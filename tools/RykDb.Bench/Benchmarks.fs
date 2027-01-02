// ===========================================================================
// RykDbの性能ベンチマーク。
//
// 目的: 性能に影響する変更の前後を同じ条件で比較できるようにする。
// CIではビルドのみ。実行は手元で `dotnet run -c Release` を使う。
//
// 方針:
//   * クエリ系は `Session.OpenWithSync`（background compactionなしの同期flush）で開き、
//     background compactionのタイミングで測定が揺れないようにする。
//   * シード後は一度CloseしてmemtableをSSTableへflushし、
//     ディスクからの走査を測る（再オープンして測定する）。
//   * ポイント検索は4段階を同じDBで測れるようにする:
//       PointLookup（SQL、計画キャッシュあり）
//       > PointLookupParsed（parse済みの文、キャッシュなし）
//       > PointLookupPlanned（計画済みの木）> PointLookupStorage（ストレージ直）
//     PointLookupはSession.Executeの計画キャッシュが効くため、
//     PointLookupParsedより速いことがある。両者の差はparseコストではなく
//     計画キャッシュの効果（ヒット vs 毎回の計画）として読む。
//     parse単体はParsePoint（字句解析 + 構文解析だけ）で直接測る。
//     4段階の差はコストの単純な内訳分解ではない。
//   * compactionは内部APIを使い、4本のL0ファイルを1回compactする。
//     出力は呼び出しごとに削除する（削除時間は測定対象外）。
// ===========================================================================

namespace RykDb.Bench

open System.IO
open BenchmarkDotNet.Attributes
open RykDb.Core

module private Check =
    let ok (r: Result<'a, DbError>) =
        match r with
        | Ok v -> v
        | Error e -> failwith (DbError.toDisplayString e)

module private BenchEnv =
    let newTempDir (label: string) =
        let id = System.Guid.NewGuid().ToString "N"
        let dir = Path.Combine(Path.GetTempPath(), sprintf "rykdb-bench-%s-%s" label id)
        Directory.CreateDirectory dir |> ignore
        dir

    let deleteDir (dir: string) =
        try
            if Directory.Exists dir then
                Directory.Delete(dir, true)
        with _ ->
            ()

module private BenchText =
    /// 48文字程度のTEXT値（可変長の符号化・コピーを含む行を作る）。
    let ofInt (i: int) =
        sprintf "value-%08d-0123456789abcdef0123456789abcdef" i

module private BenchKey =
    let intKey (i: int) =
        OrderPreserving.writeValue (SqlValue.Int(int64 i)) Writer.Empty
        |> Result.map Writer.toArray
        |> Check.ok

/// クエリ系のベンチマーク。
/// シードは1回だけ行い、その後は同じDBを読み続ける。
[<MemoryDiagnoser>]
type QueryBenchmarks() =
    let mutable session = Unchecked.defaultof<Session>
    let mutable root = ""
    /// `pointSql` をparseした文。parseを除いた実行を測るために1回だけ作る。
    let mutable parsedLookup = Unchecked.defaultof<Statement>
    /// `pointSql` のSELECT文。計画だけの計測で使う。
    let mutable lookupSelect = Unchecked.defaultof<SelectStatement>
    /// `pointSql` の計画。parseとplanを除いた実行を測るために1回だけ作る。
    let mutable lookupPlan = Unchecked.defaultof<PlannedQuery>
    /// 4テーブル結合のDP / 貪欲計画（A/B用）。
    let mutable join4SparseSelect = Unchecked.defaultof<SelectStatement>
    let mutable join4SparseDp = Unchecked.defaultof<PlannedQuery>
    let mutable join4SparseGreedy = Unchecked.defaultof<PlannedQuery>
    let mutable join4DenseDp = Unchecked.defaultof<PlannedQuery>
    let mutable join4DenseGreedy = Unchecked.defaultof<PlannedQuery>
    /// 相関EXISTSのdecorrelation無効のA/B用（同じデータを別rootに持つ）。
    let mutable offSession = Unchecked.defaultof<Session>
    let mutable offRoot = ""
    /// `SELECT b` が復号する列（id, a, bのbだけ）。PkLookupが使うマスクと同じ。
    let lookupMask = [| false; false; true |]
    let pointSql = "SELECT b FROM t WHERE id = 50000"
    let countSql = "SELECT COUNT(*) FROM t"
    let rangeSql = "SELECT COUNT(*) FROM t WHERE id BETWEEN 1000 AND 1999"
    let filterSql = "SELECT COUNT(*) FROM t WHERE a < 50"
    let constantSql = "SELECT 1 FROM t"
    let constantCountSql = "SELECT COUNT(*) FROM t WHERE 1 = 1"
    let literalSql = "SELECT 1"
    let groupBySql = "SELECT a, COUNT(*) FROM t GROUP BY a"
    let distinctSql = "SELECT DISTINCT a FROM t"
    let orderBySql = "SELECT a FROM t ORDER BY a LIMIT 10"
    let joinSql = "SELECT COUNT(*) FROM a JOIN b ON a.id = b.id JOIN c ON b.id = c.id"
    let mergeJoinSql = "SELECT COUNT(*) FROM a JOIN b ON a.id = b.id"
    // 左を主キー1行に絞るので右を主キーで引く（IndexNestedLoop(pk)）。
    let indexNestedLoopSql =
        "SELECT COUNT(*) FROM a JOIN b ON a.id = b.id WHERE a.id = 10000"

    // 直積を含む疎な4テーブル結合（結合順のDPで中間行数が変わる形）。
    let join4SparseSql =
        "SELECT COUNT(*) FROM j1 JOIN j2 ON TRUE JOIN j3 ON TRUE JOIN j4 ON j3.id = j4.id"

    // 全テーブルが結合述語で繋がる密な4テーブル結合。
    let join4DenseSql =
        "SELECT COUNT(*) FROM j1 JOIN j2 ON j1.id = j2.id JOIN j3 ON j2.id = j3.id JOIN j4 ON j3.id = j4.id"

    // 同じ形・同じ行数で、ANALYZEしていないテーブル（統計あり / なしの比較用）。
    let join4SparseNoStatsSql =
        "SELECT COUNT(*) FROM k1 JOIN k2 ON TRUE JOIN k3 ON TRUE JOIN k4 ON k3.id = k4.id"

    let join4DenseNoStatsSql =
        "SELECT COUNT(*) FROM k1 JOIN k2 ON k1.id = k2.id JOIN k3 ON k2.id = k3.id JOIN k4 ON k3.id = k4.id"

    let residualJoinSql =
        "SELECT COUNT(*) FROM a JOIN b ON a.id = b.id AND a.v + b.v > 190"
    // 結果は0行。ON句だけを200 × 20,000回評価する（出力行の割当を除く）。
    let nestedLoopSql = "SELECT COUNT(*) FROM c JOIN b ON c.v = b.v + 1000"
    // EXISTSの等値相関のA/B（500行 / 50種類のキー）。
    let correlatedSql =
        "SELECT COUNT(*) FROM ct AS o WHERE EXISTS (SELECT 1 FROM ct AS x WHERE x.v = o.v)"

    let insertSql =
        let values = [ for i in 0..99 -> sprintf "(%d, 'payload')" i ] |> String.concat ", "
        sprintf "BEGIN; INSERT INTO ins VALUES %s; ROLLBACK;" values

    /// 10,000行を2,000行ずつ5文に分けたINSERT（1 transactionで流してROLLBACKする）。
    let insert10kStatements =
        [|
            for block in 0..4 ->
                let start = block * 2_000
                let stop = start + 1_999

                let values =
                    [ for i in start..stop -> sprintf "(%d, 'payload')" i ] |> String.concat ", "

                sprintf "INSERT INTO ins VALUES %s" values
        |]

    /// 主キーのポイント検索500回分（SQLの組み立て時間を測定に含めない）。
    let lookup500Sql =
        Array.init 500 (fun i -> sprintf "SELECT b FROM t WHERE id = %d" (i + 1))

    member private _.Exec(sql: string) =
        session.Execute sql |> Check.ok |> ignore

    member private this.Seed(table: string, batchSize: int, maxId: int, row: int -> string) =
        for start in 0..batchSize..maxId do
            let stop = min maxId (start + batchSize - 1)
            this.Exec "BEGIN"
            let values = [ for i in start..stop -> row i ] |> String.concat ", "
            this.Exec(sprintf "INSERT INTO %s VALUES %s" table values)
            this.Exec "COMMIT"

    [<GlobalSetup>]
    member this.Setup() =
        root <- BenchEnv.newTempDir "query"
        session <- Session.OpenWithSync(root, SessionOptions.Default) |> Check.ok
        this.Exec "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)"
        this.Exec "CREATE TABLE a (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE b (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE c (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE ins (id INTEGER PRIMARY KEY, v TEXT)"
        this.Exec "CREATE TABLE j1 (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE j2 (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE j3 (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE j4 (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE k1 (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE k2 (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE k3 (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Exec "CREATE TABLE k4 (id INTEGER PRIMARY KEY, v INTEGER)"

        this.Seed("t", 10_000, 99_999, fun i -> sprintf "(%d, %d, '%s')" i (i % 1000) (BenchText.ofInt i))
        this.Seed("a", 5_000, 19_999, fun i -> sprintf "(%d, %d)" i (i % 100))
        this.Seed("b", 5_000, 19_999, fun i -> sprintf "(%d, %d)" i (i % 100))
        this.Seed("c", 200, 199, fun i -> sprintf "(%d, %d)" i i)
        this.Seed("j1", 10, 0, fun _ -> "(1, 1)")
        this.Seed("j2", 10, 99, fun i -> sprintf "(%d, %d)" i i)
        this.Seed("j3", 10, 9, fun i -> sprintf "(%d, %d)" i i)
        this.Seed("j4", 10, 9, fun i -> sprintf "(%d, %d)" i i)
        this.Seed("k1", 10, 0, fun _ -> "(1, 1)")
        this.Seed("k2", 10, 99, fun i -> sprintf "(%d, %d)" i i)
        this.Seed("k3", 10, 9, fun i -> sprintf "(%d, %d)" i i)
        this.Seed("k4", 10, 9, fun i -> sprintf "(%d, %d)" i i)
        this.Exec "ANALYZE j1"
        this.Exec "ANALYZE j2"
        this.Exec "ANALYZE j3"
        this.Exec "ANALYZE j4"

        session.Close() |> Check.ok |> ignore

        session <- Session.OpenWithSync(root, SessionOptions.Default) |> Check.ok

        let select =
            match Parser.parseStatementsWith [||] pointSql with
            | Ok [ Statement.Select stmt ] -> stmt
            | Ok _ -> failwith "PointLookup の SQL は SELECT 1文である必要があります"
            | Error e -> failwith (DbError.toDisplayString e)

        parsedLookup <- Statement.Select select
        lookupSelect <- select
        lookupPlan <- session.PrepareSelect select |> Check.ok

        let selectOf sql =
            match Parser.parseStatementsWith [||] sql with
            | Ok [ Statement.Select stmt ] -> stmt
            | Ok _ -> failwithf "1文の SELECT である必要があります: %s" sql
            | Error e -> failwith (DbError.toDisplayString e)

        let join4SparseStmt = selectOf join4SparseSql
        join4SparseSelect <- join4SparseStmt
        join4SparseDp <- session.PrepareSelect join4SparseStmt |> Check.ok
        join4SparseGreedy <- session.PrepareSelectWith(JoinOrderStrategy.Greedy, join4SparseStmt) |> Check.ok
        join4DenseDp <- session.PrepareSelect(selectOf join4DenseSql) |> Check.ok

        join4DenseGreedy <-
            session.PrepareSelectWith(JoinOrderStrategy.Greedy, selectOf join4DenseSql)
            |> Check.ok

        let rowCount (op: Op) =
            (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op |> Check.ok).Length

        let plannedRows =
            try
                let op =
                    PlanExec.exec lookupPlan.Context lookupPlan.Tree lookupPlan.Input |> Check.ok

                rowCount op
            finally
                lookupPlan.Context.Scope.DisposeAll()

        let storageRows =
            try
                let op =
                    ExecAccess.byPrimaryKeyMasked lookupPlan.Context "t" [| SqlValue.Int 50000L |] lookupMask
                    |> Check.ok

                rowCount op
            finally
                lookupPlan.Context.Scope.DisposeAll()

        if plannedRows <> 1 || storageRows <> 1 then
            failwithf "PointLookup の低レベルシナリオが 1行を返しません（planned=%d, storage=%d）" plannedRows storageRows

        this.Exec "CREATE TABLE ct (id INTEGER PRIMARY KEY, v INTEGER)"
        this.Seed("ct", 100, 499, fun i -> sprintf "(%d, %d)" i (i % 50))

        offRoot <- BenchEnv.newTempDir "query-off"

        offSession <-
            Session.OpenWithSync(
                offRoot,
                { SessionOptions.Default with
                    Decorrelate = false
                }
            )
            |> Check.ok

        let execOff sql =
            offSession.Execute sql |> Check.ok |> ignore

        execOff "CREATE TABLE ct (id INTEGER PRIMARY KEY, v INTEGER)"

        for block in 0..4 do
            let start = block * 100
            let stop = start + 99
            execOff "BEGIN"

            let values =
                [ for i in start..stop -> sprintf "(%d, %d)" i (i % 50) ] |> String.concat ", "

            execOff (sprintf "INSERT INTO ct VALUES %s" values)
            execOff "COMMIT"

        let countOf (s: Session) =
            let r = s.Execute correlatedSql |> Check.ok

            match r.Rows with
            | [| [| SqlValue.Int n |] |] -> n
            | _ -> failwith "Correlated EXISTS の COUNT(*) が想定外の形です"

        if countOf session <> 500L || countOf offSession <> 500L then
            failwith "Correlated EXISTS の A/B で件数が一致しません"

    [<GlobalCleanup>]
    member _.Cleanup() =
        try
            if not (isNull (box session)) then
                session.Close() |> ignore
        with _ ->
            ()

        try
            if not (isNull (box offSession)) then
                offSession.Close() |> ignore
        with _ ->
            ()

        BenchEnv.deleteDir root
        BenchEnv.deleteDir offRoot

    /// 主キーのポイント検索（SSTableのBloom + 部分読み）。
    /// `Session.Execute`を使うため、単純SELECTの計画キャッシュが効く。
    [<Benchmark>]
    member this.PointLookup() = this.Exec pointSql

    /// 字句解析 + 構文解析だけ（計画・実行はしない）。
    /// 4段階の差からparseを切り出すのではなく、パーサ変更のA/Bに使う。
    [<Benchmark>]
    member _.ParsePoint() =
        (Parser.parseStatementsWith [||] pointSql |> Check.ok).Length

    /// parse済みの文をそのまま実行する（lexer / parserとSessionのゲートを通らない）。
    /// `Session.ExecuteStatement`を使うため計画キャッシュは効かない。
    /// `PointLookup` との差はparseコストではなく計画キャッシュの効果を含む。
    [<Benchmark>]
    member _.PointLookupParsed() =
        // 読み取り専用のSELECTは状態を変えないので、同じSessionを使い続けられる。
        let result = session.ExecuteStatement parsedLookup |> Check.ok
        result.Rows.Length

    /// 計画済みの論理木からOpを組み立てて実行する（parseもplanもしない）。
    /// `PointLookupParsed` との差はプランナのコストになるが、
    /// 実行経路も異なる（ExecuteStatement vs PlanExec）ため厳密な内訳ではない。
    /// 行のmaterializeは `Op.toArrayLimited` まで
    /// （`Engine.runSelect` の `ensureLoaded` / 行の複製は含まない）。
    [<Benchmark>]
    member _.PointLookupPlanned() =
        let ctx = lookupPlan.Context

        try
            let op = PlanExec.exec ctx lookupPlan.Tree lookupPlan.Input |> Check.ok
            (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op |> Check.ok).Length
        finally
            ctx.Scope.DisposeAll()

    /// ストレージ層の主キー検索だけ（`PkLookup` が実行する呼び出しそのもの）。
    /// Dml → RowStore → SSTableのポイント検索と、必要な列の復号だけを測る。
    [<Benchmark>]
    member _.PointLookupStorage() =
        let ctx = lookupPlan.Context

        try
            let op =
                ExecAccess.byPrimaryKeyMasked ctx "t" [| SqlValue.Int 50000L |] lookupMask
                |> Check.ok

            (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op |> Check.ok).Length
        finally
            ctx.Scope.DisposeAll()

    /// parse済みの文から計画だけを組み立てる（計画キャッシュなし）。
    [<Benchmark>]
    member _.PlanPoint() =
        let plan = session.PrepareSelect lookupSelect |> Check.ok

        try
            plan.Input.Columns.Length
        finally
            plan.Context.Scope.DisposeAll()

    /// 疎な4テーブルJOINの計画だけを組み立てる（DP）。
    [<Benchmark>]
    member _.PlanJoin4SparseDp() =
        let plan = session.PrepareSelect join4SparseSelect |> Check.ok

        try
            plan.Input.Columns.Length
        finally
            plan.Context.Scope.DisposeAll()

    /// 疎な4テーブルJOINの計画だけを組み立てる（貪欲法）。
    [<Benchmark>]
    member _.PlanJoin4SparseGreedy() =
        let plan =
            session.PrepareSelectWith(JoinOrderStrategy.Greedy, join4SparseSelect)
            |> Check.ok

        try
            plan.Input.Columns.Length
        finally
            plan.Context.Scope.DisposeAll()

    /// 全件のCOUNT(*)。
    /// 現状は値もデコードするため、値の遅延デコードの効果を測る基準になる。
    [<Benchmark>]
    member this.CountStar() = this.Exec countSql

    /// 主キーの範囲走査（RangeScan）。
    [<Benchmark>]
    member this.RangeScan() = this.Exec rangeSql

    /// 索引の無い列の全走査（SeqScan + Filter）。
    [<Benchmark>]
    member this.FilterSeqScan() = this.Exec filterSql

    /// 定数射影（行の値を一切読まない）。
    [<Benchmark>]
    member this.SelectConstant() = this.Exec constantSql

    /// 定数述語のCOUNT(*)（行の値を一切読まない）。
    [<Benchmark>]
    member this.CountConstantWhere() = this.Exec constantCountSql

    /// 定数 SELECT 1（行を一切読まないクエリの固定費）。
    [<Benchmark>]
    member this.SelectLiteral() = this.Exec literalSql

    /// 全件の GROUP BY（通常経路の集約。スピル強制版は SpillBenchmarks）。
    [<Benchmark>]
    member this.GroupByA() = this.Exec groupBySql

    /// 全件の DISTINCT（通常経路の重複除去）。
    [<Benchmark>]
    member this.DistinctA() = this.Exec distinctSql

    /// 全件の ORDER BY ... LIMIT 10（通常経路のソート）。
    [<Benchmark>]
    member this.OrderByLimit10() = this.Exec orderBySql

    /// 3テーブルJOIN（主キー同士の等値結合）。
    [<Benchmark>]
    member this.Join3Tables() = this.Exec joinSql

    /// 直積を含む疎な4テーブルJOIN（結合順の効果を測る）。
    [<Benchmark>]
    member this.Join4TablesSparse() = this.Exec join4SparseSql

    /// 全テーブルが結合述語で繋がる密な4テーブルJOIN。
    [<Benchmark>]
    member this.Join4TablesDense() = this.Exec join4DenseSql

    /// 疎な4テーブルJOINを統計なしのテーブルで実行する（統計ありとの比較用）。
    [<Benchmark>]
    member this.Join4TablesSparseNoStats() = this.Exec join4SparseNoStatsSql

    /// 密な4テーブルJOINを統計なしのテーブルで実行する（統計ありとの比較用）。
    [<Benchmark>]
    member this.Join4TablesDenseNoStats() = this.Exec join4DenseNoStatsSql

    /// 計画済みの4テーブルJOINを実行する（parse / planを含めない）。
    /// DPと貪欲の差はこの4つを比べる。
    member private _.RunPlanned(plan: PlannedQuery) =
        try
            let op = PlanExec.exec plan.Context plan.Tree plan.Input |> Check.ok

            (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op |> Check.ok).Length
        finally
            plan.Context.Scope.DisposeAll()

    [<Benchmark>]
    member this.Join4TablesSparseDp() = this.RunPlanned join4SparseDp

    [<Benchmark>]
    member this.Join4TablesSparseGreedy() = this.RunPlanned join4SparseGreedy

    [<Benchmark>]
    member this.Join4TablesDenseDp() = this.RunPlanned join4DenseDp

    [<Benchmark>]
    member this.Join4TablesDenseGreedy() = this.RunPlanned join4DenseGreedy

    /// 2テーブルの等値結合（主キー順の走査なのでマージ結合になる）。
    [<Benchmark>]
    member this.MergeJoin2Tables() = this.Exec mergeJoinSql

    /// 左が主キー1行の等値結合（右を主キーで引くインデックス入れ子ループ）。
    /// 4つの結合アルゴリズムを同じデータで比べるための計測。
    [<Benchmark>]
    member this.IndexNestedLoop2Tables() = this.Exec indexNestedLoopSql

    /// 等値キー + residualの結合（左右の行を連結せずにONを評価する経路）。
    [<Benchmark>]
    member this.JoinWithResidual() = this.Exec residualJoinSql

    /// 非等値の入れ子ループ（結果0行）。ON句の評価だけを測る。
    [<Benchmark>]
    member this.NestedLoopNoMatch() = this.Exec nestedLoopSql

    /// EXISTSの等値相関をValueSetへ置き換える経路（decorrelation有効）。
    [<Benchmark>]
    member _.CorrelatedExistsValueSet() =
        session.Execute correlatedSql |> Check.ok |> ignore

    /// 同じクエリを現行のApply（外側行ごとの再計画）で実行する。
    [<Benchmark>]
    member _.CorrelatedExistsApply() =
        offSession.Execute correlatedSql |> Check.ok |> ignore

    /// 100行のINSERT + ROLLBACK（parse / plan / 制約検査 / transactionバッファ）。
    [<Benchmark>]
    member this.Insert100Rows() = this.Exec insertSql

    /// 10,000行のINSERT（2,000行 × 5文）+ ROLLBACK。
    [<Benchmark>]
    member this.Insert10kRows() =
        this.Exec "BEGIN"

        for sql in insert10kStatements do
            this.Exec sql

        this.Exec "ROLLBACK"

    /// 主キーのポイント検索を500回連続で行う。
    [<Benchmark>]
    member _.PointLookup500() =
        let mutable rows = 0L

        for sql in lookup500Sql do
            let r = session.Execute sql |> Check.ok
            rows <- rows + int64 r.Rows.Length

        rows

/// スピル経路を強制するベンチマーク。
/// 作業メモリを1バイトにして、DISTINCT / GROUP BY / JOIN / ORDER BYが
/// 一時ファイルへ退避する経路を測る（通常経路との差はQueryBenchmarksと比較する）。
[<MemoryDiagnoser>]
type SpillBenchmarks() =
    let mutable session = Unchecked.defaultof<Session>
    let mutable baseline = Unchecked.defaultof<Session>
    let mutable root = ""
    let mutable baseRoot = ""
    let mutable spillDir = ""

    let distinctSql = "SELECT DISTINCT v FROM t"
    let groupBySql = "SELECT v, COUNT(*) FROM t GROUP BY v"
    let joinSql = "SELECT COUNT(*) FROM a JOIN b ON a.id = b.id JOIN c ON b.id = c.id"
    // 結合キーが主キーでない（走査順と一致しない）JOIN。ハッシュのパーティション経路を通る。
    let joinByValueSql =
        "SELECT COUNT(*) FROM a JOIN b ON a.v = b.v JOIN c ON b.v = c.v"

    // `LIMIT` を付けると `ExtSort` のtop-N経路（`TopNMaxLimit`以下）に入ってスピルしないため、
    // 外部マージソートを通すここではLIMITを付けない。
    let sortSql = "SELECT v FROM t ORDER BY v"

    member private _.Exec(sql: string) =
        session.Execute sql |> Check.ok |> ignore

    /// 通常経路（スピルなし）で同じSQLを実行する。`*Spill` との比較基準。
    member private _.ExecNoSpill(sql: string) =
        baseline.Execute sql |> Check.ok |> ignore

    /// 結果を順序非依存の文字列にする（退避経路と通常経路の比較用）。
    member private _.RowsText(s: Session, sql: string) =
        let res = s.Execute sql |> Check.ok

        res.Rows
        |> Array.map (Array.map SqlLiteral.toSqlLiteral >> String.concat ",")
        |> Array.sort
        |> String.concat "|"

    [<GlobalSetup>]
    member this.Setup() =
        root <- BenchEnv.newTempDir "spill"
        baseRoot <- BenchEnv.newTempDir "spill-base"
        spillDir <- Path.Combine(root, "spill")
        Directory.CreateDirectory spillDir |> ignore

        let options =
            { SessionOptions.Default with
                WorkMemBytes = 1L
                SortBufferBytes = 1L
                SpillDirectory = Some spillDir
            }

        session <- Session.OpenWithSync(root, options) |> Check.ok
        baseline <- Session.OpenWithSync(baseRoot, SessionOptions.Default) |> Check.ok

        let seedInto (s: Session) =
            let exec (sql: string) = s.Execute sql |> Check.ok |> ignore

            exec "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
            exec "CREATE TABLE a (id INTEGER PRIMARY KEY, v INTEGER)"
            exec "CREATE TABLE b (id INTEGER PRIMARY KEY, v INTEGER)"
            exec "CREATE TABLE c (id INTEGER PRIMARY KEY, v INTEGER)"

            let seed table count =
                let values =
                    [ for i in 0 .. count - 1 -> sprintf "(%d, %d)" i (i % 50) ]
                    |> String.concat ", "

                exec (sprintf "INSERT INTO %s VALUES %s" table values)

            seed "t" 2000
            seed "a" 200
            seed "b" 200
            seed "c" 200

        seedInto session
        seedInto baseline

        for sql in [ distinctSql; groupBySql; joinSql; joinByValueSql; sortSql ] do
            let spilled = this.RowsText(session, sql)
            let normal = this.RowsText(baseline, sql)

            if spilled <> normal then
                failwithf "スピル経路の結果が通常経路と一致しません: %s\n  spill=%s\n  normal=%s" sql spilled normal

    [<GlobalCleanup>]
    member _.Cleanup() =
        for s in [ session; baseline ] do
            try
                if not (isNull (box s)) then
                    s.Close() |> ignore
            with _ ->
                ()

        BenchEnv.deleteDir root
        BenchEnv.deleteDir baseRoot

    /// DISTINCTの外部重複除去（連番で最初の出現順を復元する経路）。
    [<Benchmark>]
    member this.DistinctSpill() = this.Exec distinctSql

    /// GROUP BYの外部集約（パーティション＋salt再分割の経路）。
    [<Benchmark>]
    member this.GroupBySpill() = this.Exec groupBySql

    /// 3テーブルJOIN（右側が上限を超え、パーティション分割ハッシュへ入る経路）。
    [<Benchmark>]
    member this.Join3TablesSpill() = this.Exec joinSql

    /// 結合キーが主キーでない3テーブルJOIN（未整列のキーでハッシュのパーティション経路を通る）。
    [<Benchmark>]
    member this.JoinByValueSpill() = this.Exec joinByValueSql

    /// ORDER BYの外部マージソート（受け皿1バイト）。
    [<Benchmark>]
    member this.SortSpill() = this.Exec sortSql

    /// スピルなしの基準（`DistinctSpill` と同じSQLを通常経路で実行する）。
    [<Benchmark>]
    member this.DistinctNoSpill() = this.ExecNoSpill distinctSql

    /// スピルなしの基準（`GroupBySpill` と同じSQL）。
    [<Benchmark>]
    member this.GroupByNoSpill() = this.ExecNoSpill groupBySql

    /// スピルなしの基準（`Join3TablesSpill` と同じSQL）。
    [<Benchmark>]
    member this.Join3TablesNoSpill() = this.ExecNoSpill joinSql

    /// スピルなしの基準（`JoinByValueSpill` と同じSQL）。
    [<Benchmark>]
    member this.JoinByValueNoSpill() = this.ExecNoSpill joinByValueSql

    /// スピルなしの基準（`SortSpill` と同じSQL）。
    [<Benchmark>]
    member this.SortNoSpill() = this.ExecNoSpill sortSql

/// compactionのベンチマーク。
/// L0に `RowsPerFile` 件のファイルを4本作り、1回のL0 → L1 compactionを測る。
[<MemoryDiagnoser>]
type CompactionBenchmarks() =
    let mutable dir = ""
    let mutable version = Version.Empty
    let mutable added: FileMetaData list = []

    /// 1ファイルあたりの行数（L0ファイルは4本）。
    [<Params(25_000, 100_000)>]
    member val RowsPerFile = 0 with get, set

    member private _.OpenScan(f: FileMetaData) =
        match SstReader.openPartial (FileMetaData.path dir f.FileNumber) with
        | Error e -> Error e
        | Ok partial -> Ok(SstRange.rangeScanPartialRaw [||] 0 partial)

    [<GlobalSetup>]
    member this.Setup() =
        dir <- BenchEnv.newTempDir "compaction"
        let fileCount = 4
        let rowsPerFile = this.RowsPerFile
        let mutable current = Version.Empty

        for file in 0 .. fileCount - 1 do
            let entries =
                [|
                    for i in 0 .. rowsPerFile - 1 ->
                        let id = i * fileCount + file

                        SstEntry.make
                            (BenchKey.intKey id)
                            (uint64 (file + 1))
                            (ValueSome [| SqlValue.Int(int64 id); SqlValue.Text(BenchText.ofInt id) |])
                |]

            let meta =
                FileMetaData.writeSstableWithOptions
                    dir
                    (int64 (10 + file))
                    0
                    0.01
                    entries.Length
                    BlockCompression.None
                    (BclStorageSync.Instance :> IStorageSync)
                    None
                    entries
                |> Check.ok

            current <- Version.addFile meta current

        version <- current

    [<GlobalCleanup>]
    member _.Cleanup() = BenchEnv.deleteDir dir

    /// L0の4ファイルを1回compactionする。
    [<Benchmark>]
    member this.CompactL0() =
        let result =
            Compaction.compactSyncWithConfig
                dir
                version
                CompactionOptions.Defaults
                0UL
                100L
                this.OpenScan
                BlockCompression.None
                (BclStorageSync.Instance :> IStorageSync)
                None
            |> Check.ok

        added <- result.Added

    /// 出力ファイルは測定の外側で削除する（削除時間を混ぜない）。
    [<IterationCleanup>]
    member _.CleanupInvocation() =
        let files = added
        added <- []

        if not (List.isEmpty files) then
            FileMetaData.deleteObsolete dir files |> Check.ok |> ignore

/// 式評価器のマイクロベンチ。
/// DBを使わず、`Eval` のKont / Stepなどの割当だけを見る。
[<MemoryDiagnoser>]
type EvalBenchmarks() =
    let outCol name =
        {
            Name = name
            Qualifier = Some "t"
            DataType = Some DataType.Integer
        }

    let schema =
        {
            Columns = [| outCol "a"; outCol "b" |]
            Tables = [ "t" ]
        }

    let row = [| SqlValue.Int 500L; SqlValue.Int 10L |]
    let compareA = SqlValue.Int 1L
    let compareB = SqlValue.Int 2L

    let col name =
        Expr.Column { Qualifier = Some "t"; Name = name }

    // 評価器キャッシュは式の参照等価で引くため、リテラルと列の式も使い回す。
    let literalExpr = Expr.Literal(Literal.Int 1L)
    let columnA = col "a"

    // a = b + 1000（二項2つ + 列2つ + リテラル1つ）
    let binary =
        Expr.Binary(BinaryOp.Eq, col "a", Expr.Binary(BinaryOp.Add, col "b", Expr.Literal(Literal.Int 1000L)))

    // a < 1000 AND (b = 10 OR b IS NULL)
    let complex =
        Expr.Binary(
            BinaryOp.And,
            Expr.Binary(BinaryOp.Lt, col "a", Expr.Literal(Literal.Int 1000L)),
            Expr.Binary(
                BinaryOp.Or,
                Expr.Binary(BinaryOp.Eq, col "b", Expr.Literal(Literal.Int 10L)),
                Expr.IsNull(col "b", false)
            )
        )

    // 式はすべて計画時に列解決済み（ベンチは評価だけを見る）。
    let resolver = EvalPrepare.prepare schema [ literalExpr; columnA; binary; complex ]

    [<Benchmark>]
    member _.MatchesLiteralV() =
        Eval.matchesWithV resolver row literalExpr |> ignore

    [<Benchmark>]
    member _.MatchesColumnV() =
        Eval.matchesWithV resolver row columnA |> ignore

    [<Benchmark>]
    member _.MatchesBinaryV() =
        Eval.matchesWithV resolver row binary |> ignore

    [<Benchmark>]
    member _.MatchesComplexV() =
        Eval.matchesWithV resolver row complex |> ignore

    [<Benchmark>]
    member _.MatchesComplexJoinedV() =
        Eval.matchesJoinedV resolver row row complex |> ignore

    [<Benchmark>]
    member _.CompareValuesV() =
        match SqlValueCompare.compareValuesV compareA compareB with
        | DbOk _ -> ()
        | DbErr _ -> failwith "比較できませんでした"

/// Op（Volcano pull）のマイクロベンチ。
/// DBを使わず、pull層（`Op.next` / `Op.pull` / `map` / `filter` / `skip` / `take`）の割当を見る。
[<MemoryDiagnoser>]
type OpBenchmarks() =
    /// 1行2列（a, b）。フィルタはa、変換はbを使う。
    let rows =
        Array.init 10_000 (fun i -> [| SqlValue.Int(int64 i); SqlValue.Int(int64 (i % 100)) |])

    /// a >= 5000だけ通す。
    let predicate (r: Row) =
        DbOk(
            match r.[0] with
            | SqlValue.Int v -> v >= 5000L
            | _ -> false
        )

    /// bを +1する（新しい行を作る）。
    let mapper (r: Row) =
        DbOk
            [|
                r.[0]
                SqlValue.Int(
                    match r.[1] with
                    | SqlValue.Int v -> v + 1L
                    | _ -> 0L
                )
            |]

    /// 1行だけのStep。`next` の呼び出しコストだけを見る（Stepは純粋なので再利用してよい）。
    let step = Op.emit [| SqlValue.Int 1L |] Op.Empty

    /// 材料化だけ（`ofArray` → `toArray`）。
    [<Benchmark>]
    member _.OpMaterialize() =
        Op.ofArray rows
        |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
        |> Check.ok
        |> ignore

    /// filter → map → skip → takeのパイプライン（10,000行のうち1,000行を出す）。
    [<Benchmark>]
    member _.OpFilterMapTake() =
        Op.ofArray rows
        |> Op.filter predicate
        |> Op.map mapper
        |> Op.skip 100
        |> Op.take 1000
        |> Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue
        |> Check.ok
        |> ignore

    /// `Step` から1行引く。`next` の `Ok` / `Some` / tupleの割当を見る。
    [<Benchmark>]
    member _.NextStep() =
        match Op.next step with
        | OpStep.OpRow _ -> ()
        | OpStep.OpDone -> failwith "行が返りませんでした"
        | OpStep.OpError e -> failwith (DbError.toDisplayString e)

/// 索引のストレージ・書き込み・被覆 / 非被覆読みのベンチマーク。
/// 同じデータを「索引あり」「索引なし」の2つのDBに入れ、
/// 総サイズの差を索引のストレージ増分として出力する。
[<MemoryDiagnoser>]
type IndexBenchmarks() =
    let mutable indexed = Unchecked.defaultof<Session>
    let mutable plain = Unchecked.defaultof<Session>
    let mutable indexedRoot = ""
    let mutable plainRoot = ""

    let exec (s: Session) (sql: string) = s.Execute sql |> Check.ok |> ignore

    let rowsOf (s: Session) (sql: string) = (s.Execute sql |> Check.ok).Rows.Length

    let seed (s: Session) (table: string) (maxId: int) =
        for start in 0..10_000..maxId do
            let stop = min maxId (start + 9_999)

            let values =
                [
                    for i in start..stop -> sprintf "(%d, %d, '%s')" i (i % 1000) (BenchText.ofInt i)
                ]
                |> String.concat ", "

            exec s "BEGIN"
            exec s (sprintf "INSERT INTO %s VALUES %s" table values)
            exec s "COMMIT"

    let insert100Sql =
        let values =
            [ for i in 0..99 -> sprintf "(%d, %d, 'payload-%d')" (20_000 + i) (i % 1000) i ]
            |> String.concat ", "

        sprintf "BEGIN; INSERT INTO t VALUES %s; ROLLBACK;" values

    let dirBytes (dir: string) =
        Directory.EnumerateFiles(dir, "*", SearchOption.AllDirectories)
        |> Seq.sumBy (fun path -> FileInfo(path).Length)

    [<GlobalSetup>]
    member _.Setup() =
        indexedRoot <- BenchEnv.newTempDir "index"
        plainRoot <- BenchEnv.newTempDir "index-plain"
        indexed <- Session.OpenWithSync(indexedRoot, SessionOptions.Default) |> Check.ok
        plain <- Session.OpenWithSync(plainRoot, SessionOptions.Default) |> Check.ok
        exec indexed "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)"
        exec plain "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)"
        exec indexed "CREATE INDEX ix_a ON t (a)"
        seed indexed "t" 19_999
        seed plain "t" 19_999

        indexed.Close() |> Check.ok |> ignore
        plain.Close() |> Check.ok |> ignore
        indexed <- Session.OpenWithSync(indexedRoot, SessionOptions.Default) |> Check.ok
        plain <- Session.OpenWithSync(plainRoot, SessionOptions.Default) |> Check.ok

        let covered = rowsOf indexed "SELECT a FROM t WHERE a = 500"
        let fetched = rowsOf indexed "SELECT b FROM t WHERE a = 500"
        let counted = rowsOf indexed "SELECT COUNT(*) FROM t WHERE a = 500"
        let ranged = rowsOf indexed "SELECT a FROM t WHERE a BETWEEN 100 AND 199"

        if covered <> 20 || fetched <> 20 || counted <> 1 || ranged <> 2000 then
            failwithf "索引ベンチの前提が崩れています（covered=%d, fetched=%d, counted=%d, ranged=%d）" covered fetched counted ranged

        printfn
            "索引のストレージ: 索引あり=%d バイト / 索引なし=%d バイト（差 %d バイト）"
            (dirBytes indexedRoot)
            (dirBytes plainRoot)
            (dirBytes indexedRoot - dirBytes plainRoot)

    [<GlobalCleanup>]
    member _.Cleanup() =
        try
            if not (isNull (box indexed)) then
                indexed.Close() |> ignore

            if not (isNull (box plain)) then
                plain.Close() |> ignore
        with _ ->
            ()

        BenchEnv.deleteDir indexedRoot
        BenchEnv.deleteDir plainRoot

    /// 被覆読み（索引列 + 主キーだけで完結する）。
    [<Benchmark>]
    member _.IndexCoveredLookup() =
        rowsOf indexed "SELECT a FROM t WHERE a = 500"

    /// 非被覆読み（本体からbをfetchする）。
    [<Benchmark>]
    member _.IndexFetchLookup() =
        rowsOf indexed "SELECT b FROM t WHERE a = 500"

    /// 件数だけ（値を復号しない）。
    [<Benchmark>]
    member _.IndexCoveredCount() =
        rowsOf indexed "SELECT COUNT(*) FROM t WHERE a = 500"

    /// 被覆の範囲読み（索引列 + 主キーだけで完結する）。
    [<Benchmark>]
    member _.IndexCoveredRange() =
        rowsOf indexed "SELECT a FROM t WHERE a BETWEEN 100 AND 199"

    /// 非被覆の範囲読み。
    [<Benchmark>]
    member _.IndexFetchRange() =
        rowsOf indexed "SELECT b FROM t WHERE a BETWEEN 100 AND 199"

    /// 索引2本（作成済みのix_aと暗黙なし）を持つ表への100行INSERT + ROLLBACK。
    [<Benchmark>]
    member _.InsertWithIndex100Rows() = exec indexed insert100Sql

    /// 索引なしの表への100行INSERT + ROLLBACK。
    [<Benchmark>]
    member _.InsertNoIndex100Rows() = exec plain insert100Sql

/// ストレージ層のポイント検索マイクロベンチ。
/// `RowStoreScan.getAtMasked`（Version leaseあり）と `IStorageEngine.GetAtMasked`
/// （leaseなし）の差が、Version pinのオーバーヘッドになる。
[<MemoryDiagnoser>]
type StorageBenchmarks() =
    let mutable store = Unchecked.defaultof<RowStore>
    let mutable root = ""
    let key = BenchKey.intKey 12345
    let physicalKey = Keyspace.prefixedKey "t" key
    let mask = [| true; true |]

    let entries () =
        [|
            for i in 0..19_999 ->
                let k = BenchKey.intKey i
                Entry.put k (uint64 i + 1UL) [| SqlValue.Int(int64 i); SqlValue.Int(int64 (i % 100)) |]
        |]

    [<GlobalSetup>]
    member _.Setup() =
        root <- BenchEnv.newTempDir "storage"

        let opened =
            RowStoreOpen.openStoreWithOptions RowStoreOptions.Background root |> Check.ok

        let opened =
            RowStoreWrite.writeBatchesWithCommitSeqWith 0UL false 0UL [ ("t", entries ()) ] opened
            |> Check.ok

        RowStoreOpen.close opened |> Check.ok
        store <- RowStoreOpen.openStoreWithOptions RowStoreOptions.Background root |> Check.ok
        let byStore = RowStoreScan.getAtMasked "t" key mask None store |> Check.ok
        let byEngine = store.Engine.GetAtMasked physicalKey mask None |> Check.ok

        if byStore.IsNone || byEngine.IsNone then
            failwithf "StorageBenchmarks のポイント検索が 1行を返しません（store=%A engine=%A）" byStore byEngine

    [<GlobalCleanup>]
    member _.Cleanup() =
        try
            if not (isNull (box store)) then
                RowStoreOpen.close store |> Check.ok |> ignore
        with _ ->
            ()

        BenchEnv.deleteDir root

    /// 公開経路（`RowStore`）。Version leaseの取得と解放を含む。
    [<Benchmark>]
    member _.RowStorePointLookup() =
        (RowStoreScan.getAtMasked "t" key mask None store |> Check.ok).IsSome

    /// エンジン直（`IStorageEngine.GetAtMasked`）。Version leaseを含まない。
    [<Benchmark>]
    member _.EnginePointLookup() =
        (store.Engine.GetAtMasked physicalKey mask None |> Check.ok).IsSome
