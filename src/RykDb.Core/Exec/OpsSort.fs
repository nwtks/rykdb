// ===========================================================================
// OpsSort — 並べ替え。
// 依存: AggExpr / Eval / EvalPrepare / ExtSort / Op / Schema / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal OpsSort =
    /// ORDER BYの式が列参照なのに解決できないときのエラーを返す。
    let private unresolvedSortColumn (schema: Schema) (keys: SortKey list) =
        keys
        |> List.tryPick (fun k ->
            Schema.tryAsColumnRef k.Expression
            |> Option.bind (fun c ->
                match Schema.resolve c schema with
                | Ok _ -> None
                | Error e -> Some e))

    /// ORDER BY式を列位置へ解決する。
    /// 修飾子の付いた参照を裸の名前に落とさない
    /// （`ORDER BY u.v` でuはあるがu.vが無いときに、別テーブルのvで並べない）。
    let private sortResolveColumn (resolve: Prepared) (k: SortKey) =
        Schema.tryAsColumnRef k.Expression
        |> Option.bind (fun c ->
            match resolve.Resolve c with
            | Ok i -> Some(i, k.Direction)
            | Error _ -> None)

    /// 列位置へ解決できたキーだけをソート計画へまとめる。
    let private sortResolvedPlanOf (resolve: Prepared) (keys: SortKey list) =
        let columns = keys |> List.map (sortResolveColumn resolve)

        if List.forall Option.isSome columns then
            Some(columns |> List.choose id)
        else
            None

    /// キー式の評価器を準備する（通常は列参照、集約後はスロット参照）。
    let private sortPrepareKeys
        (schema: Schema)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (exprs: Expr list)
        =
        if List.isEmpty groupBy && List.isEmpty aggs then
            let resolve = EvalPrepare.prepare schema exprs
            EvalPrepare.checkPrepared resolve >>= fun () -> ret (resolve, exprs)
        else
            AggExpr.prepareAggExprs groupBy aggs exprs

    /// 行末に足したキーの列位置を計算する。
    let private sortPlanOf (width: int) (keys: SortKey list) =
        keys |> List.mapi (fun i k -> width + i, k.Direction)

    /// キー式1つを評価して一時配列へ詰める。
    let private sortFillOne (resolve: Prepared) (row: Row) (keyValues: SqlValue array) (i: int) (e: Expr) =
        match Eval.evalWithV resolve row e with
        | DbOk v ->
            keyValues.[i] <- v
            DbOk()
        | DbErr er -> DbErr er

    /// 評価したキー値を一時配列へ詰める再帰本体。
    [<TailCall>]
    let rec private sortFillKeys (resolve: Prepared) (row: Row) (keyValues: SqlValue array) (i: int) =
        function
        | [] -> DbOk(Array.append row keyValues)
        | e :: tail ->
            match sortFillOne resolve row keyValues i e with
            | DbOk() -> sortFillKeys resolve row keyValues (i + 1) tail
            | DbErr er -> DbErr er

    /// キー式を評価して行末へ足すOpを作る。
    let private sortProjectKeys (resolveKeys: Prepared) (slotExprs: Expr list) (src: Op) =
        Op.map
            (fun row ->
                let keyValues = Array.zeroCreate<SqlValue> slotExprs.Length
                sortFillKeys resolveKeys row keyValues 0 slotExprs)
            src

    /// 行末のキー列を落とす。
    let private sortStripKeys (width: int) =
        Op.map (fun row -> DbOk(Array.sub row 0 width))

    /// キー位置ごとの比較可能性代表値表。
    /// キー数は少ない前提の連想リストで持ち、毎行の `Map.tryFind`/`Some` 確保を避ける。
    /// 同じキー位置の更新は先頭へ積み、参照は先頭から引く（古い項目は影になる）。
    type private SortCheckReps = (int * (int * SqlValue) list) list

    /// キー位置の代表値表を引く（無ければ空）。
    [<TailCall>]
    let rec private sortRepsOf (i: int) =
        function
        | [] -> []
        | (k, values) :: rest -> if k = i then values else sortRepsOf i rest

    /// 1列の代表値を検査してaccを更新する。
    /// 比較可能なら同じ代表値表への参照が返るので、変化したときだけ状態を更新する。
    let private sortCheckRepOf (i: int) (acc: SortCheckReps) (v: SqlValue) =
        let reps = sortRepsOf i acc

        match SqlValueCompare.checkComparabilityRep reps v with
        | DbOk reps' ->
            if obj.ReferenceEquals(reps', reps) then
                DbOk acc
            else
                DbOk((i, reps') :: acc)
        | DbErr e -> DbErr e

    /// キー1つの代表値検査を行う（NULLはスキップ）。
    let private sortCheckOne (row: Row) (reps: SortCheckReps) (i: int) =
        let v = row.[i]

        if SqlValue.isNull v then
            DbOk reps
        else
            sortCheckRepOf i reps v

    /// キー列の代表値を集めて比較不能な値を検出する。
    [<TailCall>]
    let rec private sortCheckNulls (plan: (int * SortDirection) list) (reps: SortCheckReps) (row: Row) =
        match plan with
        | [] -> DbOk reps
        | (i, _) :: tail ->
            match sortCheckOne row reps i with
            | DbOk acc -> sortCheckNulls tail acc row
            | DbErr e -> DbErr e

    /// ソートキー1つを比較する（0は「次のキーへ」を表す）。
    let private sortCompareOne (i: int) (dir: SortDirection) (a: Row) (b: Row) =
        match SqlValueCompare.compareValuesForSortV a.[i] b.[i] with
        | DbOk c ->
            if c = 0 then
                0
            else
                match dir with
                | SortDirection.Ascending -> c
                | SortDirection.Descending -> -c
        | DbErr _ -> 0

    /// ソートキーを順に比較する（比較不能な値は飛ばす）。
    [<TailCall>]
    let rec private sortCompareKeys (plan: (int * SortDirection) list) (a: Row) (b: Row) =
        match plan with
        | [] -> 0
        | (i, dir) :: tail ->
            let c = sortCompareOne i dir a b
            if c = 0 then sortCompareKeys tail a b else c

    /// 外部ソートへ渡す検査・比較関数を組み立てて実行する。
    let private sortExtSortOf (budget: MemoryBudget) (plan: (int * SortDirection) list) (limit: int option) (src: Op) =
        ExtSort.sortRowsWithLimit budget [] (sortCheckNulls plan) (sortCompareKeys plan) limit src

    /// キー式を評価して行末へ足してからソートする。
    let private sortByExpressions
        (budget: MemoryBudget)
        (schema: Schema)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (keys: SortKey list)
        (limit: int option)
        (src: Op)
        =
        let exprs = keys |> List.map _.Expression

        sortPrepareKeys schema groupBy aggs exprs
        >>= fun (resolveKeys, slotExprs) ->
            let width = schema.Columns.Length
            let plan = sortPlanOf width keys
            let projected = sortProjectKeys resolveKeys slotExprs src
            sortExtSortOf budget plan limit projected |> Result.map (sortStripKeys width)

    /// ソート。
    /// ORDER BYのキーを列位置へ解決できるならそのまま使い、式が含まれる場合はキーを評価して行末へ足してからソートする。
    /// 集約後の行（`groupBy` / `aggs` が非空）では、キー式をグループ値・集約値のスロット参照へ計画時に置き換えてから評価する
    /// （`ORDER BY COUNT(*)` / `ORDER BY age + 1` / 別名・序数経由の同じ形）。
    /// `*` / `t.*` はORDER BYには書けない。
    let sortBy
        (budget: MemoryBudget)
        (schema: Schema)
        (groupBy: Expr list)
        (aggs: (AggFunc * bool * bool * Expr) list)
        (keys: SortKey list)
        (limit: int option)
        (src: Op)
        =
        let exprs = keys |> List.map _.Expression
        let resolve = EvalPrepare.prepare schema exprs

        match unresolvedSortColumn schema keys with
        | Some e -> err e
        | None ->
            if List.isEmpty keys then
                ret src
            else
                match sortResolvedPlanOf resolve keys with
                | Some plan -> sortExtSortOf budget plan limit src
                | None -> sortByExpressions budget schema groupBy aggs keys limit src
