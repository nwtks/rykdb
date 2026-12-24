// ===========================================================================
// 走査最適化のE2Eテスト
//   A1: MIN(列) の索引端点走査
//   A2: IN / 同一列OR の索引引き
//   A3: 複合主キーの前置走査
//   A5: GROUP BY の索引順ストリーミング集約（ORDER BY + LIMIT）
//   A8: EXPLAIN の推定コスト表示（統計があるときだけ）
// ===========================================================================

module RykDb.ScanOptimizationTests

open System.Text
open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// EXPLAINの計画行を取り出す。
let private planLines (db: Session) (sql: string) =
    let r = query db ("EXPLAIN " + sql)
    r.Rows |> Array.map (fun row -> asText row.[0]) |> Array.toList

/// 計画全体を1つの文字列にする。
let private planText (db: Session) (sql: string) = planLines db sql |> String.concat "\n"

/// 1列目をINTEGERとして読む（NULLはNone）。
let private intsOf (r: StatementResult) =
    r.Rows
    |> Array.map (fun row ->
        match row.[0] with
        | SqlValue.Null -> None
        | v -> Some(asInt v))
    |> Array.toList

/// 単一列の結果を昇順に並べる（NULLは落とす）。
let private sortedInts (db: Session) (sql: string) =
    intsOf (query db sql) |> List.choose id |> List.sort

// ---------------------------------------------------------------------------
// A1: MIN(列) の索引端点走査
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: MIN(主キー) は主キー先頭の端点走査になる`` () =
    withSession "a1-min-pk"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (3,30),(1,10),(2,20)"
        let plan = planText db2 "SELECT MIN(id) FROM t"
        Assert.Contains("Aggregate", plan)
        Assert.Contains("RangeScan(", plan)
        Assert.DoesNotContain("SeqScan", plan)
        Assert.Equal<Option<int64> list>([ Some 1L ], intsOf (query db2 "SELECT MIN(id) FROM t"))

[<Fact>]
let ``ScanOptimization: MIN(索引列) は索引先頭の端点走査になりNULLを飛ばす`` () =
    withSession "a1-min-index"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"
        let db3 = exec db2 "INSERT INTO t VALUES (1,NULL),(2,30),(3,10),(4,NULL),(5,20)"
        let plan = planText db3 "SELECT MIN(v) FROM t"
        Assert.Contains("IndexRangeScan(ix_v", plan)
        Assert.DoesNotContain("SeqScan", plan)
        Assert.Equal<Option<int64> list>([ Some 10L ], intsOf (query db3 "SELECT MIN(v) FROM t"))

[<Fact>]
let ``ScanOptimization: 空表と全NULLのMINはNULLを1行返す`` () =
    withSession "a1-min-empty"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        Assert.Equal<Option<int64> list>([ None ], intsOf (query db1 "SELECT MIN(id) FROM t"))
        Assert.Equal<Option<int64> list>([ None ], intsOf (query db1 "SELECT MIN(v) FROM t"))

        let db2 = exec db1 "INSERT INTO t VALUES (1,NULL),(2,NULL)"
        Assert.Equal<Option<int64> list>([ None ], intsOf (query db2 "SELECT MIN(v) FROM t"))
        Assert.Equal<Option<int64> list>([ Some 1L ], intsOf (query db2 "SELECT MIN(id) FROM t"))

[<Fact>]
let ``ScanOptimization: GROUP BY付きMINは端点走査にしない`` () =
    withSession "a1-min-group"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,1,50),(2,1,10),(3,2,40)"
        let r = query db2 "SELECT k, MIN(v) FROM t GROUP BY k ORDER BY k"
        Assert.Equal<int>(2, r.Rows.Length)
        Assert.Equal<int64>(1L, asInt r.Rows.[0].[0])
        Assert.Equal<int64>(10L, asInt r.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt r.Rows.[1].[0])
        Assert.Equal<int64>(40L, asInt r.Rows.[1].[1])

// ---------------------------------------------------------------------------
// A2: IN / 同一列OR
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 主キーINはPkInLookupになり行が揃う`` () =
    withSession "a2-pk-in"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20),(3,30),(4,40)"
        let plan = planText db2 "SELECT id FROM t WHERE id IN (1,3)"
        Assert.Contains("PkInLookup(1; 3)", plan)
        Assert.DoesNotContain("SeqScan", plan)
        Assert.Equal<int64 list>([ 1L; 3L ], sortedInts db2 "SELECT id FROM t WHERE id IN (1,3)")

        // 不在のキーが混ざっても行は増えない
        Assert.Equal<int64 list>([ 2L ], sortedInts db2 "SELECT id FROM t WHERE id IN (2, 99)")

[<Fact>]
let ``ScanOptimization: 同じ列のORはPkInLookupになる`` () =
    withSession "a2-pk-or"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20),(3,30)"
        let plan = planText db2 "SELECT id FROM t WHERE id = 1 OR id = 3"
        Assert.Contains("PkInLookup(1; 3)", plan)
        Assert.Equal<int64 list>([ 1L; 3L ], sortedInts db2 "SELECT id FROM t WHERE id = 1 OR id = 3")

[<Fact>]
let ``ScanOptimization: 索引列INはIndexInLookupになる`` () =
    withSession "a2-index-in"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"
        let db3 = exec db2 "INSERT INTO t VALUES (1,10),(2,20),(3,30),(4,40)"
        let plan = planText db3 "SELECT id FROM t WHERE v IN (20,40)"
        Assert.Contains("IndexInLookup(ix_v", plan)
        Assert.DoesNotContain("SeqScan", plan)
        Assert.Equal<int64 list>([ 2L; 4L ], sortedInts db3 "SELECT id FROM t WHERE v IN (20,40)")

[<Fact>]
let ``ScanOptimization: INは索引が無い列では全走査+Filterになる`` () =
    withSession "a2-no-index"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, w INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20),(3,30)"
        let plan = planText db2 "SELECT id FROM t WHERE w IN (10,30)"
        Assert.Contains("SeqScan", plan)
        Assert.Contains("Filter", plan)
        Assert.Equal<int64 list>([ 1L; 3L ], sortedInts db2 "SELECT id FROM t WHERE w IN (10,30)")

[<Fact>]
let ``ScanOptimization: INはUPDATEとDELETEの候補走査にも使える`` () =
    withSession "a2-dml-in"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20),(3,30),(4,40)"
        let db3, updated = execRes db2 "UPDATE t SET v = 99 WHERE id IN (2,4)"
        Assert.Equal<int>(2, updated.RowsAffected)
        Assert.Equal<int64 list>([ 10L; 30L; 99L; 99L ], sortedInts db3 "SELECT v FROM t")

        let db4, deleted = execRes db3 "DELETE FROM t WHERE id IN (1,3)"
        Assert.Equal<int>(2, deleted.RowsAffected)
        Assert.Equal<int64 list>([ 2L; 4L ], sortedInts db4 "SELECT id FROM t")

[<Fact>]
let ``ScanOptimization: 多数のINキーでも結果が揃う`` () =
    withSession "a2-many-in"
    <| fun db0 ->
        let rows = 300
        let sql = StringBuilder()
        sql.Append "INSERT INTO t VALUES " |> ignore

        for i in 1..rows do
            if i > 1 then
                sql.Append "," |> ignore

            sql.Append(sprintf "(%d,%d)" i i) |> ignore

        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 (sql.ToString())
        let keys = [ for i in 1..rows -> string i ] |> String.concat ","
        let r = query db2 (sprintf "SELECT COUNT(*) FROM t WHERE id IN (%s)" keys)
        Assert.Equal<int64>(int64 rows, asInt r.Rows.[0].[0])

// ---------------------------------------------------------------------------
// A3: 複合主キーの前置走査
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 複合主キーの前置等値はPkPrefixScanになる`` () =
    withSession "a3-pk-prefix"
    <| fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE c (a INTEGER, b INTEGER, v INTEGER, PRIMARY KEY (a, b))"

        let db2 =
            exec db1 "INSERT INTO c VALUES (1,1,10),(1,2,20),(2,1,30),(2,2,40),(3,1,50)"

        let plan = planText db2 "SELECT v FROM c WHERE a = 1"
        Assert.Contains("PkPrefixScan(1)", plan)

        let r = query db2 "SELECT b, v FROM c WHERE a = 1 ORDER BY b"
        Assert.Equal<int>(2, r.Rows.Length)
        Assert.Equal<int64>(1L, asInt r.Rows.[0].[0])
        Assert.Equal<int64>(10L, asInt r.Rows.[0].[1])
        Assert.Equal<int64>(2L, asInt r.Rows.[1].[0])
        Assert.Equal<int64>(20L, asInt r.Rows.[1].[1])

        // 全列揃えばPkLookupのまま
        Assert.Contains("PkLookup(2, 2)", planText db2 "SELECT v FROM c WHERE a = 2 AND b = 2")
        Assert.Equal<int64 list>([ 40L ], sortedInts db2 "SELECT v FROM c WHERE a = 2 AND b = 2")

[<Fact>]
let ``ScanOptimization: 複合主キーの前置走査はORDER BY + LIMITの先頭読みになる`` () =
    withSession "a3-pk-prefix-top"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE c (a INTEGER, b INTEGER, PRIMARY KEY (a, b))"
        let db2 = exec db1 "INSERT INTO c VALUES (1,3),(1,1),(1,2),(2,1)"
        let plan = planText db2 "SELECT a, b FROM c ORDER BY a, b LIMIT 2"
        Assert.Contains("RangeScan(", plan)
        Assert.DoesNotContain("Sort", plan)

        let r = query db2 "SELECT a, b FROM c ORDER BY a, b LIMIT 2"
        Assert.Equal<int>(2, r.Rows.Length)
        Assert.Equal<int64>(1L, asInt r.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt r.Rows.[0].[1])
        Assert.Equal<int64>(1L, asInt r.Rows.[1].[0])
        Assert.Equal<int64>(2L, asInt r.Rows.[1].[1])

[<Fact>]
let ``ScanOptimization: 複合主キーの前置範囲とINは前置走査になる`` () =
    withSession "a3-pk-prefix-range"
    <| fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE c (a INTEGER, b INTEGER, v INTEGER, PRIMARY KEY (a, b))"

        let db2 =
            exec db1 "INSERT INTO c VALUES (1,1,10),(1,2,20),(1,3,30),(2,1,40),(2,2,50)"

        let between = "SELECT v FROM c WHERE a BETWEEN 1 AND 2"
        Assert.Contains("PkPrefixRangeScan(1..2)", planText db2 between)
        Assert.Equal<int64 list>([ 10L; 20L; 30L; 40L; 50L ], sortedInts db2 between)

        let inList = "SELECT v FROM c WHERE a IN (1,2)"
        Assert.Contains("PkPrefixInLookup(1; 2)", planText db2 inList)
        Assert.Equal<int64 list>([ 10L; 20L; 30L; 40L; 50L ], sortedInts db2 inList)

        let prefixedIn = "SELECT v FROM c WHERE a = 1 AND b IN (2,3)"
        Assert.Contains("PkPrefixInLookup(1, 2; 1, 3)", planText db2 prefixedIn)
        Assert.Equal<int64 list>([ 20L; 30L ], sortedInts db2 prefixedIn)

        // 上限の無い前置範囲は等値前置の外（a=2）へはみ出さない。
        let prefixedRange = "SELECT v FROM c WHERE a = 1 AND b > 1"
        Assert.Contains("PkPrefixRangeScan(1, 1..1)", planText db2 prefixedRange)
        Assert.Equal<int64 list>([ 20L; 30L ], sortedInts db2 prefixedRange)

        // DMLの候補走査も同じ前置走査を使う。
        let _, updated = execRes db2 "UPDATE c SET v = v + 100 WHERE a = 1 AND b IN (2,3)"
        Assert.Equal<int>(2, updated.RowsAffected)
        Assert.Equal<int64 list>([ 10L; 40L; 50L; 120L; 130L ], sortedInts db2 "SELECT v FROM c")

        let _, deleted = execRes db2 "DELETE FROM c WHERE a = 1 AND b > 1"
        Assert.Equal<int>(2, deleted.RowsAffected)
        Assert.Equal<int64 list>([ 10L; 40L; 50L ], sortedInts db2 "SELECT v FROM c")

[<Fact>]
let ``ScanOptimization: ANALYZEは主キーprefix NDVを保存して前置推定に使う`` () =
    withSession "a3-pk-prefix-ndv"
    <| fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE cp (a INTEGER, b INTEGER, c INTEGER, PRIMARY KEY (a, b, c))"

        // aごとにbの範囲がずれる（列NDVの積では実際より小さく出る）。
        let values =
            [
                for a in 1..10 do
                    for j in 0..19 do
                        let b = (a * 10 + j) % 100

                        for c in 0..4 do
                            yield sprintf "(%d,%d,%d)" a b c
            ]
            |> String.concat ","

        let db2 = exec db1 ("INSERT INTO cp VALUES " + values)
        let db3 = exec db2 "ANALYZE cp"
        let plan = planText db3 "SELECT * FROM cp WHERE a = 1 AND b = 10"
        Assert.Contains("PkPrefixScan(1, 10)", plan)
        Assert.Contains("rows=5", plan)

        let r = query db3 "SELECT c FROM cp WHERE a = 1 AND b = 10 ORDER BY c"
        Assert.Equal<int>(5, r.Rows.Length)

[<Fact>]
let ``ScanOptimization: LEFT JOINがあっても先頭INNER区間は先頭テーブルを緩和する`` () =
    withSession "a3-left-first-relax"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE big (id INTEGER PRIMARY KEY, v INTEGER)"

        let bigValues =
            [ 1..1000 ]
            |> List.map (fun i -> sprintf "(%d,%d)" i (i % 100))
            |> String.concat ","

        let db2 = exec db1 ("INSERT INTO big VALUES " + bigValues)
        let db2 = exec db2 "CREATE INDEX ix_big_v ON big (v)"
        let db3 = exec db2 "CREATE TABLE small (bid INTEGER PRIMARY KEY, tag INTEGER)"

        let smallValues =
            [ 1..10 ] |> List.map (fun i -> sprintf "(%d,%d)" i i) |> String.concat ","

        let db4 = exec db3 ("INSERT INTO small VALUES " + smallValues)
        let db5 = exec db4 "CREATE TABLE lft (id INTEGER PRIMARY KEY)"

        let leftValues =
            [ 1..10 ] |> List.map (fun i -> sprintf "(%d)" i) |> String.concat ","

        let db6 = exec db5 ("INSERT INTO lft VALUES " + leftValues)
        let db6 = exec db6 "ANALYZE big"
        let db6 = exec db6 "ANALYZE small"
        let db6 = exec db6 "ANALYZE lft"

        let sql =
            "SELECT COUNT(*) AS c FROM big JOIN small ON big.v = small.bid LEFT JOIN lft ON small.bid = lft.id"

        let plan = planText db6 sql
        let smallPos = plan.IndexOf("Scan(small")
        let bigPos = plan.IndexOf("Scan(big")
        Assert.True(smallPos >= 0 && bigPos >= 0, plan)
        Assert.True(smallPos < bigPos, plan)

        let _, res = execRes db6 sql
        Assert.Equal<int64>(100L, asInt res.Rows.[0].[0])

[<Fact>]
let ``ScanOptimization: MAXとDESC LIMITは主キーの逆順端点走査になる`` () =
    withSession "a3-max-desc-pk"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        let values =
            [ 1..100 ]
            |> List.map (fun i -> sprintf "(%d,%d)" i (i % 10))
            |> String.concat ","

        let db2 = exec db1 ("INSERT INTO t VALUES " + values)
        let db2 = exec db2 "CREATE INDEX ix_v ON t (v)"

        Assert.Contains("RangeScanDesc", planText db2 "SELECT MAX(id) FROM t")
        Assert.Contains("RangeScanDesc", planText db2 "SELECT id FROM t ORDER BY id DESC LIMIT 5")
        Assert.Contains("IndexRangeScanDesc(ix_v)", planText db2 "SELECT MAX(v) FROM t")
        Assert.Contains("IndexRangeScanDesc(ix_v)", planText db2 "SELECT v FROM t ORDER BY v DESC LIMIT 5")

        let _, maxValue = execRes db2 "SELECT MAX(v) AS m FROM t"
        Assert.Equal<int64>(9L, asInt maxValue.Rows.[0].[0])

        let vdesc = query db2 "SELECT v FROM t ORDER BY v DESC LIMIT 3"
        Assert.Equal<int64 list>([ 9L; 9L; 9L ], intsOf vdesc |> List.choose id)

        let _, maxRow = execRes db2 "SELECT MAX(id) AS m FROM t"
        Assert.Equal<int64>(100L, asInt maxRow.Rows.[0].[0])

        let desc = query db2 "SELECT id FROM t ORDER BY id DESC LIMIT 3"
        Assert.Equal<int64 list>([ 100L; 99L; 98L ], intsOf desc |> List.choose id)

        // WHEREの上限から逆順走査を始める。
        let boundedPk = "SELECT id FROM t WHERE id <= 50 ORDER BY id DESC LIMIT 3"
        Assert.Contains("RangeScanDesc(*..50)", planText db2 boundedPk)
        Assert.Equal<int64 list>([ 50L; 49L; 48L ], intsOf (query db2 boundedPk) |> List.choose id)

        // 下限も走査範囲に含める（下限未満では止まる）。
        let lowerPk = "SELECT id FROM t WHERE id >= 90 ORDER BY id DESC LIMIT 3"
        Assert.Contains("RangeScanDesc(90..*)", planText db2 lowerPk)
        Assert.Equal<int64 list>([ 100L; 99L; 98L ], intsOf (query db2 lowerPk) |> List.choose id)

        let betweenPk =
            "SELECT id FROM t WHERE id BETWEEN 20 AND 30 ORDER BY id DESC LIMIT 5"

        Assert.Contains("RangeScanDesc(20..30)", planText db2 betweenPk)

        Assert.Equal<int64 list>([ 30L; 29L; 28L; 27L; 26L ], intsOf (query db2 betweenPk) |> List.choose id)

        let boundedIndex = "SELECT v FROM t WHERE v <= 5 ORDER BY v DESC LIMIT 3"
        Assert.Contains("IndexRangeScanDesc(ix_v, *..5)", planText db2 boundedIndex)
        Assert.Equal<int64 list>([ 5L; 5L; 5L ], intsOf (query db2 boundedIndex) |> List.choose id)

        let lowerIndex = "SELECT v FROM t WHERE v >= 7 ORDER BY v DESC LIMIT 3"
        Assert.Contains("IndexRangeScanDesc(ix_v, 7..*)", planText db2 lowerIndex)
        Assert.Equal<int64 list>([ 9L; 9L; 9L ], intsOf (query db2 lowerIndex) |> List.choose id)

        // transactionの未確定行も逆順走査のmergeに含める（INSERT/DELETE/ROLLBACK）。
        let txnInsert = "SELECT id FROM t ORDER BY id DESC LIMIT 3"

        let dbTxn = exec db2 "BEGIN"
        let dbInTxn = exec dbTxn "INSERT INTO t VALUES (105, 5)"
        let dbInTxn = exec dbInTxn "INSERT INTO t VALUES (104, 4)"
        let dbInTxn = exec dbInTxn "DELETE FROM t WHERE id = 100"

        Assert.Equal<int64 list>([ 105L; 104L; 99L ], intsOf (query dbInTxn txnInsert) |> List.choose id)

        let dbRolled = exec dbInTxn "ROLLBACK"

        Assert.Equal<int64 list>([ 100L; 99L; 98L ], intsOf (query dbRolled txnInsert) |> List.choose id)

        // 非UNIQUE索引は主キーをtie-breakerに含める。
        let tie = "SELECT id FROM t ORDER BY v DESC, id DESC LIMIT 3"
        Assert.Contains("IndexRangeScanDesc(ix_v)", planText db2 tie)
        Assert.DoesNotContain("Sort", planText db2 tie)
        Assert.Equal<int64 list>([ 99L; 89L; 79L ], intsOf (query db2 tie) |> List.choose id)

        // tombstoneがある場合も、可視な最大値へ進む。
        let db3 = exec db2 "DELETE FROM t WHERE id = 100"
        let _, maxRow2 = execRes db3 "SELECT MAX(id) AS m FROM t"
        Assert.Equal<int64>(99L, asInt maxRow2.Rows.[0].[0])

        let desc2 = query db3 "SELECT id FROM t ORDER BY id DESC LIMIT 3"
        Assert.Equal<int64 list>([ 99L; 98L; 97L ], intsOf desc2 |> List.choose id)

        // 索引の最大値側にtombstoneがあっても次の値へ進む。
        let db4 = exec db3 "DELETE FROM t WHERE v = 9"
        let _, maxValue2 = execRes db4 "SELECT MAX(v) AS m FROM t"
        Assert.Equal<int64>(8L, asInt maxValue2.Rows.[0].[0])

        let vdesc2 = query db4 "SELECT v FROM t ORDER BY v DESC LIMIT 3"
        Assert.Equal<int64 list>([ 8L; 8L; 8L ], intsOf vdesc2 |> List.choose id)

[<Fact>]
let ``ScanOptimization: 逆順走査はSSTableをまたいでも可視な最新版を返す`` () =
    withDir "a3-max-desc-sst" (fun dir ->
        let options = RowStoreOptions.Default

        let store =
            ok (
                RowStoreOpen.openStoreWithOptions
                    { options with
                        EngineOptions =
                            { options.EngineOptions with
                                MemLimitBytes = Some 1
                            }
                    }
                    dir
            )

        let session = ok (Session.OpenWithStore(dir, SessionOptions.Default, store))
        let session = exec session "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        let session =
            [ 1..10 ]
            |> List.fold
                (fun s block ->
                    let start' = (block - 1) * 100 + 1
                    let stop' = block * 100

                    let values =
                        [ start'..stop' ]
                        |> List.map (fun i -> sprintf "(%d,%d)" i (i % 10))
                        |> String.concat ","

                    exec s ("INSERT INTO t VALUES " + values))
                session

        let session = exec session "CREATE INDEX ix_v ON t (v)"

        let _, maxRow = execRes session "SELECT MAX(id) AS m FROM t"
        Assert.Equal<int64>(1000L, asInt maxRow.Rows.[0].[0])

        let _, maxValue = execRes session "SELECT MAX(v) AS m FROM t"
        Assert.Equal<int64>(9L, asInt maxValue.Rows.[0].[0])

        let desc = query session "SELECT id FROM t ORDER BY id DESC LIMIT 5"
        Assert.Equal<int64 list>([ 1000L; 999L; 998L; 997L; 996L ], intsOf desc |> List.choose id)

        let vdesc = query session "SELECT v FROM t ORDER BY v DESC LIMIT 5"
        Assert.Equal<int64 list>([ 9L; 9L; 9L; 9L; 9L ], intsOf vdesc |> List.choose id)

        let session = exec session "DELETE FROM t WHERE id = 1000"
        let _, maxRow2 = execRes session "SELECT MAX(id) AS m FROM t"
        Assert.Equal<int64>(999L, asInt maxRow2.Rows.[0].[0])

        let desc2 = query session "SELECT id FROM t WHERE v = 3 ORDER BY id DESC LIMIT 3"
        Assert.Equal<int64 list>([ 993L; 983L; 973L ], intsOf desc2 |> List.choose id)
        ok (session.Close()))

[<Fact>]
let ``ScanOptimization: DISTINCTは索引順の走査でストリーミングする`` () =
    withSession "a3-distinct-ordered"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"

        let values =
            [ 1..100 ]
            |> List.map (fun i -> sprintf "(%d,%d)" i (i % 10))
            |> String.concat ","

        let db2 = exec db1 ("INSERT INTO t VALUES " + values)
        let db2 = exec db2 "CREATE INDEX ix_v ON t (v)"
        let plan = planText db2 "SELECT DISTINCT v FROM t LIMIT 5"
        Assert.Contains("IndexRangeScan(ix_v", plan)
        Assert.DoesNotContain("SeqScan", plan)

        let r = query db2 "SELECT DISTINCT v FROM t LIMIT 5"
        Assert.Equal<int>(5, r.Rows.Length)

        let distinct = intsOf r |> List.choose id |> List.distinct |> List.length
        Assert.Equal<int>(5, distinct)

// ---------------------------------------------------------------------------
// A5: GROUP BY の索引順ストリーミング
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: GROUP BY + ORDER BY + LIMITは索引順でSortを省く`` () =
    withSession "a5-group-ordered"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE g (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON g (v)"
        let db3 = exec db2 "INSERT INTO g VALUES (1,10),(2,10),(3,20),(4,20),(5,20),(6,30)"
        let sql = "SELECT v, COUNT(*) FROM g GROUP BY v ORDER BY v LIMIT 2"
        let plan = planText db3 sql
        Assert.Contains("IndexRangeScan(ix_v", plan)
        Assert.DoesNotContain("Sort", plan)

        let r = query db3 sql
        Assert.Equal<int>(2, r.Rows.Length)
        Assert.Equal<int64>(10L, asInt r.Rows.[0].[0])
        Assert.Equal<int64>(2L, asInt r.Rows.[0].[1])
        Assert.Equal<int64>(20L, asInt r.Rows.[1].[0])
        Assert.Equal<int64>(3L, asInt r.Rows.[1].[1])

[<Fact>]
let ``ScanOptimization: LIMITが無くても被覆されるGROUP BYは索引ストリームでSortを省く`` () =
    withSession "a5-group-no-limit"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE g (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON g (v)"
        let db3 = exec db2 "INSERT INTO g VALUES (1,10),(2,20)"
        let plan = planText db3 "SELECT v, COUNT(*) FROM g GROUP BY v ORDER BY v"
        Assert.Contains("IndexRangeScan(ix_v", plan)
        Assert.DoesNotContain("Sort", plan)

        let r = query db3 "SELECT v, COUNT(*) FROM g GROUP BY v ORDER BY v"
        Assert.Equal<int>(2, r.Rows.Length)
        Assert.Equal<int64>(10L, asInt r.Rows.[0].[0])
        Assert.Equal<int64>(1L, asInt r.Rows.[0].[1])

[<Fact>]
let ``ScanOptimization: ORDER BYがGROUP BYと違えばSortは残る`` () =
    withSession "a5-group-other-order"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE g (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON g (v)"
        let db3 = exec db2 "INSERT INTO g VALUES (1,10),(2,20),(3,20)"
        let sql = "SELECT v, COUNT(*) FROM g GROUP BY v ORDER BY COUNT(*) DESC LIMIT 1"
        let plan = planText db3 sql
        Assert.Contains("Sort", plan)

        let r = query db3 sql
        Assert.Equal<int>(1, r.Rows.Length)
        Assert.Equal<int64>(20L, asInt r.Rows.[0].[0])
        Assert.Equal<int64>(2L, asInt r.Rows.[0].[1])

[<Fact>]
let ``ScanOptimization: 索引順の走査でのGROUP BYは同値グループを1行にまとめる`` () =
    withSession "a5-group-stream"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE g (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON g (v)"
        // 同値が長く続く入力でもスタックが伸びないこと（ストリーミング集約）
        let values = [ for i in 1..500 -> sprintf "(%d,7)" i ] |> String.concat ","
        let db3 = exec db2 ("INSERT INTO g VALUES " + values)
        let r = query db3 "SELECT v, COUNT(*) FROM g WHERE v = 7 GROUP BY v"
        Assert.Equal<int>(1, r.Rows.Length)
        Assert.Equal<int64>(7L, asInt r.Rows.[0].[0])
        Assert.Equal<int64>(500L, asInt r.Rows.[0].[1])

[<Fact>]
let ``ScanOptimization: DISTINCTはORDER BY + LIMITで重複を除いて先頭を返す`` () =
    withSession "a5-distinct"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE g (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON g (v)"
        let db3 = exec db2 "INSERT INTO g VALUES (1,10),(2,10),(3,20),(4,20),(5,30)"
        let sql = "SELECT DISTINCT v FROM g ORDER BY v LIMIT 2"
        Assert.Contains("Distinct", planText db3 sql)

        let r = query db3 sql
        Assert.Equal<int>(2, r.Rows.Length)
        Assert.Equal<int64>(10L, asInt r.Rows.[0].[0])
        Assert.Equal<int64>(20L, asInt r.Rows.[1].[0])

// ---------------------------------------------------------------------------
// A8: EXPLAINの推定コスト表示
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: EXPLAINは統計があるときだけcostを出す`` () =
    withSession "a8-cost"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "INSERT INTO t VALUES (1,10),(2,20),(3,30)"
        let withoutStats = planText db2 "SELECT * FROM t WHERE id = 2"
        Assert.Contains("PkLookup(2)", withoutStats)
        Assert.DoesNotContain("cost=", withoutStats)

        let db3 = exec db2 "ANALYZE t"
        let withStats = planText db3 "SELECT * FROM t WHERE id = 2"
        Assert.Contains("cost=", withStats)
        Assert.Contains("rows=", withStats)

// ---------------------------------------------------------------------------
// A9: 索引キーだけで足りる全走査（IndexOnlyScan）とLIKE prefix
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 被覆列だけの全走査はSeqScanのまま返す`` () =
    withSession "a9-covered-seqscan"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT, w INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"
        let db3 = exec db2 "INSERT INTO t VALUES (1,'a',10),(2,'b',20),(3,NULL,30)"

        // 索引キーだけで足りても、全走査を索引の全走査へは置き換えない
        // （列マスクを適用したSeqScanのほうが速い）。
        let plan = planText db3 "SELECT v FROM t"
        Assert.Contains("Scan(t, SeqScan)", plan)
        Assert.DoesNotContain("IndexOnlyScan", plan)
        Assert.DoesNotContain("IndexRangeScan", plan)

        let values db =
            query db "SELECT v FROM t"
            |> _.Rows
            |> Array.map (fun row ->
                match row.[0] with
                | SqlValue.Null -> None
                | v -> Some(asText v))
            |> Array.sort
            |> Array.toList

        Assert.Equal<Option<string> list>([ None; Some "a"; Some "b" ], values db3)

        // 主キーだけ・索引に無い列はテーブル全走査のまま。
        Assert.Contains("SeqScan", planText db3 "SELECT id FROM t")
        Assert.Contains("SeqScan", planText db3 "SELECT w FROM t")

        // transactionの未確定行も全走査のマージで見える。
        let db4 = exec db3 "BEGIN"
        let db5 = exec db4 "INSERT INTO t VALUES (4,'c',40)"
        let db6 = exec db5 "DELETE FROM t WHERE id = 1"
        Assert.Equal<Option<string> list>([ None; Some "b"; Some "c" ], values db6)
        let db7 = exec db6 "ROLLBACK"
        Assert.Equal<Option<string> list>([ None; Some "a"; Some "b" ], values db7)

[<Fact>]
let ``ScanOptimization: LIKEは最初のワイルドカードまでを索引範囲にする`` () =
    withSession "a9-like-prefix"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v TEXT)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"

        let db3 =
            exec db2 "INSERT INTO t VALUES (1,'abc'),(2,'abcd'),(3,'axc'),(4,'b'),(5,'')"

        let plan = planText db3 "SELECT id FROM t WHERE v LIKE 'a_c%'"
        Assert.Contains("IndexRangeScan(ix_v, 'a'..'b')", plan)
        Assert.DoesNotContain("SeqScan", plan)

        let ids db sql =
            query db sql |> _.Rows |> Array.map (fun row -> asInt row.[0]) |> Array.sort

        Assert.Equal<int64 array>([| 1L; 2L; 3L |], ids db3 "SELECT id FROM t WHERE v LIKE 'a_c%'")
        Assert.Equal<int64 array>([| 1L; 2L |], ids db3 "SELECT id FROM t WHERE v LIKE 'ab%'")

        // 先頭がワイルドカードなら索引範囲にはしない（全走査または索引の全走査）。
        Assert.DoesNotContain("IndexRangeScan", planText db3 "SELECT id FROM t WHERE v LIKE '%bc'")

// ---------------------------------------------------------------------------
// A10: 走査が保証する IN / OR / BETWEEN は Filter から落とす
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 走査が保証するIN・ORはFilterから落とす`` () =
    withSession "a10-implied-predicates"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"

        let db3 =
            exec
                db2
                ("INSERT INTO t VALUES "
                 + (String.concat "," [ for i in 1..100 -> sprintf "(%d,%d)" i i ]))

        let db4 = exec db3 "ANALYZE t"

        let idsOf db sql =
            query db sql |> _.Rows |> Array.map (fun row -> asInt row.[0]) |> Array.sort

        let pkPlan = planText db4 "SELECT * FROM t WHERE id IN (1,2,3)"
        Assert.Contains("PkInLookup(1; 2; 3)", pkPlan)
        Assert.DoesNotContain("Filter(", pkPlan)
        Assert.Equal<int64 array>([| 1L; 2L; 3L |], idsOf db4 "SELECT id FROM t WHERE id IN (1,2,3)")

        let idxPlan = planText db4 "SELECT * FROM t WHERE v IN (1,2,3)"
        Assert.Contains("IndexInLookup(ix_v, 1; 2; 3)", idxPlan)
        Assert.DoesNotContain("Filter(", idxPlan)

        let orPlan = planText db4 "SELECT * FROM t WHERE v = 1 OR v = 2"
        Assert.Contains("IndexInLookup(ix_v, 1; 2)", orPlan)
        Assert.DoesNotContain("Filter(", orPlan)

        let rangePlan = planText db4 "SELECT * FROM t WHERE v BETWEEN 2 AND 4"
        Assert.Contains("IndexRangeScan(ix_v, 2..4)", rangePlan)
        // 単一列の範囲走査は Filter の範囲選択性を推定に使うため残す。
        Assert.Contains("Filter((t.v BETWEEN 2 AND 4))", rangePlan)
        Assert.Equal<int64 array>([| 2L; 3L; 4L |], idsOf db4 "SELECT id FROM t WHERE v BETWEEN 2 AND 4")

        // 走査が保証しない残りの述語はFilterに残る。
        let mixed = planText db4 "SELECT * FROM t WHERE v IN (1,2,3) AND v > 2"
        Assert.Contains("Filter(", mixed)
        Assert.Equal<int64 array>([| 3L |], idsOf db4 "SELECT id FROM t WHERE v IN (1,2,3) AND v > 2")

[<Fact>]
let ``ScanOptimization: 複合主キーの前置INと前置BETWEENもFilterから落とす`` () =
    withSession "a10-pk-prefix-implied"
    <| fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE cp (a INTEGER, b INTEGER, c INTEGER, PRIMARY KEY (a,b,c))"

        let db2 =
            exec
                db1
                ("INSERT INTO cp VALUES "
                 + (String.concat "," [ for i in 1..1000 -> sprintf "(%d,%d,%d)" (i / 100) (i / 10 % 10) (i % 10) ]))

        let inPlan = planText db2 "SELECT * FROM cp WHERE a IN (1,2)"
        Assert.Contains("PkPrefixInLookup(1; 2)", inPlan)
        Assert.DoesNotContain("Filter(", inPlan)
        Assert.Equal(200L, scalar db2 "SELECT COUNT(*) FROM cp WHERE a IN (1,2)")

        let prefixInPlan = planText db2 "SELECT * FROM cp WHERE a = 1 AND b IN (2,3)"
        Assert.Contains("PkPrefixInLookup(1, 2; 1, 3)", prefixInPlan)
        Assert.DoesNotContain("Filter(", prefixInPlan)

        let rangePlan = planText db2 "SELECT * FROM cp WHERE a BETWEEN 1 AND 2"
        Assert.Contains("PkPrefixRangeScan(1..2)", rangePlan)
        Assert.DoesNotContain("Filter(", rangePlan)
        Assert.Equal(200L, scalar db2 "SELECT COUNT(*) FROM cp WHERE a BETWEEN 1 AND 2")

// ---------------------------------------------------------------------------
// A11: 昇順ORDER BYのPK tie-breakerとDISTINCTストリーム
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 昇順ORDER BYも非UNIQUE索引のPK tie-breakerでSortを省く`` () =
    withSession "a11-order-asc-tiebreak"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE ds (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_dsv ON ds (v)"

        let db3 =
            exec
                db2
                ("INSERT INTO ds VALUES "
                 + (String.concat "," [ for i in 1..100 -> sprintf "(%d,%d)" i (i % 10) ]))

        let db4 = exec db3 "ANALYZE ds"

        let ascPlan = planText db4 "SELECT id, v FROM ds ORDER BY v, id LIMIT 5"
        Assert.Contains("IndexRangeScan(ix_dsv", ascPlan)
        Assert.DoesNotContain("Sort(", ascPlan)

        let rows = query db4 "SELECT id, v FROM ds ORDER BY v, id LIMIT 5" |> _.Rows
        Assert.Equal<int64 array>([| 10L; 20L; 30L; 40L; 50L |], rows |> Array.map (fun r -> asInt r.[0]))
        Assert.Equal<int64 array>([| 0L; 0L; 0L; 0L; 0L |], rows |> Array.map (fun r -> asInt r.[1]))

        // 方向が混ざる並びは索引順に一致しないのでSortが残る。
        Assert.Contains("Sort(", planText db4 "SELECT id, v FROM ds ORDER BY v, id DESC LIMIT 5")

[<Fact>]
let ``ScanOptimization: DISTINCT + ORDER BY + LIMIT は索引ストリームでSortを省く`` () =
    withSession "a11-distinct-stream"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE ds (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_dsv ON ds (v)"

        let db3 =
            exec
                db2
                ("INSERT INTO ds VALUES "
                 + (String.concat "," [ for i in 1..100 -> sprintf "(%d,%d)" i (i % 10) ]))

        let db4 = exec db3 "ANALYZE ds"

        let streamed = planText db4 "SELECT DISTINCT v FROM ds ORDER BY v LIMIT 3"
        Assert.Contains("IndexRangeScan(ix_dsv", streamed)
        Assert.Contains("Distinct", streamed)
        Assert.DoesNotContain("Sort(", streamed)

        let values = query db4 "SELECT DISTINCT v FROM ds ORDER BY v LIMIT 3" |> _.Rows
        Assert.Equal<int64 array>([| 0L; 1L; 2L |], values |> Array.map (fun r -> asInt r.[0]))

        // LIMITだけなら索引ストリームで先頭だけ読む。
        let limited = planText db4 "SELECT DISTINCT v FROM ds LIMIT 3"
        Assert.Contains("IndexRangeScan(ix_dsv", limited)

        // LIMITもORDER BYも無いときも、被覆される列なら索引ストリームで重複を除く。
        let full = planText db4 "SELECT DISTINCT v FROM ds"
        Assert.Contains("IndexRangeScan(ix_dsv", full)
        Assert.DoesNotContain("Sort(", full)

// ---------------------------------------------------------------------------
// A12: 既に索引範囲のMIN / MAXも先頭1行で打ち切る
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 既存の索引範囲でもMIN・MAXは先頭1行で打ち切る`` () =
    withSession "a12-endpoint-index-range"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"

        let db3 =
            exec
                db2
                ("INSERT INTO t VALUES "
                 + (String.concat "," [ for i in 1..1000 -> sprintf "(%d,%d)" i i ]))

        let db4 = exec db3 "ANALYZE t"

        let minPlan = planText db4 "SELECT MIN(v) FROM t WHERE v > 900"
        Assert.Contains("IndexRangeScan(ix_v, 900..*)", minPlan)
        Assert.Contains("Limit(offset=0, count=1)", minPlan)
        Assert.Equal(901L, scalar db4 "SELECT MIN(v) FROM t WHERE v > 900")

        let maxPlan = planText db4 "SELECT MAX(v) FROM t WHERE v < 100"
        Assert.Contains("IndexRangeScanDesc(ix_v, *..100)", maxPlan)
        Assert.Contains("Limit(offset=0, count=1)", maxPlan)
        Assert.Equal(99L, scalar db4 "SELECT MAX(v) FROM t WHERE v < 100")

        let betweenPlan = planText db4 "SELECT MAX(id) FROM t WHERE id BETWEEN 100 AND 200"
        Assert.Contains("RangeScanDesc(100..200)", betweenPlan)
        Assert.Contains("Limit(offset=0, count=1)", betweenPlan)
        Assert.Equal(200L, scalar db4 "SELECT MAX(id) FROM t WHERE id BETWEEN 100 AND 200")

// ---------------------------------------------------------------------------
// A13: INサブクエリの選択性（値集合の濃度とNULL有無）
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: INサブクエリは集合の濃度で推定する`` () =
    withSession "a13-in-subquery-estimate"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE q (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE TABLE r (id INTEGER PRIMARY KEY, v INTEGER)"

        let db3 =
            exec
                db2
                ("INSERT INTO q VALUES "
                 + (String.concat "," [ for i in 1..1000 -> sprintf "(%d,%d)" i (i % 10) ]))

        let db4 =
            exec
                db3
                ("INSERT INTO r VALUES "
                 + (String.concat "," [ for i in 1..10 -> sprintf "(%d,%d)" i (i % 10) ]))

        let db5 = exec db4 "ANALYZE q"
        let db6 = exec db5 "ANALYZE r"

        let allPlan = planText db6 "SELECT COUNT(*) FROM q WHERE q.v IN (SELECT r.v FROM r)"
        Assert.Contains("rows=1000", allPlan)
        Assert.Equal(1000L, scalar db6 "SELECT COUNT(*) FROM q WHERE q.v IN (SELECT r.v FROM r)")

        let notPlan =
            planText db6 "SELECT COUNT(*) FROM q WHERE q.v NOT IN (SELECT r.v FROM r WHERE r.v > 5)"

        Assert.Contains("rows=600", notPlan)
        Assert.Equal(600L, scalar db6 "SELECT COUNT(*) FROM q WHERE q.v NOT IN (SELECT r.v FROM r WHERE r.v > 5)")

        // 内側にNULLがあるNOT INはTRUEにならない。
        let db7 = exec db6 "INSERT INTO r VALUES (11, NULL)"
        let db8 = exec db7 "ANALYZE r"
        Assert.Equal(0L, scalar db8 "SELECT COUNT(*) FROM q WHERE q.v NOT IN (SELECT r.v FROM r)")

// ---------------------------------------------------------------------------
// A14: 前置等値の後のORDER BYはSortを省く
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 前置等値の後のORDER BYはSortを省く`` () =
    withSession "a14-prefix-order"
    <| fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE cp (a INTEGER, b INTEGER, c INTEGER, PRIMARY KEY (a,b,c))"

        let db2 =
            exec
                db1
                ("INSERT INTO cp VALUES "
                 + (String.concat "," [ for i in 1..999 -> sprintf "(%d,%d,%d)" (i / 100) (i / 10 % 10) (i % 10) ]))

        let db3 = exec db2 "ANALYZE cp"

        // 主キー前置等値の次の列から始まるORDER BYは、主キー順のまま満たせる。
        for sql in
            [
                "SELECT b, c FROM cp WHERE a = 1 ORDER BY b"
                "SELECT b, c FROM cp WHERE a = 1 ORDER BY b, c"
            ] do
            Assert.DoesNotContain("Sort(", planText db3 sql)

        let rows = query db3 "SELECT b, c FROM cp WHERE a = 1 ORDER BY b, c"
        Assert.Equal<int>(100, rows.Rows.Length)

        let pairs = rows.Rows |> Array.map (fun row -> asInt row.[0], asInt row.[1])

        Assert.Equal<(int64 * int64) array>(
            [|
                for b in 0L .. 9L do
                    for c in 0L .. 9L -> (b, c)
            |],
            pairs
        )

        // 索引の等値前置でも、索引順の残り（主キー）でORDER BYできる。
        let db4 = exec db3 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db5 = exec db4 "CREATE INDEX ix_v ON t (v)"

        let db6 =
            exec
                db5
                ("INSERT INTO t VALUES "
                 + (String.concat "," [ for i in 1..1000 -> sprintf "(%d,%d)" i (i % 10) ]))

        let db7 = exec db6 "ANALYZE t"
        let indexPlan = planText db7 "SELECT id, v FROM t WHERE v = 5 ORDER BY id"
        Assert.DoesNotContain("Sort(", indexPlan)
        Assert.Contains("IndexLookup(ix_v, 5)", indexPlan)

        let ids = query db7 "SELECT id FROM t WHERE v = 5 ORDER BY id" |> _.Rows
        Assert.Equal<int64 array>([| for i in 0L .. 99L -> 5L + i * 10L |], ids |> Array.map (fun r -> asInt r.[0]))

        // 被覆されない射影（*）は索引ストリームへ差し替えずSortを残す。
        Assert.Contains("Sort(", planText db7 "SELECT * FROM t WHERE id > 1 ORDER BY v")
        // 索引順が無い列のORDER BYもSortを残す。
        Assert.Contains("Sort(", planText db3 "SELECT b FROM cp WHERE a > 1 ORDER BY b")

        // 降順も等値前置を保ったまま読める（主キー前置）。
        let descPlan =
            planText db3 "SELECT b, c FROM cp WHERE a = 1 ORDER BY b DESC, c DESC LIMIT 3"

        Assert.Contains("RangeScanDesc(1..1)", descPlan)
        Assert.DoesNotContain("Sort(", descPlan)

        let descRows =
            query db3 "SELECT b, c FROM cp WHERE a = 1 ORDER BY b DESC, c DESC LIMIT 3"

        let descPairs = descRows.Rows |> Array.map (fun row -> asInt row.[0], asInt row.[1])
        Assert.Equal<(int64 * int64) array>([| (9L, 9L); (9L, 8L); (9L, 7L) |], descPairs)

        // 索引の等値前置でも降順で読める。
        let indexDesc =
            planText db7 "SELECT id, v FROM t WHERE v = 5 ORDER BY id DESC LIMIT 3"

        Assert.Contains("IndexRangeScanDesc(ix_v, 5..5)", indexDesc)
        Assert.DoesNotContain("Sort(", indexDesc)

        let indexIds =
            query db7 "SELECT id FROM t WHERE v = 5 ORDER BY id DESC LIMIT 3" |> _.Rows

        Assert.Equal<int64 array>([| 995L; 985L; 975L |], indexIds |> Array.map (fun r -> asInt r.[0]))

// ---------------------------------------------------------------------------
// A15: 前置範囲（等値前置 + 範囲）の後のORDER BYもSortを省く
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 前置範囲の後のORDER BYもSortを省く`` () =
    withSession "a15-prefix-range-order"
    <| fun db0 ->
        let db1 =
            exec db0 "CREATE TABLE cp (a INTEGER, b INTEGER, c INTEGER, PRIMARY KEY (a,b,c))"

        let db2 =
            exec
                db1
                ("INSERT INTO cp VALUES "
                 + (String.concat "," [ for i in 1..999 -> sprintf "(%d,%d,%d)" (i / 100) (i / 10 % 10) (i % 10) ]))

        let db3 = exec db2 "ANALYZE cp"

        let ascPlan =
            planText db3 "SELECT b, c FROM cp WHERE a = 1 AND b BETWEEN 2 AND 5 ORDER BY b"

        Assert.Contains("PkPrefixRangeScan(1, 2..1, 5)", ascPlan)
        Assert.DoesNotContain("Sort(", ascPlan)

        let descPlan =
            planText db3 "SELECT b, c FROM cp WHERE a = 1 AND b BETWEEN 2 AND 5 ORDER BY b DESC, c DESC LIMIT 3"

        Assert.Contains("RangeScanDesc(1, 2..1, 5)", descPlan)
        Assert.DoesNotContain("Sort(", descPlan)

        let descRows =
            query db3 "SELECT b, c FROM cp WHERE a = 1 AND b BETWEEN 2 AND 5 ORDER BY b DESC, c DESC LIMIT 3"

        let descPairs = descRows.Rows |> Array.map (fun row -> asInt row.[0], asInt row.[1])
        Assert.Equal<(int64 * int64) array>([| (5L, 9L); (5L, 8L); (5L, 7L) |], descPairs)

        // 範囲列より後ろを並べる場合はSortが必要。
        Assert.Contains("Sort(", planText db3 "SELECT b, c FROM cp WHERE a = 1 AND b BETWEEN 2 AND 5 ORDER BY c")

        // 索引の等値前置 + 範囲でも同じ。
        let db4 = exec db3 "CREATE TABLE ix (id INTEGER PRIMARY KEY, a INTEGER, b INTEGER)"
        let db5 = exec db4 "CREATE INDEX ix_ab ON ix (a, b)"

        let db6 =
            exec
                db5
                ("INSERT INTO ix VALUES "
                 + (String.concat "," [ for i in 1..999 -> sprintf "(%d,%d,%d)" i (i / 100) (i / 10 % 10) ]))

        let db7 = exec db6 "ANALYZE ix"

        let indexPlan =
            planText db7 "SELECT id, a, b FROM ix WHERE a = 1 AND b BETWEEN 2 AND 5 ORDER BY b DESC, id DESC LIMIT 3"

        Assert.Contains("IndexRangeScanDesc(ix_ab, 1, 2..1, 5)", indexPlan)
        Assert.DoesNotContain("Sort(", indexPlan)

        let indexRows =
            query db7 "SELECT id FROM ix WHERE a = 1 AND b BETWEEN 2 AND 5 ORDER BY b DESC, id DESC LIMIT 3"

        Assert.Equal<int64 array>([| 159L; 158L; 157L |], indexRows.Rows |> Array.map (fun r -> asInt r.[0]))

// ---------------------------------------------------------------------------
// A16: ORDER BY + LIMIT の昇順走査はWHEREの範囲境界を引き継ぐ
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: ORDER BYの昇順走査はWHEREの範囲境界を引き継ぐ`` () =
    withSession "a16-ordered-bounds"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"

        let db3 =
            [ 1..40 ]
            |> List.fold (fun db i -> exec db (sprintf "INSERT INTO t VALUES (%d,%d)" i (i % 20))) db2

        let db4 = exec db3 "ANALYZE t"

        // 索引列: 範囲が表の25%以上なのでSeqScanから索引順へ差し替わる。
        // 差し替えてもWHEREの範囲を境界として引き継ぐ（..* の全走査にしない）。
        let indexPlan =
            planText db4 "SELECT v FROM t WHERE v >= 0 AND v < 15 ORDER BY v LIMIT 3"

        Assert.Contains("IndexRangeScan(ix_v, 0..15)", indexPlan)
        Assert.DoesNotContain("Sort", indexPlan)

        Assert.Equal<Option<int64> list>(
            [ Some 0L; Some 0L; Some 1L ],
            intsOf (query db4 "SELECT v FROM t WHERE v >= 0 AND v < 15 ORDER BY v LIMIT 3")
        )

        // 主キー: 同じくRangeScanの下限・上限を引き継ぐ。
        let pkPlan =
            planText db4 "SELECT id FROM t WHERE id >= 20 AND id < 35 ORDER BY id LIMIT 3"

        Assert.Contains("RangeScan(20..35)", pkPlan)
        Assert.DoesNotContain("Sort", pkPlan)

        Assert.Equal<Option<int64> list>(
            [ Some 20L; Some 21L; Some 22L ],
            intsOf (query db4 "SELECT id FROM t WHERE id >= 20 AND id < 35 ORDER BY id LIMIT 3")
        )

        // GROUP BYの索引順ストリーミングも同じ境界を使う。
        let groupPlan =
            planText db4 "SELECT v, COUNT(*) FROM t WHERE v >= 0 AND v < 15 GROUP BY v ORDER BY v LIMIT 3"

        Assert.Contains("IndexRangeScan(ix_v, 0..15)", groupPlan)
        Assert.DoesNotContain("Sort", groupPlan)

        // DESCは従来どおり上限から読む。
        let descPlan =
            planText db4 "SELECT id FROM t WHERE id >= 20 AND id < 35 ORDER BY id DESC LIMIT 3"

        Assert.Contains("RangeScanDesc(20..35)", descPlan)

// ---------------------------------------------------------------------------
// A17: 別索引の絞り込み + ORDER BY は索引順の代替を選ぶ
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 別索引の絞り込みとORDER BYは索引順の代替を選ぶ`` () =
    withSession "a17-alternate-ordered"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER, w INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"
        let db3 = exec db2 "CREATE INDEX ix_w ON t (w)"

        let db4 =
            [ 0..19999 ]
            |> List.fold
                (fun db i -> exec db (sprintf "INSERT INTO t VALUES (%d,%d,%d)" i ((i * 7919) % 20000) (i % 50)))
                db3

        let db5 = exec db4 "ANALYZE t"

        // w=5 は2%（400/20000）。w で絞ってから400行をソートするより、
        // ix_v を先頭から読んで w=5 で絞るほうが読む行数が少ない。
        let sql = "SELECT v FROM t WHERE w = 5 ORDER BY v LIMIT 5"
        let plan = planText db5 sql
        Assert.Contains("IndexRangeScan(ix_v", plan)
        Assert.Contains("w = 5", plan)
        Assert.DoesNotContain("Sort(", plan)
        Assert.DoesNotContain("IndexLookup(ix_w", plan)

        // 結果は v の昇順で5件（フィルタを取りこぼさない）。
        let rows = query db5 sql
        Assert.Equal<int>(5, rows.Rows.Length)
        let ordered = rows.Rows |> Array.map (fun row -> asInt row.[0])

        Assert.Equal<int64 array>(ordered |> Array.sort, ordered)

        // 絞り込みが強い（0.2%）場合は索引引き + Sort のほうが少ない行数で済む。
        let db6 = exec db5 "CREATE TABLE u (id INTEGER PRIMARY KEY, v INTEGER, x INTEGER)"
        let db7 = exec db6 "CREATE INDEX iu_v ON u (v)"
        let db8 = exec db7 "CREATE INDEX iu_x ON u (x)"

        let db9 =
            [ 0..19999 ]
            |> List.fold
                (fun db i -> exec db (sprintf "INSERT INTO u VALUES (%d,%d,%d)" i ((i * 7919) % 20000) (i % 500)))
                db8

        let db10 = exec db9 "ANALYZE u"

        let narrowPlan = planText db10 "SELECT v FROM u WHERE x = 5 ORDER BY v LIMIT 5"

        Assert.Contains("IndexLookup(iu_x, 5)", narrowPlan)
        Assert.Contains("Sort(", narrowPlan)

// ---------------------------------------------------------------------------
// A18: 派生テーブルとの結合は内側の統計で見積る
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 派生テーブルとの結合は内側の統計で見積る`` () =
    withSession "a18-derived-join-stats"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE d (id INTEGER PRIMARY KEY, name TEXT)"
        let db2 = exec db1 "CREATE TABLE f (id INTEGER PRIMARY KEY, k INTEGER)"

        let db3 =
            exec
                db2
                ("INSERT INTO d VALUES "
                 + (String.concat "," [ for i in 1..20 -> sprintf "(%d,'b%d')" i i ]))

        let db4 =
            exec
                db3
                ("INSERT INTO f VALUES "
                 + (String.concat "," [ for i in 1..2000 -> sprintf "(%d,%d)" i (i % 20 + 1) ]))

        let db5 = exec db4 "ANALYZE"

        let plan =
            planText db5 "SELECT COUNT(*) FROM f JOIN (SELECT id FROM d WHERE id <= 10) AS x ON f.k = x.id"

        // 内側の別名 x の NDV（20）で 1/20 を見積る（既定の0.1で穴埋めしない）。
        Assert.Contains("sel=0.05", plan)

// ---------------------------------------------------------------------------
// A19: 別索引の絞り込み + ORDER BY DESC も索引順の代替を選ぶ
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: 別索引の絞り込みとORDER BY DESCは索引順の代替を選ぶ`` () =
    withSession "a19-alternate-ordered-desc"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER, w INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"
        let db3 = exec db2 "CREATE INDEX ix_w ON t (w)"

        let db4 =
            [ 0..19999 ]
            |> List.fold
                (fun db i -> exec db (sprintf "INSERT INTO t VALUES (%d,%d,%d)" i ((i * 7919) % 20000) (i % 50)))
                db3

        let db5 = exec db4 "ANALYZE t"
        let sql = "SELECT v FROM t WHERE w = 5 ORDER BY v DESC LIMIT 5"
        let plan = planText db5 sql
        Assert.Contains("IndexRangeScanDesc(ix_v", plan)
        Assert.Contains("w = 5", plan)
        Assert.DoesNotContain("Sort(", plan)
        Assert.DoesNotContain("IndexLookup(ix_w", plan)

        let rows = query db5 sql
        Assert.Equal<int>(5, rows.Rows.Length)
        let ordered = rows.Rows |> Array.map (fun row -> asInt row.[0])

        Assert.Equal<int64 array>(ordered |> Array.sortDescending, ordered)

        // 絞り込みが強い（0.2%）場合は索引引き + Sort のまま。
        let db6 = exec db5 "CREATE TABLE u (id INTEGER PRIMARY KEY, v INTEGER, x INTEGER)"
        let db7 = exec db6 "CREATE INDEX iu_v ON u (v)"
        let db8 = exec db7 "CREATE INDEX iu_x ON u (x)"

        let db9 =
            [ 0..19999 ]
            |> List.fold
                (fun db i -> exec db (sprintf "INSERT INTO u VALUES (%d,%d,%d)" i ((i * 7919) % 20000) (i % 500)))
                db8

        let db10 = exec db9 "ANALYZE u"

        let narrowPlan = planText db10 "SELECT v FROM u WHERE x = 5 ORDER BY v DESC LIMIT 5"

        Assert.Contains("IndexLookup(iu_x, 5)", narrowPlan)
        Assert.Contains("Sort(", narrowPlan)

// ---------------------------------------------------------------------------
// A20: MIN と MAX の同時集約は列ごとの端点をUnionAllして求める
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: MINとMAXの同時集約は端点走査のUnionAllで求める`` () =
    withSession "a20-min-max-union"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER, w INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"
        let db3 = exec db2 "CREATE INDEX ix_w ON t (w)"

        let db4 =
            exec
                db3
                ("INSERT INTO t VALUES "
                 + String.concat "," [ for i in 1..1000 -> sprintf "(%d,%d,%d)" i (i % 97) (i % 13) ])

        let db5 = exec db4 "ANALYZE t"

        let sql = "SELECT MIN(v), MAX(v) FROM t"
        let plan = planText db5 sql
        Assert.Contains("UnionAll", plan)
        Assert.Contains("IndexRangeScan(ix_v", plan)
        Assert.Contains("IndexRangeScanDesc(ix_v", plan)

        let r = query db5 sql
        Assert.Equal<int>(1, r.Rows.Length)
        Assert.Equal<int64>(0L, asInt r.Rows.[0].[0])
        Assert.Equal<int64>(96L, asInt r.Rows.[0].[1])

        // 列が違っても端点を分ければ同じ結果になる。
        let mixed = query db5 "SELECT MIN(v), MAX(w), MAX(v) FROM t" |> _.Rows
        Assert.Equal<int64>(0L, asInt mixed.[0].[0])
        Assert.Equal<int64>(12L, asInt mixed.[0].[1])
        Assert.Equal<int64>(96L, asInt mixed.[0].[2])

        // WHEREの範囲は走査の境界として引き継ぐ。
        let bounded =
            query db5 "SELECT MIN(v), MAX(v) FROM t WHERE v BETWEEN 10 AND 90" |> _.Rows

        Assert.Equal<int64>(10L, asInt bounded.[0].[0])
        Assert.Equal<int64>(90L, asInt bounded.[0].[1])

        // NULLだけの列はNULL（別列の端点行を混ぜてもMINはNULL）。
        let db6 = exec db5 "CREATE TABLE n (id INTEGER PRIMARY KEY, a INTEGER, b INTEGER)"
        let db7 = exec db6 "INSERT INTO n VALUES (1,10,NULL),(2,20,NULL)"
        let db8 = exec db7 "CREATE INDEX ia ON n (a)"
        let db9 = exec db8 "ANALYZE n"
        let nulls = query db9 "SELECT MIN(a), MAX(b) FROM n" |> _.Rows
        Assert.Equal<int64>(10L, asInt nulls.[0].[0])
        Assert.Equal<SqlValue>(SqlValue.Null, nulls.[0].[1])

        // 空表は(NULL, NULL)。
        let db10 = exec db9 "CREATE TABLE e (id INTEGER PRIMARY KEY, x INTEGER)"
        let db11 = exec db10 "CREATE INDEX ie ON e (x)"
        let db12 = exec db11 "ANALYZE e"
        let empty = query db12 "SELECT MIN(x), MAX(x) FROM e" |> _.Rows
        Assert.Equal<SqlValue>(SqlValue.Null, empty.[0].[0])
        Assert.Equal<SqlValue>(SqlValue.Null, empty.[0].[1])

// ---------------------------------------------------------------------------
// A21: LIMITが無くても被覆されるORDER BYは索引ストリームでSortを省く
// ---------------------------------------------------------------------------

[<Fact>]
let ``ScanOptimization: LIMITが無くても被覆されるORDER BYは索引ストリームになる`` () =
    withSession "a21-order-no-limit"
    <| fun db0 ->
        let db1 = exec db0 "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER, w INTEGER)"
        let db2 = exec db1 "CREATE INDEX ix_v ON t (v)"

        let db3 =
            exec
                db2
                ("INSERT INTO t VALUES "
                 + String.concat "," [ for i in 1..500 -> sprintf "(%d,%d,%d)" i (i % 10) (i % 7) ])

        let db4 = exec db3 "ANALYZE t"

        // vは索引 + 主キーで被覆されるので、LIMITなしでも索引順に読む。
        let plan = planText db4 "SELECT v FROM t ORDER BY v"
        Assert.Contains("IndexRangeScan(ix_v", plan)
        Assert.DoesNotContain("Sort(", plan)

        let values =
            query db4 "SELECT v FROM t ORDER BY v"
            |> _.Rows
            |> Array.map (fun r -> asInt r.[0])

        Assert.Equal<int64 array>(values |> Array.sort, values)

        // wは被覆されないのでSeqScan + Sortのまま。
        let uncovered = planText db4 "SELECT w FROM t ORDER BY v"
        Assert.Contains("Sort(", uncovered)
