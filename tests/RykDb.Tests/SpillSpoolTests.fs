// ===========================================================================
// SpillSpool.fsのテスト: 行の退避・読み戻し
// ===========================================================================

module RykDb.SpillSpoolTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private rowsOf (values: int list) =
    values |> List.map (fun i -> [| SqlValue.Int(int64 i) |])

let private intsOf (rows: Row array) =
    rows |> Array.map (fun r -> asInt r.[0])

/// ディスクへ退避したか。
let private isSpilled =
    function
    | RowSpool.Memory _ -> false
    | RowSpool.Disk _ -> true

[<Fact>]
let ``SpillSpool.reopen: 手で作ったrunを読める`` () =
    withDir "spill-reopen-manual" (fun dir ->
        let path = SpillRun.runPath (Some dir) "manual" 0

        match SpillRun.openSink path with
        | Error e -> Assert.Fail $"書き込み口を開けません: {e.Message}"
        | Ok sink ->
            for i in [ 1; 2; 3 ] do
                match SpillRun.writeRow [| SqlValue.Int(int64 i) |] sink with
                | Error e -> Assert.Fail $"書き込めません: {e.Message}"
                | Ok() -> ()

            SpillRun.closeSink sink

        let spool = RowSpool.Disk([ path ], 3, -1L)
        Assert.True(isSpilled spool)

        let rows =
            ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (ok (SpillSpool.reopen None spool)))

        Assert.Equal<int>(3, rows.Length)
        Assert.Equal<int64>(1L, asInt rows.[0].[0])
        assertNoLeftovers dir)

[<Fact>]
let ``SpillSpool.reopen: ScanScopeの早期終了でファイルを消す`` () =
    withDir "spill-early-exit" (fun dir ->
        let scope = ScanScope()

        let budget =
            { tightBudget dir 1L with
                Scope = Some scope
            }

        let spool =
            ok (SpillSpool.spool budget (Op.ofArray (rowsOf [ 1..20 ] |> Array.ofList)))

        Assert.True(isSpilled spool)
        Assert.NotEmpty(System.IO.Directory.GetFiles dir)

        // 先頭1行だけ読んで打ち切る（LIMIT相当）。
        let op = ok (SpillSpool.reopen budget.Scope spool)

        match Op.next op with
        | OpStep.OpRow(row, _) -> Assert.Equal<int64>(1L, asInt row.[0])
        | other -> Assert.Fail(sprintf "先頭行が返りませんでした: %A" other)

        // 通常の終端には到達していないので、ここではまだファイルが残る。
        Assert.NotEmpty(System.IO.Directory.GetFiles dir)

        // EngineのDisposeAll相当: 開いたrunを閉じて消す。
        scope.DisposeAll()
        assertNoLeftovers dir)

[<Fact>]
let ``SpillSpool.spool: 上限内はメモリに収まる`` () =
    withDir "spill-memory" (fun dir ->
        let spool =
            ok (SpillSpool.spool (tightBudget dir (1024L * 1024L)) (Op.ofArray (rowsOf [ 1; 2; 3 ] |> Array.ofList)))

        Assert.False(isSpilled spool)
        Assert.Equal<int>(3, SpillSpool.spoolCount spool)

        let rows =
            ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (ok (SpillSpool.reopen None spool)))

        Assert.Equal<int64 array>([| 1L; 2L; 3L |], intsOf rows)
        assertNoLeftovers dir)

[<Fact>]
let ``SpillSpool.spool: 上限を超えると退避し、reopenで同じ順序で読める`` () =
    withDir "spill-disk" (fun dir ->
        let values = [ 1..100 ]

        let spool =
            ok (SpillSpool.spool (tightBudget dir 1L) (Op.ofArray (rowsOf values |> Array.ofList)))

        Assert.True(isSpilled spool)
        Assert.Equal<int>(100, SpillSpool.spoolCount spool)

        let rows =
            ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (ok (SpillSpool.reopen None spool)))

        Assert.Equal<int64 array>(values |> List.map int64 |> Array.ofList, intsOf rows)

        // reopenは尽きたrunを消すので、最後はディレクトリが空になる。
        assertNoLeftovers dir)

[<Fact>]
let ``SpillSpool.spool: reopenKeepは何度でも読める`` () =
    withDir "spill-keep" (fun dir ->
        let values = [ 1..50 ]

        let spool =
            ok (SpillSpool.spool (tightBudget dir 1L) (Op.ofArray (rowsOf values |> Array.ofList)))

        // 3回読んでも毎回同じ行が返る（JOINの右側を左行ごとに走査する使い方）。
        for _ in 1..3 do
            let rows =
                ok (
                    Op.toArrayLimited
                        System.Int64.MaxValue
                        System.Int64.MaxValue
                        (ok (SpillSpool.reopenKeep None spool))
                )

            Assert.Equal<int64 array>(values |> List.map int64 |> Array.ofList, intsOf rows)

        // 明示的に消すまでファイルは残る。
        Assert.NotEmpty(System.IO.Directory.GetFiles dir)
        SpillSpool.deleteSpool spool
        assertNoLeftovers dir)

[<Fact>]
let ``SpillSpool.spool: 列マスクのUnloadedも往復する`` () =
    withDir "spill-unloaded" (fun dir ->
        let rows = [| for i in 1..10 -> [| SqlValue.Int(int64 i); SqlValue.Unloaded |] |]

        let spool = ok (SpillSpool.spool (tightBudget dir 1L) (Op.ofArray rows))
        Assert.True(isSpilled spool)

        let read =
            ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (ok (SpillSpool.reopen None spool)))

        Assert.Equal<int>(10, read.Length)
        Assert.Equal<int64>(1L, asInt read.[0].[0])

        Assert.True(
            match read.[0].[1] with
            | SqlValue.Unloaded -> true
            | _ -> false
        )

        assertNoLeftovers dir)

[<Fact>]
let ``SpillSpool.spool: 退避時に書き出しバイト数を記録する`` () =
    // ハッシュ結合の再分割前判定はこの値で「読み切らずに再分割する」を決める。
    withDir "spill-bytes" (fun dir ->
        let spool =
            ok (SpillSpool.spool (tightBudget dir 1L) (Op.ofArray (rowsOf [ 1..200 ] |> Array.ofList)))

        Assert.True(isSpilled spool)
        Assert.True(SpillSpool.spoolBytes spool > 0L)
        SpillSpool.deleteSpool spool
        assertNoLeftovers dir)

[<Fact>]
let ``SpillSpool.spool: 存在しないディレクトリはIoError`` () =
    let missing =
        System.IO.Path.Combine(
            System.IO.Path.GetTempPath(),
            sprintf "rykdb-missing-%d-%s" System.DateTime.Now.Ticks (System.Guid.NewGuid().ToString "N")
        )

    let budget =
        { MemoryBudget.Default with
            Work = 1L
            Directory = Some missing
        }

    expectErrorKind
        ErrorKind.IoError
        "存在しない退避先が IoError になりません"
        (SpillSpool.spool budget (Op.ofArray (rowsOf [ 1; 2; 3 ] |> Array.ofList)))

[<Fact>]
let ``SpillSpool.spool: 入力Opのエラーを伝播し書き出し済みrunを消す`` () =
    withDir "spill-source-error" (fun dir ->
        let item i = [| SqlValue.Int(int64 i) |]

        let rec source i =
            if i <= 2 then
                Op.compute (fun () -> OpStep.OpRow(item i, source (i + 1)))
            else
                Op.compute (fun () -> OpStep.OpError(DbError.io (System.IO.IOException "source failed")))

        // Work=1で1行目を書き出した後にOpErrorになる。
        expectErrorKind ErrorKind.IoError "入力OpのエラーがIoErrorになりません" (SpillSpool.spool (tightBudget dir 1L) (source 1))

        assertNoLeftovers dir)

[<Fact>]
let ``SpillSpool.spool: 退避先へ書き込めないときはIoErrorを返す`` () =
    withDir "spill-write-error" (fun dir ->
        let blocker = System.IO.Path.Combine(dir, "blocker")
        System.IO.File.WriteAllText(blocker, "x")

        let budget =
            { MemoryBudget.Default with
                Work = 1L
                Directory = Some blocker
            }

        expectErrorKind
            ErrorKind.IoError
            "退避先がファイルなら IoError"
            (SpillSpool.spool budget (Op.ofArray (rowsOf [ 1; 2; 3 ] |> Array.ofList))))
