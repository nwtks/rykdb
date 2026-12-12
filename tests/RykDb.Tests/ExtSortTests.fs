// ===========================================================================
// ExtSort.fsのテスト: 外部マージソート（溢れ・run・merge）
// ===========================================================================

module RykDb.ExtSortTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// スピルしない既定のバジェットで `OpsSort.sortBy` を呼ぶ。
module private UnlimitedOps =
    let sortBy schema keys src =
        OpsSort.sortBy MemoryBudget.Unlimited schema [] [] keys None src

/// 行の配列をOpにする（入れ子の配列推論を避けるため明示的に作る）。
let private opOfRows (rows: Row list) = Op.ofArray (List.toArray rows)

/// 1行を作る。
let private row (values: SqlValue list) = List.toArray values

/// SqlValueから値を取り出す（テスト用）。
let private col (name: string) =
    Expr.Column { Qualifier = None; Name = name }

/// ソートの受け皿だけを指定したバジェット（スピルを強制する）。
/// 共有のOS一時ディレクトリを走査すると並列実行中の他テストのrunを
/// 拾ってしまうため、専用ディレクトリへ溢れさせる。
let private sortBudget (dir: string) (bytes: int64) =
    { MemoryBudget.Default with
        Sort = bytes
        Directory = Some dir
    }

[<Fact>]
let ``ExtSort.sortRows: バジェットが小さいと一時ファイルに溢らして整列できる`` () =
    withDir "extsort-budget" (fun dir ->
        // 1行 ≈ 数十バイト。バジェット1ならほぼ毎行がrunとして溢れる。
        let n = 500

        let shuffled =
            [ 0 .. n - 1 ]
            |> List.map (fun i -> row [ SqlValue.Int(int64 ((i * 37 + 11) % n)); SqlValue.Int(int64 i) ])

        let cmp (a: Row) (b: Row) =
            match compareValues a.[0] b.[0] with
            | Ok c -> c
            | Error _ -> 0

        let sorted =
            ok (ExtSort.sortRows (sortBudget dir 1L) Map.empty (fun _ _ -> DbOk Map.empty) cmp (opOfRows shuffled))

        let rows = ok (Op.toArray sorted)
        Assert.Equal<int>(n, rows.Length)

        for i in 1 .. n - 1 do
            Assert.True(asInt rows.[i - 1].[0] <= asInt rows.[i].[0], $"行 {i} が昇順ではありません")

        // 一時ファイルは残らない（runは尽きた時点で消える）。
        assertNoLeftovers dir)

[<Fact>]
let ``ExtSort.sortRows: 50000行を小さなバジェットで溢らしても整列できる`` () =
    withDir "extsort-many-runs" (fun dir ->
        // 1行ずつrunに溢らしながら50000行を流す。
        // ingestが末尾再帰でなければスタックを積み上がる（数百runで枯渇する）。
        let n = 50_000

        let rec make (i: int) : Op =
            if i >= n then
                Op.Empty
            else
                Op.compute (fun () ->
                    let v = int64 ((i * 7919 + 13) % n)
                    OpStep.OpRow(row [ SqlValue.Int v; SqlValue.Int(int64 i) ], make (i + 1)))

        let cmp (a: Row) (b: Row) =
            match compareValues a.[0] b.[0] with
            | Ok c -> c
            | Error _ -> 0

        // バジェット256バイト → 数百個のrunが生まれる。
        // runはMaxFanIn（32）を超えるので、中間runへのmulti-pass mergeも通る。
        let sorted =
            ok (ExtSort.sortRows (sortBudget dir 256L) Map.empty (fun _ _ -> DbOk Map.empty) cmp (make 0))

        let rows = ok (Op.toArray sorted)
        Assert.Equal<int>(n, rows.Length)

        let ascending =
            rows
            |> Array.pairwise
            |> Array.forall (fun (a, b) -> asInt a.[0] <= asInt b.[0])

        Assert.True(ascending, "昇順に並んでいません")

        // 一時ファイルは残らない。
        assertNoLeftovers dir)

[<Fact>]
let ``ExtSort.sortRows: スピル先を指定しても一時ファイルが残らない`` () =
    withDir "extsort-spill-dir" (fun dir ->
        let budget =
            { MemoryBudget.Default with
                Sort = 1L
                Directory = Some dir
            }

        let shuffled =
            [
                for i in 0..99 -> row [ SqlValue.Int(int64 ((i * 37 + 11) % 100)); SqlValue.Int(int64 i) ]
            ]

        let cmp (a: Row) (b: Row) =
            match compareValues a.[0] b.[0] with
            | Ok c -> c
            | Error _ -> 0

        let sorted =
            ok (ExtSort.sortRows budget Map.empty (fun _ _ -> DbOk Map.empty) cmp (opOfRows shuffled))

        let rows = ok (Op.toArray sorted)
        Assert.Equal<int>(100, rows.Length)

        let leftovers = System.IO.Directory.GetFiles dir

        if leftovers.Length > 0 then
            Assert.Fail(sprintf "一時ファイルが残っています: %A" (leftovers |> Array.map System.IO.Path.GetFileName)))

[<Fact>]
let ``ExtSort.sortRows: 2本のスピル結果を交互に読める`` () =
    // 結合の代替経路（両側を外部ソートしてマージ結合）と同じ使い方。
    withDir "extsort-two" (fun dir ->
        let budget =
            { MemoryBudget.Default with
                Sort = 1L
                Directory = Some dir
            }

        let make (n: int) (step: int) =
            opOfRows [ for i in 0 .. n - 1 -> row [ SqlValue.Int(int64 ((i * step) % n)) ] ]

        let cmp (a: Row) (b: Row) =
            match compareValues a.[0] b.[0] with
            | Ok c -> c
            | Error _ -> 0

        let a = ok (ExtSort.sortRows budget () (fun () _ -> DbOk()) cmp (make 50 7))
        let b = ok (ExtSort.sortRows budget () (fun () _ -> DbOk()) cmp (make 40 3))

        // 2本を交互に進める（片方だけを読み切らない）。
        let rec interleave (x: Op) (y: Op) acc =
            match Op.next x, Op.next y with
            | OpStep.OpRow(rx, nx), OpStep.OpRow(ry, ny) -> interleave nx ny (rx :: ry :: acc)
            | OpStep.OpRow(rx, nx), OpStep.OpDone -> interleave nx Op.Empty (rx :: acc)
            | OpStep.OpDone, OpStep.OpRow(ry, ny) -> interleave Op.Empty ny (ry :: acc)
            | OpStep.OpError e, _ -> failwith e.Message
            | _, OpStep.OpError e -> failwith e.Message
            | OpStep.OpDone, OpStep.OpDone -> List.rev acc

        let all = interleave a b []
        Assert.Equal<int>(90, all.Length)

        let leftovers = System.IO.Directory.GetFiles dir

        if leftovers.Length > 0 then
            Assert.Fail(sprintf "一時ファイルが残っています: %A" (leftovers |> Array.map System.IO.Path.GetFileName)))

[<Fact>]
let ``ExtSort.sortRows: 比較不能な型は呼び出し時にError`` () =
    let mixed =
        opOfRows
            [
                row [ SqlValue.Int 1L; SqlValue.Int 1L ]
                row [ SqlValue.Text "x"; SqlValue.Int 2L ]
            ]

    let keys =
        [
            {
                Expression = col "a"
                Direction = SortDirection.Ascending
            }
        ]

    expectErrorKind ErrorKind.TypeError "比較不能な型は Error" (UnlimitedOps.sortBy schema2 keys mixed)

[<Fact>]
let ``ExtSort.sortRowsWithLimit: 先頭n行だけを昇順で返す`` () =
    let n = 100

    let shuffled =
        [ 0 .. n - 1 ]
        |> List.map (fun i -> row [ SqlValue.Int(int64 ((i * 37 + 11) % n)); SqlValue.Int(int64 i) ])

    let cmp (a: Row) (b: Row) =
        match compareValues a.[0] b.[0] with
        | Ok c -> c
        | Error _ -> 0

    let sorted =
        ok (
            ExtSort.sortRowsWithLimit
                MemoryBudget.Unlimited
                Map.empty
                (fun _ _ -> DbOk Map.empty)
                cmp
                (Some 5)
                (opOfRows shuffled)
        )

    let rows = ok (Op.toArray sorted)
    Assert.Equal<int>(5, rows.Length)
    Assert.Equal<int64 list>([ 0L; 1L; 2L; 3L; 4L ], [ for r in rows -> asInt r.[0] ])

[<Fact>]
let ``ExtSort.sortRowsWithLimit: スピルしても先頭n行を返す`` () =
    withDir "extsort-topn-spill" (fun dir ->
        let n = 200

        let shuffled =
            [ 0 .. n - 1 ]
            |> List.map (fun i -> row [ SqlValue.Int(int64 ((i * 37 + 11) % n)); SqlValue.Int(int64 i) ])

        let cmp (a: Row) (b: Row) =
            match compareValues a.[0] b.[0] with
            | Ok c -> c
            | Error _ -> 0

        let sorted =
            ok (
                ExtSort.sortRowsWithLimit
                    (sortBudget dir 1L)
                    Map.empty
                    (fun _ _ -> DbOk Map.empty)
                    cmp
                    (Some 100)
                    (opOfRows shuffled)
            )

        let rows = ok (Op.toArray sorted)
        Assert.Equal<int>(100, rows.Length)

        for i in 0 .. rows.Length - 1 do
            Assert.Equal<int64>(int64 i, asInt rows.[i].[0])

        assertNoLeftovers dir)
