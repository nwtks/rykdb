// ===========================================================================
// Op.fsのテスト: Op演算子（pull / map / filter / take / skip / toArray）
// ===========================================================================

module RykDb.OpTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 1行を作る。
let private row (values: SqlValue list) = List.toArray values

let private col (name: string) =
    Expr.Column { Qualifier = None; Name = name }

let private matches (schema: Schema) (row: Row) (predicate: Expr) =
    Eval.matchesWithV (EvalPrepare.prepare schema [ predicate ]) row predicate

[<Fact>]
let ``Op: 次の行を引くまで計算しない`` () =
    // 無限に伸びるOpでも1行しか引かずに終わる。
    let rec infinite (n: int) : Op =
        Op.compute (fun () -> OpStep.OpRow([| SqlValue.Int(int64 n) |], infinite (n + 1)))

    let op = Op.take 3 (infinite 0)
    let rows = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)
    Assert.Equal<int>(3, rows.Length)
    Assert.Equal<int64>(0L, asInt rows.[0].[0])
    Assert.Equal<int64>(2L, asInt rows.[2].[0])

[<Fact>]
let ``Op: 配列の演算子は1行ずつ返す`` () =
    let op: Op = Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |]
    let rows = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)
    Assert.Equal<int>(2, rows.Length)
    Assert.Equal<int64>(1L, asInt rows.[0].[0])

[<Fact>]
let ``Op: emit / ofRowは1行ずつ返す`` () =
    let op = Op.emit (row [ SqlValue.Int 7L ]) (Op.ofRow (row [ SqlValue.Int 8L ]))
    let rows = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)
    Assert.Equal<int>(2, rows.Length)
    Assert.Equal<int64>(7L, asInt rows.[0].[0])
    Assert.Equal<int64>(8L, asInt rows.[1].[0])

[<Fact>]
let ``Op: 純粋なソースでも同じ値を2回nextすると先頭行が再び返る（継続を使う理由）`` () =
    let src = Op.ofArray [| row [ SqlValue.Int 1L ]; row [ SqlValue.Int 2L ] |]
    let first = Op.next src
    let again = Op.next src

    match first, again with
    | OpStep.OpRow(f, nxt), OpStep.OpRow(a, _) ->
        // 同じ値を2回nextすると先頭行が再び返る（one-shot違反）。
        Assert.Equal<Row>(f, a)
        // 継続を使えば残りは1行だけ。
        Assert.Equal<int>(1, (ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue nxt)).Length)
    | _ -> Assert.Fail "2 行あるはず"

[<Fact>]
let ``Op: one-shotガードは同じ値の2回目のnextを検出する`` () =
    let op = oneShot "guard" (Op.ofRow (row [ SqlValue.Int 1L ]))
    Op.next op |> ignore

    let mutable detected = false

    try
        Op.next op |> ignore
    with _ ->
        detected <- true

    Assert.True detected

[<Fact>]
let ``Op: filterとskip`` () =
    let op =
        Op.ofArray
            [|
                [| SqlValue.Int 1L |]
                [| SqlValue.Int 2L |]
                [| SqlValue.Int 3L |]
                [| SqlValue.Int 4L |]
            |]
        |> Op.filter (fun r -> matches schema2 r (Expr.Binary(BinaryOp.Gt, col "a", Expr.Literal(Literal.Int 2L))))
        |> Op.skip 1

    // a > 2は3と4の2件。そこから1件読み飛ばすので1件残る。
    let rows = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)
    Assert.Equal<int>(1, rows.Length)
    Assert.Equal<int64>(4L, asInt rows.[0].[0])

[<Fact>]
let ``Op: map / filter / take / skipは入力を1回だけ消費する`` () =
    let source =
        oneShot "source" (Op.ofArray [| row [ SqlValue.Int 1L ]; row [ SqlValue.Int 2L ]; row [ SqlValue.Int 3L ] |])

    let mapped = oneShot "map" (Op.map (fun r -> DbOk r) source)

    let filtered =
        oneShot "filter" (Op.filter (fun r -> DbOk(asInt r.[0] >= 2L)) mapped)

    let skipped = oneShot "skip" (Op.skip 1 filtered)
    let op = oneShot "take" (Op.take 1 skipped)
    let rows = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)
    Assert.Equal<int>(1, rows.Length)
    Assert.Equal<int64>(3L, asInt rows.[0].[0])

[<Fact>]
let ``Op: pullはソースを1回だけ消費する`` () =
    let src =
        oneShot "pull" (Op.ofArray [| row [ SqlValue.Int 1L ]; row [ SqlValue.Int 2L ] |])

    let out = Op.pull (fun r nxt -> OpStep.OpRow(r, nxt)) src
    let rows = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue out)
    Assert.Equal<int>(2, rows.Length)
    Assert.Equal<int64>(1L, asInt rows.[0].[0])
    Assert.Equal<int64>(2L, asInt rows.[1].[0])

[<Fact>]
let ``Op: 大きなOpでもtakeは早期に打ち切る`` () =
    // 1000000行のOpを遅延評価で作る。Stepのtailを先に評価すると
    // 1000000個が先に出来上がるので、Computeで1行ずつ生成する。
    let rec counter n =
        Op.compute (fun () ->
            if n >= 1_000_000 then
                OpStep.OpDone
            else
                OpStep.OpRow(row [ SqlValue.Int(int64 n) ], counter (n + 1)))

    let rows =
        ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue (Op.take 3 (counter 0)))

    Assert.Equal<int>(3, rows.Length)
    Assert.Equal<int64>(0L, asInt rows.[0].[0])
    Assert.Equal<int64>(2L, asInt rows.[2].[0])

[<Fact>]
let ``Op.toArrayLimited: 行数上限ちょうどは成功し、1行超過はCapacityError`` () =
    let op =
        Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |]; [| SqlValue.Int 3L |] |]

    let rows = ok (Op.toArrayLimited 3L System.Int64.MaxValue op)
    Assert.Equal<int>(3, rows.Length)
    expectErrorKind ErrorKind.CapacityError "行数上限を超えたら CapacityError" (Op.toArrayLimited 2L System.Int64.MaxValue op)

[<Fact>]
let ``Op.toArrayLimited: バイト上限ちょうどは成功し、1バイト超過はCapacityError`` () =
    let source = [| [| SqlValue.Int 1L; SqlValue.Text "abc" |] |]
    let rowBytes = int64 (ValueCodec.managedRowBytes source.[0])
    Assert.True(rowBytes > 0L)
    let op = Op.ofArray source
    let rows = ok (Op.toArrayLimited 1L rowBytes op)
    Assert.Equal<int>(1, rows.Length)
    expectErrorKind ErrorKind.CapacityError "バイト上限を超えたら CapacityError" (Op.toArrayLimited 1L (rowBytes - 1L) op)

[<Fact>]
let ``Op.toArray: 呼び出しごとに独立した配列を返す`` () =
    // 部分適用したtoArrayが行の受け皿を共有すると、2回目に前回の行が混ざる。
    let op = Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |]
    let first = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)
    let second = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)
    Assert.Equal<int>(2, first.Length)
    Assert.Equal<int>(2, second.Length)
    Assert.NotSame(first, second)

[<Fact>]
let ``Op.next: Stepからの取得でOk / Some / tupleを確保しない`` () =
    let op = Op.emit (row [ SqlValue.Int 1L ]) Op.Empty

    // Stepは純粋なので、同じ値を繰り返し引いても副作用はない（測定専用）。
    match Op.next op with
    | OpStep.OpRow(r, _) -> Assert.Equal<int64>(1L, asInt r.[0])
    | _ -> Assert.Fail "行が返りませんでした"

    let before = System.GC.GetAllocatedBytesForCurrentThread()

    let rec loop i =
        if i >= 1000 then
            ()
        else
            match Op.next op with
            | OpStep.OpRow _ -> loop (i + 1)
            | _ -> Assert.Fail "行が返りませんでした"

    loop 0
    let allocated = System.GC.GetAllocatedBytesForCurrentThread() - before
    Assert.True(allocated < 1_000L, sprintf "1000 回で %d バイト確保しました" allocated)

[<Fact>]
let ``末尾再帰: Op.ofArrayを200000行組み立ててもスタックを食わない`` () =
    // 「let rest = rowsFrom (i + 1) を先に評価する」実装だとコンストラクト時に
    // 行数ぶんのスタックを積み、実測 約130000段（Debug）でStack overflowになる。
    // Computeラップで「次を要求されてから1行だけ」作ることを深い入力で検証する。
    let rows = Array.init 200_000 (fun i -> [| SqlValue.Int(int64 i) |])
    let op = Op.ofArray rows
    let got = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)
    Assert.Equal<int>(200_000, got.Length)
