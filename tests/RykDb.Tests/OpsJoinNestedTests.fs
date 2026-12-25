// ===========================================================================
// OpsJoinNested.fsのテスト（入れ子ループ・索引・退避）
// ===========================================================================

module RykDb.OpsJoinNestedTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers
open RykDb.TestHelpers.OpsJoinFixtures

let private nestedArgs budget leftSchema left rightSchema right on =
    {
        Budget = budget
        LeftSchema = leftSchema
        Left = left
        RightSchema = rightSchema
        Right = right
        On = on
    }

[<Fact>]
let ``結合: INNER JOIN`` () =
    let left =
        Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |]; [| SqlValue.Int 3L |] |]

    let right = Op.ofArray [| [| SqlValue.Int 2L |]; [| SqlValue.Int 3L |] |]
    let on = Expr.Binary(BinaryOp.Eq, lcol, rcol)

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOpsJoin.innerJoin leftSchema left rightSchema right on))
        )

    Assert.Equal<int>(2, rows.Length)
    Assert.Equal<int64>(2L, asInt rows.[0].[0])
    Assert.Equal<int64>(3L, asInt rows.[1].[0])

[<Fact>]
let ``結合: LEFT JOINは一致が無ければNULL`` () =
    let left = Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |]
    let right = Op.ofArray [| [| SqlValue.Int 2L |] |]
    let on = Expr.Binary(BinaryOp.Eq, lcol, rcol)

    let rows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOpsJoin.leftJoin leftSchema left rightSchema right on))
        )

    Assert.Equal<int>(2, rows.Length)
    // 1は一致が無いので右がNULL
    Assert.True(SqlValue.isNull rows.[0].[1])
    // 2は一致
    Assert.Equal<int64>(2L, asInt rows.[1].[1])

[<Fact>]
let ``結合: インデックス入れ子ループ（INNER / LEFT）`` () =
    let left =
        Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |]; [| SqlValue.Int 3L |] |]

    let lookup key =
        match key with
        | [| SqlValue.Int 2L |] -> Ok(Op.ofArray [| [| SqlValue.Int 2L |] |])
        | [| SqlValue.Int 3L |] -> Ok(Op.ofArray [| [| SqlValue.Int 3L |] |])
        | _ -> Ok Op.Empty

    let inner =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOpsJoin.innerJoinIndexed leftSchema left [| 0 |] rightSchema None lookup))
        )

    Assert.Equal<int>(2, inner.Length)
    Assert.Equal<int64>(2L, asInt inner.[0].[0])
    Assert.Equal<int64>(3L, asInt inner.[1].[0])

    let left2 = Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |]

    let leftRows =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (UnlimitedOpsJoin.leftJoinIndexed leftSchema left2 [| 0 |] rightSchema None lookup))
        )

    Assert.Equal<int>(2, leftRows.Length)
    Assert.True(SqlValue.isNull leftRows.[0].[1])
    Assert.Equal<int64>(2L, asInt leftRows.[1].[1])

[<Fact>]
let ``結合: INNER JOINのON評価失敗はErrorになる`` () =
    let left = Op.ofArray [| [| SqlValue.Int 1L |] |]
    let right = Op.ofArray [| [| SqlValue.Int 1L |] |]

    let div0 =
        Expr.Binary(BinaryOp.Div, Expr.Literal(Literal.Int 1L), Expr.Literal(Literal.Int 0L))

    let on = Expr.Binary(BinaryOp.Eq, div0, Expr.Literal(Literal.Int 0L))

    // 黙って空結果にせず、エラーとして呼び出し元へ返す。
    expectError
        "ON の評価失敗が握り潰されています"
        (Op.toArrayLimited
            System.Int64.MaxValue
            System.Int64.MaxValue
            (ok (UnlimitedOpsJoin.innerJoin leftSchema left rightSchema right on)))

[<Fact>]
let ``結合: LEFT JOINのON評価失敗もErrorになる`` () =
    let left = Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |]
    let right = Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |]

    // 一致した後にエラーへ当たっても、中途半端な行を返さずエラーにする。
    let div0 =
        Expr.Binary(BinaryOp.Div, Expr.Literal(Literal.Int 1L), Expr.Literal(Literal.Int 0L))

    let on =
        Expr.Binary(
            BinaryOp.Or,
            Expr.Binary(BinaryOp.Eq, lcol, rcol),
            Expr.Binary(BinaryOp.Eq, div0, Expr.Literal(Literal.Int 0L))
        )

    expectError
        "ON の評価失敗が握り潰されています"
        (Op.toArrayLimited
            System.Int64.MaxValue
            System.Int64.MaxValue
            (ok (UnlimitedOpsJoin.leftJoin leftSchema left rightSchema right on)))

[<Fact>]
let ``結合: 入れ子ループは右を退避しても結果が変わらない`` () =
    withDir "join-nested-spill" (fun dir ->
        let baseline =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (UnlimitedOpsJoin.innerJoin leftSchema (dupLeft ()) rightSchema (dupRight ()) onEq))
            )

        let spilled =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinNested.innerJoin (
                            nestedArgs (tightBudget dir 1L) leftSchema (dupLeft ()) rightSchema (dupRight ()) onEq
                        )
                    ))
            )

        Assert.Equal<int>(120, baseline.Length)
        Assert.Equal<string>(rowsText baseline, rowsText spilled)
        assertNoLeftovers dir)

[<Fact>]
let ``結合: 入れ子ループのLEFT JOINも右を退避するとNULL拡張が同じ`` () =
    withDir "join-nested-left-spill" (fun dir ->
        let baseline =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (UnlimitedOpsJoin.leftJoin leftSchema (dupLeft ()) rightSchema (dupRight ()) onEq))
            )

        let spilled =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinNested.leftJoin (
                            nestedArgs (tightBudget dir 1L) leftSchema (dupLeft ()) rightSchema (dupRight ()) onEq
                        )
                    ))
            )

        Assert.Equal<string>(rowsText baseline, rowsText spilled)
        assertNoLeftovers dir)

[<Fact>]
let ``結合: 退避入れ子ループは右行優先でブロックを流す`` () =
    // ブロック化は1右行に対してブロック内の左を回すため、出力順は右行優先になる。
    // 旧実装（左行ごとに右を読み直す）なら (1,1),(2,2) なので、順序でブロック化を固定する。
    // SQLのORDER BYが無いときの行順は仕様ではないが、演算子のストリーム順は回帰で見る。
    withDir "join-nested-block-order" (fun dir ->
        let left = Op.ofArray [| [| SqlValue.Int 1L |]; [| SqlValue.Int 2L |] |]
        let right = Op.ofArray [| [| SqlValue.Int 2L |]; [| SqlValue.Int 1L |] |]

        let rows =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinNested.innerJoin (
                            nestedArgs (tightBudget dir 1L) leftSchema left rightSchema right onEq
                        )
                    ))
            )

        let text =
            rows
            |> Array.map (fun r -> r |> Array.map SqlLiteral.toSqlLiteral |> String.concat ",")
            |> String.concat "|"

        Assert.Equal("2,2|1,1", text)
        assertNoLeftovers dir)

[<Fact>]
let ``結合: 退避入れ子ループは複数ブロックでも全行を返す`` () =
    // 左130行はブロック境界（64行）をまたぐ。右は1回だけ流すので一致は130行。
    withDir "join-nested-blocks" (fun dir ->
        let left = Op.ofArray [| for i in 0..129 -> [| SqlValue.Int(int64 (i % 10)) |] |]
        let right = Op.ofArray [| for i in 0..9 -> [| SqlValue.Int(int64 i) |] |]

        let rows =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinNested.innerJoin (
                            nestedArgs (tightBudget dir 1L) leftSchema left rightSchema right onEq
                        )
                    ))
            )

        Assert.Equal<int>(130, rows.Length)
        assertNoLeftovers dir)

[<Fact>]
let ``結合: バッチlookupはブロック境界をまたいでも同じ結果を返す`` () =
    // 64行のバッチ境界をまたぐ左行（100行）で、1件ずつ引く経路と同じ結果になることを固定する。
    let leftRows = diffRows 20261218 100
    let rightRows = diffRows 20261219 60
    let keys = [| 0; 1 |]

    let lookupBatch (keyList: SqlValue array array) =
        let rec go acc rest =
            match rest with
            | [] -> Ok(acc |> List.rev |> List.toArray)
            | key :: tail ->
                match diffLookup rightRows keys key with
                | Error e -> Error e
                | Ok op -> go (op :: acc) tail

        go [] (keyList |> Array.toList)

    let perRow =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    OpsJoinNested.innerJoinIndexed
                        {
                            LeftSchema = diffLeftSchema
                            Left = Op.ofArray leftRows
                            LeftKeys = keys
                            RightSchema = diffRightSchema
                            Residual = Some diffResidual
                            LookupRows = diffLookup rightRows keys
                            LookupBatch = None
                            BatchSize = 0
                        }
                ))
        )

    let batched =
        ok (
            Op.toArrayLimited
                System.Int64.MaxValue
                System.Int64.MaxValue
                (ok (
                    OpsJoinNested.innerJoinIndexed
                        {
                            LeftSchema = diffLeftSchema
                            Left = Op.ofArray leftRows
                            LeftKeys = keys
                            RightSchema = diffRightSchema
                            Residual = Some diffResidual
                            LookupRows = diffLookup rightRows keys
                            LookupBatch = Some lookupBatch
                            BatchSize = 64
                        }
                ))
        )

    assertSameRows "BatchIndexNestedLoop" perRow batched

[<Fact>]
let ``結合: 退避入れ子ループのLEFT JOINはブロックごとに未一致行をNULL拡張する`` () =
    withDir "join-nested-blocks-left" (fun dir ->
        let left = Op.ofArray [| for i in 0..129 -> [| SqlValue.Int(int64 (i % 10)) |] |]
        let right = Op.ofArray [| [| SqlValue.Int 0L |] |]

        let rows =
            ok (
                Op.toArrayLimited
                    System.Int64.MaxValue
                    System.Int64.MaxValue
                    (ok (
                        OpsJoinNested.leftJoin (nestedArgs (tightBudget dir 1L) leftSchema left rightSchema right onEq)
                    ))
            )

        Assert.Equal<int>(130, rows.Length)
        // 値0の13行だけが一致し、残り117行は右がNULL。
        Assert.Equal<int>(13, rows |> Array.filter (fun r -> not (SqlValue.isNull r.[1])) |> Array.length)
        Assert.Equal<int>(117, rows |> Array.filter (fun r -> SqlValue.isNull r.[1]) |> Array.length)
        assertNoLeftovers dir)

[<Fact>]
let ``結合: ONとresidualの未知の列は空の入力でも構築時にError`` () =
    // 入力が0行でもON句は一度も評価されない。
    // 列解決は演算子の構築時に検査し、行数に依存せずNameErrorにする。
    let unknown = Expr.Column { Qualifier = None; Name = "nope" }

    expectErrorKind
        ErrorKind.NameError
        "nested loop の ON が OK になっています"
        (UnlimitedOpsJoin.innerJoin leftSchema Op.Empty rightSchema Op.Empty unknown)

    expectErrorKind
        ErrorKind.NameError
        "ハッシュ結合の residual が OK になっています"
        (UnlimitedOpsJoin.innerJoinHash leftSchema Op.Empty [| 0 |] rightSchema Op.Empty [| 0 |] (Some unknown))

    expectErrorKind
        ErrorKind.NameError
        "インデックス入れ子ループの residual が OK になっています"
        (UnlimitedOpsJoin.innerJoinIndexed leftSchema Op.Empty [| 0 |] rightSchema (Some unknown) (fun _ -> Ok Op.Empty))
