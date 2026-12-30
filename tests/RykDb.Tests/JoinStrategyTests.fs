// ===========================================================================
// JoinStrategy.fsのテスト（結合キーと結合アルゴリズムの選択）
// ===========================================================================

module RykDb.JoinStrategyTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private chooseJoinAlgorithm =
    JoinStrategy.chooseJoinAlgorithmWith (fun _ -> None)

[<Fact>]
let ``JoinStrategyLookup.joinLookupFor: 主キーが被覆すればprefix NDVの小さい索引より優先する`` () =
    // 実行側 (chooseJoinAlgorithmWith) と計画側 (JoinOrderCost.bestIndexFor) が同じ判定を使う。
    let pk: JoinLookupCandidate =
        {
            Lookup = JoinLookup.PrimaryKey
            Columns = [ "k" ]
            PrefixNDV = []
        }

    let ix: JoinLookupCandidate =
        {
            Lookup = JoinLookup.Index "ix_k"
            Columns = [ "k" ]
            PrefixNDV = [ 1L ]
        }

    match JoinStrategyLookup.joinLookupFor [ pk; ix ] [ "k" ] with
    | Some(JoinLookup.PrimaryKey, [ "k" ]) -> ()
    | other -> failActual "主キー" other

[<Fact>]
let ``JoinStrategyLookup.joinLookupFor: 結合キーを被覆しない索引は候補にしない`` () =
    let ix: JoinLookupCandidate =
        {
            Lookup = JoinLookup.Index "ix_ab"
            Columns = [ "a"; "b" ]
            PrefixNDV = [ 10L; 5L ]
        }

    Assert.True((JoinStrategyLookup.joinLookupFor [ ix ] [ "b" ]).IsNone)

[<Fact>]
let ``JoinStrategyLookup.joinLookupFor: prefix NDVが小さい索引を選ぶ`` () =
    let large: JoinLookupCandidate =
        {
            Lookup = JoinLookup.Index "ix_large"
            Columns = [ "k" ]
            PrefixNDV = [ 100L ]
        }

    let small: JoinLookupCandidate =
        {
            Lookup = JoinLookup.Index "ix_small"
            Columns = [ "k" ]
            PrefixNDV = [ 2L ]
        }

    match JoinStrategyLookup.joinLookupFor [ large; small ] [ "k" ] with
    | Some(JoinLookup.Index "ix_small", _) -> ()
    | other -> failActual "ix_small" other

[<Fact>]
let ``JoinStrategyMerge.mergeKeyOrderFor: 走査順の先頭が結合キーなら対応を返す`` () =
    let aligned =
        JoinStrategyMerge.mergeKeyOrderFor (Some [ "k"; "x" ]) (Some [ "k"; "y" ]) [ ("k", "k") ]

    let expected: MergeKeyOrder =
        {
            LeftKeys = [ "k" ]
            RightKeys = [ "k" ]
        }

    Assert.Equal<MergeKeyOrder option>(Some expected, aligned)

[<Fact>]
let ``JoinStrategyMerge.mergeKeyOrderFor: 走査順の先頭が結合キーでなければマージしない`` () =
    // キーでない列が先頭にあると、その走査はキー順にならない。
    Assert.True((JoinStrategyMerge.mergeKeyOrderFor (Some [ "x"; "k" ]) (Some [ "k"; "y" ]) [ ("k", "k") ]).IsNone)

[<Fact>]
let ``JoinStrategyMerge.mergeKeyOrderFor: 片側が単一行走査ならもう片側のキー順に合わせる`` () =
    let aligned =
        JoinStrategyMerge.mergeKeyOrderFor (Some []) (Some [ "j"; "x" ]) [ ("k", "j") ]

    let expected: MergeKeyOrder =
        {
            LeftKeys = [ "k" ]
            RightKeys = [ "j" ]
        }

    Assert.Equal<MergeKeyOrder option>(Some expected, aligned)

[<Fact>]
let ``JoinStrategyMerge.mergeKeyOrderFor: 走査順が不明ならマージしない`` () =
    Assert.True((JoinStrategyMerge.mergeKeyOrderFor None (Some [ "k" ]) [ ("k", "k") ]).IsNone)

[<Fact>]
let ``JoinStrategy.chooseJoinAlgorithm: 左が小さく右を引けるならIndexNestedLoop`` () =
    let leftTable =
        {
            Name = "l"
            Storage = Keyspace.table "l"
            Columns = [ col "a" DataType.Integer ]
            PrimaryKey = [ 0 ]
            Indexes = []
        }

    let rightTable =
        {
            Name = "r"
            Storage = Keyspace.table "r"
            Columns = [ col "a" DataType.Integer ]
            PrimaryKey = [ 0 ]
            Indexes =
                [
                    {
                        Name = "ix_r_a"
                        Storage = Keyspace.index "ix_r_a"
                        Columns = [ "a" ]
                        Unique = false
                    }
                ]
        }

    let leftSchema = Schema.ofTable "l" None leftTable
    let rightSchema = Schema.ofTable "r" None rightTable

    let on =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column { Qualifier = Some "l"; Name = "a" },
            Expr.Column { Qualifier = Some "r"; Name = "a" }
        )

    let leftSmall = Logical.Limit(0, 1, Logical.Scan("l", ScanMethod.SeqScan))
    let rightScan = Logical.Scan("r", ScanMethod.SeqScan)

    let tableOf (name: string) =
        match name with
        | "l" -> Some leftTable
        | "r" -> Some rightTable
        | _ -> None

    match chooseJoinAlgorithm tableOf leftSchema rightSchema (Some rightTable) leftSmall rightScan on with
    | JoinAlgorithm.IndexNestedLoop target, _, Some lefts ->
        // 結合キーが主キーそのものなので主キーlookupを優先する。
        Assert.Equal<JoinLookup>(JoinLookup.PrimaryKey, target)
        Assert.Equal<int array>([| 0 |], lefts)
    | other -> failActual "IndexNestedLoop ではありません" other

    // 左が大きい（Limitなし）なら、両方が主キー `a` の走査なのでマージ結合
    match
        chooseJoinAlgorithm
            tableOf
            leftSchema
            rightSchema
            (Some rightTable)
            (Logical.Scan("l", ScanMethod.SeqScan))
            rightScan
            on
    with
    | JoinAlgorithm.MergeJoin, Some keys, _ ->
        Assert.Equal<int array>([| 0 |], keys.LeftIndices)
        Assert.Equal<int array>([| 0 |], keys.RightIndices)
    | other -> failActual "MergeJoin ではありません" other

    // 非等値なら入れ子ループ
    let nonEqui =
        Expr.Binary(
            BinaryOp.Gt,
            Expr.Column { Qualifier = Some "l"; Name = "a" },
            Expr.Column { Qualifier = Some "r"; Name = "a" }
        )

    match chooseJoinAlgorithm tableOf leftSchema rightSchema (Some rightTable) leftSmall rightScan nonEqui with
    | JoinAlgorithm.NestedLoop, _, _ -> ()
    | other -> failActual "NestedLoop ではありません" other

[<Fact>]
let ``JoinStrategy.chooseJoinAlgorithm: 側内の式等値はハッシュ結合のキーにする`` () =
    let leftTable =
        {
            Name = "l"
            Storage = Keyspace.table "l"
            Columns = [ col "a" DataType.Integer ]
            PrimaryKey = [ 0 ]
            Indexes = []
        }

    let rightTable =
        {
            Name = "r"
            Storage = Keyspace.table "r"
            Columns = [ col "a" DataType.Integer; col "t" DataType.Text ]
            PrimaryKey = [ 0 ]
            Indexes = []
        }

    let leftSchema = Schema.ofTable "l" None leftTable
    let rightSchema = Schema.ofTable "r" None rightTable

    let tableOf name =
        match name with
        | "l" -> Some leftTable
        | "r" -> Some rightTable
        | _ -> None

    let leftTree = Logical.Scan("l", ScanMethod.SeqScan)
    let rightTree = Logical.Scan("r", ScanMethod.SeqScan)

    let on =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column { Qualifier = Some "l"; Name = "a" },
            Expr.Binary(BinaryOp.Add, Expr.Column { Qualifier = Some "r"; Name = "a" }, Expr.Literal(Literal.Int 1000L))
        )

    match chooseJoinAlgorithm tableOf leftSchema rightSchema (Some rightTable) leftTree rightTree on with
    | JoinAlgorithm.HashJoin, Some keys, None ->
        Assert.Equal<int>(1, keys.LeftExprs.Length)
        Assert.True(keys.LeftExprs.[0].IsSome)
        Assert.True(keys.RightExprs.[0].IsSome)
        Assert.True keys.Residual.IsSome
        Assert.False(keys.FloatKeys.[0])
    | other -> failActual "HashJoin ではありません" other

    // 型が静的に決まらない式は残差の入れ子ループに残す。
    let unknownType =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column { Qualifier = Some "l"; Name = "a" },
            Expr.FuncCall("ABS", [ Expr.Column { Qualifier = Some "r"; Name = "a" } ])
        )

    match chooseJoinAlgorithm tableOf leftSchema rightSchema (Some rightTable) leftTree rightTree unknownType with
    | JoinAlgorithm.NestedLoop, _, _ -> ()
    | other -> failActual "NestedLoop ではありません" other

[<Fact>]
let ``JoinStrategy.chooseJoinAlgorithm: 右のPkLookup / IndexLookupは吸収済み述語をresidualに戻す`` () =
    let leftTable =
        {
            Name = "l"
            Storage = Keyspace.table "l"
            Columns = [ col "a" DataType.Integer ]
            PrimaryKey = [ 0 ]
            Indexes = []
        }

    let rightTable =
        {
            Name = "r"
            Storage = Keyspace.table "r"
            Columns = [ col "a" DataType.Integer ]
            PrimaryKey = [ 0 ]
            Indexes =
                [
                    {
                        Name = "ix_r_a"
                        Storage = Keyspace.index "ix_r_a"
                        Columns = [ "a" ]
                        Unique = false
                    }
                ]
        }

    let leftSchema = Schema.ofTable "l" None leftTable
    let rightSchema = Schema.ofTable "r" None rightTable

    let on =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column { Qualifier = Some "l"; Name = "a" },
            Expr.Column { Qualifier = Some "r"; Name = "a" }
        )

    let leftSmall = Logical.Limit(0, 1, Logical.Scan("l", ScanMethod.SeqScan))

    let tableOf (name: string) =
        match name with
        | "l" -> Some leftTable
        | "r" -> Some rightTable
        | _ -> None

    let assertResidual method =
        match
            chooseJoinAlgorithm
                tableOf
                leftSchema
                rightSchema
                (Some rightTable)
                leftSmall
                (Logical.Scan("r", method))
                on
        with
        | JoinAlgorithm.IndexNestedLoop _, Some keys, Some _ ->
            match keys.Residual with
            | Some p -> Assert.Contains("r.a", Expr.toDisplayString p)
            | None -> Assert.Fail("吸収済み述語が residual に入っていません")
        | other -> failActual "IndexNestedLoop ではありません" other

    // PkLookup / IndexLookupが吸収した等値をresidualに戻してINLを使う。
    assertResidual (ScanMethod.PkLookup [| SqlValue.Int 1L |])
    assertResidual (ScanMethod.IndexLookup("ix_r_a", [| SqlValue.Int 1L |]))

    // 索引が見つからない場合はINLにしない（再構成できない）。
    match
        chooseJoinAlgorithm
            tableOf
            leftSchema
            rightSchema
            (Some rightTable)
            leftSmall
            (Logical.Scan("r", ScanMethod.IndexLookup("ix_missing", [| SqlValue.Int 1L |])))
            on
    with
    | JoinAlgorithm.IndexNestedLoop _, _, _ -> Assert.Fail "索引が無いのに IndexNestedLoop を選んでいます"
    | _ -> ()

[<Fact>]
let ``JoinStrategy.chooseJoinAlgorithm: 結合キーが走査順の先頭と一致するときだけマージ結合`` () =
    let columns = [ col "a" DataType.Integer; col "b" DataType.Integer ]

    let leftTable =
        {
            Name = "l"
            Storage = Keyspace.table "l"
            Columns = columns
            PrimaryKey = [ 0; 1 ]
            Indexes = []
        }

    let rightTable =
        {
            Name = "r"
            Storage = Keyspace.table "r"
            Columns = columns
            PrimaryKey = [ 0; 1 ]
            Indexes = []
        }

    let leftSchema = Schema.ofTable "l" None leftTable
    let rightSchema = Schema.ofTable "r" None rightTable

    let tableOf (name: string) =
        match name with
        | "l" -> Some leftTable
        | "r" -> Some rightTable
        | _ -> None

    let leftTree = Logical.Scan("l", ScanMethod.SeqScan)
    let rightTree = Logical.Scan("r", ScanMethod.SeqScan)

    let eq side column otherSide otherColumn =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column { Qualifier = Some side; Name = column },
            Expr.Column
                {
                    Qualifier = Some otherSide
                    Name = otherColumn
                }
        )

    // ONの順が主キーと逆でも、走査順 (a, b) に並べ替えてマージ結合にする
    let onReversed = Expr.Binary(BinaryOp.And, eq "l" "b" "r" "b", eq "l" "a" "r" "a")

    match chooseJoinAlgorithm tableOf leftSchema rightSchema (Some rightTable) leftTree rightTree onReversed with
    | JoinAlgorithm.MergeJoin, Some keys, _ ->
        Assert.Equal<int array>([| 0; 1 |], keys.LeftIndices)
        Assert.Equal<int array>([| 0; 1 |], keys.RightIndices)
    | other -> failActual "MergeJoin ではありません" other

    // 主キーの2列目だけの等値は走査順の先頭と一致しないのでハッシュ結合
    match
        chooseJoinAlgorithm tableOf leftSchema rightSchema (Some rightTable) leftTree rightTree (eq "l" "b" "r" "b")
    with
    | JoinAlgorithm.HashJoin, _, _ -> ()
    | other -> failActual "HashJoin ではありません" other

    // 右の主キー順が (b, a) だとキー順が揃わないのでハッシュ結合
    let rightReversed =
        {
            Name = "r"
            Storage = Keyspace.table "r"
            Columns = columns
            PrimaryKey = [ 1; 0 ]
            Indexes = []
        }

    let planReversed =
        chooseJoinAlgorithm
            (fun n -> if n = "r" then Some rightReversed else Some leftTable)
            leftSchema
            rightSchema
            (Some rightReversed)
            leftTree
            rightTree
            (Expr.Binary(BinaryOp.And, eq "l" "a" "r" "a", eq "l" "b" "r" "b"))

    match planReversed with
    | JoinAlgorithm.HashJoin, _, _ -> ()
    | other -> failActual "HashJoin ではありません" other

[<Fact>]
let ``JoinStrategy.chooseJoinAlgorithm: クロス名の等値でも列の対応を保つ`` () =
    // ON l.a = r.b AND l.b = r.aは、両側の走査順の列名が一致していても
    // 連言の位置の対応が逆。名前だけで並べ替えると誤った列同士を比較するため、
    // マージ結合を選ばずハッシュ結合へフォールバックする。
    let columns = [ col "a" DataType.Integer; col "b" DataType.Integer ]

    let leftTable =
        {
            Name = "l"
            Storage = Keyspace.table "l"
            Columns = columns
            PrimaryKey = [ 0; 1 ]
            Indexes = []
        }

    let rightTable =
        {
            Name = "r"
            Storage = Keyspace.table "r"
            Columns = columns
            PrimaryKey = [ 0; 1 ]
            Indexes = []
        }

    let leftSchema = Schema.ofTable "l" None leftTable
    let rightSchema = Schema.ofTable "r" None rightTable

    let tableOf (name: string) =
        match name with
        | "l" -> Some leftTable
        | "r" -> Some rightTable
        | _ -> None

    let eq side column otherSide otherColumn =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column { Qualifier = Some side; Name = column },
            Expr.Column
                {
                    Qualifier = Some otherSide
                    Name = otherColumn
                }
        )

    let leftTree = Logical.Scan("l", ScanMethod.SeqScan)
    let rightTree = Logical.Scan("r", ScanMethod.SeqScan)
    let crossed = Expr.Binary(BinaryOp.And, eq "l" "a" "r" "b", eq "l" "b" "r" "a")

    match chooseJoinAlgorithm tableOf leftSchema rightSchema (Some rightTable) leftTree rightTree crossed with
    | JoinAlgorithm.HashJoin, _, _ -> ()
    | JoinAlgorithm.MergeJoin, Some keys, _ ->
        // マージ結合にするなら連言の位置のペア（l.a ↔ r.b、l.b ↔ r.a）を保つこと。
        Assert.Equal<int array>([| 0; 1 |], keys.LeftIndices)
        Assert.Equal<int array>([| 1; 0 |], keys.RightIndices)
    | other -> failActual "HashJoin か正しく並べた MergeJoin ではありません" other

    // 対応が揃っている通常の等値は従来どおりマージ結合。
    let aligned = Expr.Binary(BinaryOp.And, eq "l" "a" "r" "a", eq "l" "b" "r" "b")

    match chooseJoinAlgorithm tableOf leftSchema rightSchema (Some rightTable) leftTree rightTree aligned with
    | JoinAlgorithm.MergeJoin, Some keys, _ ->
        Assert.Equal<int array>([| 0; 1 |], keys.LeftIndices)
        Assert.Equal<int array>([| 0; 1 |], keys.RightIndices)
    | other -> failActual "MergeJoin ではありません" other

[<Fact>]
let ``JoinStrategy.chooseJoinAlgorithm: 複合索引の前置と右のFilterを扱う`` () =
    let leftTable =
        {
            Name = "l"
            Storage = Keyspace.table "l"
            Columns = [ col "a" DataType.Integer; col "b" DataType.Integer ]
            PrimaryKey = [ 0; 1 ]
            Indexes = []
        }

    let rightTable =
        {
            Name = "r"
            Storage = Keyspace.table "r"
            Columns =
                [
                    col "a" DataType.Integer
                    col "b" DataType.Integer
                    col "id" DataType.Integer
                ]
            PrimaryKey = [ 2 ]
            Indexes =
                [
                    {
                        Name = "ix_r_a_b"
                        Storage = Keyspace.index "ix_r_a_b"
                        Columns = [ "a"; "b" ]
                        Unique = false
                    }
                ]
        }

    let leftSchema = Schema.ofTable "l" None leftTable
    let rightSchema = Schema.ofTable "r" None rightTable

    let eq leftCol rightCol =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column { Qualifier = Some "l"; Name = leftCol },
            Expr.Column
                {
                    Qualifier = Some "r"
                    Name = rightCol
                }
        )

    // 右のWHEREはFilterとして残っていてもresidualとして評価する
    let rightFilter =
        Expr.Binary(BinaryOp.Gt, Expr.Column { Qualifier = Some "r"; Name = "id" }, Expr.Literal(Literal.Int 1L))

    let leftSmall = Logical.Limit(0, 1, Logical.Scan("l", ScanMethod.SeqScan))
    let rightTree = Logical.Filter(rightFilter, Logical.Scan("r", ScanMethod.SeqScan))

    // 結合キーが索引の先頭1列だけでも前置lookupで使える
    match
        chooseJoinAlgorithm
            (fun _ -> Some rightTable)
            leftSchema
            rightSchema
            (Some rightTable)
            leftSmall
            rightTree
            (eq "a" "a")
    with
    | JoinAlgorithm.IndexNestedLoop target, Some keys, Some lefts ->
        Assert.Equal<JoinLookup>(JoinLookup.Index "ix_r_a_b", target)
        Assert.Equal<int array>([| 0 |], lefts)

        // Filterの述語は落とさずresidualに入れる
        match keys.Residual with
        | Some p -> Assert.Contains("r.id", Expr.toDisplayString p)
        | None -> Assert.Fail("右の Filter が residual に入っていません")
    | other -> failActual "IndexNestedLoop ではありません" other

    // 結合キーの順が索引と逆でも索引列順に並べ替える（a, b）
    match
        chooseJoinAlgorithm
            (fun _ -> Some rightTable)
            leftSchema
            rightSchema
            (Some rightTable)
            leftSmall
            (Logical.Scan("r", ScanMethod.SeqScan))
            (Expr.Binary(BinaryOp.And, eq "b" "b", eq "a" "a"))
    with
    | JoinAlgorithm.IndexNestedLoop(JoinLookup.Index "ix_r_a_b"), Some _, Some lefts ->
        Assert.Equal<int array>([| 0; 1 |], lefts)
    | other -> failActual "IndexNestedLoop(ix_r_a_b) ではありません" other

[<Fact>]
let ``JoinStrategy.chooseJoinAlgorithm: テーブルスキーマが無い右はIndexNestedLoopにしない`` () =
    let leftTable =
        {
            Name = "l"
            Storage = Keyspace.table "l"
            Columns = [ col "a" DataType.Integer ]
            PrimaryKey = [ 0 ]
            Indexes = []
        }

    let rightTable =
        {
            Name = "r"
            Storage = Keyspace.table "r"
            Columns = [ col "a" DataType.Integer ]
            PrimaryKey = [ 0 ]
            Indexes =
                [
                    {
                        Name = "ix_r_a"
                        Storage = Keyspace.index "ix_r_a"
                        Columns = [ "a" ]
                        Unique = false
                    }
                ]
        }

    let leftSchema = Schema.ofTable "l" None leftTable
    let rightSchema = Schema.ofTable "r" None rightTable

    let on =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column { Qualifier = Some "l"; Name = "a" },
            Expr.Column { Qualifier = Some "r"; Name = "a" }
        )

    let leftSmall = Logical.Limit(0, 1, Logical.Scan("l", ScanMethod.SeqScan))
    let rightScan = Logical.Scan("r", ScanMethod.SeqScan)

    let tableOf (name: string) =
        match name with
        | "l" -> Some leftTable
        | "r" -> Some rightTable
        | _ -> None

    // 派生テーブルはカタログの索引を持たない（rightTable = None）。
    // 索引が使える形でもインデックス入れ子ループにはしない。
    match chooseJoinAlgorithm tableOf leftSchema rightSchema None leftSmall rightScan on with
    | JoinAlgorithm.IndexNestedLoop _, _, _ -> Assert.Fail "IndexNestedLoop を選んではいけない"
    | _ -> ()

[<Fact>]
let ``JoinStrategyKeys.isHashableEquality: 型違いの数値等値もハッシュ辺にする`` () =
    let schema =
        outSchema
            [
                outCol "i" (Some "a") (Some DataType.Integer)
                outCol "d" (Some "b") (Some DataType.Decimal)
                outCol "r" (Some "c") (Some DataType.Real)
                outCol "t" (Some "c") (Some DataType.Text)
            ]

    let eq leftName rightName =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column
                {
                    Qualifier = Some "a"
                    Name = leftName
                },
            Expr.Column
                {
                    Qualifier = Some "c"
                    Name = rightName
                }
        )

    let numeric =
        Expr.Binary(
            BinaryOp.Eq,
            Expr.Column { Qualifier = Some "a"; Name = "i" },
            Expr.Column { Qualifier = Some "b"; Name = "d" }
        )

    Assert.True(JoinStrategyKeys.isHashableEquality schema numeric)
    Assert.False(CostModel.isJoinKeyEquality schema numeric)

    match JoinBuild.equiLinks schema numeric with
    | [ _, _, columns, hashable ] ->
        Assert.True(hashable)
        Assert.Empty columns
    | other -> Assert.Fail(sprintf "結合辺が1つではありません: %A" other)

    Assert.True(JoinStrategyKeys.isHashableEquality schema (eq "i" "r"))
    Assert.False(JoinStrategyKeys.isHashableEquality schema (eq "i" "t"))

    match JoinBuild.equiLinks schema (eq "i" "t") with
    | [ _, _, _, hashable ] -> Assert.False(hashable)
    | other -> Assert.Fail(sprintf "結合辺が1つではありません: %A" other)
