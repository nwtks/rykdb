// ===========================================================================
// JoinOrder.fsのテスト（結合順の貪欲法とSelinger DP）
// ===========================================================================

module RykDb.JoinOrderTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private item name rows position : JoinOrderItem =
    {
        Name = name
        Rows = rows
        Position = position
        Indexes = []
        RowBytes = 32.0
        NaturalOrder = None
        Lookupable = true
    }

let private index name columns prefixNdv unique : JoinOrderIndex =
    {
        IndexName = name
        IndexColumns = columns
        PrefixNDV = prefixNdv
        Unique = unique
    }

let private edgeWith selectivity a b : JoinOrderEdge =
    {
        Refs = Set.ofList [ a; b ]
        Selectivity = selectivity
        KeyColumns = Map.empty
        Hashable = false
    }

let private edge a b = edgeWith None a b

/// 型違いの正規化キーなど、KeyColumnsを持たないがハッシュ結合できる辺。
let private hashableEdge selectivity a b : JoinOrderEdge =
    {
        Refs = Set.ofList [ a; b ]
        Selectivity = selectivity
        KeyColumns = Map.empty
        Hashable = true
    }

let private itemWith name rows position indexes naturalOrder =
    { item name rows position with
        Indexes = indexes
        NaturalOrder = naturalOrder
    }

let private keyedEdge selectivity keys : JoinOrderEdge =
    {
        Refs = keys |> Map.toList |> List.map fst |> Set.ofList
        Selectivity = selectivity
        KeyColumns = keys
        Hashable = true
    }

/// 順序だけを返すDP。
let private selinger
    (initialRows: float)
    (initialRowBytes: float)
    (initialJoined: Set<string>)
    (initialOrder: string list option)
    (workMemBytes: float)
    (edges: JoinOrderEdge list)
    (items: JoinOrderItem list)
    =
    JoinOrder.selingerPlan initialRows initialRowBytes initialJoined initialOrder workMemBytes edges items
    |> Option.map _.Order

[<Fact>]
let ``JoinOrder.selinger: 小さい左と索引がある辺はINLのコストで優先する`` () =
    let edges = [ keyedEdge (Some 0.1) (Map.ofList [ "a", "j"; "b", "k" ]) ]

    let itemWithIndex =
        itemWith "b" 1_000_000.0 2 [ index "ix_k" [ "k" ] [ 100L ] false ] None

    let withIndex =
        expectSome "DP の計画" (JoinOrder.selingerPlan 10.0 32.0 (Set.singleton "a") None -1.0 edges [ itemWithIndex ])

    // 索引が無ければハッシュ結合（build + probe）のコストになる。
    let withoutIndex =
        expectSome
            "DP の計画"
            (JoinOrder.selingerPlan 10.0 32.0 (Set.singleton "a") None -1.0 edges [ item "b" 1_000_000.0 2 ])

    Assert.True(withIndex.Cost < withoutIndex.Cost, sprintf "INL %g < ハッシュ %g" withIndex.Cost withoutIndex.Cost)

[<Fact>]
let ``JoinOrder.selinger: 等値キーの無い辺は入れ子ループのコストで見積もる`` () =
    // 実行時は同じ型の等値キーが無ければ入れ子ループ（直積 + 残差）になる。
    // ハッシュ結合（build + probe）のコストにしてはいけない。
    let items = [ item "b" 100.0 1; item "c" 100.0 2 ]
    let residualEdges = [ edge "a" "b"; edge "a" "c" ]

    let nested =
        expectSome "DP の計画" (JoinOrder.selingerPlan 10.0 32.0 (Set.singleton "a") None -1.0 residualEdges items)

    let keyedEdges =
        [
            keyedEdge None (Map.ofList [ "a", "k"; "b", "k" ])
            keyedEdge None (Map.ofList [ "a", "k"; "c", "k" ])
        ]

    let hashed =
        expectSome "DP の計画" (JoinOrder.selingerPlan 10.0 32.0 (Set.singleton "a") None -1.0 keyedEdges items)

    // 10*100 + 100 + (100*100 + 1000) = 12,100が入れ子ループの見積り。
    Assert.Equal(12100.0, nested.Cost, 3)
    Assert.True(hashed.Cost < nested.Cost, sprintf "ハッシュ %g < 入れ子ループ %g" hashed.Cost nested.Cost)

[<Fact>]
let ``JoinOrder.selinger: 右が走査でなければINLのコストにしない`` () =
    // 実行時のインデックス入れ子ループは右が `Scan`（または `Filter` の連なり）のときだけ。
    let edges = [ keyedEdge (Some 0.1) (Map.ofList [ "a", "j"; "b", "k" ]) ]
    let indexes = [ index "ix_k" [ "k" ] [ 100L ] true ]
    let lookupable = itemWith "b" 1_000.0 2 indexes None
    let notLookupable = { lookupable with Lookupable = false }

    let withLookup =
        expectSome "DP の計画" (JoinOrder.selingerPlan 1.0 32.0 (Set.singleton "a") None -1.0 edges [ lookupable ])

    let withoutLookup =
        expectSome "DP の計画" (JoinOrder.selingerPlan 1.0 32.0 (Set.singleton "a") None -1.0 edges [ notLookupable ])

    // 右を実行しないINLは1*0.5 + 100 + I/O 0.5 = 101。
    // ハッシュは1 + 1000 + 100 + 0.1 + I/O(1+8ブロック)*0.5 = 1105.6。
    Assert.Equal(101.0, withLookup.Cost, 3)
    Assert.Equal(1105.6, withoutLookup.Cost, 3)

[<Fact>]
let ``JoinOrder.selinger: 初期テーブルがキー順ならb→cの順を選ぶ`` () =
    // 実行時は左部分木の走査順（`ScanPlanner.scanOrder`）を使うので、
    // 結合を重ねた左ではマージ結合を選ばない。
    let items =
        [
            itemWith "b" 100.0 1 [ index "ix_k" [ "k" ] [ 100L ] true ] (Some [ "k" ])
            itemWith "c" 100.0 2 [ index "iy_k" [ "k" ] [ 100L ] true ] (Some [ "k" ])
        ]

    let edges =
        [
            keyedEdge (Some 0.1) (Map.ofList [ "a", "k"; "b", "k" ])
            keyedEdge (Some 0.1) (Map.ofList [ "b", "k"; "c", "k" ])
        ]

    let plan =
        expectSome "DP の計画" (JoinOrder.selingerPlan 1.0 32.0 (Set.singleton "a") (Some [ "k" ]) 100.0 edges items)

    // 先頭はaのつもりなので、bとcの順だけを見る（マージ連鎖は前提にしない）。
    Assert.Equal<string list>([ "b"; "c" ], plan.Order)

[<Fact>]
let ``JoinOrder.selinger: 型違いのハッシュ辺も直積ではなくハッシュコストで見積る`` () =
    let items = [ item "b" 1000.0 1 ]

    let hashable =
        expectSome
            "DP の計画"
            (JoinOrder.selingerPlan 1.0 32.0 (Set.singleton "a") None -1.0 [ hashableEdge (Some 0.1) "a" "b" ] items)

    let product =
        expectSome
            "DP の計画"
            (JoinOrder.selingerPlan 1.0 32.0 (Set.singleton "a") None -1.0 [ edgeWith (Some 0.1) "a" "b" ] items)

    // ハッシュ = build 1 + probe 1000 + 出力100 + build係数0.1 + I/O(1+8ブロック)*0.5。
    // 直積は 1*1000+100（右が1ブロックなので繰り返し読みの追加は0）。
    Assert.Equal(1105.6, hashable.Cost, 3)
    Assert.Equal(1100.0, product.Cost, 3)

[<Fact>]
let ``JoinOrder.selinger: 同点はFROMの位置順にする`` () =
    let items = [ item "b" 10.0 1; item "c" 10.0 2 ]
    let edges = [ edge "a" "b"; edge "a" "c" ]
    let order = selinger 100.0 1.0 (Set.singleton "a") None -1.0 edges items
    Assert.Equal<string list option>(Some [ "b"; "c" ], order)

[<Fact>]
let ``JoinOrder.selinger: 推定が無限ならDPを使わない`` () =
    let items = [ item "b" 10.0 1; item "c" 10.0 2 ]

    let order =
        selinger System.Double.PositiveInfinity 1.0 (Set.singleton "a") None -1.0 [] items

    Assert.True order.IsNone

[<Fact>]
let ``JoinOrder.selinger: 上限を超えるテーブル数ではDPを使わない`` () =
    let items = [ for i in 1..13 -> item (sprintf "t%d" i) 10.0 i ]
    let items = item "a" 1.0 0 :: items

    let order = selinger 1.0 1.0 (Set.singleton "a") None -1.0 [] (List.tail items)

    Assert.True order.IsNone

[<Fact>]
let ``JoinOrder.selinger: 作業メモリを超えるとスピル分のコストが乗る`` () =
    // build側（1000行 × 32B = 32,000B）が1KBの作業メモリに収まらない。
    // 退避した行は書き出し + 読み直しの2回としてコストに乗る。
    let items = [ item "b" 1000.0 1 ]
    let edges = [ keyedEdge None (Map.ofList [ "a", "k"; "b", "k" ]) ]

    let plan workMem =
        expectSome "DP の計画" (JoinOrder.selingerPlan 1000.0 32.0 (Set.singleton "a") None workMem edges items)

    let unlimited = plan -1.0
    let spilled = CostModel.spilledBuildRows 1000.0 32.0 1024.0
    // unlimitedのコストには走査のI/Oが既に含まれる。スピル分のI/Oだけを足す。
    let io = JoinOrderCost.ioCostOf (JoinOrderCost.spillBlocksOf 1000.0 32.0 1024.0)

    let expected =
        unlimited.Cost + spilled * 2.0 + float SpillPartition.Partitions * 8.0 + io

    Assert.Equal(expected, (plan 1024.0).Cost, 3)

[<Fact>]
let ``JoinOrder.selinger: 主キーと索引の両方があるとき主キーのINLコストを使う`` () =
    // 実行側は主キーを優先する。計画側も同じ判定を使わないと
    // 「DPは索引のコストで選ぶが実行は主キー」という静かな不一致が起きる。
    let edges = [ keyedEdge (Some 0.1) (Map.ofList [ "a", "k"; "b", "k" ]) ]

    let indexes =
        [
            index JoinOrderCost.PrimaryKeyIndexName [ "k" ] [] true
            index "ix_k" [ "k" ] [ 1L ] false
        ]

    let item = itemWith "b" 1000.0 2 indexes None

    let plan =
        expectSome "DP の計画" (JoinOrder.selingerPlan 10.0 32.0 (Set.singleton "a") None -1.0 edges [ item ])

    // 主キー（一意）のprobe単価0.5: 10 * 0.5 + 1000 + I/O 0.5 = 1005.5。
    // 索引（非一意）なら10 * 0.8 + 1000 + I/O 0.5 = 1008.5になる。
    Assert.Equal(1005.5, plan.Cost, 3)

[<Fact>]
let ``JoinOrder.choose: DPが使えるときはDPの順を返す`` () =
    let items = [ item "b" 1000.0 1; item "c" 100.0 2; item "d" 100.0 3 ]
    let edges = [ keyedEdge (Some 0.1) (Map.ofList [ "a", "k"; "b", "k" ]) ]

    let order = JoinOrder.choose 1.0 1.0 (Set.singleton "a") None -1.0 edges items

    Assert.Equal<string list>([ "c"; "d"; "b" ], order)

[<Fact>]
let ``JoinOrder: 13表の結合はEXPLAINに貪欲法フォールバックを注記する`` () =
    withSession "join-order-greedy-note"
    <| fun db0 ->
        let db =
            [ 1..13 ]
            |> List.fold
                (fun db i ->
                    let db = exec db (sprintf "CREATE TABLE t%d (id INTEGER PRIMARY KEY)" i)
                    exec db (sprintf "INSERT INTO t%d VALUES (1)" i))
                db0

        let joins =
            [ 2..13 ]
            |> List.map (fun i -> sprintf "JOIN t%d ON t%d.id = t%d.id" i i (i - 1))
            |> String.concat " "

        let sql = sprintf "SELECT * FROM t1 %s" joins

        let plan =
            query db ("EXPLAIN " + sql) |> _.Rows |> Array.map (fun row -> asText row.[0])

        Assert.Contains("Join order: 13 tables, greedy fallback (DP limit 12)", plan)
        Assert.Single(query db sql |> _.Rows) |> ignore

        // 12表以下では注記しない。
        let small =
            query db "EXPLAIN SELECT * FROM t1 JOIN t2 ON t2.id = t1.id"
            |> _.Rows
            |> Array.map (fun row -> asText row.[0])

        Assert.DoesNotContain("greedy fallback", small)
