// ===========================================================================
// Catalog.fsのテスト（スキーマ永続化）
// ===========================================================================

module RykDb.CatalogTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``Catalog.addTable / findTable / removeTable: 空のカタログにテーブルを追加・検索・削除`` () =
    let defn = Catalog.toDefinitionWithForeignKeys peopleSchema []
    let c1 = Catalog.addTable defn Catalog.Empty
    Assert.Single c1.Tables |> ignore
    Assert.True(Catalog.findTable "people" c1 |> Option.isSome)
    // SQLの識別子は大文字小文字を区別しない
    Assert.True(Catalog.findTable "PEOPLE" c1 |> Option.isSome)

    let c2 = Catalog.removeTable "people" c1
    Assert.Empty c2.Tables

[<Fact>]
let ``Catalog.removeTable: 削除した定義は再読込時に消える`` () =
    withStore "cat2" (fun store ->
        let people = Catalog.toDefinitionWithForeignKeys peopleSchema []
        let orders = Catalog.toDefinitionWithForeignKeys ordersSchema []
        let c1 = Catalog.Empty |> Catalog.addTable people |> Catalog.addTable orders
        let store = ok (Catalog.saveWith false store Catalog.Empty c1)
        // peopleを消して保存し直す（消えた定義はtombstoneで落ちる）
        let c2 = Catalog.removeTable "people" c1
        let store = ok (Catalog.saveWith false store c1 c2)
        let loaded = ok (Catalog.load store)
        Assert.Single loaded.Tables |> ignore
        Assert.Equal<string>("orders", loaded.Tables.[0].Name)
        Assert.True(Catalog.findTable "people" loaded |> Option.isNone))

[<Fact>]
let ``Catalog.addIndex: 索引だけを追加して読み込める`` () =
    withStore "cat3" (fun store ->
        let ix =
            {
                IndexName = "ix_x"
                TableName = "t"
                Columns = [ "a"; "b" ]
                Unique = true
                StorageName = None
            }

        let c = Catalog.addIndex ix Catalog.Empty
        let store = ok (Catalog.saveWith false store Catalog.Empty c)
        let loaded = ok (Catalog.load store)
        Assert.Empty loaded.Tables
        Assert.Single loaded.Indexes |> ignore
        Assert.Equal<string list>([ "a"; "b" ], loaded.Indexes.[0].Columns)
        Assert.True(loaded.Indexes.[0].Unique))

[<Fact>]
let ``Catalog.removeIndex: removeIndexは指定した索引だけ消す`` () =
    let ixA =
        {
            IndexName = "ix_a"
            TableName = "t"
            Columns = [ "a" ]
            Unique = false
            StorageName = None
        }

    let ixB =
        {
            IndexName = "ix_b"
            TableName = "t"
            Columns = [ "b" ]
            Unique = false
            StorageName = None
        }

    let c =
        Catalog.Empty
        |> Catalog.addIndex ixA
        |> Catalog.addIndex ixB
        |> Catalog.removeIndex "IX_A" // 大文字小文字は無視

    Assert.True(Catalog.findIndex "ix_a" c |> Option.isNone)
    Assert.True(Catalog.findIndex "ix_b" c |> Option.isSome)

[<Fact>]
let ``Catalog.toSchema: TableSchemaを定義に変換して戻すと元に戻る`` () =
    let defn = Catalog.toDefinitionWithForeignKeys peopleSchema []
    Assert.Equal<string>("people", defn.Name)
    Assert.Equal<int>(3, defn.Columns.Length)

    let back = ok (Catalog.toSchema defn)
    Assert.Equal<string>("people", back.Name)
    Assert.Equal<int>(3, back.Columns.Length)
    Assert.Equal<int>([| 0 |], back.PrimaryKey)
    // NOT NULL / PRIMARY KEYが保存されているか
    Assert.True(back.Columns.[0].Constraint.NotNull)
    Assert.True(back.Columns.[0].Constraint.PrimaryKey)

[<Fact>]
let ``Catalog.toSchema: 主キー列が存在しない場合はエラー`` () =
    let bad =
        {
            Name = "broken"
            Columns = [ col "a" DataType.Integer ]
            PrimaryKeyColumns = [ "nope" ]
            ForeignKeys = []
            StorageName = None
            Checks = []
        }

    expectError "存在しない主キー列で復元できました" (Catalog.toSchema bad)

[<Fact>]
let ``Catalog.saveWith: deferDurabilityならdeferred書き込みだけを使う`` () =
    let defn = Catalog.toDefinitionWithForeignKeys peopleSchema []
    let c = Catalog.addTable defn Catalog.Empty
    let writes = ResizeArray<string>()

    let deferredStore =
        ok (Catalog.saveWith true (openStoreWith "" (recordingEngine writes)) Catalog.Empty c)

    Assert.Equal<string list>([ "deferred" ], List.ofSeq writes)
    // deferredでもカタログは読める（fsyncはホストのグループコミットが行う）。
    Assert.Single((ok (Catalog.load deferredStore)).Tables) |> ignore

    // 既定のsaveは従来どおりfsyncまで行う。
    let writes2 = ResizeArray<string>()

    ok (Catalog.saveWith false (openStoreWith "" (recordingEngine writes2)) Catalog.Empty c)
    |> ignore

    Assert.Equal<string list>([ "sync" ], List.ofSeq writes2)

[<Fact>]
let ``Catalog.save / load: 統計を往復し、removeTableで消える`` () =
    withStore "cat-stats" (fun store ->
        let stats =
            { tableStats
                  "people"
                  3L
                  [
                      colStats "id" 3L 0L None None
                      { colStats "name" 2L 1L (Some 1.0) (Some 3.0) with
                          Mcv = [ ("'alice'", 2L) ]
                      }
                  ]
                  [ idxStats "ix_name" [ "name" ] [ 2L ] ] with
                Changes = 4L
                RowBytes = 40.0
                SampleRows = 2L
                PrimaryKeyPrefixNDV = [ 3L ]
                ColumnPairs =
                    [
                        {
                            Left = "id"
                            Right = "name"
                            NDV = 2L
                        }
                    ]
                TextSamples = [ ("name", [ "alice"; "bob" ]) ]
            }

        let c = Catalog.addStats stats Catalog.Empty
        let store = ok (Catalog.saveWith false store Catalog.Empty c)
        let loaded = ok (Catalog.load store)
        let s = expectSome "people の統計" (Catalog.findStats "PEOPLE" loaded)
        Assert.Equal<int64>(3L, s.RowCount)

        let nameColumn = s.Columns |> List.find (fun (c: ColumnStats) -> c.Name = "name")
        Assert.Equal<int64>(2L, nameColumn.NDV)
        Assert.Equal<int64>(1L, nameColumn.Nulls)
        Assert.Equal<float option>(Some 1.0, nameColumn.Min)
        Assert.Equal<float option>(Some 3.0, nameColumn.Max)
        Assert.Equal<int>(1, s.Indexes.Length)
        Assert.Equal<string list>([ "name" ], s.Indexes.[0].Columns)
        Assert.Equal<int64 list>([ 2L ], s.Indexes.[0].PrefixNDV)
        Assert.Equal<(string * int64) list>([ ("'alice'", 2L) ], nameColumn.Mcv)
        Assert.True s.AnalyzedAt.IsNone
        Assert.Equal<int64>(4L, s.Changes)
        Assert.Equal(40.0, s.RowBytes, 3)
        Assert.Equal<int64>(2L, s.SampleRows)
        Assert.Equal<int64 list>([ 3L ], s.PrimaryKeyPrefixNDV)
        Assert.Equal<int64>(2L, (List.exactlyOne s.ColumnPairs).NDV)
        Assert.Equal<(string * string list) list>([ ("name", [ "alice"; "bob" ]) ], s.TextSamples)

        Assert.True(
            Catalog.findStats "people" (Catalog.removeTable "people" loaded)
            |> Option.isNone
        ))

[<Fact>]
let ``Catalog.save / load: 保存したカタログを読み込める`` () =
    withStore "cat1" (fun store ->
        let people = Catalog.toDefinitionWithForeignKeys peopleSchema []
        let ix = indexDefinition "people" peopleSchema.Indexes.[0]
        let c = Catalog.addTable people Catalog.Empty |> fun c -> Catalog.addIndex ix c
        let store = ok (Catalog.saveWith false store Catalog.Empty c)
        let loaded = ok (Catalog.load store)
        Assert.Single loaded.Tables |> ignore
        Assert.Single loaded.Indexes |> ignore
        Assert.Equal<string>("people", loaded.Tables.[0].Name)
        Assert.Equal<string>("ix_people_age", loaded.Indexes.[0].IndexName)
        Assert.Equal<string>("people", loaded.Indexes.[0].TableName))

[<Fact>]
let ``Catalog.save / load: DEFAULT式は保存・再読込しても復元される`` () =
    withStore "cat-default" (fun store ->
        let defaultCol name dt value =
            { col name dt with
                Constraint =
                    { ColumnConstraint.Empty with
                        Default = Some value
                    }
            }

        let defn =
            {
                Name = "t"
                Columns =
                    [
                        pkCol "id" DataType.Integer
                        defaultCol "v" DataType.Integer (Expr.Literal(Literal.Int 42L))
                        defaultCol "s" DataType.Text (Expr.Literal(Literal.String "it's"))
                        defaultCol
                            "r"
                            DataType.Real
                            (Expr.Binary(BinaryOp.Div, Expr.Literal(Literal.Real 1.0), Expr.Literal(Literal.Int 2L)))
                    ]
                PrimaryKeyColumns = [ "id" ]
                ForeignKeys = []
                StorageName = None
                Checks = []
            }

        let store =
            ok (Catalog.saveWith false store Catalog.Empty (Catalog.addTable defn Catalog.Empty))

        let loaded = ok (Catalog.load store)

        match Catalog.findTable "t" loaded with
        | None -> Assert.Fail "テーブルが読み込まれていません"
        | Some t ->
            let defaults =
                t.Columns
                |> List.map (fun c -> Option.map Expr.toPersistentString c.Constraint.Default)
                |> List.tail

            Assert.Equal<string option>(Some "42", defaults.[0])
            Assert.Equal<string option>(Some "'it''s'", defaults.[1])
            Assert.Equal<string option>(Some "(1.0 / 2)", defaults.[2]))

[<Fact>]
let ``Catalog.save / load: StorageNameを往復する`` () =
    withStore "cat-storage" (fun store ->
        let defn =
            { Catalog.toDefinitionWithForeignKeys peopleSchema [] with
                StorageName = Some "t:people#2"
            }

        let idx =
            { indexDefinition "people" peopleSchema.Indexes.[0] with
                StorageName = Some "i:ix_people_age#2"
            }

        let c = Catalog.Empty |> Catalog.addTable defn |> Catalog.addIndex idx
        let store = ok (Catalog.saveWith false store Catalog.Empty c)
        let loaded = ok (Catalog.load store)
        let t = expectSome "テーブル" (Catalog.findTable "people" loaded)
        Assert.Equal<string option>(Some "t:people#2", t.StorageName)

        let i = expectSome "索引" (Catalog.findIndex "ix_people_age" loaded)
        Assert.Equal<string option>(Some "i:ix_people_age#2", i.StorageName))

[<Fact>]
let ``Catalog.save: 消えた定義は差分からtombstoneで落ちる`` () =
    withStore "cat-sweep" (fun store ->
        let people = Catalog.toDefinitionWithForeignKeys peopleSchema []

        // テーブルを保存する
        let c1 = Catalog.addTable people Catalog.Empty
        let store = ok (Catalog.saveWith false store Catalog.Empty c1)
        let loaded = ok (Catalog.load store)
        Assert.Single loaded.Tables |> ignore

        // 消えた定義は「保存前と保存後の差分」からtombstoneにして落とす
        // （カタログkeyspaceを全走査しない）。
        let store = ok (Catalog.saveWith false store c1 Catalog.Empty)
        let loaded = ok (Catalog.load store)
        Assert.Empty loaded.Tables)

[<Fact>]
let ``Catalog.save: 変わっていない定義は書き直さない`` () =
    withStore "cat-diff" (fun store ->
        let people = Catalog.toDefinitionWithForeignKeys peopleSchema []
        let orders = Catalog.toDefinitionWithForeignKeys ordersSchema []

        let seqOf (name: string) (store: RowStore) =
            let key = System.Text.Encoding.UTF8.GetBytes("table:" + name)

            RowStore.scan Keyspace.CatalogKeyspace [||] 0 store
            |> ok
            |> SstScan.toArray
            |> ok
            |> Array.tryPick (fun e ->
                if SstEntry.key e = key then
                    Some(SstEntry.seqNo e)
                else
                    None)

        let c1 = Catalog.Empty |> Catalog.addTable people
        let store = ok (Catalog.saveWith false store Catalog.Empty c1)
        let peopleSeq = expectSome "people の定義がありません" (seqOf "people" store)
        // 別のテーブルを足しても、変わっていないpeopleは書き直さない（SeqNoが進まない）。
        let c2 = Catalog.addTable orders c1
        let store = ok (Catalog.saveWith false store c1 c2)
        Assert.Equal<uint64>(peopleSeq, expectSome "people の定義がありません" (seqOf "people" store))
        Assert.True((seqOf "orders" store).IsSome)

        // 定義が変われば書き直す。
        let renamed =
            { people with
                Columns =
                    people.Columns
                    |> List.map (fun c -> if c.Name = "age" then { c with Name = "years" } else c)
            }

        let c3 = Catalog.addTable renamed c2
        let store = ok (Catalog.saveWith false store c2 c3)
        Assert.NotEqual<uint64>(peopleSeq, expectSome "people の定義がありません" (seqOf "people" store)))

[<Fact>]
let ``Catalog.load: 未知のキーや不正な値は読み飛ばす`` () =
    withStore "cat-junk" (fun store ->
        let utf8 (s: string) = System.Text.Encoding.UTF8.GetBytes s

        // 有効なテーブルを保存しておき、その値をTEXTとして持ち直して読ませる
        let people = Catalog.toDefinitionWithForeignKeys peopleSchema []

        let store =
            ok (Catalog.saveWith false store Catalog.Empty (Catalog.addTable people Catalog.Empty))

        let raw =
            ok (RowStore.scan Keyspace.CatalogKeyspace [||] 0 store)
            |> SstScan.toArray
            |> ok

        let value =
            match SstEntry.value raw.[0] with
            | Some v -> v
            | None -> failwith "カタログの値がありません"

        // Latin1は1バイト = 1文字なので、ASCIIの定義ならTEXTとして往復できる
        let asText =
            match value with
            | [| SqlValue.Blob b |] -> System.Text.Encoding.Latin1.GetString b
            | _ -> failwith "BLOB ではありません"

        let entries =
            [|
                // 短すぎるキー（プレフィクスの判定まで届かない）
                Entry.put (utf8 "x") 100UL [| SqlValue.Blob [||] |]
                // 未知のプレフィクス
                Entry.put (utf8 "junk:y") 101UL [| SqlValue.Blob [||] |]
                // 1列のBLOB / TEXTではない値
                Entry.put (utf8 "table:weird") 102UL [| SqlValue.Blob [||]; SqlValue.Int 1L |]
                // 同じ内容をTEXTとして持つ別テーブル
                Entry.put (utf8 "table:people2") 103UL [| SqlValue.Text asText |]
            |]

        let store =
            ok (RowStore.writeBatchesWithSnapshotWith false 0UL [ (Keyspace.CatalogKeyspace, entries) ] store)

        let loaded = ok (Catalog.load store)
        Assert.Equal<int>(2, loaded.Tables.Length)
        Assert.True(Catalog.findTable "people2" loaded |> Option.isSome)
        Assert.False(Catalog.findTable "weird" loaded |> Option.isSome))

[<Fact>]
let ``Catalog.load: 壊れた定義はエラー`` () =
    withStore "cat-broken" (fun store ->
        let utf8 (s: string) = System.Text.Encoding.UTF8.GetBytes s

        let store =
            ok (
                RowStore.writeBatchesWithSnapshotWith
                    false
                    0UL
                    [
                        (Keyspace.CatalogKeyspace, [| Entry.put (utf8 "table:broken") 1UL [| SqlValue.Blob [||] |] |])
                    ]
                    store
            )

        expectError "壊れたテーブル定義を読めてしまう" (Catalog.load store)

        // 索引定義も同様
        let store =
            ok (
                RowStore.writeBatchesWithSnapshotWith
                    false
                    0UL
                    [
                        (Keyspace.CatalogKeyspace, [| Entry.put (utf8 "index:broken") 2UL [| SqlValue.Blob [||] |] |])
                    ]
                    store
            )

        expectError "壊れた索引定義を読めてしまう" (Catalog.load store))

[<Fact>]
let ``Catalog.save / load: すべての型のDEFAULT値が永続化形式で往復する`` () =
    withStore "cat-default-all-types" (fun store ->
        let valueCol name dt value =
            { col name dt with
                Constraint =
                    { ColumnConstraint.Empty with
                        Default = Some(Expr.Value value)
                    }
            }

        let ts = System.DateTimeOffset(2026, 12, 17, 1, 2, 3, System.TimeSpan.Zero)

        let defn =
            {
                Name = "t"
                Columns =
                    [
                        pkCol "id" DataType.Integer
                        valueCol "b" DataType.Boolean (SqlValue.Bool true)
                        valueCol "bl" DataType.Blob (SqlValue.Blob [| 0x01uy; 0xABuy |])
                        valueCol "d" DataType.Date (SqlValue.Date(System.DateOnly(2026, 12, 17)))
                        valueCol "ts" DataType.Timestamp (SqlValue.Timestamp ts)
                        valueCol "dec" DataType.Decimal (SqlValue.Decimal 1.25M)

                        valueCol
                            "u"
                            DataType.Uuid
                            (SqlValue.Uuid(System.Guid.Parse "01234567-89ab-cdef-0123-456789abcdef"))

                        valueCol "rn" DataType.Real (SqlValue.Real System.Double.NaN)
                        valueCol "rp" DataType.Real (SqlValue.Real System.Double.PositiveInfinity)
                        valueCol "rm" DataType.Real (SqlValue.Real System.Double.NegativeInfinity)
                        valueCol "r2" DataType.Real (SqlValue.Real 2.0)
                        valueCol "n" DataType.Integer SqlValue.Null
                    ]
                PrimaryKeyColumns = [ "id" ]
                ForeignKeys = []
                StorageName = None
                Checks = []
            }

        // 永続化形式は再パースで型が変わらない表記を使う。
        let persistentOf (v: SqlValue) = Expr.toPersistentString (Expr.Value v)
        Assert.Equal<string>("TRUE", persistentOf (SqlValue.Bool true))
        Assert.Equal<string>("X'01AB'", persistentOf (SqlValue.Blob [| 0x01uy; 0xABuy |]))
        Assert.Equal<string>("CAST('2026-12-17' AS DATE)", persistentOf (SqlValue.Date(System.DateOnly(2026, 12, 17))))
        Assert.Equal<string>("CAST('2026-12-17T01:02:03.0000000Z' AS TIMESTAMP)", persistentOf (SqlValue.Timestamp ts))
        Assert.Equal<string>("CAST('1.25' AS DECIMAL)", persistentOf (SqlValue.Decimal 1.25M))

        Assert.Equal<string>(
            "CAST('01234567-89ab-cdef-0123-456789abcdef' AS UUID)",
            persistentOf (SqlValue.Uuid(System.Guid.Parse "01234567-89ab-cdef-0123-456789abcdef"))
        )

        Assert.Equal<string>("CAST('NaN' AS REAL)", persistentOf (SqlValue.Real System.Double.NaN))
        Assert.Equal<string>("CAST('Infinity' AS REAL)", persistentOf (SqlValue.Real System.Double.PositiveInfinity))
        Assert.Equal<string>("CAST('-Infinity' AS REAL)", persistentOf (SqlValue.Real System.Double.NegativeInfinity))
        Assert.Equal<string>("2.0", persistentOf (SqlValue.Real 2.0))
        Assert.Equal<string>("NULL", persistentOf SqlValue.Null)

        let c = Catalog.addTable defn Catalog.Empty
        let store = ok (Catalog.saveWith false store Catalog.Empty c)
        let loaded = ok (Catalog.load store)

        match Catalog.findTable "t" loaded with
        | None -> Assert.Fail "テーブルが読み込まれていません"
        | Some t ->
            let persistentDefaults columns =
                columns
                |> List.tail
                |> List.map (fun col -> col.Constraint.Default |> Option.map Expr.toPersistentString)

            Assert.Equal<string option list>(persistentDefaults defn.Columns, persistentDefaults t.Columns))
