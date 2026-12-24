// ===========================================================================
// Catalog.fsのテスト（カタログモデルとスキーマ変換）
// ===========================================================================

module RykDb.CatalogTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``Catalog.addTable / findTable / removeTable: 空のカタログにテーブルを追加・検索・削除`` () =
    let defn = Catalog.toTableDefinitionWithForeignKeys peopleSchema []
    let c1 = Catalog.addTable defn Catalog.Empty
    Assert.Single c1.Tables |> ignore
    Assert.True(Catalog.findTable "people" c1 |> Option.isSome)
    // SQLの識別子は大文字小文字を区別しない
    Assert.True(Catalog.findTable "PEOPLE" c1 |> Option.isSome)

    let c2 = Catalog.removeTable "people" c1
    Assert.Empty c2.Tables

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
    let defn = Catalog.toTableDefinitionWithForeignKeys peopleSchema []
    Assert.Equal<string>("people", defn.Name)
    Assert.Equal<int>(3, defn.Columns.Length)

    let back = ok (Catalog.toTableSchema defn)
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

    expectError "存在しない主キー列で復元できました" (Catalog.toTableSchema bad)
