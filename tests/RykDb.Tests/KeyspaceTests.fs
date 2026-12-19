// ===========================================================================
// Keyspace.fsのテスト（keyspace名と物理キーの接頭辞）
// ===========================================================================

module RykDb.KeyspaceTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``Keyspace: table / indexの名前`` () =
    Assert.Equal("t:people", Keyspace.table "people")
    Assert.Equal("i:ix_people_age", Keyspace.index "ix_people_age")

[<Fact>]
let ``Keyspace: prefixedKeyは接頭辞を外すと元のキーに戻る`` () =
    let keyspaces =
        [
            "t:a"
            "t:ab"
            "i:x"
            Keyspace.CatalogKeyspace
            // NULを含むkeyspace（エスケープしないのでバイト列にそのまま入る）
            "t:" + string (char 0) + "q"
            // 長さフィールドがvarint 2バイトになる（1バイト前提の検証を防ぐ）
            "t:" + System.String('x', 130)
        ]

    let keys =
        [
            [||]
            [| 0uy |]
            [| 0uy; 0uy |]
            [| 255uy |]
            [| 1uy; 2uy; 3uy |]
            [| 0uy; 255uy; 0uy |]
        ]

    for keyspace in keyspaces do
        let prefix = Keyspace.prefix keyspace

        for key in keys do
            let physical = Keyspace.prefixedKey keyspace key
            Assert.True(KeyBuilder.startsWithPrefix physical prefix, sprintf "%s の物理キーに自分の接頭辞が付いていない" keyspace)
            Assert.Equal<byte array>(key, Array.sub physical prefix.Length (physical.Length - prefix.Length))

    // 別keyspaceの物理キーは自分の接頭辞だけが一致する（キーが混ざらないことの根拠）。
    for a in keyspaces do
        for b in keyspaces do
            if a <> b then
                let physical = Keyspace.prefixedKey b (intKey 1)

                Assert.False(
                    KeyBuilder.startsWithPrefix physical (Keyspace.prefix a),
                    sprintf "%s の物理キーが %s の範囲に入り込む" b a
                )
