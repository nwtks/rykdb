// ===========================================================================
// Keyspace — 物理keyspace名の生成と検証。
// 依存: DbError / Writer
// ===========================================================================

namespace RykDb.Core

/// 論理keyspace名から物理キーの接頭辞を作る。
module internal Keyspace =
    /// カタログ（テーブル・索引の定義）を置くkeyspace。
    [<Literal>]
    let CatalogKeyspace = "__catalog__"

    /// テーブルのkeyspace接頭辞。
    [<Literal>]
    let private TablePrefix = "t:"

    /// インデックスのkeyspace接頭辞。
    [<Literal>]
    let private IndexPrefix = "i:"

    /// テーブル名・索引名の上限（UTF-8バイト）。
    let private MaxNameBytes = 128

    /// テーブルの主キー用keyspace名。
    let table (name: string) = TablePrefix + name

    /// インデックスのキー用keyspace名。
    let index (name: string) = IndexPrefix + name

    /// 接頭辞に一致すれば、それを除いた名前を返す。
    let private nameAfterPrefix (prefix: string) (space: string) =
        if space.StartsWith(prefix, System.StringComparison.Ordinal) then
            Some(space.Substring prefix.Length)
        else
            None

    /// テーブルのkeyspace名ならテーブル名を返す。
    let tryTableName (space: string) = nameAfterPrefix TablePrefix space

    /// インデックスのkeyspace名なら索引名を返す。
    let tryIndexName (space: string) = nameAfterPrefix IndexPrefix space

    /// 物理キーのkeyspace接頭辞。
    /// 長さを先頭に置くため、`t:a` と `t:ab` のような前方一致する名前でも別keyspaceのキーが混ざらない。
    let prefix (keyspace: string) = Writer.build [ Writer.str keyspace ]

    /// 論理キーを1本のLSM用の物理キーにする。
    let prefixedKey (keyspace: string) (key: byte array) = Array.append (prefix keyspace) key

    /// 名前のUTF-8バイト長。
    let private utf8ByteCountOf (name: string) =
        System.Text.Encoding.UTF8.GetByteCount name

    /// テーブル名・索引名の長さを検証する。
    let validateName (kind: string) (name: string) =
        let bytes = utf8ByteCountOf name

        if bytes > MaxNameBytes then
            sprintf "%s名%sは長すぎます（UTF-8で%dバイト以下にしてください）" kind name MaxNameBytes
            |> DbError.name
            |> err
        else
            ret ()
