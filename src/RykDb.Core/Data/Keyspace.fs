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

    /// 名前のUTF-8バイト長。
    let private utf8ByteCountOf (name: string) =
        System.Text.Encoding.UTF8.GetByteCount name

    /// 接頭辞を出力配列へ書き、その長さを返す。
    let private writePrefix (keyspace: string) (nameBytes: int) (out: byte array) =
        let pos = Writer.writeVarintTo out 0 (uint64 nameBytes)

        System.Text.Encoding.UTF8.GetBytes(keyspace, 0, keyspace.Length, out, pos)
        |> ignore

        pos + nameBytes

    /// 物理キーのkeyspace接頭辞。
    /// 長さを先頭に置くため、`t:a` と `t:ab` のような前方一致する名前でも別keyspaceのキーが混ざらない。
    let prefix (keyspace: string) =
        let nameBytes = utf8ByteCountOf keyspace
        let out = Array.zeroCreate<byte>(Writer.varintLength (uint64 nameBytes) + nameBytes)
        writePrefix keyspace nameBytes out |> ignore
        out

    /// 論理キーを1本のLSM用の物理キーにする。
    /// 接頭辞とキーを1回の配列確保で組み立てる。
    let prefixedKey (keyspace: string) (key: byte array) =
        let nameBytes = utf8ByteCountOf keyspace

        let out =
            Array.zeroCreate<byte>(Writer.varintLength (uint64 nameBytes) + nameBytes + key.Length)

        let head = writePrefix keyspace nameBytes out
        Array.blit key 0 out head key.Length
        out

    /// 計算済みの接頭辞に論理キーを連結する。
    /// 同じkeyspaceのキーを複数処理する走査・バッチでは、`prefix` を1回だけ作って渡す。
    let prefixedKeyWith (prefix: byte array) (key: byte array) =
        let out = Array.zeroCreate<byte>(prefix.Length + key.Length)
        Array.blit prefix 0 out 0 prefix.Length
        Array.blit key 0 out prefix.Length key.Length
        out

    /// テーブル名・索引名の長さを検証する。
    let validateName (kind: string) (name: string) =
        let bytes = utf8ByteCountOf name

        if bytes > MaxNameBytes then
            sprintf "%s名%sは長すぎます（UTF-8で%dバイト以下にしてください）" kind name MaxNameBytes
            |> DbError.name
            |> err
        else
            ret ()
