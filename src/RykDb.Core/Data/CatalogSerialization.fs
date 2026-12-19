// ===========================================================================
// CatalogSerialization — カタログ定義・統計の符号化と復号。
// 依存: CatalogSchemaCodec / CatalogStatsCodec
// ===========================================================================

namespace RykDb.Core

/// カタログ定義・統計の符号化と復号の公開窓口。
module internal CatalogSerialization =
    /// テーブル定義をカタログのバイト列にする。
    let encodeTable (t: TableDefinition) = CatalogSchemaCodec.encodeTable t

    /// バイト列からテーブル定義を復元する。
    let decodeTable (name: string) (bytes: byte array) =
        CatalogSchemaCodec.decodeTable name bytes

    /// 索引定義をカタログのバイト列にする。
    let encodeIndex (i: IndexDefinition) = CatalogSchemaCodec.encodeIndex i

    /// バイト列から索引定義を復元する。
    let decodeIndex (name: string) (bytes: byte array) =
        CatalogSchemaCodec.decodeIndex name bytes

    /// テーブル統計をバイト列にする。
    let encodeStats (s: TableStats) = CatalogStatsCodec.encodeStats s

    /// バイト列からテーブル統計を復元する。
    let decodeStats (table: string) (bytes: byte array) =
        CatalogStatsCodec.decodeStats table bytes
