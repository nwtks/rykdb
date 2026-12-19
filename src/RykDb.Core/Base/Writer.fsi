// ===========================================================================
// Writer — 不変チャンク列によるバイト書き出しのシグネチャ。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// 書き出し: Writer（不変のチャンク列）。
type internal Writer

module internal Writer =
    /// 空のWriter。
    val Empty: Writer
    /// 1バイト。
    val writeByte: byte -> Writer -> Writer
    /// バイト列（並びは保たれる）。
    val writeBytes: byte array -> Writer -> Writer
    /// 真偽値（1バイト）。
    val bool: bool -> Writer -> Writer
    /// 符号なしLEB128。
    val varint: uint64 -> Writer -> Writer
    /// リトルエンディアン8バイト。
    val int64LE: int64 -> Writer -> Writer
    /// リトルエンディアン4バイト。
    val uint32LE: uint32 -> Writer -> Writer
    /// ビッグエンディアン8バイト。
    val uint64BE: uint64 -> Writer -> Writer
    /// 長さ付きバイト列（varint長 + 実体）。
    val lengthPrefixed: byte array -> Writer -> Writer
    /// UTF-8文字列を長さ付きで追加する。
    val str: string -> Writer -> Writer
    /// varintを出力配列へ書き、次の位置を返す。
    val writeVarintTo: byte array -> int -> uint64 -> int
    /// 符号なしLEB128のバイト数。
    val varintLength: uint64 -> int
    /// 全チャンクを1本のバイト列に平坦化する。
    val toArray: Writer -> byte array
    /// 書き出し手順を左から順に適用して1本のバイト列にする。
    val build: (Writer -> Writer) list -> byte array
