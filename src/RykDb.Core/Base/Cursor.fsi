// ===========================================================================
// Cursor — 読み取り位置を持つ不変カーソルのシグネチャ。
// 依存: DbError
// ===========================================================================

namespace RykDb.Core

/// 読み取り位置を値で持つカーソル。
[<Struct>]
type internal Cursor =
    private
        {
            Data: byte array
            Pos: int
            End: int
        }

module internal Cursor =
    /// 配列全体を読むカーソル（`Pos = 0` / `End = Data.Length`）。
    val create: byte array -> Cursor
    /// 配列の一部だけを読むカーソル（範囲外は `CorruptionError`）。
    val createSlice: byte array -> int -> int -> Result<Cursor, DbError>
    /// 範囲を検証済みの呼び出し側がカーソルを作る（割当・検証なし）。
    val ofRange: byte array -> int -> int -> Cursor
    /// 読み取り位置を進める。
    val advance: int -> Cursor -> Cursor
    /// 残りバイト数。
    val remaining: Cursor -> int
    /// 終端に達したか。
    val atEnd: Cursor -> bool
    /// 読み取り対象の配列。
    val data: Cursor -> byte array
    /// 現在の読み取り位置。
    val pos: Cursor -> int
    /// 読み取り終端（排他的）。
    val endPos: Cursor -> int
    /// 先頭から `length` バイトを切り出し、切り出したカーソルと残りのカーソルを返す。
    /// 範囲外は `CorruptionError`。
    val splitAt: int -> Cursor -> Result<Cursor * Cursor, DbError>
    /// `splitAt` の割当なし版。範囲外は `ValueNone`。
    val trySliceAt: int -> Cursor -> struct (Cursor * Cursor) voption
