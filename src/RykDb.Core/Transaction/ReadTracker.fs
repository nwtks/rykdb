// ===========================================================================
// ReadTracker — 読み取り足跡・競合キー・範囲境界。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// 競合検出用のキー文字列。
module internal ConflictKeys =
    /// 「(keyspace, キー)」を1本の文字列に畳む。
    let ofKey (keyspace: string) (key: byte array) =
        keyspace + ":" + System.Convert.ToBase64String key

/// 範囲読み取りの境界。
/// キーはkeyspace接頭辞を除いた論理キーで比較する。
[<RequireQualifiedAccess>]
type internal KeyBound =
    | Unbounded
    | Inclusive of byte array
    | Exclusive of byte array

/// SERIALIZABLE / 外部キー検査が読んだ範囲。
type internal ReadRange =
    {
        Keyspace: string
        Lower: KeyBound
        Upper: KeyBound
    }

/// SERIALIZABLEの読み取り足跡。
/// transactionのコピー間で共有するmutableな作業領域で、
/// commit時に `ReadDependencies` / `ReadScopes` / `ReadRanges` と合わせて検証する。
[<Sealed>]
type internal ReadTracker() =
    let keys = System.Collections.Generic.HashSet<string> System.StringComparer.Ordinal

    let scopes =
        System.Collections.Generic.HashSet<string> System.StringComparer.Ordinal

    let ranges = System.Collections.Generic.List<ReadRange>()

    /// 記録したキー。
    member _.Keys = keys :> seq<string>

    /// 記録したkeyspace。
    member _.Scopes = scopes :> seq<string>

    /// 記録した範囲。
    member _.Ranges = ranges :> seq<ReadRange>

    /// 点読みしたキーを記録する。
    member _.AddKey (keyspace: string) (key: byte array) =
        keys.Add(ConflictKeys.ofKey keyspace key) |> ignore

    /// 範囲読みしたkeyspaceを記録する。
    member _.AddScope(keyspace: string) = scopes.Add keyspace |> ignore

    /// 範囲読みした範囲を記録する。
    member _.AddRange(range: ReadRange) = ranges.Add range
