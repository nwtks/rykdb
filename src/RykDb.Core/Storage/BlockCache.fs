// ===========================================================================
// BlockCache — SSTableブロックのキャッシュ。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// ブロックキャッシュのキー（SSTableのパスとブロックの開始オフセット）。
[<Struct>]
type internal BlockCacheKey = { Path: string; Offset: int }

/// キャッシュに保持する展開済みブロック。
/// 展開したバイト列は差し替えないので、チェックサムの検証結果を1回だけ持てば足りる。
type internal BlockCacheEntry(data: byte array) =
    /// 展開済み（圧縮を解いた）ブロックのバイト列。
    member _.Data = data
    /// チェックサムを検証済みか。
    member val Verified = false with get, set

/// ブロックキャッシュの1シャード（FIFOで近似LRU）。
type private BlockCacheShard(maxBytes: int64) =
    let gate = obj ()

    let entries =
        System.Collections.Generic.Dictionary<BlockCacheKey, BlockCacheEntry>()

    let order = System.Collections.Generic.Queue<BlockCacheKey * int64>()

    let mutable bytes = 0L
    let mutable hits = 0L
    let mutable misses = 0L
    let mutable evictions = 0L

    /// キャッシュが容量内に収まるまでFIFOで追い出す。
    /// 更新後のバイト数と追い出し回数を返す。
    [<TailCall>]
    let rec evictUntilFits
        (maxBytes: int64)
        (size: int64)
        (entries: System.Collections.Generic.Dictionary<BlockCacheKey, BlockCacheEntry>)
        (order: System.Collections.Generic.Queue<BlockCacheKey * int64>)
        (bytes: int64)
        (evictions: int64)
        =
        if bytes + size <= maxBytes || order.Count = 0 then
            bytes, evictions
        else
            let oldKey, oldSize = order.Dequeue()

            if entries.Remove oldKey then
                evictUntilFits maxBytes size entries order (bytes - oldSize) (evictions + 1L)
            else
                evictUntilFits maxBytes size entries order bytes evictions

    member _.Hits = lock gate (fun () -> hits)
    member _.Misses = lock gate (fun () -> misses)
    member _.Evictions = lock gate (fun () -> evictions)
    member _.Bytes = lock gate (fun () -> bytes)

    member _.Contains(key: BlockCacheKey) =
        lock gate (fun () -> entries.ContainsKey key)

    member _.TryGetEntry(key: BlockCacheKey) =
        lock gate (fun () ->
            match entries.TryGetValue key with
            | true, entry ->
                hits <- hits + 1L
                Some entry
            | _ ->
                misses <- misses + 1L
                None)

    member this.TryGet(key: BlockCacheKey) =
        this.TryGetEntry key |> Option.map (fun entry -> entry.Data)

    member _.AddEntry(key: BlockCacheKey, entry: BlockCacheEntry) =
        if maxBytes > 0L && entry.Data.Length > 0 && int64 entry.Data.Length <= maxBytes then
            lock gate (fun () ->
                match entries.TryGetValue key with
                | true, existing -> existing
                | _ ->
                    let size = int64 entry.Data.Length

                    let newBytes, newEvictions =
                        evictUntilFits maxBytes size entries order bytes evictions

                    bytes <- newBytes
                    evictions <- newEvictions
                    entries.[key] <- entry
                    order.Enqueue((key, size))
                    bytes <- bytes + size
                    entry)
        else
            entry

    member this.Add(key: BlockCacheKey, data: byte array) =
        this.AddEntry(key, BlockCacheEntry data) |> ignore

    member _.RemovePath(path: string) =
        lock gate (fun () ->
            let removed =
                entries.Keys
                |> Seq.filter (fun key -> key.Path = path)
                |> Seq.map entries.Remove
                |> Seq.contains true

            if removed then
                order.Clear()

                let total =
                    entries
                    |> Seq.sumBy (fun kv ->
                        let size = int64 kv.Value.Data.Length
                        order.Enqueue((kv.Key, size))
                        size)

                bytes <- total)

/// DBごとの有界ブロックキャッシュ。
/// 値は展開済み（圧縮を解いた）データブロックの生バイト列。
type internal BlockCache(maxBytes: int64) =
    let shardCount = 16
    let perShard = if maxBytes <= 0L then 0L else maxBytes / int64 shardCount
    let shards = Array.init shardCount (fun _ -> BlockCacheShard perShard)

    let shardOf (path: string) (offset: int) =
        let h = path.GetHashCode() * 397 ^^^ offset
        (h &&& System.Int32.MaxValue) % shardCount

    member _.CapacityBytes = maxBytes
    member _.Hits = shards |> Array.sumBy _.Hits
    member _.Misses = shards |> Array.sumBy _.Misses
    member _.Evictions = shards |> Array.sumBy _.Evictions
    member _.Bytes = shards |> Array.sumBy _.Bytes

    member _.TryGet(path: string, offset: int) =
        let key = { Path = path; Offset = offset }
        shards.[shardOf path offset].TryGet key

    member _.TryGetEntry(path: string, offset: int) =
        let key = { Path = path; Offset = offset }
        shards.[shardOf path offset].TryGetEntry key

    member _.Contains(path: string, offset: int) =
        let key = { Path = path; Offset = offset }
        shards.[shardOf path offset].Contains key

    member _.Add(path: string, offset: int, data: byte array) =
        if maxBytes > 0L then
            let key = { Path = path; Offset = offset }
            shards.[shardOf path offset].Add(key, data)

    /// ブロックをキャッシュへ入れる。
    /// 同じキーが既にあればそのエントリを返す（キャッシュ無効ならそのまま返す）。
    member _.AddEntry(path: string, offset: int, entry: BlockCacheEntry) =
        if maxBytes > 0L then
            let key = { Path = path; Offset = offset }
            shards.[shardOf path offset].AddEntry(key, entry)
        else
            entry

    /// 指定パスのキャッシュを捨てる（SSTableが同じ番号で上書きされたとき用）。
    member _.InvalidatePath(path: string) =
        if maxBytes > 0L then
            for shard in shards do
                shard.RemovePath path
