// ===========================================================================
// BlockCache.fs — ブロックキャッシュの境界
// ===========================================================================

module RykDb.BlockCacheTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``BlockCache: 別パスの同じオフセットを混同しない`` () =
    let cache = BlockCache(1024L)
    let a = [| 1uy; 2uy |]
    let b = [| 3uy; 4uy |]
    cache.Add("/a.sst", 0, a)
    cache.Add("/b.sst", 0, b)
    Assert.True(cache.Contains("/a.sst", 0))
    Assert.True(cache.Contains("/b.sst", 0))

    match cache.TryGet("/a.sst", 0) with
    | Some data -> Assert.Equal<byte array>(a, data)
    | None -> Assert.Fail "a.sstのブロックがキャッシュにありません"

    match cache.TryGet("/b.sst", 0) with
    | Some data -> Assert.Equal<byte array>(b, data)
    | None -> Assert.Fail "b.sstのブロックがキャッシュにありません"

[<Fact>]
let ``BlockCache: 上限を超えたら古いブロックを追い出す`` () =
    let cache = BlockCache(32L)
    let path = "/evict.sst"
    // オフセット0・16・32は同じシャードに属する（下位4ビットが同じ）。
    cache.Add(path, 0, [| 1uy |])
    cache.Add(path, 16, [| 2uy |])
    Assert.Equal(2L, cache.Bytes)
    cache.Add(path, 32, [| 3uy |])
    Assert.Equal(1L, cache.Evictions)
    Assert.Equal(2L, cache.Bytes)
    Assert.False(cache.Contains(path, 0), "最も古いブロックが追い出されていません")
    Assert.True(cache.Contains(path, 16))
    Assert.True(cache.Contains(path, 32))
    Assert.True(cache.TryGet(path, 0).IsNone)
    Assert.Equal(1L, cache.Misses)

    match cache.TryGet(path, 16) with
    | Some data -> Assert.Equal<byte array>([| 2uy |], data)
    | None -> Assert.Fail "残っているブロックを読めません"

    Assert.Equal(1L, cache.Hits)

[<Fact>]
let ``BlockCache: 容量0では何も保持しない`` () =
    let cache = BlockCache(0L)
    Assert.Equal(0L, cache.CapacityBytes)
    cache.Add("/a.sst", 0, [| 1uy |])
    Assert.False(cache.Contains("/a.sst", 0))
    Assert.Equal(0L, cache.Bytes)
    Assert.Equal(0L, cache.Evictions)
    Assert.True(cache.TryGet("/a.sst", 0).IsNone)
    Assert.Equal(1L, cache.Misses)
    cache.InvalidatePath "/a.sst"

[<Fact>]
let ``BlockCache: InvalidatePathは指定したパスだけを消す`` () =
    let cache = BlockCache(1024L)
    cache.Add("/a.sst", 0, [| 1uy |])
    cache.Add("/a.sst", 1, [| 2uy |])
    cache.Add("/b.sst", 0, [| 3uy |])
    // 同じキーの再追加は上書きせず、バイト数も増やさない。
    let before = cache.Bytes
    cache.Add("/b.sst", 0, [| 9uy |])
    Assert.Equal(before, cache.Bytes)

    match cache.TryGet("/b.sst", 0) with
    | Some data -> Assert.Equal<byte array>([| 3uy |], data)
    | None -> Assert.Fail "b.sstのブロックがありません"

    cache.InvalidatePath "/a.sst"
    Assert.False(cache.Contains("/a.sst", 0))
    Assert.False(cache.Contains("/a.sst", 1))
    Assert.True(cache.Contains("/b.sst", 0))
    Assert.Equal(1L, cache.Bytes)

[<Fact>]
let ``BlockCache: シャード容量を超えるブロックは追加しない`` () =
    let cache = BlockCache(32L)
    // 16シャードなのでシャード容量は2バイト。
    cache.Add("/big.sst", 0, [| 1uy; 2uy; 3uy |])
    Assert.False(cache.Contains("/big.sst", 0))
    Assert.Equal(0L, cache.Bytes)
    Assert.Equal(0L, cache.Evictions)
