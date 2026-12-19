// ===========================================================================
// BloomFilter — SSTableのBloom filter（偽陽性のみ許す判定）。
// 依存: Cursor / DbError / Hashing / Reader / Writer
// ===========================================================================

namespace RykDb.Core

/// SSTableのBloom filter。
/// 「そのSSTableにキーが存在し得るか」をO(1) で判定し、存在しなければファイルI/Oを省く。
/// false positiveは許すがfalse negativeは許さない。
/// 構築後は不変で、複数の読み取りで共有できる。
[<Struct>]
type internal BloomFilter =
    {
        /// ビット配列（1ビット = 1ビット。長さはBitCount / 8）
        Bits: byte array
        /// ビット数（Bits.Length * 8）
        BitCount: int
        /// ハッシュ関数個数
        HashCount: int
        /// 追加された要素数（メタデータとしても保持する）
        Count: int
    }

module internal BloomFilter =
    /// 既定の誤検出率（偽陽性は性能だけに影響する）。
    [<Literal>]
    let DefaultFalsePositiveRate = 0.01

    /// Bloom filterの最小ビット数。
    [<Literal>]
    let private MinBits = 8

    /// 誤検出率の上限（これ以上緩くしない）。
    [<Literal>]
    let private MaxFalsePositiveRate = 0.99

    /// 誤検出率の下限（これより厳しくしない）。
    [<Literal>]
    let private MinFalsePositiveRate = 1e-9

    /// 自然対数2（ビット数・ハッシュ数の式で使う）。
    let private ln2 = log 2.0

    /// double hashingの起点とステップ。
    /// 起点はハッシュ上位32bit、ステップは下位32bitを1..2^32-1に正規化した奇数。
    /// <remarks>
    /// 読み取り側と構築側で `% n` と偶数 +1の順序が違っても、ビット数が必ず8の倍数（= 偶数）なので同値になる。
    /// 2つに分けると片方の変更でfalse negativeが出るため1つに畳んでいる。
    /// </remarks>
    let private firstAndStep (bitCount: int) (hash: uint64) =
        let n = uint64 bitCount
        let h1 = (hash >>> 32) % n
        let raw = hash % 4294967295UL + 1UL
        let step = if raw % 2UL = 0UL then (raw + 1UL) % n else raw % n
        h1, step

    /// 期待要素数と誤検出率から必要なビット数を求める（8ビット単位に丸める）。
    let private bitsFor (expectedCount: int) (falsePositiveRate: float) =
        if expectedCount <= 0 then
            MinBits
        else
            let rate =
                if System.Double.IsNaN falsePositiveRate then
                    DefaultFalsePositiveRate
                else
                    min MaxFalsePositiveRate (max MinFalsePositiveRate falsePositiveRate)

            let m = -float expectedCount * log rate / (ln2 * ln2)
            let words = min (ceil (m / 8.0)) (float (System.Int32.MaxValue / 8))
            max MinBits (int words * 8)

    /// ビット数と期待要素数からハッシュ関数数を求める。
    let private hashesFor (expectedCount: int) (bitCount: int) =
        if expectedCount <= 0 then
            1
        else
            max 1 (int (ceil (float bitCount / float expectedCount) * ln2))

    /// i番目のハッシュ位置。
    let private positionAt (bitCount: int) (h1: uint64) (step: uint64) (i: int32) =
        int ((h1 + uint64 i * step) % uint64 bitCount)

    /// 全ハッシュ位置のビットが立っているかを順に検査する。
    [<TailCall>]
    let rec private check (h1: uint64) (step: uint64) (i: int) (filter: BloomFilter) =
        if i >= filter.HashCount then
            true
        else
            let pos = positionAt filter.BitCount h1 step i

            if filter.Bits.[pos / 8] &&& (1uy <<< pos % 8) <> 0uy then
                check h1 step (i + 1) filter
            else
                false

    /// キーが含まれ得るならtrue（false positiveを許す）。
    /// 位置の配列を作らない（ポイント検索ごとの割り当てを避ける）。
    let mightContain (filter: BloomFilter) (keyHash: uint64) =
        let h1, step = firstAndStep filter.BitCount keyHash
        check h1 step 0 filter

    /// 逐次追加できるBloom filterビルダ。
    /// 期待要素数と誤検出率からビット数・ハッシュ数を決め、`Add` でキーを足して `Build` で確定する。
    /// 件数が期待値を大きく超えると誤検出率が悪化するが、
    /// false negativeは出ないので正しさには影響しない（遅くなるだけ）。
    [<Sealed>]
    type BloomBuilder(expectedCount: int, falsePositiveRate: float) =
        let bitCount = bitsFor expectedCount falsePositiveRate
        let hashCount = hashesFor expectedCount bitCount
        let bits = Array.zeroCreate<byte>(bitCount / 8)
        let mutable hashes = 0

        /// キーを1つ追加する（`mightContain` に渡すハッシュと同じ導出）。
        member _.Add(key: byte array) =
            let hash = key |> Hashing.hashBytes |> Hashing.mix
            let h1, step = firstAndStep bitCount hash

            for i in 0 .. hashCount - 1 do
                let pos = positionAt bitCount h1 step i
                bits.[pos / 8] <- bits.[pos / 8] ||| (1uy <<< pos % 8)

            hashes <- hashes + 1

        /// 確定したfilter。
        member _.Build() =
            {
                Bits = bits
                BitCount = bitCount
                HashCount = hashCount
                Count = hashes
            }

    /// 直列化のバージョン（1ビット = 1ビット）。
    [<Literal>]
    let private Version = 2uy

    /// filterをバイト列にする。
    let serialize (filter: BloomFilter) =
        Writer.build
            [
                Writer.writeByte Version
                byte filter.HashCount |> Writer.writeByte
                uint64 filter.Count |> Writer.varint
                uint64 filter.BitCount |> Writer.varint
                Writer.writeBytes filter.Bits
            ]

    /// バイト列からfilterを復元する。
    /// 壊れた入力は `CorruptionError`。
    let deserialize (data: byte array) =
        result {
            let c = Cursor.create data
            let! version, c = Reader.readByte c

            if version <> Version then
                return! sprintf "BloomFilter: 未対応のバージョン %d" version |> DbError.corruption |> err

            let! hashCount, c = Reader.readByte c
            let! count, c = Reader.readVarint c
            let! bitCount, c = Reader.readVarint c

            if bitCount = 0UL || bitCount > uint64 System.Int32.MaxValue then
                return! DbError.corruption "BloomFilter: ビット数が異常です" |> err

            if bitCount % 8UL <> 0UL then
                return! DbError.corruption "BloomFilter: ビット数が8の倍数ではありません" |> err

            if hashCount = 0uy then
                return! DbError.corruption "BloomFilter: ハッシュ数が0です" |> err

            if count > uint64 System.Int32.MaxValue then
                return! DbError.corruption "BloomFilter: 要素数が大きすぎます" |> err

            let! bits, c = Reader.readBytes (int (bitCount / 8UL)) c

            if not (Cursor.atEnd c) then
                return! DbError.corruption "BloomFilter: 末尾に余分なデータがあります" |> err

            return
                {
                    Bits = bits
                    BitCount = int bitCount
                    HashCount = int hashCount
                    Count = int count
                }
        }
