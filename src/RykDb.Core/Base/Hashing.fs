// ===========================================================================
// Hashing — FNV-1a 64bit・splitmix64・CRC32C。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

module internal Hashing =
    /// FNV-1aのoffset basis。
    [<Literal>]
    let private FnvOffsetBasis = 14695981039346656037UL

    /// FNV-1aのprime。
    [<Literal>]
    let private FnvPrime = 1099511628211UL

    /// 初期値と最終反転（CRC32Cの標準パラメータ）。
    [<Literal>]
    let private CrcInitial = 0xFFFFFFFFu

    /// 最終XOR値（CRC32Cの標準パラメータ）。
    [<Literal>]
    let private CrcFinalXor = 0xFFFFFFFFu

    /// splitmix64の第1シフト。
    [<Literal>]
    let private MixShift1 = 30

    /// splitmix64の第1乗数。
    [<Literal>]
    let private MixMultiplier1 = 0xBF58476D1CE4E5B9UL

    /// splitmix64の第2シフト。
    [<Literal>]
    let private MixShift2 = 27

    /// splitmix64の第2乗数。
    [<Literal>]
    let private MixMultiplier2 = 0x94D049BB133111EBUL

    /// splitmix64の最終シフト。
    [<Literal>]
    let private MixShift3 = 31

    /// バイト列の64bitハッシュ（FNV-1a）。
    /// Bloom filterのビット位置を決めるのに使う。
    /// キー自体とは独立に、値の並びには影響しない。
    let hashBytes (bs: byte array) =
        Array.fold (fun h b -> (h ^^^ uint64 b) * FnvPrime) FnvOffsetBasis bs

    /// 8バイトのリトルエンディアン固定値のFNV-1aハッシュ。
    /// `hashBytes (BitConverter.GetBytes v)` 相当を配列を作らずに計算する。
    [<TailCall>]
    let rec private hashUInt64LELoop (i: int) (h: uint64) (v: uint64) =
        if i >= 8 then
            h
        else
            let b = v >>> 8 * i &&& 0xFFUL
            hashUInt64LELoop (i + 1) ((h ^^^ b) * FnvPrime) v

    /// 8バイトのリトルエンディアン固定値のFNV-1aハッシュ。
    let hashUInt64LE (v: uint64) = hashUInt64LELoop 0 FnvOffsetBasis v

    // ---- CRC32C（Castagnoli）----
    // 生成多項式の反射表現は0x82F63B78。
    // WALのフレーム、MANIFESTのレコード、SSTableのブロック / メタデータ / Footerの破損検出に使う
    // （FNV-1aは分布用途のhashBytesにのみ残す）。
    // slicing-by-8で1回に8バイト進める。

    /// CRC32Cの1ステップ（生成多項式の反射表現）。
    [<TailCall>]
    let rec private crcStep (n: int) (c: uint32) =
        if n = 0 then
            c
        elif c &&& 1u <> 0u then
            crcStep (n - 1) ((c >>> 1) ^^^ 0x82F63B78u)
        else
            crcStep (n - 1) (c >>> 1)

    /// CRC32Cの基本テーブル。
    let private crcTable0 = Array.init 256 (fun i -> crcStep 8 (uint32 i))

    /// slicing-by-8用の次のテーブルを計算する。
    let private crcTableNext (prev: uint32 array) =
        Array.init 256 (fun i -> (prev.[i] >>> 8) ^^^ crcTable0.[int (prev.[i] &&& 0xFFu)])

    /// slicing-by-8用のテーブルを組み立てる。
    [<TailCall>]
    let rec private crcTablesBuild (n: int) =
        function
        | prev :: _ as acc when n > 0 -> crcTablesBuild (n - 1) (crcTableNext prev :: acc)
        | acc -> acc |> List.rev |> Array.ofList

    /// slicing-by-8用の8テーブル。`Tables.[k].[i]` はkバイト後ろの寄与。
    let private crcTables = crcTablesBuild 7 [ crcTable0 ]

    /// CRCを範囲の終端まで進める本体。
    [<TailCall>]
    let rec private crcUpdateLoop (i: int) (finish: int) (data: byte array) (crc: uint32) =
        if i + 8 <= finish then
            let v =
                System.Buffers.Binary.BinaryPrimitives.ReadUInt64LittleEndian(System.ReadOnlySpan<byte>(data, i, 8))
                ^^^ uint64 crc

            crcTables.[7].[int (v &&& 0xFFUL)]
            ^^^ crcTables.[6].[int (v >>> 8 &&& 0xFFUL)]
            ^^^ crcTables.[5].[int (v >>> 16 &&& 0xFFUL)]
            ^^^ crcTables.[4].[int (v >>> 24 &&& 0xFFUL)]
            ^^^ crcTables.[3].[int (v >>> 32 &&& 0xFFUL)]
            ^^^ crcTables.[2].[int (v >>> 40 &&& 0xFFUL)]
            ^^^ crcTables.[1].[int (v >>> 48 &&& 0xFFUL)]
            ^^^ crcTables.[0].[int (v >>> 56 &&& 0xFFUL)]
            |> crcUpdateLoop (i + 8) finish data
        elif i < finish then
            crcUpdateLoop (i + 1) finish data (crcTables.[0].[int (crc ^^^ uint32 data.[i] &&& 0xFFu)] ^^^ (crc >>> 8))
        else
            crc

    /// 範囲 [offset, offset + length) を1つの連続入力としてCRCを進める。
    /// チャンクをまたぐ場合は前のチャンクの戻り値をそのまま渡す。
    let private crcUpdate (offset: int) (length: int) = crcUpdateLoop offset (offset + length)

    /// バイト列の32bitチェックサム（CRC32C / Castagnoli）。
    let checksum (data: byte array) =
        CrcFinalXor ^^^ crcUpdate 0 data.Length data CrcInitial

    /// 範囲指定の32bitチェックサム（CRC32C）。
    /// SSTableのブロック末尾チェックサムを、コピーを作らずに計算する。
    let checksumRange (data: byte array) (offset: int) (length: int) =
        CrcFinalXor ^^^ crcUpdate offset length data CrcInitial

    /// チャンク列を順に畳む本体。
    [<TailCall>]
    let rec private checksumChunksLoop (i: int) (chunks: byte array array) (crc: uint32) =
        if i >= chunks.Length then
            crc
        else
            crcUpdate 0 chunks.[i].Length chunks.[i] crc
            |> checksumChunksLoop (i + 1) chunks

    /// 複数のチャンクを連結したものの32bitチェックサム（CRC32C）。
    /// SSTableのメタデータ（meta / Bloom / index）をコピーせずに検証する。
    let checksumChunks (chunks: byte array array) =
        CrcFinalXor ^^^ checksumChunksLoop 0 chunks CrcInitial

    /// ハッシュ値を攪拌する（splitmix64相当）。
    /// FNV-1aは下位ビットに偏りがちで、Bloom filterのビット分布が悪くなるため。
    let mix (x: uint64) =
        let h1 = (x ^^^ (x >>> MixShift1)) * MixMultiplier1
        let h2 = (h1 ^^^ (h1 >>> MixShift2)) * MixMultiplier2
        h2 ^^^ (h2 >>> MixShift3)
