// ===========================================================================
// CatalogStatsCodec — カタログ統計の符号化と復号。
// 依存: Cursor / DbError / Reader / Writer
// ===========================================================================

namespace RykDb.Core

module internal CatalogStatsCodec =
    /// 統計形式の基底バージョン。
    [<Literal>]
    let private StatsBaseVersion = 1uy

    /// 統計の解析時刻フィールドを持つ最小バージョン。
    [<Literal>]
    let private StatsAnalyzedAtVersion = 2uy

    /// 統計の変更行数フィールドを持つ最小バージョン。
    [<Literal>]
    let private StatsChangesVersion = 3uy

    /// 統計の行幅フィールドを持つ最小バージョン。
    [<Literal>]
    let private StatsRowBytesVersion = 4uy

    /// MCVフィールドを持つ最小バージョン。
    [<Literal>]
    let private StatsMcvVersion = 5uy

    /// 標本行数・主キーprefix NDVを持つ最小バージョン。
    [<Literal>]
    let private StatsSampleVersion = 6uy

    /// 列ペアNDVを持つ最小バージョン。
    [<Literal>]
    let private StatsColumnPairsVersion = 7uy

    /// テキスト標本を持つ最小バージョン。
    [<Literal>]
    let private StatsTextSamplesVersion = 8uy

    /// 標本行数・主キーprefix NDV・列ペアNDV・テキスト標本を持つ最新バージョン。
    [<Literal>]
    let private StatsFormatVersion = 8uy

    /// 統計用のfloatを書く。
    let private writeFloat (v: float) =
        Writer.int64LE (System.BitConverter.DoubleToInt64Bits v)

    /// 省略可能floatを書く。
    let private writeFloatOption (v: float option) (w: Writer) =
        match v with
        | None -> Writer.bool false w
        | Some x -> Writer.bool true w |> writeFloat x

    /// 統計の列1件（名前・NDV）を書く。
    let private encodeColumnStat (c: ColumnStats) (w: Writer) =
        w |> Writer.str c.Name |> Writer.int64LE c.NDV

    /// 統計の列（名前・NDV）を書く。
    let private encodeColumnBase (columns: ColumnStats list) (w: Writer) =
        columns |> List.fold (fun w c -> encodeColumnStat c w) w

    /// 統計の索引定義1件（名前・列）を書く。
    let private encodeIndexDef (i: IndexStats) (w: Writer) =
        let w = w |> Writer.str i.Name |> Writer.varint (uint64 i.Columns.Length)
        i.Columns |> List.fold (fun w c -> Writer.str c w) w

    /// 統計の索引定義（名前・列）を書く。
    let private encodeIndexDefs (indexes: IndexStats list) (w: Writer) =
        indexes |> List.fold (fun w i -> encodeIndexDef i w) w

    /// 列統計の拡張（NULL数・最小・最大・ヒストグラム）を書く。
    let private encodeColumnExtra (c: ColumnStats) (w: Writer) =
        let w =
            w
            |> Writer.int64LE c.Nulls
            |> writeFloatOption c.Min
            |> writeFloatOption c.Max
            |> Writer.varint (uint64 c.Histogram.Length)

        c.Histogram |> List.fold (fun w v -> writeFloat v w) w

    /// 統計の列拡張（NULL数・最小・最大・ヒストグラム）を書く。
    let private encodeColumnExtras (columns: ColumnStats list) (w: Writer) =
        columns |> List.fold (fun w c -> encodeColumnExtra c w) w

    /// 統計の索引1件のprefix NDVを書く。
    let private encodeIndexPrefix (i: IndexStats) (w: Writer) =
        let w = Writer.varint (uint64 i.PrefixNDV.Length) w
        i.PrefixNDV |> List.fold (fun w n -> Writer.int64LE n w) w

    /// 統計の索引prefix NDVを書く。
    let private encodeIndexPrefixNdv (indexes: IndexStats list) (w: Writer) =
        indexes |> List.fold (fun w i -> encodeIndexPrefix i w) w

    /// 解析時刻を書く（0は記録なし）。
    let private encodeAnalyzedAt (analyzedAt: System.DateTimeOffset option) (w: Writer) =
        match analyzedAt with
        | None -> Writer.int64LE 0L w
        | Some t -> Writer.int64LE t.UtcTicks w

    /// 統計の末尾（解析時刻・変更数・行幅）を書く。
    let private encodeStatsTail (s: TableStats) (w: Writer) =
        w
        |> encodeAnalyzedAt s.AnalyzedAt
        |> Writer.int64LE s.Changes
        |> writeFloat s.RowBytes

    /// 頻出値1件（SQLリテラル表記と行数）を書く。
    let private encodeMcvItem (value: string) (count: int64) (w: Writer) =
        w |> Writer.str value |> Writer.int64LE count

    /// 統計のMCV（値と行数）を書く。
    let private encodeMcv (columns: ColumnStats list) (w: Writer) =
        columns
        |> List.fold
            (fun w c ->
                let w = Writer.varint (uint64 c.Mcv.Length) w
                c.Mcv |> List.fold (fun w (value, count) -> encodeMcvItem value count w) w)
            w

    /// テーブル統計をバイト列にする。
    let encodeStats (s: TableStats) =
        Writer.Empty
        |> Writer.int64LE s.RowCount
        |> Writer.varint (uint64 s.Columns.Length)
        |> encodeColumnBase s.Columns
        |> Writer.varint (uint64 s.Indexes.Length)
        |> encodeIndexDefs s.Indexes
        |> Writer.writeByte StatsFormatVersion
        |> encodeColumnExtras s.Columns
        |> encodeIndexPrefixNdv s.Indexes
        |> encodeStatsTail s
        |> encodeMcv s.Columns
        |> Writer.int64LE s.SampleRows
        |> Writer.varint (uint64 s.PrimaryKeyPrefixNDV.Length)
        |> fun w -> s.PrimaryKeyPrefixNDV |> List.fold (fun w ndv -> Writer.int64LE ndv w) w
        |> Writer.varint (uint64 s.ColumnPairs.Length)
        |> fun w ->
            s.ColumnPairs
            |> List.fold (fun w pair -> w |> Writer.str pair.Left |> Writer.str pair.Right |> Writer.int64LE pair.NDV) w
        |> Writer.varint (uint64 s.TextSamples.Length)
        |> fun w ->
            s.TextSamples
            |> List.fold
                (fun w (name, values) ->
                    let w = Writer.str name w
                    let w = Writer.varint (uint64 values.Length) w
                    values |> List.fold (fun w v -> Writer.str v w) w)
                w
        |> Writer.toArray

    /// 列統計を読む。
    let private readColumnStat (c: Cursor) =
        result {
            let! name, c1 = Reader.readStr c
            let! ndv, c2 = Reader.readInt64LE c1
            return (name, ndv), c2
        }

    /// 索引統計を読む。
    let private readIndexStat (c: Cursor) =
        result {
            let! name, c1 = Reader.readStr c
            let! count, c2 = Reader.readVarint c1
            let! columns, c3 = Reader.readItems Reader.readStr count c2
            return (name, columns), c3
        }

    /// 省略可能なfloatを読む。
    let private readFloatOption (c: Cursor) =
        result {
            let! has, c1 = Reader.readBool c

            if not has then
                return None, c1
            else
                let! bits, c2 = Reader.readInt64LE c1
                return Some(System.BitConverter.Int64BitsToDouble bits), c2
        }

    /// 等頻度ヒストグラムの境界を読む。
    let private readHistogram (c: Cursor) =
        result {
            let! count, c1 = Reader.readVarint c
            let! bits, c2 = Reader.readItems Reader.readInt64LE count c1
            return bits |> List.map System.BitConverter.Int64BitsToDouble, c2
        }

    /// 列統計の末尾拡張（MCV・ヒストグラムなど）を読む。
    let private readColumnExtras (c: Cursor) =
        result {
            let! nulls, c1 = Reader.readInt64LE c
            let! minValue, c2 = readFloatOption c1
            let! maxValue, c3 = readFloatOption c2
            let! histogram, c4 = readHistogram c3
            return (nulls, minValue, maxValue, histogram), c4
        }

    /// 索引統計の末尾拡張を読む。
    let private readIndexExtras (c: Cursor) =
        result {
            let! count, c1 = Reader.readVarint c
            let! ndvs, c2 = Reader.readItems Reader.readInt64LE count c1
            return ndvs, c2
        }

    /// 頻出値1件（SQLリテラル表記と行数）を読む。
    let private readMcvItem (c: Cursor) =
        result {
            let! value, c1 = Reader.readStr c
            let! rows, c2 = Reader.readInt64LE c1
            return (value, rows), c2
        }

    /// 頻出値の並び（SQLリテラルの表記と行数）。
    let private readMcv (c: Cursor) =
        result {
            let! count, c1 = Reader.readVarint c
            let! items, c2 = Reader.readItems readMcvItem count c1
            return items, c2
        }

    /// 統計の索引定義（名前・列）を読む（旧形式で末尾なら空）。
    let private decodeIndexDefs (c: Cursor) =
        if Cursor.atEnd c then
            ret ([], c)
        else
            Reader.readVarint c
            >>= fun (count, c1) -> Reader.readItems readIndexStat count c1

    /// 列NDVの組から空の列統計1件を作る。
    let private emptyColumnStat (name: string, ndv: int64) =
        {
            Name = name
            NDV = ndv
            Nulls = 0L
            Min = None
            Max = None
            Histogram = []
            Mcv = []
        }

    /// 列NDVの組から空の列統計を作る。
    let private emptyColumnStats (cols: (string * int64) list) = cols |> List.map emptyColumnStat

    /// 索引定義から空の索引統計1件を作る。
    let private emptyIndexStat (name: string, columns: string list) =
        {
            Name = name
            Columns = columns
            PrefixNDV = []
        }

    /// 索引定義から空の索引統計を作る。
    let private emptyIndexStats (indexDefs: (string * string list) list) = indexDefs |> List.map emptyIndexStat

    /// 復号した先頭部分から基本統計を組み立てる。
    let private baseStatsOf
        (table: string)
        (rowCount: int64)
        (cols: (string * int64) list)
        (indexDefs: (string * string list) list)
        =
        {
            Table = table
            RowCount = rowCount
            SampleRows = 0L
            PrimaryKeyPrefixNDV = []
            Columns = emptyColumnStats cols
            Indexes = emptyIndexStats indexDefs
            ColumnPairs = []
            TextSamples = []
            AnalyzedAt = None
            Changes = 0L
            RowBytes = 0.0
        }

    /// 統計の先頭部分（行数・列NDV・索引名）を復号する。
    let private decodeStatsBase (table: string) (bytes: byte array) =
        result {
            let! rowCount, cur1 = Cursor.create bytes |> Reader.readInt64LE
            let! colCount, cur2 = Reader.readVarint cur1
            let! cols, cur3 = Reader.readItems readColumnStat colCount cur2
            let! indexDefs, afterIndexes = decodeIndexDefs cur3
            return baseStatsOf table rowCount cols indexDefs, afterIndexes
        }

    /// 統計の拡張タグとして既知か。
    let private isKnownStatsTag tag =
        tag >= StatsBaseVersion && tag <= StatsFormatVersion

    /// 解析時刻（tag >= 2）。0は「記録なし」。
    let private readAnalyzedAt (cur: Cursor) =
        Reader.readInt64LE cur
        |> Result.map (fun (ticks, c) ->
            (if ticks > 0L then
                 Some(System.DateTimeOffset(ticks, System.TimeSpan.Zero))
             else
                 None),
            c)

    /// 解析時刻（tag >= 2）。
    let private readAnalyzedAtField (tag: byte) (cur: Cursor) =
        if tag < StatsAnalyzedAtVersion then
            ret (None, cur)
        else
            readAnalyzedAt cur

    /// 変更行数（tag >= 3）。
    let private readChangesField (tag: byte) (cur: Cursor) =
        if tag < StatsChangesVersion then
            ret (0L, cur)
        else
            Reader.readInt64LE cur

    /// 行幅（tag >= 4）。
    let private readRowBytes (cur: Cursor) =
        Reader.readInt64LE cur
        |> Result.map (fun (bits, c) -> System.BitConverter.Int64BitsToDouble bits, c)

    /// 行幅（tag >= 4）。
    let private readRowBytesField (tag: byte) (cur: Cursor) =
        if tag < StatsRowBytesVersion then
            ret (0.0, cur)
        else
            readRowBytes cur

    /// 列ごとのMCV（tag >= 5）。
    let private readMcvColumns (columnCount: int) (cur: Cursor) =
        Reader.readItems readMcv (uint64 columnCount) cur

    /// 列ごとのMCV（tag >= 5）。
    let private readMcvField (tag: byte) (columnCount: int) (cur: Cursor) =
        if tag < StatsMcvVersion then
            ret (List.init columnCount (fun _ -> []), cur)
        else
            readMcvColumns columnCount cur

    /// 標本行数（tag >= 6）。
    let private readSampleRowsField (tag: byte) (cur: Cursor) =
        if tag >= StatsSampleVersion then
            Reader.readInt64LE cur
        else
            ret (0L, cur)

    /// 主キーprefix NDV（tag >= 6）。
    let private readPrimaryKeyPrefixNdvField (tag: byte) (cur: Cursor) =
        if tag >= StatsSampleVersion then
            Reader.readVarint cur
            >>= fun (count, c1) -> Reader.readItems Reader.readInt64LE count c1
        else
            ret ([], cur)

    /// 列ペアNDV1件（左列・右列・組の数）。
    let private readColumnPair (cur: Cursor) =
        result {
            let! left, c1 = Reader.readStr cur
            let! right, c2 = Reader.readStr c1
            let! ndv, c3 = Reader.readInt64LE c2

            return
                {
                    Left = left
                    Right = right
                    NDV = ndv
                },
                c3
        }

    /// 列ペアNDV（tag >= 7）。
    let private readColumnPairsField (tag: byte) (cur: Cursor) =
        if tag >= StatsColumnPairsVersion then
            Reader.readVarint cur
            >>= fun (count, c1) -> Reader.readItems readColumnPair count c1
        else
            ret ([], cur)

    /// 列のテキスト標本（列名と値の並び）を読む（タグ8）。
    let private readTextSamples (cur: Cursor) =
        result {
            let! name, c1 = Reader.readStr cur
            let! count, c2 = Reader.readVarint c1
            let! values, c3 = Reader.readItems Reader.readStr count c2
            return (name, values), c3
        }

    /// テキスト標本（tag >= 8）。
    let private readTextSamplesField (tag: byte) (cur: Cursor) =
        if tag >= StatsTextSamplesVersion then
            Reader.readVarint cur
            >>= fun (count, c1) -> Reader.readItems readTextSamples count c1
        else
            ret ([], cur)

    /// 統計の末尾フィールド（解析時刻・変更数・行幅・MCV・標本行数・主キーprefix NDV）を読み取る。
    let private readStatsTail (tag: byte) (columnCount: int) (cur: Cursor) =
        result {
            let! analyzedAt, cur = readAnalyzedAtField tag cur
            let! changes, cur = readChangesField tag cur
            let! rowBytes, cur = readRowBytesField tag cur
            let! mcvs, cur = readMcvField tag columnCount cur
            let! sampleRows, cur = readSampleRowsField tag cur
            let! primaryKeyPrefixNdv, cur = readPrimaryKeyPrefixNdvField tag cur
            let! columnPairs, cur = readColumnPairsField tag cur
            let! textSamples, cur = readTextSamplesField tag cur
            return (analyzedAt, changes, rowBytes, mcvs, sampleRows, primaryKeyPrefixNdv, columnPairs, textSamples), cur
        }

    /// 列統計へ拡張フィールドを畳み込む。
    let private applyColumnExtras
        (columns: ColumnStats list)
        (columnExtras: (int64 * float option * float option * float list) list)
        (mcvs: (string * int64) list list)
        =
        List.map3
            (fun c (nulls, minValue, maxValue, histogram) mcv ->
                { c with
                    Nulls = nulls
                    Min = minValue
                    Max = maxValue
                    Histogram = histogram
                    Mcv = mcv
                })
            columns
            columnExtras
            mcvs

    /// 索引統計へprefix NDVを畳み込む。
    let private applyIndexExtras (indexes: IndexStats list) (indexExtras: int64 list list) =
        List.map2 (fun i prefix -> { i with PrefixNDV = prefix }) indexes indexExtras

    /// 読み取った拡張フィールドを基本統計へ畳み込む。
    let private applyStatsExtras
        (baseStats: TableStats)
        (columnExtras: (int64 * float option * float option * float list) list)
        (indexExtras: int64 list list)
        (analyzedAt: System.DateTimeOffset option)
        (changes: int64)
        (rowBytes: float)
        (mcvs: (string * int64) list list)
        (sampleRows: int64)
        (primaryKeyPrefixNdv: int64 list)
        (columnPairs: ColumnPairStats list)
        (textSamples: (string * string list) list)
        =
        { baseStats with
            Columns = applyColumnExtras baseStats.Columns columnExtras mcvs
            Indexes = applyIndexExtras baseStats.Indexes indexExtras
            AnalyzedAt = analyzedAt
            Changes = changes
            RowBytes = rowBytes
            SampleRows = sampleRows
            PrimaryKeyPrefixNDV = primaryKeyPrefixNdv
            ColumnPairs = columnPairs
            TextSamples = textSamples
        }

    /// 統計の拡張タグが既知か検査する。
    let private checkStatsTag (tag: byte) =
        if isKnownStatsTag tag then
            ret ()
        else
            sprintf "統計の形式が不明です: %d" tag |> DbError.corruption |> err

    /// 統計の拡張フィールドを読み取る（タグ検査を含む）。
    let private readStatsExtras (baseStats: TableStats) (afterIndexes: Cursor) =
        result {
            let! tag, cur = Reader.readByte afterIndexes
            let! () = checkStatsTag tag

            let! columnExtras, cur =
                Reader.readItems readColumnExtras (uint64 baseStats.Columns.Length) cur

            let! indexExtras, cur =
                Reader.readItems readIndexExtras (uint64 baseStats.Indexes.Length) cur

            let! (analyzedAt, changes, rowBytes, mcvs, sampleRows, primaryKeyPrefixNdv, columnPairs, textSamples), cur =
                readStatsTail tag baseStats.Columns.Length cur

            return
                (columnExtras,
                 indexExtras,
                 analyzedAt,
                 changes,
                 rowBytes,
                 mcvs,
                 sampleRows,
                 primaryKeyPrefixNdv,
                 columnPairs,
                 textSamples),
                cur
        }

    /// カーソルが末尾にあることを検査する。
    let private ensureCursorEnd (cur: Cursor) =
        if Cursor.atEnd cur then
            ret ()
        else
            DbError.corruption "統計の末尾に余分なデータがあります" |> err

    /// 統計の末尾に付く拡張フィールドを復号し、基本統計へ畳み込む。
    let private decodeStatsExtras (baseStats: TableStats) (afterIndexes: Cursor) =
        if Cursor.atEnd afterIndexes then
            ret baseStats
        else
            result {
                let! extras, cur = readStatsExtras baseStats afterIndexes

                let (columnExtras,
                     indexExtras,
                     analyzedAt,
                     changes,
                     rowBytes,
                     mcvs,
                     sampleRows,
                     primaryKeyPrefixNdv,
                     columnPairs,
                     textSamples) =
                    extras

                let! () = ensureCursorEnd cur

                return
                    applyStatsExtras
                        baseStats
                        columnExtras
                        indexExtras
                        analyzedAt
                        changes
                        rowBytes
                        mcvs
                        sampleRows
                        primaryKeyPrefixNdv
                        columnPairs
                        textSamples
            }

    /// バイト列からテーブル統計を復元する。
    let decodeStats (table: string) (bytes: byte array) =
        result {
            let! baseStats, afterIndexes = decodeStatsBase table bytes
            return! decodeStatsExtras baseStats afterIndexes
        }
