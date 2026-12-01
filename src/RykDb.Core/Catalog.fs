// ===========================================================================
// Catalog — スキーマ（テーブル・索引）の管理と永続化。
//
// 専用 keyspace __catalog__ に「1キー = 1定義」で構造化して保存する。
//   キー table:<name> -> テーブル定義
//   キー index:<name> -> 索引定義（属するテーブル名を含む）
// 既存の LSM（WAL / Compaction）をそのまま流用できる。
// カタログ内の名前比較は常に OrdinalIgnoreCase（SQL の識別子は大文字小文字を区別しない）。
// ===========================================================================

namespace RykDb.Core

/// 外部キーの定義（永続化の対象）。
/// 子テーブルが持つ（親の側は持たない）。
type internal ForeignKeyDefinition =
    {
        /// 子テーブル側の列名（宣言順）
        Columns: string list
        ParentTable: string
        /// 親テーブル側の列名（親の主キーと同順。作成時に解決済み）
        ParentColumns: string list
    }

/// テーブルの定義（永続化の対象）。
type internal TableDefinition =
    {
        Name: string
        Columns: ColumnDefinition list
        /// 主キーになる列名（位置ではなく名前を保持する。DDL 変更に強い）
        PrimaryKeyColumns: string list
        /// このテーブルが参照している外部キー
        ForeignKeys: ForeignKeyDefinition list
        /// 物理 keyspace 名の上書き（RENAME 後も行の置き場所を変えない）。
        /// None は論理名から導出する（`t:<Name>`）。
        StorageName: string option
    }

/// 索引の定義（永続化の対象）。
type internal IndexDefinition =
    {
        IndexName: string
        TableName: string
        Columns: string list
        Unique: bool
        /// 物理 keyspace 名の上書き（RENAME 後も索引エントリを同じ場所に残す）。
        /// None は論理名から導出する（`i:<IndexName>`）。
        StorageName: string option
    }

/// 列の統計。
type internal ColumnStats =
    {
        Name: string
        /// NULL を除いた異なり値数。
        NDV: int64
        Nulls: int64
        /// 数値型の最小値・最大値（数値以外は None）。
        Min: float option
        Max: float option
        /// 数値型の等頻度ヒストグラムの境界（昇順。空なら未収集）。
        Histogram: float list
        /// 頻出値（SQL リテラルの表記）と行数。多い順に先頭のみ。
        /// 等値の選択性はこの値を優先する（空なら NDV だけ）。
        Mcv: (string * int64) list
    }

/// 索引の統計。
type internal IndexStats =
    {
        Name: string
        Columns: string list
        /// 先頭 k 列の異なる組の数（k = 1..Columns.Length）。
        PrefixNDV: int64 list
    }

/// `ANALYZE` が収集するテーブル統計。
/// <remarks>
/// 統計は手動で更新する。INSERT / UPDATE / DELETE では自動更新しない。
/// 代わりに、コミットした DML が触った行数を `Changes` に積み、
/// `EXPLAIN` が「推定が古い」ことを示せるようにする（`ANALYZE` で 0 に戻る）。
/// </remarks>
type internal TableStats =
    {
        Table: string
        RowCount: int64
        Columns: ColumnStats list
        Indexes: IndexStats list
        /// 統計を収集した時刻（UTC）。
        AnalyzedAt: System.DateTimeOffset option
        /// この統計を取った後にコミットされた DML の行数（0 なら新鮮）。
        Changes: int64
        /// 1行の管理メモリ概算の平均（0 なら未計測）。
        RowBytes: float
    }

/// カタログ全体のスナップショット。
type internal Catalog =
    {
        Tables: TableDefinition list
        Indexes: IndexDefinition list
        Stats: TableStats list
    }

module internal Catalog =
    /// 空のカタログ。
    let Empty =
        {
            Tables = []
            Indexes = []
            Stats = []
        }

    /// SQL の識別子は大文字小文字を区別しない（OrdinalIgnoreCase）。
    let eqName (a: string) (b: string) = SqlName.equal a b

    /// テーブルを探す。無ければ None。
    let findTable (name: string) (c: Catalog) =
        c.Tables |> List.tryFind (fun t -> eqName t.Name name)

    /// 索引を探す。無ければ None。
    let findIndex (name: string) (c: Catalog) =
        c.Indexes |> List.tryFind (fun i -> eqName i.IndexName name)

    /// あるテーブルが持つ索引を全部。
    let indexesOf (table: string) (c: Catalog) =
        c.Indexes |> List.filter (fun i -> eqName i.TableName table)

    /// テーブルの物理 keyspace 名。
    let tableStorage (t: TableDefinition) =
        defaultArg t.StorageName (Keyspace.table t.Name)

    /// 索引の物理 keyspace 名。
    let indexStorage (i: IndexDefinition) =
        defaultArg i.StorageName (Keyspace.index i.IndexName)

    /// 同名（大文字小文字を無視）の要素を除いてから末尾へ足す、共通の upsert。
    /// addTable / addIndex / addStats は名前の取り出し方だけが違う。
    let private upsert (nameOf: 'a -> string) (item: 'a) (items: 'a list) =
        items
        |> List.filter (fun x -> not (eqName (nameOf x) (nameOf item)))
        |> fun xs -> xs @ [ item ]

    /// テーブルの統計を探す。無ければ None。
    let findStats (table: string) (c: Catalog) =
        c.Stats |> List.tryFind (fun s -> eqName s.Table table)

    /// テーブルの統計を追加（同名があれば置き換える）。
    let addStats (s: TableStats) (c: Catalog) =
        { c with
            Stats = upsert _.Table s c.Stats
        }

    /// テーブルの統計を削除する。
    let removeStats (table: string) (c: Catalog) =
        { c with
            Stats = c.Stats |> List.filter (fun s -> not (eqName s.Table table))
        }

    /// テーブル統計のキー（`Table`）を変更する（RENAME TABLE 用）。
    /// 行の形は変わらないため、統計はそのまま使える。
    let renameStatsTable (oldName: string) (newName: string) (c: Catalog) =
        { c with
            Stats =
                c.Stats
                |> List.map (fun s ->
                    if eqName s.Table oldName then
                        { s with Table = newName }
                    else
                        s)
        }

    /// 索引統計の名前を変更する（ALTER INDEX RENAME 用）。
    let renameStatsIndex (oldName: string) (newName: string) (c: Catalog) =
        { c with
            Stats =
                c.Stats
                |> List.map (fun s ->
                    { s with
                        Indexes =
                            s.Indexes
                            |> List.map (fun i ->
                                if eqName i.Name oldName then
                                    { i with Name = newName }
                                else
                                    i)
                    })
        }

    /// テーブル統計の列名を変更する（RENAME COLUMN 用）。
    /// 列名が変わるだけで行の形は変わらないため、統計はそのまま使える。
    let renameStatsColumn (oldName: string) (newName: string) (table: string) (c: Catalog) =
        let rename name =
            if eqName name oldName then newName else name

        { c with
            Stats =
                c.Stats
                |> List.map (fun s ->
                    if not (eqName s.Table table) then
                        s
                    else
                        { s with
                            Columns =
                                s.Columns
                                |> List.map (fun col ->
                                    if eqName col.Name oldName then
                                        { col with Name = newName }
                                    else
                                        col)
                            Indexes =
                                s.Indexes
                                |> List.map (fun idx ->
                                    { idx with
                                        Columns = idx.Columns |> List.map rename
                                    })
                        })
        }

    /// テーブルを追加（同名があれば置き換える）。
    let addTable (t: TableDefinition) (c: Catalog) =
        { c with
            Tables = upsert _.Name t c.Tables
        }

    /// テーブルを削除する（そのテーブルの索引と統計も消える）。
    let removeTable (name: string) (c: Catalog) =
        { c with
            Tables = c.Tables |> List.filter (fun t -> not (eqName t.Name name))
            Indexes = c.Indexes |> List.filter (fun i -> not (eqName i.TableName name))
            Stats = c.Stats |> List.filter (fun s -> not (eqName s.Table name))
        }

    /// 索引を追加（同名があれば置き換える）。
    let addIndex (i: IndexDefinition) (c: Catalog) =
        { c with
            Indexes = upsert _.IndexName i c.Indexes
        }

    /// 索引を削除する。
    let removeIndex (name: string) (c: Catalog) =
        { c with
            Indexes = c.Indexes |> List.filter (fun i -> not (eqName i.IndexName name))
        }

    /// TableSchema を永続化形にする（外部キーなし）。
    let toDefinition (schema: TableSchema) =
        {
            Name = schema.Name
            Columns = schema.Columns
            PrimaryKeyColumns = TableSchema.primaryKeyColumns schema |> List.ofArray
            ForeignKeys = []
            StorageName =
                if schema.Storage = Keyspace.table schema.Name then
                    None
                else
                    Some schema.Storage
        }

    /// TableSchema と外部キー定義から永続化形を作る。
    let toDefinitionWithForeignKeys (schema: TableSchema) (foreignKeys: ForeignKeyDefinition list) =
        { toDefinition schema with
            ForeignKeys = foreignKeys
        }

    /// このテーブルを参照している外部キー（親側）を、子テーブルの定義と対にして返す。
    let referencingForeignKeys (table: string) (catalog: Catalog) =
        catalog.Tables
        |> List.collect (fun t ->
            t.ForeignKeys
            |> List.filter (fun fk -> eqName fk.ParentTable table)
            |> List.map (fun fk -> t, fk))

    /// 主キー列名を列位置へ変換する。
    [<TailCall>]
    let rec private primaryKeyIndices (t: TableDefinition) (names: string list) (acc: int list) =
        match names with
        | [] -> ret (List.rev acc)
        | name :: rest ->
            match t.Columns |> List.tryFindIndex (fun c -> eqName c.Name name) with
            | Some i -> primaryKeyIndices t rest (i :: acc)
            | None -> err (sprintf "テーブル %s に主キー列 %s がありません" t.Name name |> DbError.name)

    /// 永続化形を TableSchema に戻す。
    let toSchema (t: TableDefinition) =
        primaryKeyIndices t t.PrimaryKeyColumns []
        |> Result.map (fun idx ->
            {
                Name = t.Name
                Storage = tableStorage t
                Columns = t.Columns
                PrimaryKey = idx |> List.sort
                Indexes = []
            })

    /// 永続化形を IndexSchema に戻す。
    let toIndexSchema (i: IndexDefinition) =
        {
            Name = i.IndexName
            Storage = indexStorage i
            Columns = i.Columns
            Unique = i.Unique
        }

    /// UNIQUE 制約が自動作成する索引の名前。
    let implicitIndexName (table: string) (ordinal: int) = sprintf "__unique_%s_%d" table ordinal

    /// ユーザーが作成・削除できない予約索引名か。
    /// 暗黙の UNIQUE 索引を DROP して制約を消せないようにする。
    let isReservedIndexName (name: string) =
        name.StartsWith("__unique_", System.StringComparison.OrdinalIgnoreCase)

    /// カタログにある索引を実行用の IndexSchema に変換する。
    let indexSchemasOf (table: string) (catalog: Catalog) =
        indexesOf table catalog |> List.map toIndexSchema

    // -- 直列化 --------------------------------------------------------------
    //
    //   テーブル: [colCount:varint]
    //            col × [name:lenPrefixed][tag:1][flags:1][default:lenPrefixed]
    //            [pkCount:varint][name:lenPrefixed] × pkCount
    //            [fkCount:varint]
    //            fk × [colCount:varint][name:lenPrefixed] × colCount
    //                 [parentTable:lenPrefixed][parentColCount:varint]
    //                 [name:lenPrefixed] × parentColCount
    //
    //   索引    : [table:lenPrefixed][unique:1][colCount:varint]
    //            [name:lenPrefixed] × colCount
    //
    // flags: bit0 = NOT NULL / bit1 = PRIMARY KEY / bit2 = UNIQUE
    // default は長さ 0 が「DEFAULT なし」。
    // 外部キーを追加する前のテーブル定義は末尾に何も無いので、そこで読むのを止める。
    //

    /// テーブル定義をカタログのバイト列にする。
    let private encodeTable (t: TableDefinition) =
        let w0 = Writer.varint (uint64 t.Columns.Length) Writer.Empty

        let w2 =
            t.Columns
            |> List.fold
                (fun w c ->
                    let w = Writer.str c.Name w |> Writer.writeByte (DataType.toTag c.DataType)

                    let flags =
                        (if c.Constraint.NotNull then 1uy else 0uy)
                        ||| (if c.Constraint.PrimaryKey then 2uy else 0uy)
                        ||| if c.Constraint.Unique then 4uy else 0uy

                    let w = Writer.writeByte flags w

                    match c.Constraint.Default with
                    | None -> Writer.lengthPrefixed [||] w
                    | Some e -> Writer.str (Expr.toPersistentString e) w)
                w0
            |> Writer.varint (uint64 t.PrimaryKeyColumns.Length)

        let w4 =
            t.PrimaryKeyColumns
            |> List.fold (fun w name -> Writer.str name w) w2
            |> Writer.varint (uint64 t.ForeignKeys.Length)

        let body =
            t.ForeignKeys
            |> List.fold
                (fun w fk ->
                    let w = Writer.varint (uint64 fk.Columns.Length) w
                    let w = fk.Columns |> List.fold (fun w name -> Writer.str name w) w
                    let w = Writer.str fk.ParentTable w
                    let w = Writer.varint (uint64 fk.ParentColumns.Length) w
                    fk.ParentColumns |> List.fold (fun w name -> Writer.str name w) w)
                w4

        match t.StorageName with
        | None -> Writer.toArray body
        | Some storage -> body |> Writer.writeByte 1uy |> Writer.str storage |> Writer.toArray

    /// 外部キー定義を読む。
    let private readForeignKey (c: Cursor) =
        result {
            let! colCount, c1 = Reader.readVarint c
            let! cols, c2 = Reader.readItems Reader.readStr colCount c1
            let! parent, c3 = Reader.readStr c2
            let! parentCount, c4 = Reader.readVarint c3
            let! parentColumns, c5 = Reader.readItems Reader.readStr parentCount c4

            return
                {
                    Columns = cols
                    ParentTable = parent
                    ParentColumns = parentColumns
                },
                c5
        }

    /// カタログの列定義 1件を復号する。
    let private decodeColumn (c: Cursor) =
        result {
            let! name, c1 = Reader.readStr c
            let! tag, c2 = Reader.readByte c1
            let! flags, c3 = Reader.readByte c2
            let! defaultText, c4 = Reader.readStr c3
            let! dt = DataType.fromTag tag

            let! defaultExpr =
                if defaultText = "" then
                    ret None
                else
                    match Parser.parseExpression defaultText with
                    | Ok e -> ret (Some e)
                    | Error e -> err (sprintf "DEFAULT 式を復元できません: %s" e.Message |> DbError.corruption)

            return
                {
                    Name = name
                    DataType = dt
                    // 型引数は宣言のみで実行時の意味を持たないため保存しない。
                    TypeArguments = []
                    Constraint =
                        {
                            NotNull = flags &&& 1uy <> 0uy
                            PrimaryKey = flags &&& 2uy <> 0uy
                            Unique = flags &&& 4uy <> 0uy
                            Default = defaultExpr
                            References = None
                        }
                },
                c4
        }

    /// バイト列からテーブル定義を復元する。
    let private decodeTable (name: string) (bytes: byte array) =
        result {
            let! colCount, cur1 = Cursor.create bytes |> Reader.readVarint
            let! cols, cur2 = Reader.readItems decodeColumn colCount cur1
            let! pkCount, cur3 = Reader.readVarint cur2
            let! pks, cur4 = Reader.readItems Reader.readStr pkCount cur3

            let! foreignKeys, afterFk =
                if Cursor.atEnd cur4 then
                    ret ([], cur4)
                else
                    Reader.readVarint cur4
                    >>= fun (fkCount, cur5) -> Reader.readItems readForeignKey fkCount cur5

            let! storageName =
                if Cursor.atEnd afterFk then
                    ret None
                else
                    result {
                        let! tag, cur5 = Reader.readByte afterFk

                        match tag with
                        | 1uy ->
                            let! storage, _ = Reader.readStr cur5
                            return Some storage
                        | other -> return! sprintf "カタログのテーブル拡張タグ %d は未知です" (int other) |> DbError.corruption |> err
                    }

            return
                {
                    Name = name
                    Columns = cols
                    PrimaryKeyColumns = pks
                    ForeignKeys = foreignKeys
                    StorageName = storageName
                }
        }

    /// 索引定義をカタログのバイト列にする。
    let private encodeIndex (i: IndexDefinition) =
        let w2 =
            Writer.Empty
            |> Writer.str i.TableName
            |> Writer.bool i.Unique
            |> Writer.varint (uint64 i.Columns.Length)

        let body = i.Columns |> List.fold (fun w c -> Writer.str c w) w2

        match i.StorageName with
        | None -> Writer.toArray body
        | Some storage -> body |> Writer.writeByte 1uy |> Writer.str storage |> Writer.toArray

    /// バイト列から索引定義を復元する。
    let private decodeIndex (name: string) (bytes: byte array) =
        result {
            let! table, cur1 = Cursor.create bytes |> Reader.readStr
            let! unique, cur2 = Reader.readBool cur1
            let! colCount, cur3 = Reader.readVarint cur2
            let! cols, afterCols = Reader.readItems Reader.readStr colCount cur3

            let! storageName =
                if Cursor.atEnd afterCols then
                    ret None
                else
                    result {
                        let! tag, cur4 = Reader.readByte afterCols

                        match tag with
                        | 1uy ->
                            let! storage, _ = Reader.readStr cur4
                            return Some storage
                        | other -> return! sprintf "カタログの索引拡張タグ %d は未知です" (int other) |> DbError.corruption |> err
                    }

            return
                {
                    IndexName = name
                    TableName = table
                    Columns = cols
                    Unique = unique
                    StorageName = storageName
                }
        }

    /// 統計用の float を書く。
    let private writeFloat (v: float) =
        Writer.int64LE (System.BitConverter.DoubleToInt64Bits v)

    /// 省略可能な float を書く。
    let private writeFloatOption (v: float option) (w: Writer) =
        match v with
        | None -> Writer.bool false w
        | Some x -> Writer.bool true w |> writeFloat x

    /// 統計の列（名前・NDV）を書く。
    let private encodeColumnBase (columns: ColumnStats list) (w: Writer) =
        columns
        |> List.fold (fun w c -> w |> Writer.str c.Name |> Writer.int64LE c.NDV) w

    /// 統計の索引定義（名前・列）を書く。
    let private encodeIndexDefs (indexes: IndexStats list) (w: Writer) =
        indexes
        |> List.fold
            (fun w i ->
                let w = w |> Writer.str i.Name |> Writer.varint (uint64 i.Columns.Length)
                i.Columns |> List.fold (fun w c -> Writer.str c w) w)
            w

    /// 統計の列拡張（NULL 数・最小・最大・ヒストグラム）を書く。
    let private encodeColumnExtras (columns: ColumnStats list) (w: Writer) =
        columns
        |> List.fold
            (fun w c ->
                let w =
                    w
                    |> Writer.int64LE c.Nulls
                    |> writeFloatOption c.Min
                    |> writeFloatOption c.Max
                    |> Writer.varint (uint64 c.Histogram.Length)

                c.Histogram |> List.fold (fun w v -> writeFloat v w) w)
            w

    /// 統計の索引 prefix NDV を書く。
    let private encodeIndexPrefixNdv (indexes: IndexStats list) (w: Writer) =
        indexes
        |> List.fold
            (fun w i ->
                let w = Writer.varint (uint64 i.PrefixNDV.Length) w
                i.PrefixNDV |> List.fold (fun w n -> Writer.int64LE n w) w)
            w

    /// 統計の末尾（解析時刻・変更数・行幅）を書く。
    let private encodeStatsTail (s: TableStats) (w: Writer) =
        let w =
            match s.AnalyzedAt with
            | None -> Writer.int64LE 0L w
            | Some t -> Writer.int64LE t.UtcTicks w

        w |> Writer.int64LE s.Changes |> writeFloat s.RowBytes

    /// 統計の MCV（値と行数）を書く。
    let private encodeMcv (columns: ColumnStats list) (w: Writer) =
        columns
        |> List.fold
            (fun w c ->
                let w = Writer.varint (uint64 c.Mcv.Length) w

                c.Mcv
                |> List.fold (fun w (value, count) -> w |> Writer.str value |> Writer.int64LE count) w)
            w

    /// テーブル統計をバイト列にする。
    let private encodeStats (s: TableStats) =
        Writer.Empty
        |> Writer.int64LE s.RowCount
        |> Writer.varint (uint64 s.Columns.Length)
        |> encodeColumnBase s.Columns
        |> Writer.varint (uint64 s.Indexes.Length)
        |> encodeIndexDefs s.Indexes
        |> Writer.writeByte 5uy
        |> encodeColumnExtras s.Columns
        |> encodeIndexPrefixNdv s.Indexes
        |> encodeStatsTail s
        |> encodeMcv s.Columns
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

    /// 省略可能な float を読む。
    let private readFloatOption (c: Cursor) =
        result {
            let! has, c1 = Reader.readBool c

            if not has then
                return None, c1
            else
                let! bits, c2 = Reader.readInt64LE c1
                return Some(System.BitConverter.Int64BitsToDouble bits), c2
        }

    /// 列統計の末尾拡張（MCV・ヒストグラムなど）を読む。
    let private readColumnExtras (c: Cursor) =
        result {
            let! nulls, c1 = Reader.readInt64LE c
            let! minValue, c2 = readFloatOption c1
            let! maxValue, c3 = readFloatOption c2
            let! histogramCount, c4 = Reader.readVarint c3
            let! bits, c5 = Reader.readItems Reader.readInt64LE histogramCount c4
            let histogram = bits |> List.map System.BitConverter.Int64BitsToDouble
            return (nulls, minValue, maxValue, histogram), c5
        }

    /// 索引統計の末尾拡張を読む。
    let private readIndexExtras (c: Cursor) =
        result {
            let! count, c1 = Reader.readVarint c
            let! ndvs, c2 = Reader.readItems Reader.readInt64LE count c1
            return ndvs, c2
        }

    /// 頻出値の並び（SQL リテラルの表記と行数）。
    let private readMcv (c: Cursor) =
        result {
            let! count, c1 = Reader.readVarint c

            let! items, c2 =
                Reader.readItems
                    (fun c ->
                        result {
                            let! value, c1 = Reader.readStr c
                            let! rows, c2 = Reader.readInt64LE c1
                            return (value, rows), c2
                        })
                    count
                    c1

            return items, c2
        }

    /// 統計の索引定義（名前・列）を読む（旧形式で末尾なら空）。
    let private decodeIndexDefs (c: Cursor) =
        if Cursor.atEnd c then
            ret ([], c)
        else
            Reader.readVarint c
            >>= fun (count, c1) -> Reader.readItems readIndexStat count c1

    /// 列 NDV の組から空の列統計を作る。
    let private emptyColumnStats (cols: (string * int64) list) : ColumnStats list =
        cols
        |> List.map (fun (name, ndv) ->
            {
                Name = name
                NDV = ndv
                Nulls = 0L
                Min = None
                Max = None
                Histogram = []
                Mcv = []
            })

    /// 索引定義から空の索引統計を作る。
    let private emptyIndexStats (indexDefs: (string * string list) list) : IndexStats list =
        indexDefs
        |> List.map (fun (name, columns) ->
            {
                Name = name
                Columns = columns
                PrefixNDV = []
            })

    /// 統計の先頭部分（行数・列 NDV・索引名）を復号する。
    let private decodeStatsBase (table: string) (bytes: byte array) =
        result {
            let! rowCount, cur1 = Cursor.create bytes |> Reader.readInt64LE
            let! colCount, cur2 = Reader.readVarint cur1
            let! cols, cur3 = Reader.readItems readColumnStat colCount cur2
            let! indexDefs, afterIndexes = decodeIndexDefs cur3

            let baseStats: TableStats =
                {
                    Table = table
                    RowCount = rowCount
                    Columns = emptyColumnStats cols
                    Indexes = emptyIndexStats indexDefs
                    AnalyzedAt = None
                    Changes = 0L
                    RowBytes = 0.0
                }

            return baseStats, afterIndexes
        }

    /// 統計の拡張タグとして既知か。
    let private isKnownStatsTag tag = tag >= 1uy && tag <= 5uy

    /// 解析時刻（tag >= 2）。0 は「記録なし」。
    let private readAnalyzedAt (cur: Cursor) =
        Reader.readInt64LE cur
        |> Result.map (fun (ticks, c) ->
            (if ticks > 0L then
                 Some(System.DateTimeOffset(ticks, System.TimeSpan.Zero))
             else
                 None),
            c)

    /// 行幅（tag >= 4）。
    let private readRowBytes (cur: Cursor) =
        Reader.readInt64LE cur
        |> Result.map (fun (bits, c) -> System.BitConverter.Int64BitsToDouble bits, c)

    /// 列ごとの MCV（tag >= 5）。
    let private readMcvColumns (columnCount: int) (cur: Cursor) =
        Reader.readItems readMcv (uint64 columnCount) cur

    /// 統計の末尾フィールド（解析時刻・変更数・行幅・MCV）を読み取る。
    let private readStatsTail (tag: byte) (columnCount: int) (cur: Cursor) =
        result {
            let! analyzedAt, cur = if tag < 2uy then ret (None, cur) else readAnalyzedAt cur

            let! changes, cur = if tag < 3uy then ret (0L, cur) else Reader.readInt64LE cur

            let! rowBytes, cur = if tag < 4uy then ret (0.0, cur) else readRowBytes cur

            let! mcvs, cur =
                if tag < 5uy then
                    ret (List.init columnCount (fun _ -> []), cur)
                else
                    readMcvColumns columnCount cur

            return (analyzedAt, changes, rowBytes, mcvs), cur
        }

    /// 読み取った拡張フィールドを基本統計へ畳み込む。
    let private applyStatsExtras
        (baseStats: TableStats)
        (columnExtras: (int64 * float option * float option * float list) list)
        (indexExtras: int64 list list)
        (analyzedAt: System.DateTimeOffset option)
        (changes: int64)
        (rowBytes: float)
        (mcvs: (string * int64) list list)
        =
        let columns =
            List.map3
                (fun c (nulls, minValue, maxValue, histogram) mcv ->
                    { c with
                        Nulls = nulls
                        Min = minValue
                        Max = maxValue
                        Histogram = histogram
                        Mcv = mcv
                    })
                baseStats.Columns
                columnExtras
                mcvs

        let indexes =
            List.map2 (fun i prefix -> { i with PrefixNDV = prefix }) baseStats.Indexes indexExtras

        { baseStats with
            Columns = columns
            Indexes = indexes
            AnalyzedAt = analyzedAt
            Changes = changes
            RowBytes = rowBytes
        }

    /// 統計の末尾に付く拡張フィールドを復号し、基本統計へ畳み込む。
    let private decodeStatsExtras (baseStats: TableStats) (afterIndexes: Cursor) =
        if Cursor.atEnd afterIndexes then
            ret baseStats
        else
            result {
                let! tag, cur = Reader.readByte afterIndexes

                if not (isKnownStatsTag tag) then
                    return! err (sprintf "統計の形式が不明です: %d" tag |> DbError.corruption)
                else
                    let! columnExtras, cur =
                        Reader.readItems readColumnExtras (uint64 baseStats.Columns.Length) cur

                    let! indexExtras, cur =
                        Reader.readItems readIndexExtras (uint64 baseStats.Indexes.Length) cur

                    let! (analyzedAt, changes, rowBytes, mcvs), cur =
                        readStatsTail tag baseStats.Columns.Length cur

                    if not (Cursor.atEnd cur) then
                        return! err (DbError.corruption "統計の末尾に余分なデータがあります")
                    else
                        return applyStatsExtras baseStats columnExtras indexExtras analyzedAt changes rowBytes mcvs
            }

    /// バイト列からテーブル統計を復元する。
    let private decodeStats (table: string) (bytes: byte array) =
        result {
            let! baseStats, afterIndexes = decodeStatsBase table bytes
            return! decodeStatsExtras baseStats afterIndexes
        }

    /// カタログのテーブル定義キー（`table:<name>`）。
    let private tableKey (name: string) =
        System.Text.Encoding.UTF8.GetBytes("table:" + name)

    /// カタログの索引定義キー（`index:<name>`）。
    let private indexKey (name: string) =
        System.Text.Encoding.UTF8.GetBytes("index:" + name)

    /// カタログの統計キー（`stats:<name>`）。
    let private statsKey (name: string) =
        System.Text.Encoding.UTF8.GetBytes("stats:" + name)

    /// カタログ値を BLOB 1列の行にする。
    let private toValue (bytes: byte array) = [| SqlValue.Blob bytes |]

    /// テーブル定義の書き込みエントリを作る。
    let private tableBatch (t: TableDefinition) (seq: SeqNo) =
        Keyspace.CatalogKeyspace, [| Entry.put (tableKey t.Name) seq (toValue (encodeTable t)) |]

    /// 索引定義の書き込みエントリを作る。
    let private indexBatch (i: IndexDefinition) (seq: SeqNo) =
        Keyspace.CatalogKeyspace, [| Entry.put (indexKey i.IndexName) seq (toValue (encodeIndex i)) |]

    /// 統計の書き込みエントリを作る。
    let private statsBatch (s: TableStats) (seq: SeqNo) =
        Keyspace.CatalogKeyspace, [| Entry.put (statsKey s.Table) seq (toValue (encodeStats s)) |]

    /// カタログ値の削除エントリを作る。
    let private deleteBatch (key: byte array) (seq: SeqNo) =
        Keyspace.CatalogKeyspace, [| Entry.delete key seq |]

    /// 連番を振りながら定義列を書き込みエントリへ変換する。
    [<TailCall>]
    let rec private numberList (mk: 'a -> SeqNo -> 'b) (rest: 'a list) (seq: SeqNo) (acc: 'b list) =
        match rest with
        | [] -> List.rev acc, seq
        | x :: tail -> numberList mk tail (seq + 1UL) (mk x seq :: acc)

    /// テーブル定義を transaction に積む（`ALTER TABLE` が行の書き換えと原子的に commit する）。
    let putTableInTxn (t: TableDefinition) (txn: Transaction) =
        Transaction.put Keyspace.CatalogKeyspace (tableKey t.Name) (toValue (encodeTable t)) txn

    /// 索引定義を transaction に積む（列名の変更を 1 commit で反映する）。
    let putIndexInTxn (i: IndexDefinition) (txn: Transaction) =
        Transaction.put Keyspace.CatalogKeyspace (indexKey i.IndexName) (toValue (encodeIndex i)) txn

    /// テーブルの統計を transaction で削除する（`ALTER TABLE` で行の形が変わるとき）。
    let removeStatsInTxn (table: string) (txn: Transaction) =
        Transaction.remove Keyspace.CatalogKeyspace (statsKey table) txn

    /// テーブルの統計を transaction に積む（DML のコミットと同時に鮮度を進める）。
    /// 統計は助言情報なので競合検査の対象外にする
    /// （同じ表の別行を更新する 2つの transaction が偽の競合にならないようにする）。
    let putStatsInTxn (s: TableStats) (txn: Transaction) =
        Transaction.putAdvisory Keyspace.CatalogKeyspace (statsKey s.Table) (toValue (encodeStats s)) txn

    /// 2つのバイト列が等しいか。
    let private bytesEqual (a: byte array) (b: byte array) =
        a.Length = b.Length && Array.forall2 (=) a b

    /// 名前の大文字小文字だけが違うか（カタログのキーは名前の完全一致）。
    let private sameSpelling (a: string) (b: string) =
        System.String.Equals(a, b, System.StringComparison.Ordinal)

    /// 保存形が前回から変わったテーブルか。
    let private changedTable (previous: Catalog) (t: TableDefinition) =
        match previous.Tables |> List.tryFind (fun p -> eqName p.Name t.Name) with
        | Some p ->
            not (sameSpelling p.Name t.Name)
            || not (bytesEqual (encodeTable p) (encodeTable t))
        | None -> true

    /// 保存形が前回から変わった索引か。
    let private changedIndex (previous: Catalog) (i: IndexDefinition) =
        match previous.Indexes |> List.tryFind (fun p -> eqName p.IndexName i.IndexName) with
        | Some p ->
            not (sameSpelling p.IndexName i.IndexName)
            || not (bytesEqual (encodeIndex p) (encodeIndex i))
        | None -> true

    /// 保存形が前回から変わった統計か。
    let private changedStats (previous: Catalog) (s: TableStats) =
        match previous.Stats |> List.tryFind (fun p -> eqName p.Table s.Table) with
        | Some p ->
            not (sameSpelling p.Table s.Table)
            || not (bytesEqual (encodeStats p) (encodeStats s))
        | None -> true

    /// カタログを保存する（消えた定義は tombstone で落とす）。
    /// previous は保存前のカタログ（store にあった内容）。
    /// 書き込みは「前回から変わった定義」と「消えた定義」の差分だけにする。
    /// 定義の比較は保存形（エンコード後）のバイト列で行う
    /// （`Expr` は構造比較できないため、カタログのレコードどうしは比べられない）。
    /// 書き込みは 1バッチにまとめる。
    /// `deferDurability` が true なら WAL への追記だけを行い、fsync は呼び出し側に任せる
    /// （`DatabaseHost` のグループコミットが WAL 位置ごとに 1回だけ fsync する）。
    let saveWith (deferDurability: bool) (store: RowStore) (previous: Catalog) (catalog: Catalog) =
        let staleKeys =
            let wanted =
                (catalog.Tables |> List.map (fun t -> tableKey t.Name))
                @ (catalog.Indexes |> List.map (fun i -> indexKey i.IndexName))
                @ (catalog.Stats |> List.map (fun s -> statsKey s.Table))

            let known =
                (previous.Tables |> List.map (fun t -> tableKey t.Name))
                @ (previous.Indexes |> List.map (fun i -> indexKey i.IndexName))
                @ (previous.Stats |> List.map (fun s -> statsKey s.Table))

            known
            |> List.filter (fun k -> not (wanted |> List.exists (fun w -> bytesEqual k w)))

        result {
            let! e = RowStore.ensure store
            let seq0 = e.NextSeqNo

            let tableBatches, seq1 =
                numberList tableBatch (catalog.Tables |> List.filter (changedTable previous)) seq0 []

            let indexBatches, seq2 =
                numberList indexBatch (catalog.Indexes |> List.filter (changedIndex previous)) seq1 []

            let statsBatches, seq3 =
                numberList statsBatch (catalog.Stats |> List.filter (changedStats previous)) seq2 []

            let deleteBatches, _ = numberList deleteBatch staleKeys seq3 []

            let! updated =
                RowStore.writeBatchesWithSnapshotWith
                    deferDurability
                    0UL
                    (tableBatches @ indexBatches @ statsBatches @ deleteBatches)
                    store

            return updated
        }

    /// カタログ値から Blob / Text のバイト列を取り出す。
    let private catalogValueOf =
        function
        | [| SqlValue.Blob b |] -> Some b
        | [| SqlValue.Text t |] -> Some(System.Text.Encoding.UTF8.GetBytes t)
        | _ -> None

    /// キーが指定の接頭辞を持てば残りの名前を返す。
    let private tryKeyPrefix (key: byte array) (prefix: string) =
        let p = System.Text.Encoding.UTF8.GetBytes prefix

        if key.Length < p.Length then
            None
        elif Array.forall2 (=) key.[0 .. p.Length - 1] p then
            Some(System.Text.Encoding.UTF8.GetString(key, p.Length, key.Length - p.Length))
        else
            None

    /// カタログキーの種別（0=テーブル, 1=索引, 2=統計）と名前を返す。
    let private keyKindOf (key: byte array) =
        match tryKeyPrefix key "table:" with
        | Some name -> Some(0, name)
        | None ->
            match tryKeyPrefix key "index:" with
            | Some name -> Some(1, name)
            | None ->
                match tryKeyPrefix key "stats:" with
                | Some name -> Some(2, name)
                | None -> None

    /// 読み出したカタログ行を末尾再帰で畳み込む。
    [<TailCall>]
    let rec private decodeCatalogRows (rows: (byte array * SqlValue array option) array) (i: int) (c: Catalog) =
        if i >= rows.Length then
            ret c
        else
            let key, value = rows.[i]

            match value with
            | None -> decodeCatalogRows rows (i + 1) c
            | Some v ->
                match catalogValueOf v with
                | None -> decodeCatalogRows rows (i + 1) c
                | Some bytes ->
                    match keyKindOf key with
                    | Some(0, name) ->
                        match decodeTable name bytes with
                        | Ok t -> addTable t c |> decodeCatalogRows rows (i + 1)
                        | Error e -> err e
                    | Some(1, name) ->
                        match decodeIndex name bytes with
                        | Ok idx -> addIndex idx c |> decodeCatalogRows rows (i + 1)
                        | Error e -> err e
                    | Some(2, name) ->
                        match decodeStats name bytes with
                        | Ok s -> addStats s c |> decodeCatalogRows rows (i + 1)
                        | Error e -> err e
                    | _ -> decodeCatalogRows rows (i + 1) c

    /// カタログを読み込む。キーが無ければ空を返す。
    let load (store: RowStore) =
        RowStore.scan Keyspace.CatalogKeyspace [||] 0 store
        >>= fun rows -> SstScan.toArray rows
        >>= fun rows -> decodeCatalogRows (rows |> Array.map (fun e -> e.Key, e.Value)) 0 Empty
