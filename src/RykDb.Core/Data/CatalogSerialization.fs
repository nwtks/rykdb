// ===========================================================================
// CatalogSerialization — カタログ定義・統計の符号化と復号。
// ===========================================================================

namespace RykDb.Core

module internal CatalogSerialization =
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
    // defaultは長さ0が「DEFAULTなし」。
    // 外部キーを追加する前のテーブル定義は末尾に何も無いので、そこで読むのを止める。
    //
    // 拡張suffix（末尾から順に、未知タグはCorruptionError）:
    //   tag 1: [storageName:lenPrefixed]
    //   tag 2: [colCount:varint] col×[argCount:varint][(name:lenPrefixed, value:varint)]…
    //   tag 3: [checkCount:varint] check×[hasName:bool][name?][expr:lenPrefixed]
    //   tag 4: [colCount:varint] col×[hasIdentity:bool][seed:int64LE][increment:int64LE?]
    //   tag 5: [fkCount:varint] fk×[onDelete:byte][onUpdate:byte]
    //

    /// 列制約フラグ: NOT NULL。
    [<Literal>]
    let private ColumnFlagNotNull = 1uy

    /// 列制約フラグ: PRIMARY KEY。
    [<Literal>]
    let private ColumnFlagPrimaryKey = 2uy

    /// 列制約フラグ: UNIQUE。
    [<Literal>]
    let private ColumnFlagUnique = 4uy

    /// 物理keyspace名の拡張タグ。
    [<Literal>]
    let private StorageSuffixTag = 1uy

    /// 型引数の拡張タグ。
    [<Literal>]
    let private TypeArgsSuffixTag = 2uy

    /// CHECK制約の拡張タグ。
    [<Literal>]
    let private ChecksSuffixTag = 3uy

    /// IDENTITYの拡張タグ。
    [<Literal>]
    let private IdentitySuffixTag = 4uy

    /// FK参照アクションの拡張タグ。
    [<Literal>]
    let private FkActionsSuffixTag = 5uy

    /// 参照アクションのタグ。
    let private actionTag =
        function
        | ReferentialAction.NoAction -> 0uy
        | ReferentialAction.Restrict -> 1uy
        | ReferentialAction.Cascade -> 2uy
        | ReferentialAction.SetNull -> 3uy

    /// 参照アクションのタグを復元する。
    let private actionOfTag =
        function
        | 0uy -> ret ReferentialAction.NoAction
        | 1uy -> ret ReferentialAction.Restrict
        | 2uy -> ret ReferentialAction.Cascade
        | 3uy -> ret ReferentialAction.SetNull
        | other -> sprintf "カタログの参照アクション%dは未知です" (int other) |> DbError.corruption |> err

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

    /// 標本行数・主キーprefix NDV・列ペアNDV・テキスト標本を持つ最新バージョン。
    [<Literal>]
    let private StatsFormatVersion = 8uy

    /// 列定義の制約フラグを組み立てる。
    let private columnFlags (c: ColumnDefinition) =
        (if c.Constraint.NotNull then ColumnFlagNotNull else 0uy)
        ||| (if c.Constraint.PrimaryKey then
                 ColumnFlagPrimaryKey
             else
                 0uy)
        ||| if c.Constraint.Unique then ColumnFlagUnique else 0uy

    /// 列定義1件を書き出す。
    let private encodeColumn (c: ColumnDefinition) (w: Writer) =
        let w = Writer.str c.Name w |> Writer.writeByte (DataType.toTag c.DataType)
        let w = Writer.writeByte (columnFlags c) w

        match c.Constraint.Default with
        | None -> Writer.lengthPrefixed [||] w
        | Some e -> Writer.str (Expr.toPersistentString e) w

    /// 列数・各列・主キー列数を書き出す。
    let private encodeColumns (t: TableDefinition) (w: Writer) =
        t.Columns
        |> List.fold (fun w c -> encodeColumn c w) (Writer.varint (uint64 t.Columns.Length) w)
        |> Writer.varint (uint64 t.PrimaryKeyColumns.Length)

    /// 外部キー定義1件を書き出す。
    let private encodeForeignKey (fk: ForeignKeyDefinition) (w: Writer) =
        let w = Writer.varint (uint64 fk.Columns.Length) w
        let w = fk.Columns |> List.fold (fun w name -> Writer.str name w) w
        let w = Writer.str fk.ParentTable w
        let w = Writer.varint (uint64 fk.ParentColumns.Length) w
        fk.ParentColumns |> List.fold (fun w name -> Writer.str name w) w

    /// 主キー列名と外部キー定義を書き出す。
    let private encodeForeignKeys (t: TableDefinition) (w: Writer) =
        t.PrimaryKeyColumns
        |> List.fold (fun w name -> Writer.str name w) w
        |> Writer.varint (uint64 t.ForeignKeys.Length)
        |> fun w -> t.ForeignKeys |> List.fold (fun w fk -> encodeForeignKey fk w) w

    /// 物理keyspace名の拡張を書き出す。
    let private encodeStorageSuffix (storage: string option) (w: Writer) =
        match storage with
        | None -> w
        | Some s -> w |> Writer.writeByte StorageSuffixTag |> Writer.str s

    /// 型引数を書き出す（全列が空ならタグ自体を書かない）。
    let private encodeTypeArgs (t: TableDefinition) (w: Writer) =
        if t.Columns |> List.exists (fun c -> not c.TypeArguments.IsEmpty) then
            w
            |> Writer.writeByte TypeArgsSuffixTag
            |> Writer.varint (uint64 t.Columns.Length)
            |> fun w ->
                t.Columns
                |> List.fold
                    (fun w c ->
                        w
                        |> Writer.varint (uint64 c.TypeArguments.Length)
                        |> fun w ->
                            c.TypeArguments
                            |> List.fold (fun w (n, v) -> w |> Writer.str n |> Writer.varint (uint64 v)) w)
                    w
        else
            w

    /// CHECK制約を書き出す。
    let private encodeChecks (checks: (string option * Expr) list) (w: Writer) =
        if checks.IsEmpty then
            w
        else
            w
            |> Writer.writeByte ChecksSuffixTag
            |> Writer.varint (uint64 checks.Length)
            |> fun w ->
                checks
                |> List.fold
                    (fun w (name, expr) ->
                        let w =
                            match name with
                            | Some n -> w |> Writer.bool true |> Writer.str n
                            | None -> w |> Writer.bool false

                        w |> Writer.str (Expr.toPersistentString expr))
                    w

    /// IDENTITYを書き出す（全列がなしならタグ自体を書かない）。
    let private encodeIdentity (t: TableDefinition) (w: Writer) =
        if t.Columns |> List.exists (fun c -> c.Constraint.Identity.IsSome) then
            w
            |> Writer.writeByte IdentitySuffixTag
            |> Writer.varint (uint64 t.Columns.Length)
            |> fun w ->
                t.Columns
                |> List.fold
                    (fun w c ->
                        match c.Constraint.Identity with
                        | None -> w |> Writer.bool false
                        | Some s -> w |> Writer.bool true |> Writer.int64LE s.Seed |> Writer.int64LE s.Increment)
                    w
        else
            w

    /// FK参照アクションを書き出す（全てNoActionならタグ自体を書かない）。
    let private encodeFkActions (fks: ForeignKeyDefinition list) (w: Writer) =
        if
            fks
            |> List.exists (fun fk ->
                fk.OnDelete <> ReferentialAction.NoAction
                || fk.OnUpdate <> ReferentialAction.NoAction)
        then
            w
            |> Writer.writeByte FkActionsSuffixTag
            |> Writer.varint (uint64 fks.Length)
            |> fun w ->
                fks
                |> List.fold
                    (fun w fk ->
                        w
                        |> Writer.writeByte (actionTag fk.OnDelete)
                        |> Writer.writeByte (actionTag fk.OnUpdate))
                    w
        else
            w

    /// テーブル定義をカタログのバイト列にする。
    let encodeTable (t: TableDefinition) =
        Writer.Empty
        |> encodeColumns t
        |> encodeForeignKeys t
        |> encodeStorageSuffix t.StorageName
        |> encodeTypeArgs t
        |> encodeChecks t.Checks
        |> encodeIdentity t
        |> encodeFkActions t.ForeignKeys
        |> Writer.toArray

    /// 外部キー定義を読む（参照アクションはsuffixで上書きする）。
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
                    OnDelete = ReferentialAction.NoAction
                    OnUpdate = ReferentialAction.NoAction
                },
                c5
        }

    /// 保存された式を復元する。
    let private decodePersistedExpr (text: string) =
        match Parser.parseExpression text with
        | Ok e -> ret e
        | Error e -> sprintf "保存された式を復元できません: %s" e.Message |> DbError.corruption |> err

    /// 保存されたDEFAULT式を復元する（空文字はDEFAULTなし）。
    let private decodeDefaultExpr (text: string) =
        if text = "" then
            ret None
        else
            decodePersistedExpr text |> Result.map Some

    /// 復号したフラグとDEFAULT式から列制約を組み立てる。
    let private columnConstraint (flags: byte) (defaultExpr: Expr option) : ColumnConstraint =
        {
            NotNull = flags &&& ColumnFlagNotNull <> 0uy
            PrimaryKey = flags &&& ColumnFlagPrimaryKey <> 0uy
            Unique = flags &&& ColumnFlagUnique <> 0uy
            Default = defaultExpr
            References = None
            Identity = None
            Check = None
        }

    /// カタログの列定義1件を復号する。
    let private decodeColumn (c: Cursor) =
        result {
            let! name, c1 = Reader.readStr c
            let! tag, c2 = Reader.readByte c1
            let! flags, c3 = Reader.readByte c2
            let! defaultText, c4 = Reader.readStr c3
            let! dt = DataType.fromTag tag
            let! defaultExpr = decodeDefaultExpr defaultText

            return
                {
                    Name = name
                    DataType = dt
                    TypeArguments = []
                    Constraint = columnConstraint flags defaultExpr
                },
                c4
        }

    /// 外部キー定義の並びを読む（旧形式なら空）。
    let private readForeignKeys (cur: Cursor) =
        if Cursor.atEnd cur then
            ret ([], cur)
        else
            Reader.readVarint cur
            >>= fun (fkCount, cur') -> Reader.readItems readForeignKey fkCount cur'

    /// 物理keyspace名の拡張を読む（旧形式ならNone）。
    /// `label` はエラー文言に使う定義種別。
    let private readStorageName (label: string) (cur: Cursor) =
        if Cursor.atEnd cur then
            ret None
        else
            result {
                let! tag, cur' = Reader.readByte cur

                match tag with
                | StorageSuffixTag ->
                    let! storage, _ = Reader.readStr cur'
                    return Some storage
                | other -> return! sprintf "カタログの%s拡張タグ %dは未知です" label (int other) |> DbError.corruption |> err
            }

    /// テーブル拡張suffixの復号結果。
    type private TableSuffixes =
        {
            Storage: string option
            TypeArgs: (string * int) list list
            Checks: (string option * Expr) list
            Identity: IdentitySpec option list
            FkActions: (ReferentialAction * ReferentialAction) list
        }

    /// 型引数の並びを末尾再帰で読む。
    [<TailCall>]
    let rec private readTypeArgsLoop (n: uint64) (acc: (string * int) list) (c: Cursor) =
        if n = 0UL then
            ret (List.rev acc, c)
        else
            match Reader.readStr c with
            | Error e -> err e
            | Ok(name, c1) ->
                match Reader.readVarint c1 with
                | Error e -> err e
                | Ok(value, c2) -> readTypeArgsLoop (n - 1UL) ((name, int value) :: acc) c2

    /// 型引数1列分を読む。
    let private readTypeArgsOfColumn (cur: Cursor) =
        result {
            let! count, c1 = Reader.readVarint cur
            let! args, c2 = readTypeArgsLoop count [] c1
            return args, c2
        }

    /// CHECK制約1件を読む。
    let private readCheck (cur: Cursor) =
        result {
            let! hasName, c1 = Reader.readBool cur

            let! name, c2 =
                if hasName then
                    Reader.readStr c1 |> Result.map (fun (s, c) -> Some s, c)
                else
                    ret (None, c1)

            let! text, c3 = Reader.readStr c2
            let! expr = decodePersistedExpr text
            return (name, expr), c3
        }

    /// IDENTITY 1列分を読む。
    let private readIdentity (cur: Cursor) =
        result {
            let! has, c1 = Reader.readBool cur

            if not has then
                return None, c1
            else
                let! seed, c2 = Reader.readInt64LE c1
                let! increment, c3 = Reader.readInt64LE c2
                return Some { Seed = seed; Increment = increment }, c3
        }

    /// FK参照アクション1件を読む。
    let private readFkActions (cur: Cursor) =
        result {
            let! del, c1 = Reader.readByte cur
            let! upd, c2 = Reader.readByte c1
            let! onDelete = actionOfTag del
            let! onUpdate = actionOfTag upd
            return (onDelete, onUpdate), c2
        }

    /// 空のテーブル拡張suffix。
    let private emptyTableSuffixes =
        {
            Storage = None
            TypeArgs = []
            Checks = []
            Identity = []
            FkActions = []
        }

    /// テーブル拡張suffixを末尾まで末尾再帰で読む。
    [<TailCall>]
    let rec private readTableSuffixesLoop (acc: TableSuffixes) (c: Cursor) =
        if Cursor.atEnd c then
            ret acc
        else
            match Reader.readByte c with
            | Error e -> err e
            | Ok(tag, c1) ->
                match tag with
                | StorageSuffixTag ->
                    match Reader.readStr c1 with
                    | Error e -> err e
                    | Ok(storage, c2) -> readTableSuffixesLoop { acc with Storage = Some storage } c2
                | TypeArgsSuffixTag ->
                    match Reader.readVarint c1 with
                    | Error e -> err e
                    | Ok(count, c2) ->
                        match Reader.readItems readTypeArgsOfColumn count c2 with
                        | Error e -> err e
                        | Ok(items, c3) -> readTableSuffixesLoop { acc with TypeArgs = items } c3
                | ChecksSuffixTag ->
                    match Reader.readVarint c1 with
                    | Error e -> err e
                    | Ok(count, c2) ->
                        match Reader.readItems readCheck count c2 with
                        | Error e -> err e
                        | Ok(items, c3) -> readTableSuffixesLoop { acc with Checks = items } c3
                | IdentitySuffixTag ->
                    match Reader.readVarint c1 with
                    | Error e -> err e
                    | Ok(count, c2) ->
                        match Reader.readItems readIdentity count c2 with
                        | Error e -> err e
                        | Ok(items, c3) -> readTableSuffixesLoop { acc with Identity = items } c3
                | FkActionsSuffixTag ->
                    match Reader.readVarint c1 with
                    | Error e -> err e
                    | Ok(count, c2) ->
                        match Reader.readItems readFkActions count c2 with
                        | Error e -> err e
                        | Ok(items, c3) -> readTableSuffixesLoop { acc with FkActions = items } c3
                | other -> sprintf "カタログのテーブル拡張タグ %dは未知です" (int other) |> DbError.corruption |> err

    /// テーブル拡張suffixを末尾まで読む（旧形式は空のまま）。
    let private readTableSuffixes (cur: Cursor) =
        readTableSuffixesLoop emptyTableSuffixes cur

    /// 列ごとの拡張情報を列定義へ反映する。
    let private applyColumnExtensions (cols: ColumnDefinition list) (suffix: TableSuffixes) =
        cols
        |> List.mapi (fun i c ->
            let args = suffix.TypeArgs |> List.tryItem i |> Option.defaultValue []
            let identity = suffix.Identity |> List.tryItem i |> Option.defaultValue None

            { c with
                TypeArguments = args
                Constraint =
                    { c.Constraint with
                        Identity = identity
                    }
            })

    /// FKごとの参照アクションを反映する。
    let private applyFkActions (fks: ForeignKeyDefinition list) (suffix: TableSuffixes) =
        fks
        |> List.mapi (fun i fk ->
            match suffix.FkActions |> List.tryItem i with
            | Some(onDelete, onUpdate) ->
                { fk with
                    OnDelete = onDelete
                    OnUpdate = onUpdate
                }
            | None -> fk)

    /// バイト列からテーブル定義を復元する。
    let decodeTable (name: string) (bytes: byte array) =
        result {
            let! colCount, cur1 = Cursor.create bytes |> Reader.readVarint
            let! cols, cur2 = Reader.readItems decodeColumn colCount cur1
            let! pkCount, cur3 = Reader.readVarint cur2
            let! pks, cur4 = Reader.readItems Reader.readStr pkCount cur3
            let! foreignKeys, afterFk = readForeignKeys cur4
            let! suffix = readTableSuffixes afterFk

            return
                {
                    Name = name
                    Columns = applyColumnExtensions cols suffix
                    PrimaryKeyColumns = pks
                    ForeignKeys = applyFkActions foreignKeys suffix
                    StorageName = suffix.Storage
                    Checks = suffix.Checks
                }
        }

    /// 索引定義をカタログのバイト列にする。
    let encodeIndex (i: IndexDefinition) =
        Writer.Empty
        |> Writer.str i.TableName
        |> Writer.bool i.Unique
        |> Writer.varint (uint64 i.Columns.Length)
        |> fun w -> i.Columns |> List.fold (fun w c -> Writer.str c w) w
        |> encodeStorageSuffix i.StorageName
        |> Writer.toArray

    /// バイト列から索引定義を復元する。
    let decodeIndex (name: string) (bytes: byte array) =
        result {
            let! table, cur1 = Cursor.create bytes |> Reader.readStr
            let! unique, cur2 = Reader.readBool cur1
            let! colCount, cur3 = Reader.readVarint cur2
            let! cols, afterCols = Reader.readItems Reader.readStr colCount cur3
            let! storageName = readStorageName "索引" afterCols

            return
                {
                    IndexName = name
                    TableName = table
                    Columns = cols
                    Unique = unique
                    StorageName = storageName
                }
        }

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

    /// 行幅（tag >= 4）。
    let private readRowBytes (cur: Cursor) =
        Reader.readInt64LE cur
        |> Result.map (fun (bits, c) -> System.BitConverter.Int64BitsToDouble bits, c)

    /// 列ごとのMCV（tag >= 5）。
    let private readMcvColumns (columnCount: int) (cur: Cursor) =
        Reader.readItems readMcv (uint64 columnCount) cur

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
    let private readRowBytesField (tag: byte) (cur: Cursor) =
        if tag < StatsRowBytesVersion then
            ret (0.0, cur)
        else
            readRowBytes cur

    /// 列ごとのMCV（tag >= 5）。
    let private readMcvField (tag: byte) (columnCount: int) (cur: Cursor) =
        if tag < StatsMcvVersion then
            ret (List.init columnCount (fun _ -> []), cur)
        else
            readMcvColumns columnCount cur

    /// 列ペアNDV1件（左列・右列・組の数）。
    let private readColumnPair (c: Cursor) =
        result {
            let! left, c1 = Reader.readStr c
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

    /// 列のテキスト標本（列名と値の並び）を読む（タグ8）。
    let private readTextSamples (c: Cursor) =
        Reader.readStr c
        >>= fun (name, c1) ->
            Reader.readVarint c1
            >>= fun (count, c2) ->
                Reader.readItems Reader.readStr count c2
                |> Result.map (fun (values, c3) -> (name, values), c3)

    /// 統計の末尾フィールド（解析時刻・変更数・行幅・MCV・標本行数・主キーprefix NDV）を読み取る。
    let private readStatsTail (tag: byte) (columnCount: int) (cur: Cursor) =
        result {
            let! analyzedAt, cur = readAnalyzedAtField tag cur
            let! changes, cur = readChangesField tag cur
            let! rowBytes, cur = readRowBytesField tag cur
            let! mcvs, cur = readMcvField tag columnCount cur
            let! sampleRows, cur = if tag >= 6uy then Reader.readInt64LE cur else ret (0L, cur)

            let! primaryKeyPrefixNdv, cur =
                if tag >= 6uy then
                    Reader.readVarint cur
                    >>= fun (count, c1) -> Reader.readItems Reader.readInt64LE count c1
                else
                    ret ([], cur)

            let! columnPairs, cur =
                if tag >= 7uy then
                    Reader.readVarint cur
                    >>= fun (count, c1) -> Reader.readItems readColumnPair count c1
                else
                    ret ([], cur)

            let! textSamples, cur =
                if tag >= 8uy then
                    Reader.readVarint cur
                    >>= fun (count, c1) -> Reader.readItems readTextSamples count c1
                else
                    ret ([], cur)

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
            err (sprintf "統計の形式が不明です: %d" tag |> DbError.corruption)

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
            err (DbError.corruption "統計の末尾に余分なデータがあります")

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
