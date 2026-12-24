// ===========================================================================
// CatalogSchemaCodec — カタログ定義の符号化と復号。
// 依存: Cursor / DataType / DbError / Expr / Parser / Reader / Writer
// ===========================================================================

namespace RykDb.Core

module internal CatalogSchemaCodec =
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
    let private readForeignKey (cur: Cursor) =
        result {
            let! colCount, c1 = Reader.readVarint cur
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
    let private decodeColumn (cur: Cursor) =
        result {
            let! name, c1 = Reader.readStr cur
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
    let rec private readTypeArgsLoop (n: uint64) (acc: (string * int) list) (cur: Cursor) =
        if n = 0UL then
            ret (List.rev acc, cur)
        else
            match Reader.readStr cur with
            | Ok(name, c1) ->
                match Reader.readVarint c1 with
                | Ok(value, c2) -> readTypeArgsLoop (n - 1UL) ((name, int value) :: acc) c2
                | Error e -> err e
            | Error e -> err e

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
    let rec private readTableSuffixesLoop (acc: TableSuffixes) (cur: Cursor) =
        if Cursor.atEnd cur then
            ret acc
        else
            match Reader.readByte cur with
            | Ok(tag, c1) ->
                match tag with
                | StorageSuffixTag ->
                    match Reader.readStr c1 with
                    | Ok(storage, c2) -> readTableSuffixesLoop { acc with Storage = Some storage } c2
                    | Error e -> err e
                | TypeArgsSuffixTag ->
                    match Reader.readVarint c1 with
                    | Ok(count, c2) ->
                        match Reader.readItems readTypeArgsOfColumn count c2 with
                        | Ok(items, c3) -> readTableSuffixesLoop { acc with TypeArgs = items } c3
                        | Error e -> err e
                    | Error e -> err e
                | ChecksSuffixTag ->
                    match Reader.readVarint c1 with
                    | Ok(count, c2) ->
                        match Reader.readItems readCheck count c2 with
                        | Ok(items, c3) -> readTableSuffixesLoop { acc with Checks = items } c3
                        | Error e -> err e
                    | Error e -> err e
                | IdentitySuffixTag ->
                    match Reader.readVarint c1 with
                    | Ok(count, c2) ->
                        match Reader.readItems readIdentity count c2 with
                        | Ok(items, c3) -> readTableSuffixesLoop { acc with Identity = items } c3
                        | Error e -> err e
                    | Error e -> err e
                | FkActionsSuffixTag ->
                    match Reader.readVarint c1 with
                    | Ok(count, c2) ->
                        match Reader.readItems readFkActions count c2 with
                        | Ok(items, c3) -> readTableSuffixesLoop { acc with FkActions = items } c3
                        | Error e -> err e
                    | Error e -> err e
                | other -> sprintf "カタログのテーブル拡張タグ %dは未知です" (int other) |> DbError.corruption |> err
            | Error e -> err e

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
