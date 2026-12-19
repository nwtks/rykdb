// ===========================================================================
// Catalog — スキーマ（テーブル・索引）の管理と永続化の入口。
// 依存: CatalogSerialization / DbError / Entry / Keyspace / RowStore / SqlName / SqlValue / SstEntry / SstScan / TableSchema / Transaction
// ===========================================================================

namespace RykDb.Core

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

    /// 暗黙のUNIQUE索引名の接頭辞（永続化形式）。
    [<Literal>]
    let private ImplicitIndexPrefix = "__unique_"

    /// カタログのテーブル定義キーの接頭辞（永続化形式）。
    [<Literal>]
    let private TableKeyPrefix = "table:"

    /// カタログの索引定義キーの接頭辞（永続化形式）。
    [<Literal>]
    let private IndexKeyPrefix = "index:"

    /// カタログの統計キーの接頭辞（永続化形式）。
    [<Literal>]
    let private StatsKeyPrefix = "stats:"

    /// カタログキーの接頭辞と種別（0=テーブル, 1=索引, 2=統計）。
    let private catalogKeyKinds =
        [ TableKeyPrefix, 0; IndexKeyPrefix, 1; StatsKeyPrefix, 2 ]

    /// テーブルを探す。無ければNone。
    let findTable (name: string) (c: Catalog) =
        c.Tables |> List.tryFind (fun t -> SqlName.equal t.Name name)

    /// 索引を探す。無ければNone。
    let findIndex (name: string) (c: Catalog) =
        c.Indexes |> List.tryFind (fun i -> SqlName.equal i.IndexName name)

    /// あるテーブルが持つ索引を全部。
    let indexesOf (table: string) (c: Catalog) =
        c.Indexes |> List.filter (fun i -> SqlName.equal i.TableName table)

    /// テーブルの統計を探す。無ければNone。
    let findStats (table: string) (c: Catalog) =
        c.Stats |> List.tryFind (fun s -> SqlName.equal s.Table table)

    /// テーブルの物理keyspace名。
    let tableStorage (t: TableDefinition) =
        defaultArg t.StorageName (Keyspace.table t.Name)

    /// 索引の物理keyspace名。
    let indexStorage (i: IndexDefinition) =
        defaultArg i.StorageName (Keyspace.index i.IndexName)

    /// 同名（大文字小文字を無視）の要素を除いてから末尾へ足す、共通のupsert。
    /// addTable / addIndex / addStatsは名前の取り出し方だけが違う。
    let private upsert (nameOf: 'a -> string) (item: 'a) (items: 'a list) =
        items
        |> List.filter (fun x -> not (SqlName.equal (nameOf x) (nameOf item)))
        |> fun xs -> xs @ [ item ]

    /// テーブルの統計を追加（同名があれば置き換える）。
    let addStats (s: TableStats) (c: Catalog) =
        { c with
            Stats = upsert _.Table s c.Stats
        }

    /// テーブルの統計を削除する。
    let removeStats (table: string) (c: Catalog) =
        { c with
            Stats = c.Stats |> List.filter (fun s -> not (SqlName.equal s.Table table))
        }

    /// テーブル統計のキー（`Table`）を変更する（RENAME TABLE用）。
    /// 行の形は変わらないため、統計はそのまま使える。
    let renameStatsTable (oldName: string) (newName: string) (c: Catalog) =
        { c with
            Stats =
                c.Stats
                |> List.map (fun s ->
                    if SqlName.equal s.Table oldName then
                        { s with Table = newName }
                    else
                        s)
        }

    /// 索引統計の名前を変更する。
    let private renameIndexNames (oldName: string) (newName: string) (indexes: IndexStats list) =
        indexes
        |> List.map (fun i ->
            if SqlName.equal i.Name oldName then
                { i with Name = newName }
            else
                i)

    /// 索引統計の名前を変更する（ALTER INDEX RENAME用）。
    let renameStatsIndex (oldName: string) (newName: string) (c: Catalog) =
        { c with
            Stats =
                c.Stats
                |> List.map (fun s ->
                    { s with
                        Indexes = renameIndexNames oldName newName s.Indexes
                    })
        }

    /// 列統計の列名を変更する。
    let private renameColumnNames (oldName: string) (newName: string) (columns: ColumnStats list) =
        columns
        |> List.map (fun col ->
            if SqlName.equal col.Name oldName then
                { col with Name = newName }
            else
                col)

    /// 索引統計の列名を変更する。
    let private renameIndexColumnNames (oldName: string) (newName: string) (indexes: IndexStats list) =
        let rename name =
            if SqlName.equal name oldName then newName else name

        indexes
        |> List.map (fun idx ->
            { idx with
                Columns = idx.Columns |> List.map rename
            })

    /// テーブル統計の列名を変更する（RENAME COLUMN用）。
    /// 列名が変わるだけで行の形は変わらないため、統計はそのまま使える。
    let renameStatsColumn (oldName: string) (newName: string) (table: string) (c: Catalog) =
        { c with
            Stats =
                c.Stats
                |> List.map (fun s ->
                    if not (SqlName.equal s.Table table) then
                        s
                    else
                        { s with
                            Columns = renameColumnNames oldName newName s.Columns
                            Indexes = renameIndexColumnNames oldName newName s.Indexes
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
            Tables = c.Tables |> List.filter (fun t -> not (SqlName.equal t.Name name))
            Indexes = c.Indexes |> List.filter (fun i -> not (SqlName.equal i.TableName name))
            Stats = c.Stats |> List.filter (fun s -> not (SqlName.equal s.Table name))
        }

    /// 索引を追加（同名があれば置き換える）。
    let addIndex (i: IndexDefinition) (c: Catalog) =
        { c with
            Indexes = upsert _.IndexName i c.Indexes
        }

    /// 索引を削除する。
    let removeIndex (name: string) (c: Catalog) =
        { c with
            Indexes = c.Indexes |> List.filter (fun i -> not (SqlName.equal i.IndexName name))
        }

    /// 物理keyspace名の上書きを求める（既定の導出ならNone）。
    let private storageOverride (schema: TableSchema) =
        if schema.Storage = Keyspace.table schema.Name then
            None
        else
            Some schema.Storage

    /// TableSchemaを永続化形にする（外部キーなし）。
    let private toDefinition (schema: TableSchema) =
        {
            Name = schema.Name
            Columns = schema.Columns
            PrimaryKeyColumns = TableSchema.primaryKeyColumns schema |> List.ofArray
            ForeignKeys = []
            StorageName = storageOverride schema
            Checks = []
        }

    /// TableSchemaと外部キー定義から永続化形を作る。
    let toDefinitionWithForeignKeys (schema: TableSchema) (foreignKeys: ForeignKeyDefinition list) =
        { toDefinition schema with
            ForeignKeys = foreignKeys
        }

    /// 1つの子テーブル定義から、指定親を参照する外部キーを取り出す。
    let private foreignKeysReferencing (table: string) (t: TableDefinition) =
        t.ForeignKeys
        |> List.filter (fun fk -> SqlName.equal fk.ParentTable table)
        |> List.map (fun fk -> t, fk)

    /// このテーブルを参照している外部キー（親側）を、子テーブルの定義と対にして返す。
    let referencingForeignKeys (table: string) (catalog: Catalog) =
        catalog.Tables |> List.collect (foreignKeysReferencing table)

    /// 主キー列名を列位置へ変換する。
    [<TailCall>]
    let rec private primaryKeyIndices (t: TableDefinition) (acc: int list) =
        function
        | [] -> ret (List.rev acc)
        | name :: rest ->
            match t.Columns |> List.tryFindIndex (fun c -> SqlName.equal c.Name name) with
            | Some i -> primaryKeyIndices t (i :: acc) rest
            | None -> err (sprintf "テーブル%sに主キー列%sがありません" t.Name name |> DbError.name)

    /// 主キー位置からTableSchemaを組み立てる。
    let private tableSchemaOf (t: TableDefinition) (idx: int list) =
        {
            Name = t.Name
            Storage = tableStorage t
            Columns = t.Columns
            PrimaryKey = idx |> List.sort
            Indexes = []
        }

    /// 永続化形をTableSchemaに戻す。
    let toSchema (t: TableDefinition) =
        primaryKeyIndices t [] t.PrimaryKeyColumns |> Result.map (tableSchemaOf t)

    /// 永続化形をIndexSchemaに戻す。
    let toIndexSchema (i: IndexDefinition) =
        {
            Name = i.IndexName
            Storage = indexStorage i
            Columns = i.Columns
            Unique = i.Unique
        }

    /// UNIQUE制約が自動作成する索引の名前。
    let implicitIndexName (table: string) (ordinal: int) =
        sprintf "%s%s_%d" ImplicitIndexPrefix table ordinal

    /// ユーザーが作成・削除できない予約索引名か。
    /// 暗黙のUNIQUE索引をDROPして制約を消せないようにする。
    let isReservedIndexName (name: string) =
        name.StartsWith(ImplicitIndexPrefix, System.StringComparison.OrdinalIgnoreCase)

    /// カタログにある索引を実行用のIndexSchemaに変換する。
    let indexSchemasOf (table: string) (catalog: Catalog) =
        indexesOf table catalog |> List.map toIndexSchema

    /// カタログのテーブル定義キー（`table:<name>`）。
    let private tableKey (name: string) =
        System.Text.Encoding.UTF8.GetBytes(TableKeyPrefix + name)

    /// カタログの索引定義キー（`index:<name>`）。
    let private indexKey (name: string) =
        System.Text.Encoding.UTF8.GetBytes(IndexKeyPrefix + name)

    /// カタログの統計キー（`stats:<name>`）。
    let private statsKey (name: string) =
        System.Text.Encoding.UTF8.GetBytes(StatsKeyPrefix + name)

    /// カタログ値をBLOB1列の行にする。
    let private toValue (bytes: byte array) = [| SqlValue.Blob bytes |]

    /// テーブル定義をtransactionに積む（`ALTER TABLE` が行の書き換えと原子的にcommitする）。
    let putTableInTxn (t: TableDefinition) (txn: Transaction) =
        Transaction.put Keyspace.CatalogKeyspace (tableKey t.Name) (toValue (CatalogSerialization.encodeTable t)) txn

    /// 索引定義をtransactionに積む（列名の変更を1commitで反映する）。
    let putIndexInTxn (i: IndexDefinition) (txn: Transaction) =
        Transaction.put
            Keyspace.CatalogKeyspace
            (indexKey i.IndexName)
            (toValue (CatalogSerialization.encodeIndex i))
            txn

    /// テーブルの統計をtransactionで削除する（`ALTER TABLE` で行の形が変わるとき）。
    let removeStatsInTxn (table: string) (txn: Transaction) =
        Transaction.remove Keyspace.CatalogKeyspace (statsKey table) txn

    /// テーブルの統計をtransactionに積む（DMLのコミットと同時に鮮度を進める）。
    /// 統計は助言情報なので競合検査の対象外にする
    /// （同じ表の別行を更新する2つのtransactionが偽の競合にならないようにする）。
    let putStatsInTxn (s: TableStats) (txn: Transaction) =
        Transaction.putAdvisory
            Keyspace.CatalogKeyspace
            (statsKey s.Table)
            (toValue (CatalogSerialization.encodeStats s))
            txn

    /// 名前の大文字小文字だけが違うか（カタログのキーは名前の完全一致）。
    let private sameSpelling (a: string) (b: string) =
        System.String.Equals(a, b, System.StringComparison.Ordinal)

    /// 2つのバイト列が等しいか。
    let private bytesEqual (a: byte array) (b: byte array) =
        a.Length = b.Length && Array.forall2 (=) a b

    /// 前回と今回の定義が同じ保存形か（名前の大小文字違いも含めて比較）。
    let private sameDefinition (nameOf: 'a -> string) (encode: 'a -> byte array) (previous: 'a) (item: 'a) =
        sameSpelling (nameOf previous) (nameOf item)
        && bytesEqual (encode previous) (encode item)

    /// 前回の定義から保存形が変わったか（名前の大小文字違いも変更とみなす）。
    let private changedOf
        (nameOf: 'a -> string)
        (encode: 'a -> byte array)
        (find: Catalog -> 'a option)
        (previous: Catalog)
        (item: 'a)
        =
        match find previous with
        | Some p -> not (sameDefinition nameOf encode p item)
        | None -> true

    /// 保存形が前回から変わったテーブルか。
    let private changedTable (previous: Catalog) (t: TableDefinition) =
        changedOf
            (fun (x: TableDefinition) -> x.Name)
            CatalogSerialization.encodeTable
            (fun c -> findTable t.Name c)
            previous
            t

    /// テーブル定義の書き込みエントリを作る。
    let private tableBatch (t: TableDefinition) (seq: SeqNo) =
        Keyspace.CatalogKeyspace,
        [|
            Entry.put (tableKey t.Name) seq (toValue (CatalogSerialization.encodeTable t))
        |]

    /// 保存形が前回から変わった索引か。
    let private changedIndex (previous: Catalog) (i: IndexDefinition) =
        changedOf
            (fun (x: IndexDefinition) -> x.IndexName)
            CatalogSerialization.encodeIndex
            (fun c -> findIndex i.IndexName c)
            previous
            i

    /// 索引定義の書き込みエントリを作る。
    let private indexBatch (i: IndexDefinition) (seq: SeqNo) =
        Keyspace.CatalogKeyspace,
        [|
            Entry.put (indexKey i.IndexName) seq (toValue (CatalogSerialization.encodeIndex i))
        |]

    /// 保存形が前回から変わった統計か。
    let private changedStats (previous: Catalog) (s: TableStats) =
        changedOf
            (fun (x: TableStats) -> x.Table)
            CatalogSerialization.encodeStats
            (fun c -> findStats s.Table c)
            previous
            s

    /// 統計の書き込みエントリを作る。
    let private statsBatch (s: TableStats) (seq: SeqNo) =
        Keyspace.CatalogKeyspace,
        [|
            Entry.put (statsKey s.Table) seq (toValue (CatalogSerialization.encodeStats s))
        |]

    /// カタログが持つ定義キー（テーブル・索引・統計）を列挙する。
    let private keysOf (c: Catalog) =
        (c.Tables |> List.map (fun t -> tableKey t.Name))
        @ (c.Indexes |> List.map (fun i -> indexKey i.IndexName))
        @ (c.Stats |> List.map (fun s -> statsKey s.Table))

    /// 候補キーが除外集合に含まれないか。
    let private notIn (excluded: byte array list) (key: byte array) =
        not (excluded |> List.exists (fun w -> bytesEqual key w))

    /// 前回あって今回無いカタログキーを列挙する。
    let private staleKeysOf (previous: Catalog) (catalog: Catalog) =
        keysOf previous |> List.filter (notIn (keysOf catalog))

    /// カタログ値の削除エントリを作る。
    let private deleteBatch (key: byte array) (seq: SeqNo) =
        Keyspace.CatalogKeyspace, [| Entry.delete key seq |]

    /// 連番を振りながら定義列を書き込みエントリへ変換する。
    [<TailCall>]
    let rec private numberList (mk: 'a -> SeqNo -> 'b) (rest: 'a list) (seq: SeqNo) (acc: 'b list) =
        match rest with
        | [] -> List.rev acc, seq
        | x :: tail -> numberList mk tail (seq + 1UL) (mk x seq :: acc)

    /// 定義列を連番付きで書き込みエントリへ変換する。
    let private batchesOf (mk: 'a -> SeqNo -> 'b) (items: 'a list) (seq: SeqNo) = numberList mk items seq []

    /// 変更のあった定義を連番付きで1つの書き込みバッチ列へ変換する。
    let private changedBatchesOf (previous: Catalog) (catalog: Catalog) (seq0: SeqNo) =
        let tableBatches, seq1 =
            batchesOf tableBatch (catalog.Tables |> List.filter (changedTable previous)) seq0

        let indexBatches, seq2 =
            batchesOf indexBatch (catalog.Indexes |> List.filter (changedIndex previous)) seq1

        let statsBatches, seq3 =
            batchesOf statsBatch (catalog.Stats |> List.filter (changedStats previous)) seq2

        let deleteBatches, _ = batchesOf deleteBatch (staleKeysOf previous catalog) seq3
        tableBatches @ indexBatches @ statsBatches @ deleteBatches

    /// カタログを保存する（消えた定義はtombstoneで落とす）。
    /// previousは保存前のカタログ（storeにあった内容）。
    /// 書き込みは「前回から変わった定義」と「消えた定義」の差分だけにする。
    /// 定義の比較は保存形（エンコード後）のバイト列で行う
    /// （`Expr` は構造比較できないため、カタログのレコードどうしは比べられない）。
    /// 書き込みは1バッチにまとめる。
    /// `deferDurability` がtrueならWALへの追記だけを行い、fsyncは呼び出し側に任せる
    /// （`DatabaseHost` のグループコミットがWAL位置ごとに1回だけfsyncする）。
    let saveWith (deferDurability: bool) (store: RowStore) (previous: Catalog) (catalog: Catalog) =
        result {
            let! e = RowStore.ensure store
            let batches = changedBatchesOf previous catalog e.NextSeqNo

            let! updated =
                RowStore.writeBatchesWithSnapshotWith deferDurability 0UL batches store

            return updated
        }

    /// カタログ値からBlob / Textのバイト列を取り出す。
    let private catalogValueOf =
        function
        | [| SqlValue.Blob b |] -> Some b
        | [| SqlValue.Text t |] -> Some(System.Text.Encoding.UTF8.GetBytes t)
        | _ -> None

    /// カタログ値から保存バイト列を取り出す（値が無いか不正ならNone）。
    let private catalogValueBytes (value: SqlValue array option) = value |> Option.bind catalogValueOf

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
        catalogKeyKinds
        |> List.tryPick (fun (prefix, kind) -> tryKeyPrefix key prefix |> Option.map (fun name -> kind, name))

    /// カタログキーの種別に応じてデコード結果をカタログへ適用する。
    let private decodeCatalogValue (kind: int) (name: string) (bytes: byte array) (c: Catalog) =
        match kind with
        | 0 ->
            CatalogSerialization.decodeTable name bytes
            |> Result.map (fun t -> addTable t c)
        | 1 ->
            CatalogSerialization.decodeIndex name bytes
            |> Result.map (fun idx -> addIndex idx c)
        | 2 ->
            CatalogSerialization.decodeStats name bytes
            |> Result.map (fun s -> addStats s c)
        | _ -> Ok c

    /// カタログ行1件を現在のカタログへ適用する。
    let private applyCatalogRow (key: byte array) (value: SqlValue array option) (c: Catalog) =
        match catalogValueBytes value with
        | None -> Ok c
        | Some bytes ->
            match keyKindOf key with
            | Some(kind, name) -> decodeCatalogValue kind name bytes c
            | None -> Ok c

    /// ストアからカタログ行（キーと値の対）を読み出す。
    let private catalogRowsOf (store: RowStore) =
        RowStore.scan Keyspace.CatalogKeyspace [||] 0 store
        >>= SstScan.toArray
        >>= fun rows -> ret (rows |> Array.map (fun e -> SstEntry.key e, SstEntry.value e))

    /// 読み出したカタログ行を末尾再帰で畳み込む。
    [<TailCall>]
    let rec private decodeCatalogRows (rows: (byte array * SqlValue array option) array) (i: int) (c: Catalog) =
        if i >= rows.Length then
            ret c
        else
            let key, value = rows.[i]

            match applyCatalogRow key value c with
            | Error e -> err e
            | Ok c' -> decodeCatalogRows rows (i + 1) c'

    /// カタログを読み込む。キーが無ければ空を返す。
    let load (store: RowStore) =
        catalogRowsOf store >>= fun rows -> decodeCatalogRows rows 0 Empty
