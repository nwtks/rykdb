// ===========================================================================
// CatalogStore — カタログの行ストア永続化（キー・transaction積み込み・差分保存・読み込み）。
// 依存: Catalog / CatalogSchemaCodec / CatalogStatsCodec / Entry / Keyspace / RowStoreScan / RowStoreTypes / RowStoreWrite / SstEntry / SstScan / SqlValue / Transaction
// ===========================================================================

namespace RykDb.Core

module internal CatalogStore =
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
        Transaction.put Keyspace.CatalogKeyspace (tableKey t.Name) (toValue (CatalogSchemaCodec.encodeTable t)) txn

    /// 索引定義をtransactionに積む（列名の変更を1commitで反映する）。
    let putIndexInTxn (i: IndexDefinition) (txn: Transaction) =
        Transaction.put Keyspace.CatalogKeyspace (indexKey i.IndexName) (toValue (CatalogSchemaCodec.encodeIndex i)) txn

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
            (toValue (CatalogStatsCodec.encodeStats s))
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
            CatalogSchemaCodec.encodeTable
            (fun c -> Catalog.findTable t.Name c)
            previous
            t

    /// テーブル定義の書き込みエントリを作る。
    let private tableBatch (t: TableDefinition) (seq: SeqNo) =
        Keyspace.CatalogKeyspace,
        [|
            Entry.put (tableKey t.Name) seq (toValue (CatalogSchemaCodec.encodeTable t))
        |]

    /// 保存形が前回から変わった索引か。
    let private changedIndex (previous: Catalog) (i: IndexDefinition) =
        changedOf
            (fun (x: IndexDefinition) -> x.IndexName)
            CatalogSchemaCodec.encodeIndex
            (fun c -> Catalog.findIndex i.IndexName c)
            previous
            i

    /// 索引定義の書き込みエントリを作る。
    let private indexBatch (i: IndexDefinition) (seq: SeqNo) =
        Keyspace.CatalogKeyspace,
        [|
            Entry.put (indexKey i.IndexName) seq (toValue (CatalogSchemaCodec.encodeIndex i))
        |]

    /// 保存形が前回から変わった統計か。
    let private changedStats (previous: Catalog) (s: TableStats) =
        changedOf
            (fun (x: TableStats) -> x.Table)
            CatalogStatsCodec.encodeStats
            (fun c -> Catalog.findStats s.Table c)
            previous
            s

    /// 統計の書き込みエントリを作る。
    let private statsBatch (s: TableStats) (seq: SeqNo) =
        Keyspace.CatalogKeyspace,
        [|
            Entry.put (statsKey s.Table) seq (toValue (CatalogStatsCodec.encodeStats s))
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
            let! e = RowStoreTypes.ensure store
            let batches = changedBatchesOf previous catalog e.NextSeqNo

            let! updated =
                RowStoreWrite.writeBatchesWithCommitSeqWith 0UL deferDurability 0UL batches store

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
            CatalogSchemaCodec.decodeTable name bytes
            |> Result.map (fun t -> Catalog.addTable t c)
        | 1 ->
            CatalogSchemaCodec.decodeIndex name bytes
            |> Result.map (fun idx -> Catalog.addIndex idx c)
        | 2 ->
            CatalogStatsCodec.decodeStats name bytes
            |> Result.map (fun s -> Catalog.addStats s c)
        | _ -> ret c

    /// カタログ行1件を現在のカタログへ適用する。
    let private applyCatalogRow (key: byte array) (value: SqlValue array option) (c: Catalog) =
        match catalogValueBytes value with
        | Some bytes ->
            match keyKindOf key with
            | Some(kind, name) -> decodeCatalogValue kind name bytes c
            | None -> ret c
        | None -> ret c

    /// 読み出したカタログ行を末尾再帰で畳み込む。
    [<TailCall>]
    let rec private decodeCatalogRows (rows: (byte array * SqlValue array option) array) (i: int) (c: Catalog) =
        if i >= rows.Length then
            ret c
        else
            let key, value = rows.[i]

            match applyCatalogRow key value c with
            | Ok c' -> decodeCatalogRows rows (i + 1) c'
            | Error e -> err e

    /// ストアからカタログ行（キーと値の対）を読み出す。
    let private catalogRowsOf (store: RowStore) =
        result {
            let! scan = RowStoreScan.scan Keyspace.CatalogKeyspace [||] 0 store
            let! rows = SstScan.toArray scan

            return
                rows
                |> Array.map (fun e -> SstEntry.key e, SstEntry.value e |> ValueOption.toOption)
        }

    /// カタログを読み込む。キーが無ければ空を返す。
    let load (store: RowStore) =
        result {
            let! rows = catalogRowsOf store
            return! decodeCatalogRows rows 0 Catalog.Empty
        }
