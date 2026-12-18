namespace RykDb.Core

/// 索引キー構築の事前準備（文単位で1回だけ列名→位置を解決する）。
type internal IndexAccess =
    {
        Index: IndexSchema
        Columns: int list
        Primary: int list
    }

/// DML — スキーマとtransactionを使う上位操作。
/// 1行の書き込みは「主キーへの1件 + 各索引への1件」。
/// これらは論理keyspaceが違うだけで物理的には同じLSMに入り、
/// 1回のWALバッチで原子的にcommitされる。
/// 削除は主キー + 全索引にtombstoneを書く
/// （書き漏らすと索引経由で消えた行が復活する）。
module internal RowDml =
    /// テーブルの物理keyspace名（RENAME後も変わらない）。
    let tableSpace (schema: TableSchema) = schema.Storage

    /// 索引の物理keyspace名（RENAME後も変わらない）。
    let indexSpace (index: IndexSchema) = index.Storage

    /// 解決済み列位置から索引アクセスを作る。
    let private indexAccessRecordOf (index: IndexSchema) (columns: int list) (primary: int list) =
        {
            Index = index
            Columns = columns
            Primary = primary
        }

    /// 1つの索引のアクセスを準備する。
    let private indexAccessOf (schema: TableSchema) (index: IndexSchema) =
        index.Columns
        |> List.map (TableSchema.requireIndexOf schema)
        |> all
        |> Result.map (fun columns -> indexAccessRecordOf index columns schema.PrimaryKey)

    /// スキーマから索引アクセスを準備する。
    /// 壊れたカタログの列名はここで `NameError` にする（行ごとの検査はしない）。
    let prepareIndexAccess (schema: TableSchema) =
        schema.Indexes |> List.map (indexAccessOf schema) |> all

    /// 索引を構成する列の表内位置。
    let private indexColumnIndices (schema: TableSchema) (index: IndexSchema) =
        index.Columns |> List.map (TableSchema.requireIndexOf schema) |> all

    /// 索引キーに含まれる列の表内位置（索引列 + 主キー列の順）。
    let private indexAndPrimaryIndices (schema: TableSchema) (index: IndexSchema) =
        indexColumnIndices schema index
        |> Result.map (fun positions -> positions @ schema.PrimaryKey)

    /// 索引キーが被覆する列のマスクを作る。
    let private coveredMaskOf (schema: TableSchema) (positions: int list) =
        let covered = Array.create schema.Columns.Length false

        positions
        |> List.iter (fun p ->
            if p >= 0 && p < covered.Length then
                covered.[p] <- true)

        covered

    /// 被覆外で必要な列のマスクを作る。
    let private fetchMaskOf (mask: bool array) (covered: bool array) =
        Array.init covered.Length (fun i -> i < mask.Length && mask.[i] && not covered.[i])

    /// マスクに列を足したコピーを返す（共有しているマスクを書き換えない）。
    let private widenMask (mask: bool array) (indices: int seq) =
        let copy = Array.copy mask

        for i in indices do
            if i >= 0 && i < copy.Length then
                copy.[i] <- true

        copy

    /// 被覆外の列をfetchするならscanMaskへ主キーを足す。
    let private scanMaskOf (mask: bool array) (primaryKey: int list) (needsFetch: bool) =
        if needsFetch then widenMask mask primaryKey else mask

    /// 索引スキャンで使うmaskと、本体からfetchする列のmaskを返す。
    /// <remarks>
    /// 索引キーには索引列 + 主キーが入っているので、その範囲内だけなら索引スキャンで完結する。
    /// 被覆外の列が必要な場合は、スキャン時に主キーを復号できるようscanMaskにPKを足し、
    /// fetchMaskに「必要かつ被覆外」の列を立てる。
    /// </remarks>
    let indexAccessMasks (schema: TableSchema) (index: IndexSchema) (mask: bool array) =
        indexAndPrimaryIndices schema index
        |> Result.map (fun positions ->
            let covered = coveredMaskOf schema positions
            let fetchMask = fetchMaskOf mask covered
            let needsFetch = fetchMask |> Array.exists id
            scanMaskOf mask schema.PrimaryKey needsFetch, fetchMask)

    /// txnスロットの行をマスクして返す。
    let private maskedSlotRowOf (mask: bool array) (slot: Row option) =
        slot |> Option.map (SqlValue.maskRow mask)

    /// 符号化済みの主キーで既存行を列マスク付きで取り出す。
    let getByPrimaryKeyBytesWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (key: byte array)
        (mask: bool array)
        (visible: uint64 option)
        (txn: Transaction)
        =
        match Transaction.tryFind (tableSpace schema) key txn with
        | Some slot -> ret (maskedSlotRowOf mask slot)
        | None ->
            Transaction.recordReadKey (tableSpace schema) key txn
            RowStore.getAtMasked (tableSpace schema) key mask visible store

    /// 主キーで既存行を列マスク付きで取り出す。
    let getByPrimaryKeyWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (key: SqlValue array)
        (mask: bool array)
        (visible: uint64 option)
        (txn: Transaction)
        =
        KeyBuilder.ofValues key
        >>= fun bytes -> getByPrimaryKeyBytesWithTxnMask store schema bytes mask visible txn

    /// 複数の符号化済み主キーで既存行を列マスク付きで取り出す。
    /// transactionの未commit行を優先し、無いキーだけをストレージへまとめて引く。
    let getManyByPrimaryKeyBytesWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (keys: byte array array)
        (mask: bool array)
        (visible: uint64 option)
        (txn: Transaction)
        =
        let keyspace = tableSpace schema
        let results = Array.zeroCreate<Row option> keys.Length

        let missing =
            keys
            |> Array.mapi (fun i key ->
                match Transaction.tryFind keyspace key txn with
                | Some slot ->
                    results.[i] <- maskedSlotRowOf mask slot
                    None
                | None ->
                    Transaction.recordReadKey keyspace key txn
                    Some(i, key))
            |> Array.choose id

        if Array.isEmpty missing then
            ret results
        else
            let missingKeys = missing |> Array.map snd

            RowStore.getManyAtMasked keyspace missingKeys mask visible store
            |> Result.map (fun rows ->
                missing |> Array.iteri (fun j (i, _) -> results.[i] <- rows.[j])
                results)

    /// 幅ぶんのUnloaded行を作る。
    let private unloadedRowOf (width: int) = Array.create width SqlValue.Unloaded

    /// 走査行の幅を検証して列配列にする。
    let private rowOfFixedWidth (width: int) (row: Row) =
        if row.Length = width then
            Ok row
        elif row.Length = 0 then
            Ok(unloadedRowOf width)
        else
            err (DbError.internalError (sprintf "行の幅が列数と一致しません（%d列、%d値）" width row.Length))

    /// 走査から1行ずつOpを組み立てる（emit側）。
    [<TailCall>]
    let rec private opOfScanEmit (width: int) (take: SstEntry -> bool) (scan: SstScan) =
        Op.compute (fun () -> opOfScanPull width take scan)

    /// 走査の1ステップを進め、不要な行はスキップする（pull側）。
    and private opOfScanPull (width: int) (take: SstEntry -> bool) (current: SstScan) =
        match SstScan.next current with
        | Error e ->
            SstScan.dispose current
            OpStep.OpError e
        | Ok None -> OpStep.OpDone
        | Ok(Some(e, rest)) ->
            if not (take e) then
                SstScan.dispose rest
                OpStep.OpDone
            else
                match SstEntry.value e with
                | Some row ->
                    match rowOfFixedWidth width row with
                    | Ok values -> OpStep.OpRow(values, opOfScanEmit width take rest)
                    | Error e ->
                        SstScan.dispose rest
                        OpStep.OpError e
                | None -> opOfScanPull width take rest

    /// `SstScan` を `Op` に変換する。
    /// `take` がfalseになった時点で走査を打ち切る（キー昇順なので範囲の上限に使える）。
    /// <remarks>
    /// engineの走査はtombstoneを返さない契約（`StorageEngine.scanAtWith` が除外する。
    /// 回帰: `StorageEngine: 走査とポイント検索はtombstoneを返さない`）。
    /// 防御として `Value = None` は読み飛ばし、想定外の行幅は `InternalError` にする。
    /// </remarks>
    let private opOfScan (width: int) (take: SstEntry -> bool) (scan: SstScan) = opOfScanEmit width take scan

    /// 主キー走査をOpへ変換する。
    let private primaryScanOpOf (schema: TableSchema) (scan: SstScan) =
        opOfScan schema.Columns.Length (fun _ -> true) scan

    /// 主キーでprefix走査する（キー昇順）。
    /// 返り値は遅延の `Op`（1行ずつ引くまでstoreを読まない）。
    let private scanByPrimaryKeyScopedMask
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        =
        RowStore.scanAtRawMasked (tableSpace schema) [||] limit mask visible scope store
        |> Result.map (primaryScanOpOf schema)

    /// 主キーでprefix走査する（列マスク付き、スコープなし・txnなし）。
    /// 索引backfillのように一部の列しか使わない走査で復号を減らす。
    let scanByPrimaryKeyMasked
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        =
        scanByPrimaryKeyScopedMask store schema limit mask visible None

    /// 削除スロットの件数。
    let private deletionCountOf =
        List.fold (fun n (_, value: Row option) -> if value.IsNone then n + 1 else n) 0

    /// storeの読み取り上限（txnの削除分を足す）。
    /// 削除スロットはoverlayで出力から落ちるので、その分だけ余分に読む。
    let private storeLimitFor (limit: int) (slots: (byte array * Row option) list) =
        if limit <= 0 then
            0
        else
            int (min (int64 System.Int32.MaxValue) (int64 limit + int64 (deletionCountOf slots)))

    /// txnスロットがあればmaskへ主キーを足す。
    let private maskWithSlotsOf (mask: bool array) (slots: 'a list) (primaryKey: int list) =
        if List.isEmpty slots then
            mask
        else
            widenMask mask primaryKey

    /// LIMITを適用する。
    let private takeLimitOf (limit: int) (op: Op) =
        if limit > 0 then Op.take limit op else op

    /// 残りのtxnスロットを順に出力する遅延Op。
    let rec private overlayEmitRemaining (slotArr: (byte array * Row option) array) (i: int) =
        if i >= slotArr.Length then
            Op.Empty
        else
            Op.compute (fun () ->
                match slotArr.[i] with
                | _, Some v -> OpStep.OpRow(v, overlayEmitRemaining slotArr (i + 1))
                | _, None -> Op.next (overlayEmitRemaining slotArr (i + 1)))

    /// store行とslotの突き合わせ結果。
    type private OverlayAction =
        | OverlayEmit of Row * Op * int
        | OverlayEmitThen of Row * Row * Op * int
        | OverlaySkip of Op * int

    /// store行とslotの比較から次の動作を決める（再帰は呼び出し側へ残す）。
    let private overlayActionOf
        (keyOf: Row -> DbResult<byte array>)
        (row: Row)
        (nxt: Op)
        (sk: byte array)
        (sv: Row option)
        (i: int)
        =
        match keyOf row with
        | DbErr e -> Error e
        | DbOk rk ->
            match Bytes.compare rk sk with
            | c when c < 0 -> Ok(OverlayEmit(row, nxt, i))
            | 0 ->
                match sv with
                | Some v -> Ok(OverlayEmit(v, nxt, i + 1))
                | None -> Ok(OverlaySkip(nxt, i + 1))
            | _ ->
                match sv with
                | Some v -> Ok(OverlayEmitThen(v, row, nxt, i + 1))
                | None -> Ok(OverlayEmit(row, nxt, i + 1))

    /// store行とtxnスロットをキー順にマージする遅延Op。
    let rec private overlayMerge
        (keyOf: Row -> DbResult<byte array>)
        (slotArr: (byte array * Row option) array)
        (cur: Op)
        (i: int)
        =
        if i >= slotArr.Length then
            cur
        else
            Op.compute (fun () ->
                match Op.next cur with
                | OpStep.OpError e -> OpStep.OpError e
                | OpStep.OpDone -> Op.next (overlayEmitRemaining slotArr i)
                | OpStep.OpRow(row, nxt) ->
                    let sk, sv = slotArr.[i]

                    match overlayActionOf keyOf row nxt sk sv i with
                    | Error e -> OpStep.OpError e
                    | Ok(OverlayEmit(r, next, j)) -> OpStep.OpRow(r, overlayMerge keyOf slotArr next j)
                    | Ok(OverlayEmitThen(r1, r2, next, j)) ->
                        OpStep.OpRow(r1, Op.emit r2 (overlayMerge keyOf slotArr next j))
                    | Ok(OverlaySkip(next, j)) -> Op.next (overlayMerge keyOf slotArr next j))

    /// storeの行にtxnの書き込みを重ねる（ストリーミング）。
    /// <remarks>
    /// storeの行も `Transaction.slotsOf` も同じLSMキー昇順なので、
    /// 両者を突き合わせながら1行ずつ合成できる。
    /// store側は1行だけ、slot側はtxnのバッファぶんだけしか持たない。
    /// slotは1回ずつしか消費されない（store行と突き合わせたとき、あるいはstoreが尽きたとき）。
    /// </remarks>
    let private overlayRows (keyOf: Row -> DbResult<byte array>) (slots: (byte array * Row option) list) (rows: Op) =
        if List.isEmpty slots then
            rows
        else
            overlayMerge keyOf (List.toArray slots) rows 0

    /// 主キーでstore行とtxnスロットを重ね、LIMITを掛ける。
    let private overlayWithPk (schema: TableSchema) (slots: (byte array * Row option) list) (limit: int) (rows: Op) =
        overlayRows (RowKey.primaryV schema) slots rows |> takeLimitOf limit

    /// 主キーでprefix走査する（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`（1行ずつ引くまでstoreを読まない）。
    let scanByPrimaryKeyWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        Transaction.recordReadRange
            {
                Keyspace = tableSpace schema
                Lower = KeyBound.Unbounded
                Upper = KeyBound.Unbounded
            }
            txn

        let slots = Transaction.slotsOf (tableSpace schema) txn
        let mask = maskWithSlotsOf mask slots schema.PrimaryKey

        scanByPrimaryKeyScopedMask store schema (storeLimitFor limit slots) mask visible scope
        |> Result.map (overlayWithPk schema slots limit)

    /// 上限が無いか、キーが上限以下か。
    let private withinUpper (upperBytes: byte array option) (key: byte array) =
        match upperBytes with
        | None -> true
        | Some hb -> Bytes.compare key hb <= 0

    /// 主キーのキーが範囲内か。
    let private inKeyRange (lowerBytes: byte array) (upperBytes: byte array option) (key: byte array) =
        Bytes.compare key lowerBytes >= 0 && withinUpper upperBytes key

    /// 範囲内のtxnスロットだけを残す。
    let private slotsInPkRangeOf
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (slots: (byte array * Row option) list)
        =
        slots |> List.filter (fun (key, _) -> inKeyRange lowerBytes upperBytes key)

    /// 範囲内のstore行をOpにする。
    let private rangeRowsOf
        (schema: TableSchema)
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (scan: SstScan)
        =
        opOfScan schema.Columns.Length (fun e -> inKeyRange lowerBytes upperBytes (SstEntry.key e)) scan

    /// 範囲走査のOpを作る（LIMIT付き）。
    let private rangeScanOpOf
        (schema: TableSchema)
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (limit: int)
        (scan: SstScan)
        =
        rangeRowsOf schema lowerBytes upperBytes scan |> takeLimitOf limit

    /// 主キー範囲をストアから走査し、上限チェックとLIMITを掛ける。
    let private scanPrimaryKeyRange
        (store: RowStore)
        (schema: TableSchema)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (limit: int)
        =
        RowStore.scanAtRawMasked (tableSpace schema) lowerBytes limit mask visible scope store
        |> Result.map (rangeScanOpOf schema lowerBytes upperBytes limit)

    /// 符号化済みの主キー範囲を、txnのスロットを重ねて走査する。
    let private pkRangeScanWithTxnOf
        (store: RowStore)
        (schema: TableSchema)
        (startBytes: byte array)
        (endBytes: byte array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        let slots =
            slotsInPkRangeOf startBytes endBytes (Transaction.slotsOf (tableSpace schema) txn)

        let mask = maskWithSlotsOf mask slots schema.PrimaryKey

        scanPrimaryKeyRange store schema mask visible scope startBytes endBytes (storeLimitFor limit slots)
        |> Result.map (overlayWithPk schema slots limit)

    /// 主キーの範囲走査（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`。
    let scanByPrimaryKeyRangeWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! startBytes = KeyBuilder.ofValues startKey
            let! endBytes = KeyBuilder.ofOptionalValues endKey

            Transaction.recordReadRange
                {
                    Keyspace = tableSpace schema
                    Lower = KeyBound.Inclusive startBytes
                    Upper =
                        endBytes
                        |> Option.map KeyBound.Inclusive
                        |> Option.defaultValue KeyBound.Unbounded
                }
                txn

            return! pkRangeScanWithTxnOf store schema startBytes endBytes limit mask visible scope txn
        }

    /// 主キーの前置範囲走査（txnの書き込みを含む）。
    /// `startKey` / `endKey` は前置を含む値で、両端は包含。
    /// 上限は前置の全キーを含めるため `equalityPrefixUpper` で排他境界にする。
    /// `<` / `>` の厳密さは呼び出し側の Filter が担う。
    let scanByPrimaryKeyPrefixRangeWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (startKey: SqlValue array)
        (endKey: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! startBytes = KeyBuilder.ofValues startKey
            let! endBytes = KeyBuilder.ofOptionalValues endKey
            let endBytes = endBytes |> Option.map KeyBuilder.equalityPrefixUpper

            Transaction.recordReadRange
                {
                    Keyspace = tableSpace schema
                    Lower = KeyBound.Inclusive startBytes
                    Upper =
                        endBytes
                        |> Option.map KeyBound.Exclusive
                        |> Option.defaultValue KeyBound.Unbounded
                }
                txn

            return! pkRangeScanWithTxnOf store schema startBytes endBytes limit mask visible scope txn
        }

    /// txnの論理キーが降順走査の範囲 [lower, upperExclusive) に入るか。
    let private inDescRangeOf (lower: byte array option) (upperExclusive: byte array option) (key: byte array) =
        let aboveLower =
            match lower with
            | Some l -> Bytes.compare key l >= 0
            | None -> true

        let belowUpper =
            match upperExclusive with
            | Some u -> Bytes.compare key u < 0
            | None -> true

        aboveLower && belowUpper

    /// txnの論理キーが [lower, upper) に入るスロットだけをキー降順に残す。
    /// `upperExclusive` は `equalityPrefixUpper` の形（Noneは上限なし）。
    let private slotsInDescRangeOf
        (lower: byte array option)
        (upperExclusive: byte array option)
        (slots: (byte array * Row option) list)
        =
        slots
        |> List.filter (fun (key, _) -> inDescRangeOf lower upperExclusive key)
        |> List.sortWith (fun (a, _) (b, _) -> Bytes.compare b a)

    /// 逆順のストア走査と txn の書き込みをキー降順でマージするOp。
    /// txnの行が同じキーにあればそちらを優先し、tombstone はストア行を抑止する。
    /// <remarks>
    /// 行を返したあとの継続は `Op.compute` のサンクに包む（1行ずつ進める遅延評価）。
    /// そのため再帰呼び出しは末尾位置ではないが、サンク1つ分の深さでしか積まれない。
    /// </remarks>
    let rec private mergeDescGo
        (limit: int)
        (slotRow: Row -> Row)
        (storeKeyOf: SstEntry -> byte array)
        (entryOf: SstEntry -> Result<Row, DbError>)
        (count: int)
        (slots: (byte array * Row option) list)
        (storeHead: SstEntry option)
        (scan: SstScan)
        =
        if limit > 0 && count >= limit then
            SstScan.dispose scan
            OpStep.OpDone
        else
            match storeHead with
            | None ->
                match SstScan.next scan with
                | Error e ->
                    SstScan.dispose scan
                    OpStep.OpError e
                | Ok None ->
                    match slots with
                    | [] ->
                        SstScan.dispose scan
                        OpStep.OpDone
                    | (_, None) :: rest -> mergeDescGo limit slotRow storeKeyOf entryOf count rest None scan
                    | (_, Some row) :: rest ->
                        OpStep.OpRow(
                            slotRow row,
                            Op.compute (fun () ->
                                mergeDescGo limit slotRow storeKeyOf entryOf (count + 1) rest None scan)
                        )
                | Ok(Some(e, rest)) -> mergeDescGo limit slotRow storeKeyOf entryOf count slots (Some e) rest
            | Some e ->
                let storeKey = storeKeyOf e

                match slots with
                | [] ->
                    match entryOf e with
                    | Error err ->
                        SstScan.dispose scan
                        OpStep.OpError err
                    | Ok row ->
                        OpStep.OpRow(
                            row,
                            Op.compute (fun () -> mergeDescGo limit slotRow storeKeyOf entryOf (count + 1) [] None scan)
                        )
                | (slotKey, slotValue) :: rest ->
                    let order = Bytes.compare slotKey storeKey

                    if order > 0 then
                        match slotValue with
                        | None -> mergeDescGo limit slotRow storeKeyOf entryOf count rest (Some e) scan
                        | Some row ->
                            OpStep.OpRow(
                                slotRow row,
                                Op.compute (fun () ->
                                    mergeDescGo limit slotRow storeKeyOf entryOf (count + 1) rest (Some e) scan)
                            )
                    elif order < 0 then
                        match entryOf e with
                        | Error err ->
                            SstScan.dispose scan
                            OpStep.OpError err
                        | Ok row ->
                            OpStep.OpRow(
                                row,
                                Op.compute (fun () ->
                                    mergeDescGo limit slotRow storeKeyOf entryOf (count + 1) slots None scan)
                            )
                    else
                        match slotValue with
                        | None -> mergeDescGo limit slotRow storeKeyOf entryOf count rest None scan
                        | Some row ->
                            OpStep.OpRow(
                                slotRow row,
                                Op.compute (fun () ->
                                    mergeDescGo limit slotRow storeKeyOf entryOf (count + 1) rest None scan)
                            )

    /// 逆順のストア走査と txn の書き込みをマージするOpを作る。
    let private mergeDescSlotsOp
        (lower: byte array option)
        (upperExclusive: byte array option)
        (limit: int)
        (slotRow: Row -> Row)
        (storeKeyOf: SstEntry -> byte array)
        (entryOf: SstEntry -> Result<Row, DbError>)
        (slots: (byte array * Row option) list)
        (scan: SstScan)
        =
        let slots = slotsInDescRangeOf lower upperExclusive slots
        Op.compute (fun () -> mergeDescGo limit slotRow storeKeyOf entryOf 0 slots None scan)

    /// 降順走査の境界を符号化する（lowerはそのまま、upperは等値prefixの排他境界）。
    let private descBoundsOf (lower: SqlValue array option) (upper: SqlValue array option) =
        result {
            let! lowerLogical =
                match lower with
                | None -> ret None
                | Some values -> KeyBuilder.ofValues values |> Result.map Some

            let! upperExclusive =
                match upper with
                | None -> ret None
                | Some values ->
                    KeyBuilder.ofValues values
                    |> Result.map (KeyBuilder.equalityPrefixUpper >> Some)

            return lowerLogical, upperExclusive
        }

    /// 降順マージでスロット行へ列マスクを適用する。
    let private descMaskRowOf (mask: bool array) (row: Row) =
        if Array.isEmpty mask then
            row
        else
            SqlValue.maskRow mask row

    /// txnスロットがあるときの主キー降順走査（マージ経路）。
    let private primaryDescWithSlotsOf
        (store: RowStore)
        (keyspace: string)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (slots: (byte array * Row option) list)
        =
        result {
            let! lowerLogical, upperExclusive = descBoundsOf lower upper

            let! scan =
                RowStore.scanAtRawMaskedDesc keyspace lower upper 0 mask visible scope store

            return
                mergeDescSlotsOp
                    lowerLogical
                    upperExclusive
                    limit
                    (descMaskRowOf mask)
                    SstEntry.key
                    (fun e ->
                        match SstEntry.value e with
                        | Some row -> ret row
                        | None -> err (DbError.internalError "主キー走査に値がありません"))
                    slots
                    scan
        }

    /// 主キーをキー降順で走査する（txnの書き込みを含む）。
    /// txnに書き込みがある場合は、ストアの逆順走査とtxnの行をキー降順でマージする。
    let scanByPrimaryKeyDescWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        let keyspace = tableSpace schema

        result {
            let! lowerLogical, upperExclusive = descBoundsOf lower upper

            Transaction.recordReadRange
                {
                    Keyspace = keyspace
                    Lower =
                        lowerLogical
                        |> Option.map KeyBound.Inclusive
                        |> Option.defaultValue KeyBound.Unbounded
                    Upper =
                        upperExclusive
                        |> Option.map KeyBound.Exclusive
                        |> Option.defaultValue KeyBound.Unbounded
                }
                txn

            let slots = Transaction.slotsOf keyspace txn

            if List.isEmpty slots then
                return!
                    RowStore.scanAtRawMaskedDesc keyspace lower upper limit mask visible scope store
                    |> Result.map (primaryScanOpOf schema)
            else
                return! primaryDescWithSlotsOf store keyspace lower upper limit mask visible scope slots
        }

    /// 主キー前置範囲の行をOpにする（上限は排他）。
    let private prefixRowsOf (schema: TableSchema) (prefix: byte array) (upper: byte array) (scan: SstScan) =
        opOfScan schema.Columns.Length (fun e -> KeyBuilder.inEqualityPrefix prefix upper (SstEntry.key e)) scan

    /// 主キー前置範囲のOpを作る（LIMIT付き）。
    let private prefixScanOpOf
        (schema: TableSchema)
        (prefix: byte array)
        (upper: byte array)
        (limit: int)
        (scan: SstScan)
        =
        prefixRowsOf schema prefix upper scan |> takeLimitOf limit

    /// 主キー前置一致をストアから走査し、上限チェックとLIMITを掛ける。
    let private scanPrimaryKeyPrefix
        (store: RowStore)
        (schema: TableSchema)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (prefix: byte array)
        (upper: byte array)
        (limit: int)
        =
        RowStore.scanAtRawMasked (tableSpace schema) prefix limit mask visible scope store
        |> Result.map (prefixScanOpOf schema prefix upper limit)

    /// 主キーの前置一致（複合主キーの先頭から連続する等値）を走査する（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`。
    let scanByPrimaryKeyPrefixWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (prefix: SqlValue array)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! startBytes = KeyBuilder.ofValues prefix
            let upper = KeyBuilder.equalityPrefixUpper startBytes
            let inPrefix = KeyBuilder.inEqualityPrefix startBytes upper

            Transaction.recordReadRange
                {
                    Keyspace = tableSpace schema
                    Lower = KeyBound.Inclusive startBytes
                    Upper = KeyBound.Exclusive upper
                }
                txn

            let slots =
                Transaction.slotsOf (tableSpace schema) txn
                |> List.filter (fun (key, _) -> inPrefix key)

            let mask = maskWithSlotsOf mask slots schema.PrimaryKey

            let! rows =
                scanPrimaryKeyPrefix store schema mask visible scope startBytes upper (storeLimitFor limit slots)

            return overlayWithPk schema slots limit rows
        }

    /// 等値prefix内のキーかを判定する関数を作る。
    let private inEqualityPrefixOf (prefix: byte array) =
        let upper = KeyBuilder.equalityPrefixUpper prefix
        fun key -> KeyBuilder.inEqualityPrefix prefix upper key

    /// 等値prefix内のスロットだけを残す。
    let private prefixSlotsOf (inPrefix: byte array -> bool) (slots: (byte array * Row option) list) =
        slots |> List.filter (fun (key, _) -> inPrefix key)

    /// スロット配列と件数を作る。
    let private slotArrayWithCountOf (slots: (byte array * Row option) list) =
        let arr = List.toArray slots
        arr, arr.Length

    /// 索引スロットだけを残り出力する。
    [<TailCall>]
    let rec private indexScanEmitSlots
        (rowOf: byte array -> Result<Row, DbError>)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (i: int)
        =
        if i >= slotCount then
            Op.Empty
        else
            Op.compute (fun () -> indexScanAdvanceSlots rowOf slotArr slotCount i)

    /// 索引スロットの1ステップを進める。
    and private indexScanAdvanceSlots
        (rowOf: byte array -> Result<Row, DbError>)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (j: int)
        =
        if j >= slotCount then
            OpStep.OpDone
        else
            let key, value = slotArr.[j]

            match value with
            | None -> indexScanAdvanceSlots rowOf slotArr slotCount (j + 1)
            | Some _ ->
                match rowOf key with
                | Error e -> OpStep.OpError e
                | Ok row -> OpStep.OpRow(row, indexScanEmitSlots rowOf slotArr slotCount (j + 1))

    /// スロットが先にあるとき、読んだ行を戻して再読めるようにする。
    let private replayIndexEntry (e: SstEntry) (rest: SstScan) =
        SstScan.ofStepWithClose (fun () -> ret (Some(e, rest))) (fun () -> SstScan.dispose rest)

    /// 索引スキャンを1行ずつ引く。
    [<TailCall>]
    let rec private indexScanPull
        (rowOf: byte array -> Result<Row, DbError>)
        (inRange: byte array -> bool)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (scan: SstScan)
        (i: int)
        =
        Op.compute (fun () -> indexScanAdvanceScan rowOf inRange slotArr slotCount scan i)

    /// 索引スキャンの1ステップを進め、スロットとマージする。
    and [<TailCall>] private indexScanAdvanceScan
        (rowOf: byte array -> Result<Row, DbError>)
        (inRange: byte array -> bool)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (scan: SstScan)
        (i: int)
        =
        if i >= slotCount then
            match SstScan.next scan with
            | Error e ->
                SstScan.dispose scan
                OpStep.OpError e
            | Ok None -> OpStep.OpDone
            | Ok(Some(e, rest)) ->
                if not (inRange (SstEntry.key e)) then
                    SstScan.dispose rest
                    OpStep.OpDone
                elif (SstEntry.value e).IsNone then
                    indexScanAdvanceScan rowOf inRange slotArr slotCount rest i
                else
                    decodedIndexStep rowOf inRange slotArr slotCount rest (SstEntry.key e) i
        else
            match SstScan.next scan with
            | Error e ->
                SstScan.dispose scan
                OpStep.OpError e
            | Ok None -> Op.next (indexScanEmitSlots rowOf slotArr slotCount i)
            | Ok(Some(e, rest)) ->
                if not (inRange (SstEntry.key e)) then
                    SstScan.dispose rest
                    Op.next (indexScanEmitSlots rowOf slotArr slotCount i)
                else
                    let sk, sv = slotArr.[i]

                    match Bytes.compare (SstEntry.key e) sk with
                    | c when c < 0 ->
                        if (SstEntry.value e).IsNone then
                            indexScanAdvanceScan rowOf inRange slotArr slotCount rest i
                        else
                            decodedIndexStep rowOf inRange slotArr slotCount rest (SstEntry.key e) i
                    | 0 ->
                        match sv with
                        | None -> indexScanAdvanceScan rowOf inRange slotArr slotCount rest (i + 1)
                        | Some _ -> decodedIndexStep rowOf inRange slotArr slotCount rest sk (i + 1)
                    | _ ->
                        let replay = replayIndexEntry e rest

                        match sv with
                        | None -> indexScanAdvanceScan rowOf inRange slotArr slotCount replay (i + 1)
                        | Some _ -> decodedIndexStep rowOf inRange slotArr slotCount replay sk (i + 1)

    /// キーから行を復号してOpStepを作る（失敗時は走査を閉じる）。
    and private decodedIndexStep
        (rowOf: byte array -> Result<Row, DbError>)
        (inRange: byte array -> bool)
        (slotArr: (byte array * Row option) array)
        (slotCount: int)
        (scan: SstScan)
        (key: byte array)
        (i: int)
        =
        match rowOf key with
        | Error e ->
            SstScan.dispose scan
            OpStep.OpError e
        | Ok row -> OpStep.OpRow(row, indexScanPull rowOf inRange slotArr slotCount scan i)

    /// 索引スキャン。
    /// storeの走査とtransactionのスロットをキーでマージする。
    /// <remarks>
    /// 索引値は空なので、行はキーから復号する。
    /// `slots` の値（`Some` / `None`）は存在・削除の区別にだけ使い、中身は読まない。
    /// engineはtombstoneを返さない契約なので、`e.Value.IsNone` は防御分岐。
    /// </remarks>
    let private opOfIndexScan
        (rowOf: byte array -> Result<Row, DbError>)
        (inRange: byte array -> bool)
        (slots: (byte array * Row option) list)
        (scan: SstScan)
        =
        let slotArr, slotCount = slotArrayWithCountOf slots
        indexScanPull rowOf inRange slotArr slotCount scan 0

    /// 索引キーから値を復号する（余分なバイトはCorruptionError）。
    let private decodeIndexKeyOf (mask: bool array) (count: int) (key: byte array) =
        OrderPreserving.readValuesMasked mask count (Cursor.create key)
        >>= fun (values, rest) ->
            if not (Cursor.atEnd rest) then
                err (DbError.corruption "索引キーに余分なバイトがあります")
            else
                ret values

    /// 復号対象の位置だけを立てたコンパクトなmaskを作る。
    let private compactMaskOf (positions: int array) (mask: bool array) =
        positions |> Array.map (fun p -> p >= 0 && p < mask.Length && mask.[p])

    /// 復号した値を表幅の行へ戻す。
    let private rowFromDecodedOf (schema: TableSchema) (positions: int array) (values: SqlValue array) =
        let row = Array.create schema.Columns.Length SqlValue.Unloaded
        Array.iteri (fun i p -> row.[p] <- values.[i]) positions
        row

    /// 索引キーから表幅の行を組み立てる関数を作る。
    /// `positions` は「索引列 + 主キー列」の表内位置。
    /// mask falseの列は復号せず `Unloaded` のままにする。
    let private indexRowDecoder (schema: TableSchema) (positions: int list) (mask: bool array) (key: byte array) =
        let positions' = Array.ofList positions

        decodeIndexKeyOf (compactMaskOf positions' mask) positions'.Length key
        |> Result.map (rowFromDecodedOf schema positions')

    /// 索引スキャンからLIMIT付きのOpを作る。
    let private indexRowsOf
        (schema: TableSchema)
        (positions: int list)
        (mask: bool array)
        (inRange: byte array -> bool)
        (slots: (byte array * Row option) list)
        (scan: SstScan)
        (limit: int)
        =
        let rowOf = indexRowDecoder schema positions mask
        let rows = opOfIndexScan rowOf inRange slots scan
        if limit > 0 then Op.take limit rows else rows

    /// 絞り込んだ索引スロットを重ね、索引キー範囲をOpにする。
    let private indexScanRowsWithSlotsOf
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (startBytes: byte array)
        (inRange: byte array -> bool)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (slots: (byte array * Row option) list)
        =
        result {
            let! positions = indexAndPrimaryIndices schema index

            let! scan =
                RowStore.scanAtRawMasked
                    (indexSpace index)
                    startBytes
                    (storeLimitFor limit slots)
                    [||]
                    visible
                    scope
                    store

            return indexRowsOf schema positions mask inRange slots scan limit
        }

    /// 索引の値に一致する全行を引く（txnのスロットを明示渡し）。
    /// `slots` は文の開始時に1回だけ作った `Transaction.slotsOf` の結果を受け取る。
    /// 文内で追加した行は呼び出し側のガードが別途見る（DmlOpsSharedのUniqueGuard）。
    let scanByIndexPrefixWithSlots
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (values: SqlValue array)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (slots: (byte array * Row option) list)
        =
        result {
            let! prefix = KeyBuilder.ofValues values
            let inPrefix = inEqualityPrefixOf prefix
            let slots = prefixSlotsOf inPrefix slots
            return! indexScanRowsWithSlotsOf store schema index prefix inPrefix limit mask visible scope slots
        }

    /// 索引の値に一致する全行を引く（txnの書き込みを含む）。
    /// 索引値は空で、行は「索引列 + 主キー」のキーから復号する。
    /// 返り値は遅延の `Op`。
    let scanByIndexPrefixWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (values: SqlValue array)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! prefix = KeyBuilder.ofValues values

            Transaction.recordReadRange
                {
                    Keyspace = indexSpace index
                    Lower = KeyBound.Inclusive prefix
                    Upper = KeyBound.Exclusive(KeyBuilder.equalityPrefixUpper prefix)
                }
                txn

            return!
                scanByIndexPrefixWithSlots
                    store
                    schema
                    index
                    values
                    limit
                    mask
                    visible
                    scope
                    (Transaction.slotsOf (indexSpace index) txn)
        }

    /// 索引キーが範囲内か。
    let private inIndexRange (lowerBytes: byte array) (upperBytes: byte array option) (key: byte array) =
        inKeyRange lowerBytes upperBytes key
        || match upperBytes with
           | Some hb -> KeyBuilder.startsWithPrefix key hb
           | None -> false

    /// 範囲内のtxnスロットだけを残す。
    let private slotsInIndexRangeOf
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (slots: (byte array * Row option) list)
        =
        slots |> List.filter (fun (key, _) -> inIndexRange lowerBytes upperBytes key)

    /// 範囲内の索引スロットを引く。
    let private indexRangeSlotsOf
        (index: IndexSchema)
        (lowerBytes: byte array)
        (upperBytes: byte array option)
        (txn: Transaction)
        =
        slotsInIndexRangeOf lowerBytes upperBytes (Transaction.slotsOf (indexSpace index) txn)

    /// 索引の値が範囲 [lower, upper] に入る行を引く（txnの書き込みを含む）。
    /// 返り値は遅延の `Op`。
    let scanByIndexRangeWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (lower: SqlValue array)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! lowerBytes = KeyBuilder.ofValues lower
            let! upperBytes = KeyBuilder.ofOptionalValues upper

            Transaction.recordReadRange
                {
                    Keyspace = indexSpace index
                    Lower = KeyBound.Inclusive lowerBytes
                    Upper =
                        upperBytes
                        |> Option.map (KeyBuilder.equalityPrefixUpper >> KeyBound.Exclusive)
                        |> Option.defaultValue KeyBound.Unbounded
                }
                txn

            let slots = indexRangeSlotsOf index lowerBytes upperBytes txn

            return!
                indexScanRowsWithSlotsOf
                    store
                    schema
                    index
                    lowerBytes
                    (inIndexRange lowerBytes upperBytes)
                    limit
                    mask
                    visible
                    scope
                    slots
        }

    /// txnスロットが無いときの索引降順走査。
    let private indexDescPlainOf
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        =
        result {
            let! positions = indexAndPrimaryIndices schema index

            let! scan =
                RowStore.scanAtRawMaskedDesc (indexSpace index) lower upper limit [||] visible scope store

            return indexRowsOf schema positions mask (fun _ -> true) [] scan limit
        }

    /// txnスロットがあるときの索引降順走査（マージ経路）。
    let private indexDescWithSlotsOf
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (slots: (byte array * Row option) list)
        =
        result {
            let! positions = indexAndPrimaryIndices schema index
            let rowOf = indexRowDecoder schema positions mask
            let! lowerLogical, upperExclusive = descBoundsOf lower upper

            let! slotRows =
                slots
                |> List.map (fun (key, value) ->
                    match value with
                    | None -> ret (key, None)
                    | Some _ -> rowOf key |> Result.map (fun row -> key, Some row))
                |> all

            let! scan =
                RowStore.scanAtRawMaskedDesc (indexSpace index) lower upper 0 [||] visible scope store

            return
                mergeDescSlotsOp
                    lowerLogical
                    upperExclusive
                    limit
                    id
                    SstEntry.key
                    (fun e -> rowOf (SstEntry.key e))
                    slotRows
                    scan
        }

    /// 索引をキー降順で全件走査する（txnの書き込みを含む）。
    /// txnに書き込みがある場合は前方向走査で全件を読み、反転する。
    let scanByIndexDescWithTxnMask
        (store: RowStore)
        (schema: TableSchema)
        (index: IndexSchema)
        (lower: SqlValue array option)
        (upper: SqlValue array option)
        (limit: int)
        (mask: bool array)
        (visible: uint64 option)
        (scope: ScanScope option)
        (txn: Transaction)
        =
        result {
            let! lowerLogical, upperExclusive = descBoundsOf lower upper

            Transaction.recordReadRange
                {
                    Keyspace = indexSpace index
                    Lower =
                        lowerLogical
                        |> Option.map KeyBound.Inclusive
                        |> Option.defaultValue KeyBound.Unbounded
                    Upper =
                        upperExclusive
                        |> Option.map KeyBound.Exclusive
                        |> Option.defaultValue KeyBound.Unbounded
                }
                txn

            let slots = Transaction.slotsOf (indexSpace index) txn

            if List.isEmpty slots then
                return! indexDescPlainOf store schema index lower upper limit mask visible scope
            else
                return! indexDescWithSlotsOf store schema index lower upper limit mask visible scope slots
        }
