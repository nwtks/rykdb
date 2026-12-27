// ===========================================================================
// RowAccess — 索引アクセス（IndexAccess・列マスク・復号）。
// 依存: Bytes / DbError / KeyBuilder / Op / SqlValue / SstEntry / SstScan / TableSchema
// ===========================================================================

namespace RykDb.Core

/// 索引キー構築の事前準備（文単位で1回だけ列名→位置を解決する）。
type internal IndexAccess =
    {
        Index: IndexSchema
        Columns: int list
        Primary: int list
    }

module internal RowAccess =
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
    let indexAndPrimaryIndices (schema: TableSchema) (index: IndexSchema) =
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
    let private fetchMaskOf (mask: Mask) (covered: Mask) =
        Array.init covered.Length (fun i -> i < mask.Length && mask.[i] && not covered.[i])

    /// マスクに列を足したコピーを返す（共有しているマスクを書き換えない）。
    let private widenMask (mask: Mask) (indices: int seq) =
        let copy = Array.copy mask

        for i in indices do
            if i >= 0 && i < copy.Length then
                copy.[i] <- true

        copy

    /// 被覆外の列をfetchするならscanMaskへ主キーを足す。
    let private scanMaskOf (mask: Mask) (primaryKey: int list) (needsFetch: bool) =
        if needsFetch then widenMask mask primaryKey else mask

    /// 索引スキャンで使うmaskと、本体からfetchする列のmaskを返す。
    /// <remarks>
    /// 索引キーには索引列 + 主キーが入っているので、その範囲内だけなら索引スキャンで完結する。
    /// 被覆外の列が必要な場合は、スキャン時に主キーを復号できるようscanMaskにPKを足し、
    /// fetchMaskに「必要かつ被覆外」の列を立てる。
    /// </remarks>
    let indexAccessMasks (schema: TableSchema) (index: IndexSchema) (mask: Mask) =
        indexAndPrimaryIndices schema index
        |> Result.map (fun positions ->
            let covered = coveredMaskOf schema positions
            let fetchMask = fetchMaskOf mask covered
            let needsFetch = fetchMask |> Array.exists id
            scanMaskOf mask schema.PrimaryKey needsFetch, fetchMask)

    /// txnスロットの行をマスクして返す。
    let maskedSlotRowOf (mask: Mask) (slot: Row option) = slot |> Option.map (Row.maskRow mask)

    /// 走査行の幅を検証して列配列にする。
    /// 空の行（列が不要な走査）は走査単位で共有する `unloadedRow` を使う。
    let private rowOfFixedWidth (unloadedRow: Row) (width: int) (row: Row) =
        if row.Length = width then
            ret row
        elif row.Length = 0 then
            ret unloadedRow
        else
            sprintf "行の幅が列数と一致しません（%d列、%d値）" width row.Length
            |> DbError.internalError
            |> err

    /// 走査Opの固定設定（走査中は不変）。
    type private ScanPullConfig =
        {
            Width: int
            UnloadedRow: Row
            Take: SstEntry -> bool
        }

    /// 走査の1ステップを進め、不要な行はスキップする（pull側）。
    let rec private opOfScanPullState (configObj: obj) (currentObj: obj) =
        let config = unbox<ScanPullConfig> configObj
        let current = unbox<SstScan> currentObj

        match SstScan.nextStep current with
        | SstStepError e ->
            SstScan.dispose current
            OpStep.OpError e
        | SstStepDone -> OpStep.OpDone
        | SstStepEntry(e, rest) ->
            if not (config.Take e) then
                SstScan.dispose rest
                OpStep.OpDone
            else
                match SstEntry.value e with
                | ValueSome row ->
                    match rowOfFixedWidth config.UnloadedRow config.Width row with
                    | Ok values -> OpStep.OpRow(values, Op.ofState configObj (box rest) opOfScanPullState)
                    | Error e ->
                        SstScan.dispose rest
                        OpStep.OpError e
                | ValueNone -> opOfScanPullState configObj (box rest)

    /// `SstScan` を `Op` に変換する。
    /// `take` がfalseになった時点で走査を打ち切る（キー昇順なので範囲の上限に使える）。
    /// <remarks>
    /// engineの走査はtombstoneを返さない契約（`StorageEngine.scanAtWith` が除外する。
    /// 回帰: `StorageEngine: 走査とポイント検索はtombstoneを返さない`）。
    /// 防御として `Value = None` は読み飛ばし、想定外の行幅は `InternalError` にする。
    /// 列が不要な走査の空行は、行ごとに配列を作らずこの走査で共有する読み取り専用の配列を返す。
    /// </remarks>
    let opOfScan (width: int) (take: SstEntry -> bool) (scan: SstScan) =
        let unloadedRow = Array.create width SqlValue.Unloaded

        let config =
            {
                Width = width
                UnloadedRow = unloadedRow
                Take = take
            }

        Op.ofState (box config) (box scan) opOfScanPullState

    /// 削除スロットの件数。
    let private deletionCountOf =
        List.fold (fun n (_, value: Row option) -> if value.IsNone then n + 1 else n) 0

    /// storeの読み取り上限（txnの削除分を足す）。
    /// 削除スロットはoverlayで出力から落ちるので、その分だけ余分に読む。
    let storeLimitFor (limit: int) (slots: (byte array * Row option) list) =
        if limit <= 0 then
            0
        else
            int (min (int64 System.Int32.MaxValue) (int64 limit + int64 (deletionCountOf slots)))

    /// txnスロットがあればmaskへ主キーを足す。
    let maskWithSlotsOf (mask: Mask) (slots: 'a list) (primaryKey: int list) =
        if List.isEmpty slots then
            mask
        else
            widenMask mask primaryKey

    /// 上限が無いか、キーが上限以下か。
    let private withinUpper (upperBytes: byte array option) (key: byte array) =
        upperBytes |> Option.forall (fun hb -> Bytes.compare key hb <= 0)

    /// 主キーのキーが範囲内か。
    let inKeyRange (lowerBytes: byte array) (upperBytes: byte array option) (key: byte array) =
        Bytes.compare key lowerBytes >= 0 && withinUpper upperBytes key

    /// txnの論理キーが降順走査の範囲 [lower, upperExclusive) に入るか。
    let private inDescRangeOf (lower: byte array option) (upperExclusive: byte array option) (key: byte array) =
        let aboveLower = lower |> Option.forall (fun l -> Bytes.compare key l >= 0)
        let belowUpper = upperExclusive |> Option.forall (fun u -> Bytes.compare key u < 0)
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

    /// 降順マージの固定設定（走査中は不変）。
    type private MergeDescConfig =
        {
            Limit: int
            SlotRow: Row -> Row
            StoreKeyOf: SstEntry -> byte array
            EntryOf: SstEntry -> Result<Row, DbError>
        }

    /// 降順マージの1ステップ状態。
    type private MergeDescState =
        {
            Count: int
            Slots: (byte array * Row option) list
            StoreHead: SstEntry option
            Scan: SstScan
        }

    /// 逆順のストア走査と txn の書き込みをキー降順で1ステップずつマージする（pull側）。
    /// txnの行が同じキーにあればそちらを優先し、tombstone はストア行を抑止する。
    /// 行を返すときは状態だけを差し替えた `Op` を継続にする（行ごとのクロージャを避ける）。
    let rec private mergeDescStep (configObj: obj) (stateObj: obj) =
        let config = unbox<MergeDescConfig> configObj
        let state = unbox<MergeDescState> stateObj

        if config.Limit > 0 && state.Count >= config.Limit then
            SstScan.dispose state.Scan
            OpStep.OpDone
        else
            match state.StoreHead with
            | Some e -> mergeDescStoreHead configObj config state e
            | None -> mergeDescScan configObj config state

    /// ストア側の先頭エントリとtxnスロットをマージする1ステップ。
    and private mergeDescStoreHead (configObj: obj) (config: MergeDescConfig) (state: MergeDescState) (e: SstEntry) =
        match state.Slots with
        | [] -> mergeDescStoreRow configObj config state e [] None
        | (slotKey, slotValue) :: rest ->
            let storeKey = config.StoreKeyOf e
            let order = Bytes.compare slotKey storeKey

            if order > 0 then
                mergeDescSlotValue configObj config state slotValue rest (Some e)
            elif order < 0 then
                mergeDescStoreRow configObj config state e state.Slots None
            else
                mergeDescSlotValue configObj config state slotValue rest None

    /// ストア側エントリを復号して1行を返す（失敗時は走査を閉じる）。
    and private mergeDescStoreRow
        (configObj: obj)
        (config: MergeDescConfig)
        (state: MergeDescState)
        (e: SstEntry)
        (slots: (byte array * Row option) list)
        (storeHead: SstEntry option)
        =
        match config.EntryOf e with
        | Ok row -> OpStep.OpRow(row, mergeDescNext configObj (state.Count + 1) slots storeHead state.Scan)
        | Error err ->
            SstScan.dispose state.Scan
            OpStep.OpError err

    /// txnスロットの値を出力するか、削除なら次へ進む。
    and private mergeDescSlotValue
        (configObj: obj)
        (config: MergeDescConfig)
        (state: MergeDescState)
        (slotValue: Row option)
        (rest: (byte array * Row option) list)
        (storeHead: SstEntry option)
        =
        match slotValue with
        | Some row ->
            OpStep.OpRow(config.SlotRow row, mergeDescNext configObj (state.Count + 1) rest storeHead state.Scan)
        | None ->
            mergeDescStep
                configObj
                (box
                    { state with
                        Slots = rest
                        StoreHead = storeHead
                    })

    /// ストア走査を1段進め、残るtxnスロットを出力する1ステップ。
    and private mergeDescScan (configObj: obj) (config: MergeDescConfig) (state: MergeDescState) =
        match SstScan.nextStep state.Scan with
        | SstStepEntry(e, rest) ->
            mergeDescStep
                configObj
                (box
                    { state with
                        StoreHead = Some e
                        Scan = rest
                    })
        | SstStepDone -> mergeDescRemainingSlots configObj config state
        | SstStepError e ->
            SstScan.dispose state.Scan
            OpStep.OpError e

    /// ストア走査が終わったあと、残るtxnスロットをキー降順に出力する1ステップ。
    and private mergeDescRemainingSlots (configObj: obj) (config: MergeDescConfig) (state: MergeDescState) =
        match state.Slots with
        | [] ->
            SstScan.dispose state.Scan
            OpStep.OpDone
        | (_, None) :: rest ->
            mergeDescStep
                configObj
                (box
                    { state with
                        Slots = rest
                        StoreHead = None
                    })
        | (_, Some row) :: rest ->
            OpStep.OpRow(config.SlotRow row, mergeDescNext configObj (state.Count + 1) rest None state.Scan)

    /// 降順マージの継続Opを作る（状態だけを差し替える）。
    and private mergeDescNext
        (configObj: obj)
        (count: int)
        (slots: (byte array * Row option) list)
        (storeHead: SstEntry option)
        (scan: SstScan)
        =
        Op.ofState
            configObj
            (box
                {
                    Count = count
                    Slots = slots
                    StoreHead = storeHead
                    Scan = scan
                })
            mergeDescStep

    /// 逆順のストア走査と txn の書き込みをマージするOpを作る。
    let mergeDescSlotsOp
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

        let config =
            {
                Limit = limit
                SlotRow = slotRow
                StoreKeyOf = storeKeyOf
                EntryOf = entryOf
            }

        let state =
            {
                Count = 0
                Slots = slots
                StoreHead = None
                Scan = scan
            }

        Op.ofState (box config) (box state) mergeDescStep

    /// 降順走査の境界を符号化する（lowerはそのまま、upperは等値prefixの排他境界）。
    let descBoundsOf (lower: SqlValue array option) (upper: SqlValue array option) =
        result {
            let! lowerLogical =
                match lower with
                | Some values -> KeyBuilder.ofValues values |> Result.map Some
                | None -> ret None

            let! upperExclusive =
                match upper with
                | Some values ->
                    KeyBuilder.ofValues values
                    |> Result.map (KeyBuilder.equalityPrefixUpper >> Some)
                | None -> ret None

            return lowerLogical, upperExclusive
        }
