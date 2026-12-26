// ===========================================================================
// Memtable — memtable（Entry・Treap・可視性つき探索）。
// 依存: Bytes / Cursor / DbError / Hashing / KeyOrder / LoadedRow / Reader / SqlValue / ValueCodec / Writer
// ===========================================================================

namespace RykDb.Core

/// memtableの1エントリ。
type internal Entry =
    {
        /// 論理keyspaceの接頭辞を含む物理キー
        Key: byte array
        /// 書き込みの論理時計。大きいほど新しい
        SeqNo: SeqNo
        /// ValueSomeが値、ValueNoneが削除tombstone
        Value: SqlValue array voption
    }

module internal Entry =
    /// 値を持つエントリを作る。
    let put (key: byte array) (seqNo: SeqNo) (value: SqlValue array) =
        {
            Key = key
            SeqNo = seqNo
            Value = ValueSome value
        }

    /// 削除tombstoneのエントリを作る。
    let delete (key: byte array) (seqNo: SeqNo) =
        {
            Key = key
            SeqNo = seqNo
            Value = ValueNone
        }

    /// エントリ列に含まれるSeqNoの最大値（空なら0）。
    let maxSeqNo (entries: Entry seq) =
        entries |> Seq.fold (fun acc e -> max acc e.SeqNo) 0UL

    /// 1エントリを長さ付きで符号化する。
    let private encodeEntry (e: Entry) =
        let header =
            Writer.build
                [
                    Writer.varint e.SeqNo
                    Writer.bool e.Value.IsNone
                    Writer.lengthPrefixed e.Key
                ]

        match e.Value with
        | ValueSome values ->
            ValueCodec.writeValues values Writer.Empty
            |> Result.map (fun vw -> Writer.build [ Writer.writeBytes header; Writer.writeBytes (Writer.toArray vw) ])
        | ValueNone -> ret header
        |> Result.map (fun b -> Writer.build [ Writer.lengthPrefixed b ])

    /// 1エントリを復号する
    /// （フレームのチェックサムは呼び出し側で検証済み）。
    let private decodeEntry (data: byte array) =
        result {
            let c = Cursor.create data
            let! seqNo, c = Reader.readVarint c
            let! isDelete, c = Reader.readBool c
            let! key, c = Reader.readLengthPrefixed c

            let! value: SqlValue array voption =
                if isDelete then
                    ret ValueNone
                else
                    ValueCodec.readValues c |> Result.map (fun (values, _) -> ValueSome values)

            return
                {
                    Key = key
                    SeqNo = seqNo
                    Value = value
                }
        }

    /// transactionのエントリ列をWAL用のバイト列にする。
    let encodeBatch (txnId: TxnId) (entries: Entry array) =
        entries
        |> foldOk
            (fun w e -> encodeEntry e |> Result.map (fun bytes -> Writer.writeBytes bytes w))
            (Writer.Empty
             |> Writer.uint64BE (uint64 txnId)
             |> Writer.varint (uint64 entries.Length))
        |> Result.map Writer.toArray

    /// 長さ付きの1エントリを読んで、エントリと後続カーソルを返す。
    let private readOne (c: Cursor) =
        result {
            let! bs, c1 = Reader.readLengthPrefixed c
            let! e = decodeEntry bs
            return e, c1
        }

    /// WALのバイト列からtransaction番号とエントリ列を復元する。
    let decodeBatch (data: byte array) =
        result {
            let c = Cursor.create data
            let! rawTxnId, c = Reader.readUint64BE c
            let! count, c = Reader.readVarint c

            if count > uint64 System.Int32.MaxValue then
                return! sprintf "Wal: バッチのエントリ数が大きすぎます(%d)" count |> DbError.corruption |> err
            else
                let! items, _ = Reader.readItems readOne count c
                return LanguagePrimitives.UInt64WithMeasure<txnId> rawTxnId, List.toArray items
        }

/// 永続Treap。
/// 挿入は根から再構築して新しい木を返す（破壊的変更なし）。
/// 構造は「キー昇順・同一キーはSeqNo降順」で探索・全順序走査できる平衡木。
type internal Treap =
    {
        Entry: Entry
        Priority: uint64
        Left: Treap option
        Right: Treap option
    }

module internal Treap =
    /// キーの昇順、同一キーはSeqNoの降順（新しい版が先）。
    let private compareKeys (a: Entry) (b: Entry) =
        KeyOrder.compare a.Key a.SeqNo b.Key b.SeqNo

    /// 探索スタックを巻き戻し、左右の部分木を組み直す。
    [<TailCall>]
    let rec private unwind (target: Entry) (left: Treap option) (right: Treap option) =
        function
        | [] -> left, right
        | r :: rest ->
            if compareKeys r.Entry target < 0 then
                unwind target (Some { r with Right = left }) right rest
            else
                unwind target left (Some { r with Left = right }) rest

    /// 挿入位置へ向かって下降し、経路をスタックに積む。
    [<TailCall>]
    let rec private down (target: Entry) (stack: Treap list) =
        function
        | Some r ->
            if compareKeys r.Entry target < 0 then
                down target (r :: stack) r.Right
            else
                down target (r :: stack) r.Left
        | None -> unwind target None None stack

    /// スタックを積み直して部分木を再構築する。
    [<TailCall>]
    let rec private rebuild (stack: (Treap * bool) list) (node: Treap option) =
        match stack with
        | [] -> node
        | (r, wentLeft) :: rest ->
            if wentLeft then
                Some { r with Left = node }
            else
                Some { r with Right = node }
            |> rebuild rest

    /// 優先度に従って挿入位置を探し、ノードを組み込む。
    [<TailCall>]
    let rec private descend (e: Entry) (p: uint64) (stack: (Treap * bool) list) =
        function
        | Some r ->
            if p > r.Priority then
                let left, right = down e [] (Some r)

                Some
                    {
                        Entry = e
                        Priority = p
                        Left = left
                        Right = right
                    }
                |> rebuild stack
            else if compareKeys e r.Entry < 0 then
                descend e p ((r, true) :: stack) r.Left
            else
                descend e p ((r, false) :: stack) r.Right
        | None ->
            Some
                {
                    Entry = e
                    Priority = p
                    Left = None
                    Right = None
                }
            |> rebuild stack

    /// Treapの優先度。
    /// キーとSeqNoから決定的に導く。
    let private priority (e: Entry) =
        let h = Hashing.hashBytes e.Key
        Hashing.mix (h ^^^ e.SeqNo * 0x9E3779B97F4A7C15UL) |> Hashing.mix

    /// 1エントリを挿入した新しい根を返す。
    let insert (e: Entry) (root: Treap option) = descend e (priority e) [] root

    /// キーとSeqNoの上限から、可視な最小ノードを探す。
    [<TailCall>]
    let rec private ceiling (key: byte array) (bound: uint64) (best: Treap option) =
        function
        | Some r ->
            let c = Bytes.compare r.Entry.Key key

            if c > 0 then
                ceiling key bound (Some r) r.Left
            elif c < 0 then
                ceiling key bound best r.Right
            else if r.Entry.SeqNo <= bound then
                ceiling key bound (Some r) r.Left
            else
                ceiling key bound best r.Right
        | None -> best

    /// 可視な最新版を返す（ポイントルックアップ）。
    /// <remarks>
    /// 木はキー昇順・同一キーはSeqNo降順。
    /// `(キー, bound)` 以上で最小のノードを探し、見つかったノードのキーが一致すれば、
    /// それが可視な最新版である（対数時間）。
    /// </remarks>
    let tryFindVisible (key: byte array) (bound: uint64) (root: Treap option) =
        match ceiling key bound None root with
        | Some r when Bytes.compare r.Entry.Key key = 0 -> Some r.Entry
        | _ -> None

    /// 範囲走査の作業リスト。
    /// 探索中のノードと、「このエントリを結果に積む」という操作を交互に並べる。
    type internal Work =
        /// 探索するノード。Noneは「ここより先には対象がない」を意味する。
        | Visit of Treap option
        /// 結果に積むエントリ。
        | Emit of Entry

    /// 逆順走査の作業リスト。
    type internal DescWork =
        | VisitDesc of Treap option
        | EmitDesc of Entry

    /// 昇順走査の作業リストを1段進める（割当なし）。
    /// 見つかったエントリ・残りの作業・件数を返す。
    [<TailCall>]
    let rec ascStep (startKey: byte array) (limit: int) (work: Work list) (count: int) =
        match work with
        | [] -> struct (ValueNone, [], count)
        | _ when limit > 0 && count >= limit -> struct (ValueNone, [], count)
        | Emit e :: rest -> struct (ValueSome e, rest, count + 1)
        | Visit None :: rest -> ascStep startKey limit rest count
        | Visit(Some r) :: rest ->
            if Bytes.compare r.Entry.Key startKey < 0 then
                ascStep startKey limit (Visit r.Right :: rest) count
            else
                ascStep startKey limit (Visit r.Left :: Emit r.Entry :: Visit r.Right :: rest) count

    /// 降順走査の作業リストを1段進める（割当なし）。
    [<TailCall>]
    let rec descStep
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (work: DescWork list)
        (count: int)
        =
        match work with
        | [] -> struct (ValueNone, [], count)
        | _ when limit > 0 && count >= limit -> struct (ValueNone, [], count)
        | EmitDesc e :: rest -> struct (ValueSome e, rest, count + 1)
        | VisitDesc None :: rest -> descStep startKey endKey limit rest count
        | VisitDesc(Some r) :: rest ->
            match startKey with
            | Some k when Bytes.compare r.Entry.Key k < 0 ->
                descStep startKey endKey limit (VisitDesc r.Right :: rest) count
            | _ ->
                match endKey with
                | Some k when Bytes.compare r.Entry.Key k > 0 ->
                    descStep startKey endKey limit (VisitDesc r.Left :: rest) count
                | _ ->
                    descStep
                        startKey
                        endKey
                        limit
                        (VisitDesc r.Right :: EmitDesc r.Entry :: VisitDesc r.Left :: rest)
                        count

    /// startKey以降をキー昇順（同一キーはSeqNo降順）で遅延生成する。
    /// 状態は作業リスト（木の高さ分）と件数だけで、結果を溜めない。
    /// limitが0以下のときは上限なし。
    let rangeScan (startKey: byte array) (limit: int) (root: Treap option) =
        Seq.unfold
            (fun (struct (work, count)) ->
                match ascStep startKey limit work count with
                | struct (ValueNone, _, _) -> None
                | struct (ValueSome e, rest, count') -> Some(e, struct (rest, count')))
            (struct ([ Visit root ], 0))

    /// [startKey, endKey] をキー降順で遅延生成する。
    /// 同一キーのSeqNo順は保証しない（結合側で同じキーをまとめて最新版を選ぶ）。
    /// limitが0以下のときは上限なし。
    let rangeScanDesc (startKey: byte array option) (endKey: byte array option) (limit: int) (root: Treap option) =
        Seq.unfold
            (fun (struct (work, count)) ->
                match descStep startKey endKey limit work count with
                | struct (ValueNone, _, _) -> None
                | struct (ValueSome e, rest, count') -> Some(e, struct (rest, count')))
            (struct ([ VisitDesc root ], 0))

/// memtable走査の状態。
/// 作業リスト（木の高さ分）と出力件数だけを持ち、結果を溜めない。
/// `.fsi` で表現を隠す。
type internal MemScanState =
    | AscScan of startKey: byte array * limit: int * maskOpt: Mask option * work: Treap.Work list * count: int
    | DescScan of
        startKey: byte array option *
        endKey: byte array option *
        limit: int *
        maskOpt: Mask option *
        work: Treap.DescWork list *
        count: int

/// memtable走査の1ステップ（割当なしの構造体）。
[<Struct; NoEquality; NoComparison>]
type internal MemScanStep =
    | MemScanDone
    | MemScanEntry of entry: Entry * next: MemScanState

/// memtable。
/// 挿入は新しいmemtableを返す（破壊的変更をしない）。
/// 挿入前のスナップショットはそのまま残るため、読み取りは常に安全。
type internal Memtable =
    {
        Root: Treap option
        Count: int
        /// メモリ上限判定用の概算サイズ（管理メモリ。Treapノード・Entry・行配列・値を含む）
        ApproxBytes: int
    }

module internal Memtable =
    /// 空のmemtable。
    let Empty =
        {
            Root = None
            Count = 0
            ApproxBytes = 0
        }

    /// 所有権を移す: キーと行を複製する。
    /// <remarks>
    /// 木の探索は配列の中身に依存するので、挿入後に呼び出し側が書き換えると壊れる。
    /// </remarks>
    let private takeOwnership (given: Entry) =
        { given with
            Key = Array.copy given.Key
            Value = given.Value |> ValueOption.map Row.copyRow
        }

    /// memtableが1エントリを保持するのに要するヒープ上の概算サイズ。
    /// <remarks>
    /// Treapノード + Entry + キー配列 + 行配列と値の合計（64bit .NET前提の概算）。
    /// ファイルサイズの見積り（`SstEntry.approximateBytes`）とは別物。
    /// </remarks>
    let private managedBytes (e: Entry) =
        let rowBytes =
            match e.Value with
            | ValueSome values -> ValueCodec.managedRowBytes values
            | ValueNone -> 0

        48 + 40 + 24 + 24 + e.Key.Length + rowBytes

    /// 1エントリを挿入する。
    /// キーと行は複製して保持する。
    let insert (given: Entry) (mem: Memtable) =
        let e = takeOwnership given

        {
            Root = Treap.insert e mem.Root
            Count = mem.Count + 1
            ApproxBytes = mem.ApproxBytes + managedBytes e
        }

    /// 複数のエントリをまとめて挿入する。
    let apply (entries: Entry seq) (mem: Memtable) =
        Seq.fold (fun mem e -> insert e mem) mem entries

    /// 可視な最新版を返す（ポイントルックアップ）。
    let getVisible (key: byte array) (visible: uint64 option) (mem: Memtable) =
        let bound = Option.defaultValue System.UInt64.MaxValue visible
        Treap.tryFindVisible key bound mem.Root

    /// 列マスクを適用する（マスクなしなら同じEntryを返す）。
    let private maskEntryOf (maskOpt: Mask option) (e: Entry) =
        match maskOpt with
        | Some mask ->
            { e with
                Value = e.Value |> ValueOption.map (Row.maskRow mask)
            }
        | None -> e

    /// 昇順走査の作業リストを1段進め、走査状態へ包む。
    let private ascStep
        (startKey: byte array)
        (limit: int)
        (maskOpt: Mask option)
        (work: Treap.Work list)
        (count: int)
        =
        match Treap.ascStep startKey limit work count with
        | struct (ValueNone, _, _) -> MemScanDone
        | struct (ValueSome e, rest, count') ->
            MemScanEntry(maskEntryOf maskOpt e, AscScan(startKey, limit, maskOpt, rest, count'))

    /// 降順走査の作業リストを1段進め、走査状態へ包む。
    let private descStep
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (maskOpt: Mask option)
        (work: Treap.DescWork list)
        (count: int)
        =
        match Treap.descStep startKey endKey limit work count with
        | struct (ValueNone, _, _) -> MemScanDone
        | struct (ValueSome e, rest, count') ->
            MemScanEntry(maskEntryOf maskOpt e, DescScan(startKey, endKey, limit, maskOpt, rest, count'))

    /// 昇順走査を開始する（startKey以降・limit件。limitが0以下なら無制限）。
    let startRangeScan (startKey: byte array) (limit: int) (maskOpt: Mask option) (mem: Memtable) =
        AscScan(startKey, limit, maskOpt, [ Treap.Visit mem.Root ], 0)

    /// 降順走査を開始する。
    let startRangeScanDesc
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (maskOpt: Mask option)
        (mem: Memtable)
        =
        DescScan(startKey, endKey, limit, maskOpt, [ Treap.VisitDesc mem.Root ], 0)

    /// 走査を1段進める。
    let nextRangeScan (state: MemScanState) =
        match state with
        | AscScan(startKey, limit, maskOpt, work, count) -> ascStep startKey limit maskOpt work count
        | DescScan(startKey, endKey, limit, maskOpt, work, count) -> descStep startKey endKey limit maskOpt work count

    /// startKey以降をキー昇順（同一キーはSeqNo降順）で遅延生成する。
    /// limitが0以下のときは上限なし。
    let rangeScan (startKey: byte array) (limit: int) (mem: Memtable) = Treap.rangeScan startKey limit mem.Root

    /// [startKey, endKey] をキー降順で遅延生成する。
    /// 同一キーのSeqNo順は保証しない（結合側で同じキーをまとめて最新版を選ぶ）。
    /// limitが0以下のときは上限なし。
    let rangeScanDesc (startKey: byte array option) (endKey: byte array option) (limit: int) (mem: Memtable) =
        Treap.rangeScanDesc startKey endKey limit mem.Root

    /// エントリを1つも持たないか。
    let isEmpty (mem: Memtable) = mem.Count = 0

    /// 保持しているエントリ数
    /// （SSTable書き出し時のBloom filterの見積りに使う）。
    let count (mem: Memtable) = mem.Count

    /// 保持しているエントリの管理メモリ概算。
    let approxBytes (mem: Memtable) = mem.ApproxBytes
