// ===========================================================================
// SstEntry / SstScan / SstMerge — SSTableの1エントリと遅延走査・k-way merge。
// 走査はone-shot（同じ値のnextを2回呼ばない）。
// ===========================================================================

namespace RykDb.Core

/// SSTableブロック内の値タグ。
/// `RawSstValue.Buffer.[Offset]` の先頭1バイトがこのタグ。
module internal SstValueTag =
    /// 削除tombstone。
    [<Literal>]
    let Tombstone = 0uy

    /// 値が存在する。
    [<Literal>]
    let Value = 1uy

    /// タグの符号化長（バイト）。
    [<Literal>]
    let TagBytes = 1

/// SSTableブロック内の符号化された値の位置。
/// `Buffer.[Offset]` が削除タグ（0 = tombstone / 1 = 値）で、続きが値本体。
/// ブロックのバッファを参照するので、スライスを持つ間はバッファがGCされない。
type internal RawSstValue =
    {
        Buffer: byte array
        Offset: int
        Length: int
    }

/// SSTableの1エントリ。
type internal SstEntry =
    {
        Key: byte array
        SeqNo: SeqNo
        /// Noneが削除tombstone（復号済みの値）
        Value: SqlValue array option
        /// 符号化されたままの値（compaction用。`Value` とどちらか一方だけが有効）
        RawValue: RawSstValue option
    }

module internal SstEntry =
    /// 復号済みの値を持つエントリを作る。
    let make (key: byte array) (seqNo: SeqNo) (value: SqlValue array option) =
        {
            Key = key
            SeqNo = seqNo
            Value = value
            RawValue = None
        }

    /// 復号せずに値スライスを保持するエントリ（compaction用）。
    let makeRaw (key: byte array) (seqNo: SeqNo) (raw: RawSstValue) =
        {
            Key = key
            SeqNo = seqNo
            Value = None
            RawValue = Some raw
        }

    /// キーを差し替えたエントリ（SeqNoと値はそのまま）。
    let withKey (newKey: byte array) (e: SstEntry) = { e with Key = newKey }

    /// キー。
    let key (e: SstEntry) = e.Key

    /// SeqNo。
    let seqNo (e: SstEntry) = e.SeqNo

    /// 復号済みの値（Noneはtombstone）。
    let value (e: SstEntry) = e.Value

    /// 並び。
    /// キー昇順・同一キーはSeqNo降順（新しい版が先）。
    /// 定義は `KeyOrder.compare` に1つだけ置く。
    let compare (a: SstEntry) (b: SstEntry) =
        KeyOrder.compare a.Key a.SeqNo b.Key b.SeqNo

    let isDelete (e: SstEntry) =
        match e.RawValue with
        | Some raw -> raw.Length > 0 && raw.Buffer.[raw.Offset] = SstValueTag.Tombstone
        | None -> e.Value.IsNone

    /// 値部分の正確な符号化長。
    let encodedValueLength (e: SstEntry) =
        let seqLength = Writer.varintLength e.SeqNo

        match e.RawValue with
        | Some raw -> seqLength + raw.Length
        | None ->
            match e.Value with
            | None -> seqLength + SstValueTag.TagBytes + ValueCodec.encodedValuesLength [||]
            | Some values -> seqLength + SstValueTag.TagBytes + ValueCodec.encodedValuesLength values

    /// 値部分を出力配列へ直接書く。
    /// 次の位置を返す。
    let writeValueTo (out: byte array) (pos: int) (e: SstEntry) =
        let pos = Writer.writeVarintTo out pos e.SeqNo

        match e.RawValue with
        | Some raw ->
            Array.blit raw.Buffer raw.Offset out pos raw.Length
            ret (pos + raw.Length)
        | None ->
            match e.Value with
            | None ->
                out.[pos] <- SstValueTag.Tombstone
                ValueCodec.writeValuesTo out (pos + SstValueTag.TagBytes) [||]
            | Some values ->
                out.[pos] <- SstValueTag.Value
                ValueCodec.writeValuesTo out (pos + SstValueTag.TagBytes) values

    /// SeqNoのvarintをデコードする本体。
    [<TailCall>]
    let rec private readSeqNoLoop (shift: int) (acc: uint64) (c: Cursor) =
        if shift > 63 || Cursor.pos c >= Cursor.endPos c then
            ValueNone
        else
            let b = (Cursor.data c).[Cursor.pos c]
            let payload = b &&& 0x7Fuy

            if shift = 63 && payload > 1uy then
                ValueNone
            else
                let acc = acc ||| (uint64 payload <<< shift)
                let next = Cursor.advance 1 c

                if b &&& 0x80uy <> 0uy then
                    readSeqNoLoop (shift + 7) acc next
                else
                    ValueSome struct (acc, next)

    /// varintのSeqNoを読む。
    let private readSeqNo = readSeqNoLoop 0 0UL

    /// エントリのヘッダ（SeqNoと削除タグ）を読む。
    let private decodeHeader (c: Cursor) =
        match readSeqNo c with
        | ValueNone -> err (DbError.corruption "Sstable: SeqNoのvarintが不正です")
        | ValueSome struct (seqNo, c) ->
            if Cursor.pos c >= Cursor.endPos c then
                err (DbError.corruption "Sstable: 値タグがありません")
            else
                let tag = (Cursor.data c).[Cursor.pos c]
                ret (seqNo, tag, Cursor.advance 1 c)

    /// 削除タグと値本体を復号する。
    let private decodePayload (seqNo: SeqNo) (tag: byte) (c: Cursor) =
        result {
            let! values, _ = ValueCodec.readValues c

            if tag = SstValueTag.Tombstone then
                return seqNo, None
            elif tag = SstValueTag.Value then
                return seqNo, Some values
            else
                return! err (sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption)
        }

    /// 値部分を復元する。
    /// キーは呼び出し側が付ける。
    let decodeValue (data: byte array) =
        Cursor.create data
        |> decodeHeader
        >>= fun (seqNo, tag, c) -> decodePayload seqNo tag c

    /// 値部分をカーソルから直接復元する。
    /// `length` バイトを消費した次のカーソルも返す。
    /// 値の一時配列を作らずにブロックを読み進められる。
    let decodeValueAt (length: int) (c: Cursor) =
        Cursor.splitAt length c
        >>= fun (value, rest) ->
            decodeHeader value
            >>= fun (seqNo, tag, payload) -> decodePayload seqNo tag payload
            |> Result.map (fun (seqNo, decoded) -> seqNo, decoded, rest)

    /// 値を復号せず、削除タグだけ見て空の行を返す。
    /// 列が1つも不要なクエリ（COUNT(*) など）用。
    /// `length` バイトを消費した次のカーソルも返す。
    let decodeSkippedValueAt (length: int) (c: Cursor) =
        Cursor.splitAt length c
        >>= fun (value, rest) ->
            match decodeHeader value with
            | Ok(seqNo, SstValueTag.Tombstone, _) -> ret (seqNo, None, rest)
            | Ok(seqNo, SstValueTag.Value, _) -> ret (seqNo, Some Array.empty<SqlValue>, rest)
            | Ok(_, tag, _) -> err (sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption)
            | Error e -> err e

    /// 列マスクに従って値を復号する。
    /// `mask` がfalseの列は `SqlValue.Unloaded` を置き、値本体を読み飛ばす。
    /// `keepsNothing` は「どの列も必要ない」の事前計算（行ごとにforallしない）。
    let decodeMaskedValueAt (mask: bool array) (keepsNothing: bool) (length: int) (c: Cursor) =
        Cursor.splitAt length c
        >>= fun (value, rest) ->
            match decodeHeader value with
            | Ok(seqNo, SstValueTag.Tombstone, _) -> ret (seqNo, None, rest)
            | Ok(seqNo, SstValueTag.Value, payload) ->
                if keepsNothing then
                    ret (seqNo, Some(Array.create mask.Length SqlValue.Unloaded), rest)
                else
                    ValueCodec.readValuesMasked mask payload
                    |> Result.map (fun (values, _) -> seqNo, Some values, rest)
            | Ok(_, tag, _) -> err (sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption)
            | Error e -> err e

    /// 符号化された値の位置を返す（復号しない）。
    /// `length` バイトを消費した次のカーソルも返す。
    let decodeRawValueAt (length: int) (c: Cursor) =
        Cursor.splitAt length c
        >>= fun (value, rest) ->
            decodeHeader value
            >>= fun (seqNo, tag, payload) ->
                if tag <> SstValueTag.Tombstone && tag <> SstValueTag.Value then
                    err (sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption)
                else
                    let rawStart = Cursor.pos payload - 1

                    ret (
                        seqNo,
                        {
                            Buffer = Cursor.data value
                            Offset = rawStart
                            Length = Cursor.endPos value - rawStart
                        },
                        rest
                    )

    /// 符号化された値を復号する（復号済みならそのまま）。
    let decoded (e: SstEntry) =
        match e.RawValue with
        | None -> ret e.Value
        | Some raw ->
            if raw.Length < 1 || raw.Offset < 0 || raw.Offset > raw.Buffer.Length - raw.Length then
                err (DbError.corruption "Sstable: 値スライスが不正です")
            else
                let tag = raw.Buffer.[raw.Offset]

                if tag = SstValueTag.Tombstone then
                    ret None
                elif tag = SstValueTag.Value then
                    Cursor.createSlice raw.Buffer (raw.Offset + 1) (raw.Length - 1)
                    >>= (ValueCodec.readValues >> Result.map (fst >> Some))
                else
                    err (sprintf "Sstable: 不明な値タグ%d" (int tag) |> DbError.corruption)

    /// 1エントリの符号化後のおおよそのバイト数。
    /// compactionの出力をバイト幅で分けるための見積りで、実際のSSTableサイズとは厳密には一致しない。
    let approximateBytes (e: SstEntry) =
        let valueTotal =
            match e.RawValue with
            | Some raw -> Writer.varintLength e.SeqNo + raw.Length
            | None ->
                match e.Value with
                | None -> 2
                | Some vs -> Array.sumBy ValueCodec.approximateBytes vs + 4

        e.Key.Length + valueTotal

/// SSTableの遅延走査。
/// `next` を呼ぶまでデータブロックを読まず、呼び出しごとに必要なブロックを最大8個まとめて読み、
/// 解析は1個ずつ行う。
/// ブロックのチェックサムや内容の検証に失敗した場合は、そのブロックを読む `next` が `Error` を返す。
/// `Sstable.openPartial` はfooterやメタデータを検証するが、
/// まだ読んでいないデータブロックは検証しない。
type internal SstScan =
    /// ステップ関数と、途中で捨てられたときの後始末（ファイルを持つ走査だけが使う）。
    | SstScan of (unit -> Result<(SstEntry * SstScan) option, DbError>) * (unit -> unit)
    /// 配列内の次の1件を返す状態。
    /// 1件ごとにクロージャを作らず、位置だけを進める。
    | ArrayScan of
        SstEntry array *
        int *
        int *
        int *
        (int -> Result<(SstEntry * SstScan) option, DbError>) *
        (unit -> unit)
    /// 呼び出し側の状態を共有ステップ関数で進める走査。
    /// 行ごとにクロージャを作らず、状態だけを差し替える。
    | StateScan of obj * (obj -> Result<(SstEntry * SstScan) option, DbError>) * (obj -> unit)
    /// 下流scanと述語リストを保持するfilter。
    /// 述語を1つの継続にまとめ、通過行ごとにFilterScanを積み直さない。
    | FilterScan of SstScan * (SstEntry -> bool) list
    /// ScanScopeに登録された走査。nextのたびに最新のcontinuationを登録し直す。
    | ScopedScan of SstScan * ScanScope * obj

    interface System.IDisposable with
        member this.Dispose() =
            match this with
            | ArrayScan(_, _, _, _, _, close) -> close ()
            | FilterScan(inner, _) -> (inner :> System.IDisposable).Dispose()
            | StateScan(state, _, close) -> close state
            | ScopedScan(_, scope, key) -> scope.Release key
            | SstScan(_, close) -> close ()

module internal SstScan =
    /// ステップ関数から走査を作る（資源は持たない）。
    let ofStep (step: unit -> Result<(SstEntry * SstScan) option, DbError>) = SstScan(step, ignore)

    /// ファイルなど資源を持つステップ走査を作る。
    /// `Dispose` で `close` を呼ぶので、途中で捨ててもハンドルが残らない。
    let ofStepWithClose (step: unit -> Result<(SstEntry * SstScan) option, DbError>) (close: unit -> unit) =
        SstScan(step, close)

    /// 配列走査を作る。
    let ofArray
        (entries: SstEntry array)
        (pos: int)
        (count: int)
        (limit: int)
        (loadNext: int -> Result<(SstEntry * SstScan) option, DbError>)
        (close: unit -> unit)
        =
        ArrayScan(entries, pos, count, limit, loadNext, close)

    /// 状態付き走査を作る。
    /// `StateScan` は異なる状態型を1つの型で持つため内部では `obj` を使うが、
    /// キャストはこの関数の中だけに閉じ込める（呼び出し側は型付きのまま書ける）。
    let ofState<'s> (state: 's) (step: 's -> Result<(SstEntry * SstScan) option, DbError>) (close: 's -> unit) =
        StateScan(box state, (fun o -> step (unbox<'s> o)), (fun o -> close (unbox<'s> o)))

    /// filter走査を作る。
    let ofFilter (predicate: SstEntry -> bool) (scan: SstScan) = FilterScan(scan, [ predicate ])

    /// スコープ登録された走査を作る。
    let ofScoped (key: obj) (scope: ScanScope) (scan: SstScan) = ScopedScan(scan, scope, key)

    /// 終端（これ以上要素は無い）。
    let Empty = ofStep (fun () -> ret None)

    /// 台帳から登録を外して閉じる。
    let private releaseScope =
        function
        | Some(scope: ScanScope, key: obj) -> scope.Release key
        | None -> ()

    /// 残りの走査を台帳の最新版へ差し替える。
    let private finishScoped (e: SstEntry) (scope: (ScanScope * obj) option) (scan: SstScan) =
        match scope with
        | None -> ret (Some(e, scan))
        | Some(scope, key) ->
            scope.Register(key, scan :> System.IDisposable)
            ret (Some(e, ofScoped key scope scan))

    /// 述語をすべて満たすか（行ごとのクロージャを作らない）。
    [<TailCall>]
    let rec private allPass (predicates: (SstEntry -> bool) list) (e: SstEntry) =
        match predicates with
        | [] -> true
        | predicate :: rest -> if predicate e then allPass rest e else false

    /// 次の1件。
    /// Noneは終端。
    /// フィルタの継続は述語リストとして持ち、すべての再帰呼び出しを末尾に置く。
    [<TailCall>]
    let rec private nextWithFilters (filters: (SstEntry -> bool) list) (scope: (ScanScope * obj) option) =
        function
        | FilterScan(inner, predicates) ->
            match filters with
            | [] -> nextWithFilters predicates scope inner
            | _ -> nextWithFilters (predicates @ filters) scope inner
        | SstScan(step, _) -> continueWith filters scope (step ())
        | ArrayScan(entries, pos, count, limit, loadNext, close) ->
            if limit > 0 && count >= limit then
                close ()
                releaseScope scope
                ret None
            elif pos < entries.Length then
                continueWith
                    filters
                    scope
                    (ret (Some(entries.[pos], ofArray entries (pos + 1) (count + 1) limit loadNext close)))
            else
                continueWith filters scope (loadNext count)
        | StateScan(state, step, _) -> continueWith filters scope (step state)
        | ScopedScan(inner, scanScope, key) -> nextWithFilters filters (Some(scanScope, key)) inner

    /// 下流scanの結果に、積んだ述語を順に適用する。
    /// すべて通れば、残りの走査にも同じ述語を付け直して返す。
    and [<TailCall>] private continueWith (filters: (SstEntry -> bool) list) (scope: (ScanScope * obj) option) =
        function
        | Error e ->
            releaseScope scope
            err e
        | Ok None ->
            releaseScope scope
            ret None
        | Ok(Some(e, rest)) ->
            match filters with
            | [] -> finishScoped e scope rest
            | _ ->
                if allPass filters e then
                    finishScoped e scope (FilterScan(rest, filters))
                else
                    nextWithFilters filters scope rest

    /// 次のエントリを返す（フィルタなしの通常入口）。
    let next (scan: SstScan) = nextWithFilters [] None scan

    /// 明示的に資源を解放する（終端・エラー後の呼び出しも安全）。
    let dispose (scan: SstScan) = (scan :> System.IDisposable).Dispose()

    /// 走査の続きに同じ後始末を付ける。
    let rec private wrapWithResource (release: unit -> unit) (current: SstScan) =
        ofStepWithClose
            (fun () ->
                match next current with
                | Ok None ->
                    release ()
                    ret None
                | Ok(Some(e, rest)) -> ret (Some(e, wrapWithResource release rest))
                | Error e ->
                    release ()
                    err e)
            (fun () ->
                dispose current
                release ())

    /// 走査に追加の資源（Version pinのleaseなど）を結び付ける。
    /// 資源はDispose・自然終端・エラーのいずれでも1回だけ解放する
    /// （冪等な `ScanScope.Release` に任せる）。
    /// 続きにも同じ後始末を付けるので、途中で捨てられた走査からも解放される。
    let withResource (resource: System.IDisposable) (scan: SstScan) =
        let holder = ScanScope()
        let key = obj ()
        holder.Register(key, resource)
        wrapWithResource (fun () -> holder.Release key) scan

    /// 走査を使い、成功・失敗・例外のいずれでもDisposeする。
    /// 開いた走査を全件読み切る用途で使う。
    let withScan (f: SstScan -> Result<'a, DbError>) (scan: SstScan) =
        try
            f scan
        finally
            dispose scan

    /// 走査をScanScopeに登録する。
    /// 途中で消費者が止まっても、ScanScope.DisposeAllが最新のcontinuationを閉じる。
    let scoped (scope: ScanScope) (scan: SstScan) =
        let key = obj ()
        scope.Register(key, scan :> System.IDisposable)
        ofScoped key scope scan

    /// 1件を返す走査。
    /// 続き（rest）は次を要求されるまで組み立てない
    /// （ここで組み立てると1回のnextがブロック全体を辿ってしまい、遅延にならない）。
    let emit (rest: unit -> SstScan) (e: SstEntry) =
        ofStep (fun () -> Some(e, rest ()) |> ret)

    /// 残りを配列へ畳む本体（壊れたブロックに当たったらその場でError）。
    [<TailCall>]
    let rec private drainToArray (acc: SstEntry list) (cur: SstScan) =
        match next cur with
        | Ok None -> List.rev acc |> Array.ofList |> ret
        | Ok(Some(e, nxt)) -> drainToArray (e :: acc) nxt
        | Error e -> err e

    /// 残りを配列に畳む（壊れたブロックに当たったらその場でError）。
    let toArray (scan: SstScan) = withScan (drainToArray []) scan

    /// 条件を満たすエントリだけを返す走査。
    /// 条件を満たさない間は次のエントリを読み進める（ブロック単位のまま）。
    let filter (predicate: SstEntry -> bool) (scan: SstScan) = ofFilter predicate scan

/// k-way mergeの1ソース。
/// 先頭を1件読んだ状態を表す。
[<Struct>]
type internal MergeHead =
    {
        /// ソースの識別子（完全に同じエントリが複数あるときの順序を安定させる）。
        Source: int
        Entry: SstEntry
        Scan: SstScan
    }

/// 左偏木のノード。
/// rankは右スパインの長さ。
type internal MergeNode =
    | MergeEmpty
    | MergeNode of int * MergeHead * MergeNode * MergeNode

/// 開いたソースのk-way merge。
/// <remarks>
/// 値として持ち回れる（1件読むたびに新しい `SstMerge` を返す）。
/// ヒープは左偏木で、`descend` を明示スタックにして自己再帰を消す。
/// 比較は `SstEntry.compare`（キー昇順・同一キーはSeqNo降順）。
/// 完全に同じエントリが複数ソースにある場合はソース順で安定させる。
/// 壊れたブロックは「そのソースの次を読む」時点でErrorになる。
/// </remarks>
type internal SstMerge = private SstMerge of descending: bool * MergeNode

module internal SstMerge =
    /// 空のマージ（すぐ終端）。
    let Empty = SstMerge(false, MergeEmpty)

    /// 空の逆順マージ（キー降順）。
    let EmptyDesc = SstMerge(true, MergeEmpty)

    /// 逆順のキー比較（同一キーは0）。
    let private compareDescendingKeys (a: SstEntry) (b: SstEntry) =
        let c = Bytes.compare (SstEntry.key a) (SstEntry.key b)
        if c = 0 then 0 else -c

    /// エントリ順（同一ならソース順）でヘッドを比較する。
    /// 逆順ではキーだけを降順にし、同一キー内のSeqNo順は問わない
    /// （`EngineScan`が同一キーをまとめて最新版を選ぶ）。
    let private compareHead (descending: bool) (a: MergeHead) (b: MergeHead) =
        let order =
            if descending then
                compareDescendingKeys a.Entry b.Entry
            else
                SstEntry.compare a.Entry b.Entry

        if order <> 0 then order else compare a.Source b.Source

    /// 右スパインをpickedへ移しながら2つのヒープを合成する。
    [<TailCall>]
    let rec private descendMerge
        (descending: bool)
        (picked: (MergeHead * MergeNode) list)
        (a: MergeNode)
        (b: MergeNode)
        =
        match a, b with
        | MergeEmpty, heap
        | heap, MergeEmpty -> picked, heap
        | MergeNode(_, ha, _, _), MergeNode(_, hb, _, _) when compareHead descending ha hb > 0 ->
            descendMerge descending picked b a
        | MergeNode(_, ha, left, right), _ -> descendMerge descending ((ha, left) :: picked) right b

    /// 左偏木のrank（右スパインの長さ）。
    let private rank =
        function
        | MergeEmpty -> 0
        | MergeNode(r, _, _, _) -> r

    /// rankの小さい側を右に置いてノードを作る。
    let private node (head: MergeHead) (left: MergeNode) (right: MergeNode) =
        if rank left >= rank right then
            MergeNode(rank right + 1, head, left, right)
        else
            MergeNode(rank left + 1, head, right, left)

    /// 右スパインを積んだ経路からヒープを組み直す。
    let private rebuildHeap = List.fold (fun acc (h, left) -> node h left acc)

    /// 1つのヘッドを挿入しながら右スパインを辿る。
    [<TailCall>]
    let rec private descendPush (picked: (MergeHead * MergeNode) list) (descending: bool) (head: MergeHead) =
        function
        | MergeEmpty -> rebuildHeap (MergeNode(1, head, MergeEmpty, MergeEmpty)) picked
        | MergeNode(_, h, left, right) as current ->
            if compareHead descending head h > 0 then
                descendPush ((h, left) :: picked) descending head right
            else
                rebuildHeap (node head MergeEmpty current) picked

    /// 単一のヘッドをヒープへ追加する。
    /// singletonを作って汎用mergeに通すより、右スパインの更新1回で済む。
    let private push = descendPush []

    /// 先頭を1件読んだソースを登録する。
    let private insertWith (descending: bool) (source: int) (entry: SstEntry) (scan: SstScan) (SstMerge(_, heap)) =
        let head =
            {
                Source = source
                Entry = entry
                Scan = scan
            }

        SstMerge(descending, push descending head heap)

    /// 先頭を1件読んだソースを登録する（昇順）。
    let insert (source: int) (entry: SstEntry) (scan: SstScan) (merge: SstMerge) =
        insertWith false source entry scan merge

    /// 走査の先頭1件をマージのソースとして登録する。
    let private ofScanEntry (descending: bool) (source: int) (scan: SstScan) =
        match SstScan.next scan with
        | Ok None -> ret (SstMerge(descending, MergeEmpty))
        | Ok(Some(entry, rest)) -> ret (insertWith descending source entry rest (SstMerge(descending, MergeEmpty)))
        | Error e -> err e

    /// 2つの左偏ヒープを合成する。
    let private mergeHeaps (descending: bool) (first: MergeNode) (second: MergeNode) =
        let picked, rest = descendMerge descending [] first second
        List.fold (fun acc (head, left) -> node head left acc) rest picked

    /// 2つのマージヒープを統合する。
    let private unionHeaps (SstMerge(descending, a)) (SstMerge(_, b)) =
        SstMerge(descending, mergeHeaps descending a b)

    /// スキャンを順に追加する本体。
    [<TailCall>]
    let rec private addScans (descending: bool) (i: int) (merge: SstMerge) (scans: SstScan array) =
        if i >= scans.Length then
            ret merge
        else
            match ofScanEntry descending i scans.[i] with
            | Ok more -> addScans descending (i + 1) (unionHeaps merge more) scans
            | Error e -> err e

    /// 複数のスキャンをまとめて登録する（昇順）。
    let ofScans (scans: SstScan array) = addScans false 0 Empty scans

    /// 複数のスキャンをまとめて登録する（キー降順）。
    let ofScansDesc (scans: SstScan array) = addScans true 0 EmptyDesc scans

    /// ヒープのノードをスタックで辿って閉じる。
    [<TailCall>]
    let rec private disposeMergeNodes =
        function
        | [] -> ()
        | MergeEmpty :: rest -> disposeMergeNodes rest
        | MergeNode(_, head, left, right) :: rest ->
            SstScan.dispose head.Scan
            disposeMergeNodes (left :: right :: rest)

    /// ヒープが持つソースをすべて閉じる。
    let dispose (SstMerge(_, heap)) = disposeMergeNodes [ heap ]

    /// 先頭のエントリ（取り出さない）。
    /// 空ならNone。
    let top (SstMerge(_, heap)) =
        match heap with
        | MergeEmpty -> None
        | MergeNode(_, head, _, _) -> Some head.Entry

    /// 先頭を取り出し、そのソースを1件進める。
    /// 進めた先が壊れていればError（取り出したエントリは捨てる）。
    /// ヒープはもう使えないので、残りのソースも閉じる。
    let next (SstMerge(descending, heap)) =
        match heap with
        | MergeEmpty -> ret None
        | MergeNode(_, head, left, right) ->
            match SstScan.next head.Scan with
            | Error e ->
                dispose (SstMerge(descending, heap))
                err e
            | Ok None -> ret (Some(head.Entry, SstMerge(descending, mergeHeaps descending left right)))
            | Ok(Some(entry, rest)) ->
                let advanced =
                    {
                        Source = head.Source
                        Entry = entry
                        Scan = rest
                    }

                let restHeap = mergeHeaps descending left right |> push descending advanced
                ret (Some(head.Entry, SstMerge(descending, restHeap)))
