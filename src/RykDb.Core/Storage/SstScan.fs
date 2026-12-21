// ===========================================================================
// SstScan / SstMerge — SSTableの遅延走査（one-shot）とk-way merge。
// 依存: Bytes / SstEntry
// ===========================================================================

namespace RykDb.Core

/// 走査の1ステップ（行ごとの `Result`・`Some`・組を作らない）。
[<Struct; NoEquality; NoComparison>]
type internal SstStep<'T> =
    | SstStepDone
    | SstStepError of error: DbError
    | SstStepEntry of entry: SstEntry * next: 'T

/// SSTableの遅延走査。
/// `next` を呼ぶまでデータブロックを読まず、呼び出しごとに必要なブロックを最大8個まとめて読み、
/// 解析は1個ずつ行う。
/// ブロックのチェックサムや内容の検証に失敗した場合は、そのブロックを読む `next` が `Error` を返す。
/// `Sstable.openPartial` はfooterやメタデータを検証するが、
/// まだ読んでいないデータブロックは検証しない。
type internal SstScan =
    /// ステップ関数と、途中で捨てられたときの後始末（ファイルを持つ走査だけが使う）。
    | SstScan of (unit -> SstStep<SstScan>) * (unit -> unit)
    /// 配列内の次の1件を返す状態。
    /// 1件ごとにクロージャを作らず、位置だけを進める。
    | ArrayScan of SstEntry array * int * int * int * (int -> SstStep<SstScan>) * (unit -> unit)
    /// 呼び出し側の状態を共有ステップ関数で進める走査。
    /// 行ごとにクロージャを作らず、状態だけを差し替える。
    | StateScan of obj * (obj -> SstStep<SstScan>) * (obj -> unit)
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
    let private ofStep (step: unit -> SstStep<SstScan>) = SstScan(step, ignore)

    /// ファイルなど資源を持つステップ走査を作る。
    /// `Dispose` で `close` を呼ぶので、途中で捨ててもハンドルが残らない。
    let ofStepWithClose (step: unit -> SstStep<SstScan>) (close: unit -> unit) = SstScan(step, close)

    /// 配列走査を作る。
    let ofArray
        (entries: SstEntry array)
        (pos: int)
        (count: int)
        (limit: int)
        (loadNext: int -> SstStep<SstScan>)
        (close: unit -> unit)
        =
        ArrayScan(entries, pos, count, limit, loadNext, close)

    /// 状態付き走査を作る。
    /// `StateScan` は異なる状態型を1つの型で持つため内部では `obj` を使うが、
    /// キャストはこの関数の中だけに閉じ込める（呼び出し側は型付きのまま書ける）。
    let ofState<'s> (state: 's) (step: 's -> SstStep<SstScan>) (close: 's -> unit) =
        StateScan(box state, (fun o -> step (unbox<'s> o)), (fun o -> close (unbox<'s> o)))

    /// `obj` 状態のまま渡す走査。
    /// 呼び出し側が型変換を関数内に閉じ込めることで、行ごとのアダプタクロージャを避ける。
    let ofObjState (state: obj) (step: obj -> SstStep<SstScan>) (close: obj -> unit) = StateScan(state, step, close)

    /// filter走査を作る。
    let private ofFilter (predicate: SstEntry -> bool) (scan: SstScan) = FilterScan(scan, [ predicate ])

    /// スコープ登録された走査を作る。
    let private ofScoped (key: obj) (scope: ScanScope) (scan: SstScan) = ScopedScan(scan, scope, key)

    /// 終端（これ以上要素は無い）。
    let Empty = ofStep (fun () -> SstStepDone)

    /// 台帳から登録を外して閉じる。
    let private releaseScope =
        function
        | Some(scope: ScanScope, key: obj) -> scope.Release key
        | None -> ()

    /// 残りの走査を台帳の最新版へ差し替える。
    let private finishScoped (e: SstEntry) (scope: (ScanScope * obj) option) (scan: SstScan) =
        match scope with
        | None -> SstStepEntry(e, scan)
        | Some(scope, key) ->
            scope.Register(key, scan :> System.IDisposable)
            SstStepEntry(e, ofScoped key scope scan)

    /// 述語をすべて満たすか（行ごとのクロージャを作らない）。
    [<TailCall>]
    let rec private allPass (predicates: (SstEntry -> bool) list) (e: SstEntry) =
        match predicates with
        | [] -> true
        | predicate :: rest -> if predicate e then allPass rest e else false

    /// 次の1件（割当なしの構造体ステップ）。
    /// フィルタの継続は述語リストとして持ち、すべての再帰呼び出しを末尾に置く。
    [<TailCall>]
    let rec private nextStepWithFilters (filters: (SstEntry -> bool) list) (scope: (ScanScope * obj) option) =
        function
        | FilterScan(inner, predicates) ->
            match filters with
            | [] -> nextStepWithFilters predicates scope inner
            | _ -> nextStepWithFilters (predicates @ filters) scope inner
        | SstScan(step, _) -> continueWith filters scope (step ())
        | ArrayScan(entries, pos, count, limit, loadNext, close) ->
            if limit > 0 && count >= limit then
                close ()
                releaseScope scope
                SstStepDone
            elif pos < entries.Length then
                continueWith
                    filters
                    scope
                    (SstStepEntry(entries.[pos], ofArray entries (pos + 1) (count + 1) limit loadNext close))
            else
                continueWith filters scope (loadNext count)
        | StateScan(state, step, _) -> continueWith filters scope (step state)
        | ScopedScan(inner, scanScope, key) -> nextStepWithFilters filters (Some(scanScope, key)) inner

    /// 下流scanの結果に、積んだ述語を順に適用する。
    /// すべて通れば、残りの走査にも同じ述語を付け直して返す。
    and [<TailCall>] private continueWith (filters: (SstEntry -> bool) list) (scope: (ScanScope * obj) option) =
        function
        | SstStepError e ->
            releaseScope scope
            SstStepError e
        | SstStepDone ->
            releaseScope scope
            SstStepDone
        | SstStepEntry(e, rest) as result ->
            match filters with
            | [] ->
                match scope with
                | None -> result
                | Some _ -> finishScoped e scope rest
            | _ ->
                if allPass filters e then
                    finishScoped e scope (FilterScan(rest, filters))
                else
                    nextStepWithFilters filters scope rest

    /// 次のエントリを返す（割当なしの構造体ステップ）。
    let nextStep (scan: SstScan) = nextStepWithFilters [] None scan

    /// 次のエントリを返す（公開互換API。ホットパスは `nextStep` を使う）。
    let next (scan: SstScan) =
        match nextStep scan with
        | SstStepDone -> ret None
        | SstStepError e -> err e
        | SstStepEntry(e, rest) -> ret (Some(e, rest))

    /// 明示的に資源を解放する（終端・エラー後の呼び出しも安全）。
    let dispose (scan: SstScan) = (scan :> System.IDisposable).Dispose()

    /// 資源付き走査の状態を閉じる（今の走査を捨ててから資源を解放）。
    let private wrapWithResourceClose (state: obj) =
        let pair = unbox<(unit -> unit) * SstScan> state
        dispose (snd pair)
        fst pair ()

    /// 資源付き走査の1ステップ。
    /// 自分自身を継続として渡すため `[<TailCall>]` にはできない（TailAudit 既知）。
    let rec private wrapWithResourceStep (state: obj) =
        let pair = unbox<(unit -> unit) * SstScan> state
        let release = fst pair

        match nextStep (snd pair) with
        | SstStepDone ->
            release ()
            SstStepDone
        | SstStepEntry(e, rest) ->
            SstStepEntry(e, ofObjState (box (release, rest)) wrapWithResourceStep wrapWithResourceClose)
        | SstStepError e ->
            release ()
            SstStepError e

    /// 走査に追加の資源（Version pinのleaseなど）を結び付ける。
    /// 資源はDispose・自然終端・エラーのいずれでも1回だけ解放する
    /// （冪等な `ScanScope.Release` に任せる）。
    /// 続きにも同じ後始末を付けるので、途中で捨てられた走査からも解放される。
    let withResource (resource: System.IDisposable) (scan: SstScan) =
        let holder = ScanScope()
        let key = obj ()
        holder.Register(key, resource)
        ofObjState (box ((fun () -> holder.Release key), scan)) wrapWithResourceStep wrapWithResourceClose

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
        ofStep (fun () -> SstStepEntry(e, rest ()))

    /// 残りを配列へ畳む本体（壊れたブロックに当たったらその場でError）。
    [<TailCall>]
    let rec private drainToArray (acc: SstEntry list) (cur: SstScan) =
        match nextStep cur with
        | SstStepDone -> List.rev acc |> Array.ofList |> ret
        | SstStepEntry(e, nxt) -> drainToArray (e :: acc) nxt
        | SstStepError e -> err e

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
type internal SstMerge = private SstMerge of bool * MergeNode

module internal SstMerge =
    /// 空のマージ（すぐ終端）。
    let private Empty = SstMerge(false, MergeEmpty)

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
        match SstScan.nextStep scan with
        | SstStepDone -> ret (SstMerge(descending, MergeEmpty))
        | SstStepError e -> err e
        | SstStepEntry(entry, rest) -> ret (insertWith descending source entry rest (SstMerge(descending, MergeEmpty)))

    /// 2つの左偏ヒープを合成する。
    let private mergeHeaps (descending: bool) (first: MergeNode) (second: MergeNode) =
        match first, second with
        | MergeEmpty, heap
        | heap, MergeEmpty -> heap
        | _ ->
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
        | MergeEmpty -> SstStepDone
        | MergeNode(_, head, left, right) ->
            match SstScan.nextStep head.Scan with
            | SstStepError e ->
                dispose (SstMerge(descending, heap))
                SstStepError e
            | SstStepDone -> SstStepEntry(head.Entry, SstMerge(descending, mergeHeaps descending left right))
            | SstStepEntry(entry, rest) ->
                let advanced =
                    {
                        Source = head.Source
                        Entry = entry
                        Scan = rest
                    }

                let restHeap = mergeHeaps descending left right |> push descending advanced
                SstStepEntry(head.Entry, SstMerge(descending, restHeap))
