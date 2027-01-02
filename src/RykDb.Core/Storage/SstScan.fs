// ===========================================================================
// SstScan / SstMerge — SSTableの遅延走査（one-shot）とk-way merge。
// 依存: Bytes / SstEntry
// ===========================================================================

namespace RykDb.Core

/// 走査の1ステップ。
/// チャンク（配列の `[start, stop)` 区間）をまとめて返す。
/// 継続はチャンクごとに1回だけ作る。`start < stop` を満たす。
[<Struct; NoEquality; NoComparison>]
type internal SstStep<'T> =
    | SstStepEntries of entries: SstEntry array * start: int * stop: int * next: 'T
    | SstStepDone
    | SstStepError of error: DbError

/// SSTableの遅延走査。
/// `next` を呼ぶまでデータブロックを読まず、呼び出しごとに必要なブロックを最大8個まとめて読み、
/// 解析は1個ずつ行う。
/// ブロックのチェックサムや内容の検証に失敗した場合は、そのブロックを読む `next` が `Error` を返す。
/// `Sstable.openPartial` はfooterやメタデータを検証するが、
/// まだ読んでいないデータブロックは検証しない。
type internal SstScan =
    /// ステップ関数と、途中で捨てられたときの後始末（ファイルを持つ走査だけが使う）。
    | SstScan of (unit -> SstStep<SstScan>) * (unit -> unit)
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
            | FilterScan(inner, _) -> (inner :> System.IDisposable).Dispose()
            | StateScan(state, _, close) -> close state
            | ScopedScan(_, scope, key) -> scope.Release key
            | SstScan(_, close) -> close ()

module internal SstScan =
    /// ステップ関数から走査を作る（資源は持たない）。
    let private ofStep (step: unit -> SstStep<SstScan>) = SstScan(step, ignore)

    /// 終端（これ以上要素は無い）。
    let Empty = ofStep (fun () -> SstStepDone)

    /// `obj` 状態のまま渡す走査。
    /// 呼び出し側が型変換を関数内に閉じ込めることで、行ごとのアダプタクロージャを避ける。
    let ofObjState (state: obj) (step: obj -> SstStep<SstScan>) (close: obj -> unit) = StateScan(state, step, close)

    /// filter走査を作る。
    let private ofFilter (predicate: SstEntry -> bool) (scan: SstScan) = FilterScan(scan, [ predicate ])

    /// スコープ登録された走査を作る。
    let private ofScoped (key: obj) (scope: ScanScope) (scan: SstScan) = ScopedScan(scan, scope, key)

    /// 台帳から登録を外して閉じる。
    let private releaseScope =
        function
        | Some(scope: ScanScope, key: obj) -> scope.Release key
        | None -> ()

    /// 残りの走査を台帳の最新版へ差し替え、スコープ付きの継続を作る（チャンクごとに1回）。
    let private scopedContinuation (scope: (ScanScope * obj) option) (scan: SstScan) =
        match scope with
        | Some(scope, key) ->
            scope.Register(key, scan :> System.IDisposable)
            ofScoped key scope scan
        | None -> scan

    /// 述語をすべて満たすか（行ごとのクロージャを作らない）。
    [<TailCall>]
    let rec private allPass (predicates: (SstEntry -> bool) list) (e: SstEntry) =
        match predicates with
        | [] -> true
        | predicate :: rest -> if predicate e then allPass rest e else false

    /// チャンクの全エントリが述語を満たすか。
    [<TailCall>]
    let rec private chunkAllPass (predicates: (SstEntry -> bool) list) (entries: SstEntry array) (i: int) (stop: int) =
        if i >= stop then
            true
        elif allPass predicates entries.[i] then
            chunkAllPass predicates entries (i + 1) stop
        else
            false

    /// チャンクから述語を満たすエントリだけを取り出す（一部だけ通るときだけ使う）。
    let private filterChunk (predicates: (SstEntry -> bool) list) (entries: SstEntry array) (start: int) (stop: int) =
        [
            for i in start .. stop - 1 do
                let e = entries.[i]

                if allPass predicates e then
                    yield e
        ]
        |> List.toArray

    /// 次のチャンク（割当なしの構造体ステップ）。
    /// フィルタの継続は述語リストとして持ち、すべての再帰呼び出しを末尾に置く。
    [<TailCall>]
    let rec private nextStepWithFilters (filters: (SstEntry -> bool) list) (scope: (ScanScope * obj) option) =
        function
        | FilterScan(inner, predicates) ->
            match filters with
            | [] -> nextStepWithFilters predicates scope inner
            | _ -> nextStepWithFilters (predicates @ filters) scope inner
        | SstScan(step, _) -> continueWith filters scope (step ())
        | StateScan(state, step, _) -> continueWith filters scope (step state)
        | ScopedScan(inner, scanScope, key) -> nextStepWithFilters filters (Some(scanScope, key)) inner

    /// 下流scanの結果に、積んだ述語を順に適用する。
    /// すべて通れば、残りの走査にも同じ述語を付け直して返す。
    and [<TailCall>] private continueWith (filters: (SstEntry -> bool) list) (scope: (ScanScope * obj) option) =
        function
        | SstStepEntries(entries, start, stop, rest) ->
            if start >= stop then
                nextStepWithFilters filters scope rest
            elif List.isEmpty filters then
                SstStepEntries(entries, start, stop, scopedContinuation scope rest)
            elif chunkAllPass filters entries start stop then
                SstStepEntries(entries, start, stop, scopedContinuation scope (FilterScan(rest, filters)))
            else
                let filtered = filterChunk filters entries start stop

                if filtered.Length = 0 then
                    nextStepWithFilters filters scope rest
                else
                    SstStepEntries(filtered, 0, filtered.Length, scopedContinuation scope (FilterScan(rest, filters)))
        | SstStepDone ->
            releaseScope scope
            SstStepDone
        | SstStepError e ->
            releaseScope scope
            SstStepError e

    /// 次のチャンクを返す（割当なしの構造体ステップ）。
    let nextStep (scan: SstScan) = nextStepWithFilters [] None scan

    /// 明示的に資源を解放する（終端・エラー後の呼び出しも安全）。
    let dispose (scan: SstScan) = (scan :> System.IDisposable).Dispose()

    /// 走査を使い、成功・失敗・例外のいずれでもDisposeする。
    /// 開いた走査を全件読み切る用途で使う。
    let withScan (f: SstScan -> Result<'a, DbError>) (scan: SstScan) =
        try
            f scan
        finally
            dispose scan

    /// チャンクのエントリを逆順リストへ積む（最後に `List.rev` で順序を戻す）。
    [<TailCall>]
    let rec private pushChunk (entries: SstEntry array) (i: int) (stop: int) (acc: SstEntry list) =
        if i >= stop then
            acc
        else
            pushChunk entries (i + 1) stop (entries.[i] :: acc)

    /// 残りを配列へ畳む本体（壊れたブロックに当たったらその場でError）。
    [<TailCall>]
    let rec private drainToArray (acc: SstEntry list) (cur: SstScan) =
        match nextStep cur with
        | SstStepEntries(entries, start, stop, nxt) -> drainToArray (pushChunk entries start stop acc) nxt
        | SstStepDone -> List.rev acc |> Array.ofList |> ret
        | SstStepError e -> err e

    /// 残りを配列に畳む（壊れたブロックに当たったらその場でError）。
    let toArray (scan: SstScan) = withScan (drainToArray []) scan

    /// 条件を満たすエントリだけを返す走査。
    /// 条件を満たさない間は次のエントリを読み進める（ブロック単位のまま）。
    let filter (predicate: SstEntry -> bool) (scan: SstScan) = ofFilter predicate scan

/// k-way mergeの1ソース。
/// 先頭を1件読んだ状態と、そのソースの現在のチャンク位置を表す。
[<Struct>]
type internal MergeHead =
    {
        /// ソースの識別子（完全に同じエントリが複数あるときの順序を安定させる）。
        Source: int
        /// 現在の先頭エントリ（`Chunk.[Pos]`）。
        Entry: SstEntry
        /// 現在のチャンク。
        Chunk: SstEntry array
        /// チャンク内の現在位置。
        Pos: int
        /// チャンクの終端（exclusive）。
        Stop: int
        /// チャンクの先の継続。
        Scan: SstScan
    }

/// 左偏木のノード。
/// rankは右スパインの長さ。
type internal MergeNode =
    | MergeEmpty
    | MergeNode of int * MergeHead * MergeNode * MergeNode

/// 開いたソースのk-way merge。
type internal SstMerge = private SstMerge of bool * MergeNode

/// k-way mergeの1ステップ（1件ずつ）。
[<Struct; NoEquality; NoComparison>]
type internal SstMergeStep =
    | SstMergeEntry of entry: SstEntry * next: SstMerge
    | SstMergeDone
    | SstMergeError of error: DbError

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
        | MergeNode(r, _, _, _) -> r
        | MergeEmpty -> 0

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
        | MergeNode(_, h, left, right) as current ->
            if compareHead descending head h > 0 then
                descendPush ((h, left) :: picked) descending head right
            else
                rebuildHeap (node head MergeEmpty current) picked
        | MergeEmpty -> rebuildHeap (MergeNode(1, head, MergeEmpty, MergeEmpty)) picked

    /// 単一のヘッドをヒープへ追加する。
    /// singletonを作って汎用mergeに通すより、右スパインの更新1回で済む。
    let private push = descendPush []

    /// ソースの次のチャンクからヘッドを作る（空チャンクは読み飛ばす）。
    [<TailCall>]
    let rec private nextHeadAfter (source: int) (scan: SstScan) =
        match SstScan.nextStep scan with
        | SstStepEntries(chunk, start, stop, rest) ->
            if start < stop then
                ret (
                    Some
                        {
                            Source = source
                            Entry = chunk.[start]
                            Chunk = chunk
                            Pos = start
                            Stop = stop
                            Scan = rest
                        }
                )
            else
                nextHeadAfter source rest
        | SstStepDone -> ret None
        | SstStepError e -> Error e

    /// ヘッドを1エントリ進める（チャンク内は位置だけ進め、チャンク終端で次のチャンクを読む）。
    let private advanceHead (head: MergeHead) =
        if head.Pos + 1 < head.Stop then
            ret (
                Some
                    { head with
                        Pos = head.Pos + 1
                        Entry = head.Chunk.[head.Pos + 1]
                    }
            )
        else
            nextHeadAfter head.Source head.Scan

    /// 先頭チャンクを読んだソースを登録する（空のソースならヒープに追加しない）。
    let insertScan (source: int) (scan: SstScan) (SstMerge(_, heap)) =
        match nextHeadAfter source scan with
        | Ok(Some head) -> ret (SstMerge(false, push false head heap))
        | Ok None -> ret (SstMerge(false, heap))
        | Error e -> err e

    /// 走査の先頭チャンクをマージのソースとして登録する。
    let private ofScanEntry (descending: bool) (source: int) (scan: SstScan) =
        match nextHeadAfter source scan with
        | Ok(Some head) -> ret (SstMerge(descending, push descending head MergeEmpty))
        | Ok None -> ret (SstMerge(descending, MergeEmpty))
        | Error e -> err e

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
        | MergeNode(_, head, left, right) :: rest ->
            SstScan.dispose head.Scan
            disposeMergeNodes (left :: right :: rest)
        | MergeEmpty :: rest -> disposeMergeNodes rest

    /// ヒープが持つソースをすべて閉じる。
    let dispose (SstMerge(_, heap)) = disposeMergeNodes [ heap ]

    /// 先頭のエントリ（取り出さない）。
    /// 空ならNone。
    let top (SstMerge(_, heap)) =
        match heap with
        | MergeNode(_, head, _, _) -> Some head.Entry
        | MergeEmpty -> None

    /// 先頭を取り出し、そのソースを1件進める。
    /// 進めた先が壊れていればError（取り出したエントリは捨てる）。
    /// ヒープはもう使えないので、残りのソースも閉じる。
    let next (SstMerge(descending, heap)) =
        match heap with
        | MergeNode(_, head, left, right) ->
            match advanceHead head with
            | Ok(Some advanced) ->
                let restHeap = mergeHeaps descending left right |> push descending advanced
                SstMergeEntry(head.Entry, SstMerge(descending, restHeap))
            | Ok None -> SstMergeEntry(head.Entry, SstMerge(descending, mergeHeaps descending left right))
            | Error e ->
                dispose (SstMerge(descending, heap))
                SstMergeError e
        | MergeEmpty -> SstMergeDone
