// ===========================================================================
// KeyHistory — keyspace内のキー履歴（永続Treap）。
// 依存: Bytes / Hashing
// ===========================================================================

namespace RykDb.Core

/// keyspace内のキー履歴（byte[]キー → SeqNo）。
/// 永続Treapで範囲走査をO(log n + 範囲内キー数)にする。
type internal KeyHistory =
    {
        Key: byte array
        SeqNo: SeqNo
        Priority: uint64
        Left: KeyHistory option
        Right: KeyHistory option
    }

module internal KeyHistory =
    /// 左の脊柱をスタックへ積む（根が手前）。
    [<TailCall>]
    let rec private pushLeft (stack: KeyHistory list) =
        function
        | Some n -> pushLeft (n :: stack) n.Left
        | None -> stack

    /// lower以上の最小ノードへの経路をスタックへ積む。
    [<TailCall>]
    let rec private descendLower (lower: byte array) (stack: KeyHistory list) =
        function
        | Some n ->
            if Bytes.compare n.Key lower < 0 then
                descendLower lower stack n.Right
            else
                descendLower lower (n :: stack) n.Left
        | None -> stack

    /// 範囲を昇順に走査する。
    [<TailCall>]
    let rec private scanFrom
        (upperOk: byte array -> bool)
        (lowerOk: byte array -> bool)
        (acc: (byte array * SeqNo) list)
        =
        function
        | [] -> List.rev acc
        | n :: rest ->
            if not (upperOk n.Key) then
                List.rev acc
            else
                let acc' = if lowerOk n.Key then (n.Key, n.SeqNo) :: acc else acc
                scanFrom upperOk lowerOk acc' (pushLeft rest n.Right)

    /// 下限境界を満たすか（lowerは(境界キー, 排他か)、Noneは無境界）。
    let private lowerOk (lower: byte array option * bool) =
        match fst lower with
        | Some l ->
            fun key ->
                let c = Bytes.compare key l
                if snd lower then c > 0 else c >= 0
        | None -> fun _ -> true

    /// 上限境界を満たすか（upperは(境界キー, 排他か)、Noneは無境界）。
    let private upperOk (upper: byte array option * bool) =
        match fst upper with
        | Some u ->
            fun key ->
                let c = Bytes.compare key u
                if snd upper then c < 0 else c <= 0
        | None -> fun _ -> true

    /// 範囲内の(キー, SeqNo)を昇順で返す。
    /// lower/upperは(境界キー, 排他か)。Noneは無境界。
    let rangeScan (lower: byte array option * bool) (upper: byte array option * bool) (root: KeyHistory option) =
        match fst lower with
        | Some l -> descendLower l [] root
        | None -> pushLeft [] root
        |> scanFrom (upperOk upper) (lowerOk lower) []

    /// 探索経路を巻き戻して部分木を組み直す（既存キーのSeqNoは除外して返す）。
    [<TailCall>]
    let rec private unwind
        (key: byte array)
        (oldSeq: SeqNo option)
        (left: KeyHistory option)
        (right: KeyHistory option)
        =
        function
        | [] -> left, right, oldSeq
        | r :: rest ->
            if Bytes.compare r.Key key < 0 then
                unwind key oldSeq (Some { r with Right = left }) right rest
            else
                unwind key oldSeq left (Some { r with Left = right }) rest

    /// キーで木を分け、既存キーのSeqNoを取り除く。
    [<TailCall>]
    let rec private down (key: byte array) (oldSeq: SeqNo option) (stack: KeyHistory list) =
        function
        | Some r ->
            let c = Bytes.compare r.Key key

            if c = 0 then
                let newest =
                    match oldSeq with
                    | Some o -> max o r.SeqNo
                    | None -> r.SeqNo

                unwind key (Some newest) r.Left r.Right stack
            elif c < 0 then
                down key oldSeq (r :: stack) r.Right
            else
                down key oldSeq (r :: stack) r.Left
        | None -> unwind key oldSeq None None stack

    /// 降りた経路を巻き戻して永続木を組み直す。
    [<TailCall>]
    let rec private rebuild (stack: (KeyHistory * bool) list) (node: KeyHistory option) =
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
    let rec private descend (p: uint64) (stack: (KeyHistory * bool) list) (key: byte array) (seq: SeqNo) =
        function
        | Some r ->
            let c = Bytes.compare key r.Key

            if c = 0 then
                if r.SeqNo >= seq then
                    Some r
                else
                    Some { r with SeqNo = seq }
                |> rebuild stack
            elif p > r.Priority then
                let left, right, old = down key None [] (Some r)

                let seq' =
                    match old with
                    | Some o -> max o seq
                    | None -> seq

                Some
                    {
                        Key = key
                        SeqNo = seq'
                        Priority = p
                        Left = left
                        Right = right
                    }
                |> rebuild stack
            elif c < 0 then
                descend p ((r, true) :: stack) key seq r.Left
            else
                descend p ((r, false) :: stack) key seq r.Right
        | None ->
            Some
                {
                    Key = key
                    SeqNo = seq
                    Priority = p
                    Left = None
                    Right = None
                }
            |> rebuild stack

    /// キーから決定的な優先度を導く。
    let private priorityOf (key: byte array) = Hashing.hashBytes key |> Hashing.mix

    /// 1キーを挿入した新しい根を返す（既存より新しいSeqNoだけ残す）。
    let add (key: byte array) (seq: SeqNo) (root: KeyHistory option) =
        descend (priorityOf key) [] key seq root

    /// 境界より古いSeqNoを捨てた木を返す。
    let filterSeq (threshold: SeqNo) (root: KeyHistory option) =
        rangeScan (None, false) (None, false) root
        |> List.filter (fun (_, s) -> s >= threshold)
        |> List.fold (fun acc (k, s) -> add k s acc) None
