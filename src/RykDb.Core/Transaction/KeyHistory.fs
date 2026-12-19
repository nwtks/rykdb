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
    /// キーから決定的な優先度を導く。
    let private priorityOf (key: byte array) = Hashing.mix (Hashing.hashBytes key)

    /// 左の脊柱をスタックへ積む（根が手前）。
    [<TailCall>]
    let rec private pushLeft (stack: KeyHistory list) =
        function
        | None -> stack
        | Some n -> pushLeft (n :: stack) n.Left

    /// lower以上の最小ノードへの経路をスタックへ積む。
    [<TailCall>]
    let rec private descendLower (lower: byte array) (stack: KeyHistory list) =
        function
        | None -> stack
        | Some n ->
            if Bytes.compare n.Key lower < 0 then
                descendLower lower stack n.Right
            else
                descendLower lower (n :: stack) n.Left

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
    let private lowerOk (lower: byte array option * bool) (key: byte array) =
        match fst lower with
        | None -> true
        | Some l ->
            let c = Bytes.compare key l
            if snd lower then c > 0 else c >= 0

    /// 上限境界を満たすか（upperは(境界キー, 排他か)、Noneは無境界）。
    let private upperOk (upper: byte array option * bool) (key: byte array) =
        match fst upper with
        | None -> true
        | Some u ->
            let c = Bytes.compare key u
            if snd upper then c < 0 else c <= 0

    /// 範囲内の(キー, SeqNo)を昇順で返す。
    /// lower/upperは(境界キー, 排他か)。Noneは無境界。
    let rangeScan (lower: byte array option * bool) (upper: byte array option * bool) (root: KeyHistory option) =
        let stack =
            match fst lower with
            | None -> pushLeft [] root
            | Some l -> descendLower l [] root

        scanFrom (upperOk upper) (lowerOk lower) [] stack

    /// 探索経路を巻き戻して部分木を組み直す（既存キーのSeqNoは除外して返す）。
    [<TailCall>]
    let rec private unwind
        (left: KeyHistory option)
        (right: KeyHistory option)
        (stack: KeyHistory list)
        (key: byte array)
        (oldSeq: SeqNo option)
        =
        match stack with
        | [] -> left, right, oldSeq
        | r :: rest ->
            if Bytes.compare r.Key key < 0 then
                unwind (Some { r with Right = left }) right rest key oldSeq
            else
                unwind left (Some { r with Left = right }) rest key oldSeq

    /// キーで木を分け、既存キーのSeqNoを取り除く。
    [<TailCall>]
    let rec private down (node: KeyHistory option) (stack: KeyHistory list) (key: byte array) (oldSeq: SeqNo option) =
        match node with
        | None -> unwind None None stack key oldSeq
        | Some r ->
            let c = Bytes.compare r.Key key

            if c = 0 then
                let newest =
                    match oldSeq with
                    | Some o -> max o r.SeqNo
                    | None -> r.SeqNo

                unwind r.Left r.Right stack key (Some newest)
            elif c < 0 then
                down r.Right (r :: stack) key oldSeq
            else
                down r.Left (r :: stack) key oldSeq

    [<TailCall>]
    let rec private rebuild (stack: (KeyHistory * bool) list) (node: KeyHistory option) =
        match stack with
        | [] -> node
        | (r, wentLeft) :: rest ->
            let rebuilt =
                if wentLeft then
                    Some { r with Left = node }
                else
                    Some { r with Right = node }

            rebuild rest rebuilt

    [<TailCall>]
    let rec private descend (key: byte array) (seq: SeqNo) (p: uint64) (stack: (KeyHistory * bool) list) =
        function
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
        | Some r ->
            let c = Bytes.compare key r.Key

            if c = 0 then
                (if r.SeqNo >= seq then
                     Some r
                 else
                     Some { r with SeqNo = seq })
                |> rebuild stack
            elif p > r.Priority then
                let left, right, old = down (Some r) [] key None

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
                descend key seq p ((r, true) :: stack) r.Left
            else
                descend key seq p ((r, false) :: stack) r.Right

    /// 1キーを挿入した新しい根を返す（既存より新しいSeqNoだけ残す）。
    let add (key: byte array) (seq: SeqNo) (root: KeyHistory option) =
        descend key seq (priorityOf key) [] root

    /// 境界より古いSeqNoを捨てた木を返す。
    let filterSeq (threshold: SeqNo) (root: KeyHistory option) =
        rangeScan (None, false) (None, false) root
        |> List.filter (fun (_, s) -> s >= threshold)
        |> List.fold (fun acc (k, s) -> add k s acc) None
