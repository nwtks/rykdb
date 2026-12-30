// ===========================================================================
// JoinStrategyMerge — マージ結合のキー順対応とキー列の整列・再配置。
// 依存: DataType / Logical / ScanPlanner / Schema / SqlName
// ===========================================================================

namespace RykDb.Core

module internal JoinStrategyMerge =
    /// 片側の走査順からキー対応を作る（primaryIsLeftで基準側を指定）。
    let private mergeKeysOf (primaryIsLeft: bool) (keyPairs: (string * string) list) (names: string list) =
        let n = List.length keyPairs

        if List.length names < n then
            None
        else
            let prefix = List.truncate n names

            let pairs =
                prefix
                |> List.choose (fun p ->
                    keyPairs
                    |> List.tryFind (fun (kl, kr) -> SqlName.equal (if primaryIsLeft then kl else kr) p))

            if List.length pairs = n then
                Some
                    {
                        LeftKeys = if primaryIsLeft then prefix else pairs |> List.map fst
                        RightKeys = if primaryIsLeft then pairs |> List.map snd else prefix
                    }
            else
                None

    /// 右の走査順から、キー対を右基準で揃える（左は対応するキー列）。
    let private mergeKeysByRight = mergeKeysOf false

    /// 左の走査順から、キー対を左基準で揃える（右は対応するキー列）。
    let private mergeKeysByLeft = mergeKeysOf true

    /// 両方の走査順が、左基準でキー対の順に一致しているかを確かめる。
    let private mergeKeysAligned (keyPairs: (string * string) list) (leftNames: string list) (rightNames: string list) =
        let n = List.length keyPairs

        if List.length leftNames < n || List.length rightNames < n then
            None
        else
            let lp = List.truncate n leftNames
            let rp = List.truncate n rightNames

            let aligned =
                List.forall2
                    (fun l r ->
                        match keyPairs |> List.tryFind (fun (kl, _) -> SqlName.equal kl l) with
                        | Some(_, kr) -> SqlName.equal kr r
                        | None -> false)
                    lp
                    rp

            if aligned then
                Some { LeftKeys = lp; RightKeys = rp }
            else
                None

    /// 走査順と等値キー対からマージ結合のキー対応を求める。
    /// 計画側の `JoinOrderCost.mergeKeyOrder` と実行側の `chooseJoinAlgorithmWith` が同じ判定を使う。
    /// 片側が単一行走査（順序なし）なら、もう片側のキー順に合わせる。
    let mergeKeyOrderFor
        (leftOrder: string list option)
        (rightOrder: string list option)
        (keyPairs: (string * string) list)
        =
        match leftOrder, rightOrder with
        | Some [], Some [] ->
            Some
                {
                    LeftKeys = keyPairs |> List.map fst
                    RightKeys = keyPairs |> List.map snd
                }
        | Some [], Some rightNames -> mergeKeysByRight keyPairs rightNames
        | Some leftNames, Some [] -> mergeKeysByLeft keyPairs leftNames
        | Some leftNames, Some rightNames -> mergeKeysAligned keyPairs leftNames rightNames
        | _ -> None

    /// 結合キーの列名対を作る。
    let private keyPairsOf (leftSchema: Schema) (rightSchema: Schema) (keys: JoinKeys) =
        keys.LeftIndices
        |> Array.mapi (fun i li -> leftSchema.Columns.[li].Name, rightSchema.Columns.[keys.RightIndices.[i]].Name)
        |> Array.toList

    /// 列名を未使用の結合キー位置へ順に対応付ける。
    [<TailCall>]
    let rec private alignJoinKeysPick (schema: Schema) (indices: int array) (used: int list) (acc: int list) =
        function
        | [] -> Some(List.rev acc)
        | n :: rest ->
            let hit =
                indices
                |> Array.indexed
                |> Array.tryFind (fun (_, i) -> not (List.contains i used) && SqlName.equal schema.Columns.[i].Name n)

            match hit with
            | Some(_, i) -> alignJoinKeysPick schema indices (i :: used) (i :: acc) rest
            | None -> None

    /// 対応付いた列位置を配列へ整える。
    let private alignJoinKeysReorder (schema: Schema) (indices: int array) (keys: string list) =
        keys |> alignJoinKeysPick schema indices [] [] |> Option.map List.toArray

    /// 列の宣言型がREALか。
    let private isRealType (schema: Schema) (i: int) =
        match schema.Columns.[i].DataType with
        | Some DataType.Real -> true
        | _ -> false

    /// 整列済みキーを列位置へ戻す。
    let private reorderKeysOf (leftSchema: Schema) (rightSchema: Schema) (keys: JoinKeys) (aligned: MergeKeyOrder) =
        match
            alignJoinKeysReorder leftSchema keys.LeftIndices aligned.LeftKeys,
            alignJoinKeysReorder rightSchema keys.RightIndices aligned.RightKeys
        with
        | Some l, Some r ->
            let floatKeys =
                Array.map2 (fun li ri -> isRealType leftSchema li || isRealType rightSchema ri) l r

            Some
                { keys with
                    LeftIndices = l
                    RightIndices = r
                    FloatKeys = floatKeys
                }
        | _ -> None

    /// 両入力がキー順ならマージ結合用のキーへ整える。
    let joinMergeKeys
        (tableOf: string -> TableSchema option)
        (leftTree: Logical)
        (rightTree: Logical)
        (leftSchema: Schema)
        (rightSchema: Schema)
        (keys: JoinKeys)
        =
        let keyPairs = keyPairsOf leftSchema rightSchema keys
        let leftOrder = ScanPlanner.scanOrder tableOf leftTree
        let rightOrder = ScanPlanner.scanOrder tableOf rightTree

        mergeKeyOrderFor leftOrder rightOrder keyPairs
        |> Option.bind (reorderKeysOf leftSchema rightSchema keys)
