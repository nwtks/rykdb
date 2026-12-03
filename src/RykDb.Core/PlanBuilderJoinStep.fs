// ===========================================================================
// PlanBuilderJoinStep — ON述語の昇格、結合順の積み上げ、LEFT JOIN越しの前倒し。
// ===========================================================================

namespace RykDb.Core

module internal PlanBuilderJoinStep =
    /// 未使用のON述語。
    let private leftoverOnsOf (env: JoinOrderInput) (usedOns: Set<int>) =
        env.OnPredicates
        |> List.choose (fun (i, _, e) -> if Set.contains i usedOns then None else Some e)

    /// ON述語を昇格できるか。
    let private promotableOnAt (joined: Set<string>) (next: string) (used: Set<int>) (i, refs, _) =
        not (Set.contains i used) && Set.isSubset refs (Set.add next joined)

    /// 昇格できるON述語と使用済み番号。
    let private promotedOnsAt (env: JoinOrderInput) (joined: Set<string>) (next: string) (usedOns: Set<int>) =
        env.OnPredicates
        |> List.fold
            (fun (take, used) (i, refs, e) ->
                if promotableOnAt joined next used (i, refs, e) then
                    e :: take, Set.add i used
                else
                    take, used)
            ([], usedOns)

    /// その結合に固定されたON述語。
    let private ownOnOf (env: JoinOrderInput) (index: int) =
        env.UnmovableOns
        |> List.tryFind (fun (i, _) -> i = index)
        |> Option.map snd
        |> Option.toList

    /// 昇格した述語から結合条件のON式を作る。
    let private joinOnOf (promotedOns: Expr list) (promotedWhere: Expr list) (ownOn: Expr list) =
        Predicate.joinConjuncts (List.rev promotedOns @ promotedWhere @ ownOn)
        |> Option.defaultValue (Expr.Literal(Literal.Bool true))

    /// 昇格できるWHERE/ON述語と使用済み番号を求める。
    let private promotionsOf
        (env: JoinOrderInput)
        (joined: Set<string>)
        (used: Set<int>)
        (usedOns: Set<int>)
        (next: string)
        =
        let promotedWhere, used' =
            JoinPlanning.promoteAt env.JoinPredicates joined used next

        let promotedOns, usedOns' = promotedOnsAt env joined next usedOns
        promotedWhere, used', promotedOns, usedOns'

    /// 1つのINNER JOINを積み、更新後の状態を返す。
    let private buildInnerStep
        (env: JoinOrderInput)
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (usedOns: Set<int>)
        (next: string)
        (index: int)
        =
        let promotedWhere, used', promotedOns, usedOns' =
            promotionsOf env joined used usedOns next

        let ownOn = ownOnOf env index
        let on = joinOnOf promotedOns promotedWhere ownOn

        JoinPlanning.buildJoin env.Bindings env.Scans acc accSchema JoinKind.Inner index [] on
        |> Result.map (fun (node, schema) -> node, schema, used', usedOns')

    /// 残ったON述語をFilterにまとめる。
    let private withLeftoverOnFilter (env: JoinOrderInput) (usedOns: Set<int>) (acc: Logical) =
        let leftovers = leftoverOnsOf env usedOns

        match Predicate.joinConjuncts leftovers with
        | None -> acc
        | Some p -> Logical.Filter(p, acc)

    /// 結合順に従って1つずつ結合を積む（末尾再帰）。
    /// `order` はテーブル名（小文字）の列。
    /// 残ったON述語は最後にFilterにまとめる。
    [<TailCall>]
    let rec applyJoinOrder
        (env: JoinOrderInput)
        (acc: Logical)
        (accSchema: Schema)
        (joined: Set<string>)
        (used: Set<int>)
        (usedOns: Set<int>)
        =
        function
        | [] -> ret (withLeftoverOnFilter env usedOns acc, accSchema, used)
        | next :: tail ->
            match env.ByName |> Map.tryFind next with
            | None -> err (DbError.internalError "結合順の候補が FROM / JOIN の別名に対応しません")
            | Some index ->
                match buildInnerStep env acc accSchema joined used usedOns next index with
                | Ok(node, schema, used', usedOns') ->
                    applyJoinOrder env node schema (Set.add next joined) used' usedOns' tail
                | Error e -> err e

    /// 依存が満たされた結合か。
    let private fitsReady (nameOf: 'a -> 'b) (ready: Set<'b>) ((i, _), refs) =
        Set.isSubset refs (Set.add (nameOf i) ready)
        && not (Set.isEmpty (Set.intersect refs ready))

    /// 取り込んだ結合をreadyに追加する。
    let private readyWith (nameOf: 'a -> 'b) (ready: Set<'b>) (fits: (('a * 'c) * Set<'b>) list) =
        fits |> List.fold (fun s ((i, _), _) -> Set.add (nameOf i) s) ready

    /// 取り込んだ項目だけを返す。
    let private acceptedItemsOf (fits: (('a * 'c) * Set<'b>) list) = fits |> List.map fst

    /// 述語の依存が満たされた結合を繰り返し取り込む（LEFT JOIN越しの前倒し用）。
    [<TailCall>]
    let rec private growAccepted
        (nameOf: 'a -> 'b)
        (ready: Set<'b>)
        (accepted: ('a * 'c) list)
        (pending: (('a * 'c) * Set<'b>) list)
        =
        let fits, waiting = pending |> List.partition (fitsReady nameOf ready)

        match fits with
        | [] -> accepted
        | _ ->
            let ready' = readyWith nameOf ready fits
            growAccepted nameOf ready' (accepted @ acceptedItemsOf fits) waiting

    /// 前倒しの出発点となるテーブル名集合。
    let private readyNamesOf (bindings: SourceBinding list) (leading: (int * JoinClause) list) =
        Set.ofList (
            PlanBuilderJoinTypes.nameOfBinding bindings 0
            :: (leading
                |> List.map (fun (i, _) -> PlanBuilderJoinTypes.nameOfBinding bindings i))
        )

    /// 前倒し対象のON述語の参照テーブル集合。
    let private promotableOnOf (j: JoinClause) =
        match JoinPlanning.referencedTables j.On with
        | Some refs when PlanBuilderJoinTypes.isReorderableJoin j.Kind -> Some refs
        | _ -> None

    /// 前倒しできるON述語を集める。
    let private promotedOnsOf
        (bindings: SourceBinding list)
        (leading: (int * JoinClause) list)
        (rest: (int * JoinClause) list)
        =
        rest
        |> List.choose (fun (i, j) -> promotableOnOf j |> Option.map (fun refs -> (i, j), refs))
        |> growAccepted (PlanBuilderJoinTypes.nameOfBinding bindings) (readyNamesOf bindings leading) []

    /// 並べ替え可能な先頭区間とそれ以降に分ける。
    let private leadingAndRestOf (steps: (int * JoinClause) list) =
        steps
        |> List.takeWhile (fun (_, j) -> PlanBuilderJoinTypes.isReorderableJoin j.Kind),
        steps
        |> List.skipWhile (fun (_, j) -> PlanBuilderJoinTypes.isReorderableJoin j.Kind)

    /// 前倒しした述語を反映した手順を作る。
    let private hoistedStepsOf leading accepted rest =
        let hoisted = accepted |> List.map fst |> Set.ofList

        leading
        @ accepted
        @ (rest |> List.filter (fun (i, _) -> not (Set.contains i hoisted)))

    /// LEFT JOINより前のINNER JOINに、後続のINNER JOINのONから移せる述語を前倒しする。
    let hoistAcrossLeft (bindings: SourceBinding list) (steps: (int * JoinClause) list) =
        let leading, rest = leadingAndRestOf steps

        if List.isEmpty rest || List.isEmpty bindings then
            steps
        else
            let accepted = promotedOnsOf bindings leading rest

            if List.isEmpty accepted then
                steps
            else
                hoistedStepsOf leading accepted rest
