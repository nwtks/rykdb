// ===========================================================================
// JoinBuildStep — ON述語の昇格、結合順の積み上げ、LEFT JOIN越しの前倒し。
// 依存: DbError / Expr / JoinBuild / JoinBuildTypes / Logical / Predicate
// ===========================================================================

namespace RykDb.Core

/// 結合順に従って結合を積むときの静的な入力。
type internal JoinOrderInput =
    {
        Bindings: SourceBinding list
        Scans: Logical array
        JoinPredicates: (Set<string> * Expr) array
        OnPredicates: (int * Set<string> * Expr) list
        UnmovableOns: (int * Expr) list
        ByName: Map<string, int>
    }

module internal JoinBuildStep =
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

    /// 昇格できるWHERE/ON述語と使用済み番号を求める。
    let private promotionsOf
        (env: JoinOrderInput)
        (joined: Set<string>)
        (used: Set<int>)
        (usedOns: Set<int>)
        (next: string)
        =
        let promotedWhere, used' = JoinBuild.promoteAt env.JoinPredicates joined used next

        let promotedOns, usedOns' = promotedOnsAt env joined next usedOns
        promotedWhere, used', promotedOns, usedOns'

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

        JoinBuild.buildJoin env.Bindings env.Scans acc accSchema JoinKind.Inner index [] on
        |> Result.map (fun (node, schema) -> node, schema, used', usedOns')

    /// 未使用のON述語。
    let private leftoverOnsOf (env: JoinOrderInput) (usedOns: Set<int>) =
        env.OnPredicates
        |> List.choose (fun (i, _, e) -> if Set.contains i usedOns then None else Some e)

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
            | Some index ->
                match buildInnerStep env acc accSchema joined used usedOns next index with
                | Ok(node, schema, used', usedOns') ->
                    applyJoinOrder env node schema (Set.add next joined) used' usedOns' tail
                | Error e -> err e
            | None -> DbError.internalError "結合順の候補がFROM / JOINの別名に対応しません" |> err

    /// 依存が満たされた結合か。
    let private fitsReady (nameOf: int -> string) (ready: Set<string>) ((i, _), refs) =
        Set.isSubset refs (Set.add (nameOf i) ready)
        && not (Set.isEmpty (Set.intersect refs ready))

    /// 述語の依存が満たされた結合を繰り返し取り込む（LEFT JOIN越しの前倒し用）。
    [<TailCall>]
    let rec private growAccepted
        (nameOf: int -> string)
        (ready: Set<string>)
        (accepted: (int * JoinClause) list)
        (pending: ((int * JoinClause) * Set<string>) list)
        =
        let fits, waiting = pending |> List.partition (fitsReady nameOf ready)

        match fits with
        | [] -> accepted
        | _ ->
            let ready' = fits |> List.fold (fun s ((i, _), _) -> Set.add (nameOf i) s) ready
            growAccepted nameOf ready' (accepted @ (fits |> List.map fst)) waiting

    /// 前倒しの出発点となるテーブル名集合。
    let private readyNamesOf (bindings: SourceBinding list) (leading: (int * JoinClause) list) =
        JoinBuild.nameOfBinding bindings 0
        :: (leading |> List.map (fun (i, _) -> JoinBuild.nameOfBinding bindings i))
        |> Set.ofList

    /// 前倒し対象のON述語の参照テーブル集合。
    let private promotableOnOf (j: JoinClause) =
        match JoinBuild.referencedTables j.On with
        | Some refs when JoinBuild.isReorderableJoin j.Kind -> Some refs
        | _ -> None

    /// 前倒しできるON述語を集める。
    let private promotedOnsOf
        (bindings: SourceBinding list)
        (leading: (int * JoinClause) list)
        (rest: (int * JoinClause) list)
        =
        rest
        |> List.choose (fun (i, j) -> promotableOnOf j |> Option.map (fun refs -> (i, j), refs))
        |> growAccepted (JoinBuild.nameOfBinding bindings) (readyNamesOf bindings leading) []

    /// 並べ替え可能な先頭区間とそれ以降に分ける。
    let private leadingAndRestOf (steps: (int * JoinClause) list) =
        steps |> List.takeWhile (fun (_, j) -> JoinBuild.isReorderableJoin j.Kind),
        steps |> List.skipWhile (fun (_, j) -> JoinBuild.isReorderableJoin j.Kind)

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
