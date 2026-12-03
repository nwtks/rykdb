// ===========================================================================
// PlanCorrelated — 相関サブクエリの判定・実行・登録と、集合演算の枝スキーマ。
// ===========================================================================

namespace RykDb.Core

/// 相関サブクエリの結果キャッシュ。
/// 直近の外側行だけに依存するサブクエリで、同じ外側行が繰り返し現れる場合に再利用する。
type internal CorrelatedResultCache() =
    let table =
        System.Collections.Generic.Dictionary<byte array, Result<SqlValue, DbError>> HashIdentity.Structural

    member _.TryGet(key: byte array) =
        match table.TryGetValue key with
        | true, value -> Some value
        | false, _ -> None

    member _.Add(key: byte array, value: Result<SqlValue, DbError>) =
        if table.Count < 1024 then
            table.[key] <- value

module internal PlanCorrelated =
    /// 複合計画の枝（PlannedQuery）を左から順に集める。
    /// 集合演算は優先順位で入れ子になるので、葉を平坦化する。
    /// `Sort` / `Limit` は複合文全体に掛かるラッパなので剥がす。
    [<TailCall>]
    let rec private branchLeaves (acc: PlannedQuery list) =
        function
        | [] -> List.rev acc
        | plan: PlannedQuery :: rest ->
            match plan.Tree with
            | Logical.SetOp(_, plans) -> branchLeaves acc (plans @ rest)
            | Logical.Sort(_, child) -> branchLeaves acc ({ plan with Tree = child } :: rest)
            | Logical.Limit(_, _, child) -> branchLeaves acc ({ plan with Tree = child } :: rest)
            | _ -> branchLeaves (plan :: acc) rest

    /// 相関サブクエリの枝ごとの入力スキーマ（コア → 集合演算の枝の順）。
    /// 複合文の枝は入力スキーマが違う。全体を連結したスキーマで外側参照を判定すると、
    /// 枝2に同名の表があるだけで枝1の外側参照を内側と誤判定する。
    /// 枝の数が文と合わないときは全体の入力（保守的）で埋める。
    let private branchSchemasOf (plan: PlannedQuery) (stmt: SelectStatement) =
        let branches = branchLeaves [] [ plan ]

        List.init (1 + stmt.SetOperations.Length) (fun i ->
            List.tryItem i branches
            |> Option.map (fun (p: PlannedQuery) -> p.Input)
            |> Option.defaultValue plan.Input)

    /// 現在のクエリの行を先頭に差し込んだスコープ列。
    let private withCurrentRow (row: SqlValue array) =
        function
        | s :: rest -> { s with Row = Some row } :: rest
        | [] -> []

    /// 相関サブクエリの依存深さ（1 = 直近の外側行）。
    let private depthsOf = List.map ((+) 1) >> List.sort

    /// 直近の外側行だけに依存する相関サブクエリの結果キャッシュを作る。
    /// 深さ2以上（外側の外側）に依存する場合は、外側行だけでは結果が決まらないので使わない。
    /// DMLの式は、先行する行の更新で結果が変わり得るのでメモ化しない。
    let correlatedCacheFor (ctx: ExecContext) (scopes: OuterScope list) (refs: int list) =
        if
            ctx.Decorrelate
            && scopes |> List.forall (fun s -> s.Stable)
            && not refs.IsEmpty
            && List.forall ((=) 0) refs
        then
            Some(CorrelatedResultCache())
        else
            None

    /// 外側行の全体をキーにして相関サブクエリの結果を再利用する。
    let memoizeCorrelated
        (cache: CorrelatedResultCache option)
        (run: SqlValue array -> Result<SqlValue, DbError>)
        (row: SqlValue array)
        =
        match cache with
        | None -> run row
        | Some c ->
            match KeyBuilder.ofValues row with
            | Error _ -> run row
            | Ok key ->
                match c.TryGet key with
                | Some value -> value
                | None ->
                    let value = run row
                    c.Add(key, value)
                    value

    /// 式の列参照が内側スコープ・直近の外側スコープ・その他のどれを指すか。
    type private RefSide =
        | InnerSide
        | OuterSide
        | OtherSide

    /// 列参照のスコープを判定する。
    /// 内側に同名のテーブルがある場合は、列が無くても内側（SQL のスコープ規則）。
    let private refSideOf (inner: Schema) (scopes: OuterScope list) (r: ColumnRef) =
        if Schema.resolve r inner |> Result.isOk || PlanScope.shadowedByInner inner r then
            InnerSide
        else
            match PlanScope.outerScopeIndex inner scopes r with
            | Some 0 -> OuterSide
            | _ -> OtherSide

    /// 式が内側だけ / 直近の外側だけを参照するかを判定する。
    /// 列参照が無い式、サブクエリを含む式、両方が混ざる式は対象外。
    let private exprSideOf (inner: Schema) (scopes: OuterScope list) (e: Expr) =
        if Expr.hasAnySubquery e then
            None
        else
            let refs =
                Expr.fold
                    (fun acc x ->
                        match x with
                        | Expr.Column c -> c :: acc
                        | Expr.Name n -> { Qualifier = None; Name = n } :: acc
                        | _ -> acc)
                    []
                    e

            match refs |> List.map (refSideOf inner scopes) with
            | [] -> None
            | sides when List.forall ((=) InnerSide) sides -> Some InnerSide
            | sides when List.forall ((=) OuterSide) sides -> Some OuterSide
            | _ -> None

    /// 式に、内側にも直近の外側にも解決できない列参照が含まれるか。
    /// EXISTS の投影を置き換えるときに、未知の列のエラーを隠さないために使う。
    let private hasUnknownRef (inner: Schema) (scopes: OuterScope list) (e: Expr) =
        Expr.fold
            (fun found x ->
                found
                || match x with
                   | Expr.Column c ->
                       Schema.resolve c inner |> Result.isError && PlanScope.shadowedByInner inner c
                       || refSideOf inner scopes c = OtherSide
                   | Expr.Name n -> refSideOf inner scopes { Qualifier = None; Name = n } = OtherSide
                   | _ -> false)
            false
            e

    /// 式に直近の外側スコープへの参照が含まれるか。
    let private hasOuterRef (inner: Schema) (scopes: OuterScope list) (e: Expr) =
        Expr.fold
            (fun found x ->
                found
                || match x with
                   | Expr.Column c -> refSideOf inner scopes c = OuterSide
                   | Expr.Name n -> refSideOf inner scopes { Qualifier = None; Name = n } = OuterSide
                   | _ -> false)
            false
            e

    /// 直近の外側スコープの先頭テーブル（FROM の先頭）だけのスキーマ。
    let private firstTableSchema (s: Schema) =
        match s.Tables with
        | [] -> None
        | first :: _ ->
            let columns =
                s.Columns
                |> Array.filter (fun c ->
                    match c.Qualifier with
                    | Some q -> SqlName.equal q first
                    | None -> false)

            Some
                {
                    Columns = columns
                    Tables = [ first ]
                }

    /// 式が直近の外側スコープの先頭テーブルだけを参照するか。
    /// FROM の先頭テーブルは ON / WHERE のどの位置でも利用できるので、
    /// 後続 JOIN を参照する EXISTS を ON の先頭へ持ち上げてしまう事故を防ぐ。
    let private exprUsesOnlyFirstTable (scopes: OuterScope list) (e: Expr) =
        match scopes with
        | [] -> false
        | s :: _ ->
            match firstTableSchema s.Schema with
            | None -> false
            | Some first ->
                let refs =
                    Expr.fold
                        (fun acc x ->
                            match x with
                            | Expr.Column c -> c :: acc
                            | Expr.Name n -> { Qualifier = None; Name = n } :: acc
                            | _ -> acc)
                        []
                        e

                not refs.IsEmpty
                && refs |> List.forall (fun r -> Schema.resolve r first |> Result.isOk)

    /// EXISTS の相関取り出しを試す形か（集合演算・集約・LIMIT 等を持たない）。
    let private existsCorrelationSupported
        (decorrelate: bool)
        (inner: Schema)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        =
        decorrelate
        && scopes |> List.forall _.Stable
        && sel.SetOperations.IsEmpty
        && sel.GroupBy.IsEmpty
        && sel.Having.IsNone
        && sel.Limit.IsNone
        && sel.Offset.IsNone
        && sel.OrderBy.IsEmpty
        && not (sel.Items |> List.exists (fun i -> Expr.isAggregate i.Expression))
        && not (sel.Items |> List.exists (fun i -> hasUnknownRef inner scopes i.Expression))

    /// 連言から「内側式 = 外側式」の候補を1つだけ取り出す。
    let private singleEqualityCorrelation (inner: Schema) (scopes: OuterScope list) (conjuncts: Expr list) =
        let candidates =
            conjuncts
            |> List.indexed
            |> List.choose (fun (i, c) ->
                match c with
                | Expr.Binary(BinaryOp.Eq, a, b) ->
                    match exprSideOf inner scopes a, exprSideOf inner scopes b with
                    | Some OuterSide, Some InnerSide -> Some(i, a, b)
                    | Some InnerSide, Some OuterSide -> Some(i, b, a)
                    | _ -> None
                | _ -> None)

        match candidates with
        | [ i, outerExpr, innerExpr ] -> Some(i, outerExpr, innerExpr)
        | _ -> None

    /// EXISTSの相関等値から (外側式, 内側キー式, 残りの WHERE) を取り出す。
    /// 対象は単一の `内側式 = 外側式` conjunctだけ。
    /// 残りのconjunctやJOINのONに外側参照が残る場合は None
    /// （呼び出し側は現行の Apply にフォールバックする）。
    let tryExtractExistsCorrelation
        (decorrelate: bool)
        (inner: Schema)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        =
        if not (existsCorrelationSupported decorrelate inner scopes sel) then
            None
        else
            match sel.Where with
            | None -> None
            | Some w ->
                let conjuncts = Predicate.splitConjuncts w

                match singleEqualityCorrelation inner scopes conjuncts with
                | None -> None
                | Some(i, outerExpr, innerExpr) ->
                    let remaining =
                        conjuncts
                        |> List.indexed
                        |> List.choose (fun (j, c) -> if j = i then None else Some c)

                    if not (exprUsesOnlyFirstTable scopes outerExpr) then
                        None
                    elif remaining |> List.exists (hasOuterRef inner scopes) then
                        None
                    elif sel.Joins |> List.exists (fun j -> hasOuterRef inner scopes j.On) then
                        None
                    else
                        Some(outerExpr, innerExpr, Predicate.joinConjuncts remaining)

    /// スカラー相関サブクエリの実行関数。
    let runScalarCorrelatedSubquery
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (row: SqlValue array)
        =
        let withRow = withCurrentRow row scopes

        PlanScope.substituteStatement (branchSchemasOf plan sel) withRow sel
        >>= runner withRow ctx
        >>= fun (_, op) ->
            match Op.next op with
            | OpStep.OpError er -> err er
            | OpStep.OpDone -> ret SqlValue.Null
            | OpStep.OpRow(r, rest) ->
                match Op.next rest with
                | OpStep.OpError er -> err er
                | OpStep.OpDone -> ret r.[0]
                | OpStep.OpRow _ -> "スカラーサブクエリが 2行以上を返しました" |> DbError.constraintViolation |> err

    /// EXISTS 相関サブクエリの実行関数。
    let private runExistsCorrelatedSubquery
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (row: SqlValue array)
        =
        let withRow = withCurrentRow row scopes

        PlanScope.substituteStatement (branchSchemasOf plan sel) withRow sel
        >>= runner withRow ctx
        >>= fun (_, op) ->
            match Op.next op with
            | OpStep.OpError er -> err er
            | OpStep.OpDone -> ret (SqlValue.ofBool false)
            | OpStep.OpRow _ -> ret (SqlValue.ofBool true)

    /// IN 相関サブクエリの実行関数。
    let runInCorrelatedSubquery
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (resolve: Expr -> SqlValue array -> Result<SqlValue, DbError>)
        (left: Expr)
        (negated: bool)
        (row: SqlValue array)
        =
        let withRow = withCurrentRow row scopes

        PlanScope.substituteStatement (branchSchemasOf plan sel) withRow sel
        >>= runner withRow ctx
        >>= fun (_, op) ->
            ValueSet.build ctx.Budget op
            >>= fun set ->
                let membership =
                    {
                        Id = System.Guid.NewGuid().ToString "N"
                        Contains = set.Contains
                        Release = fun () -> (set :> System.IDisposable).Dispose()
                    }

                let result = resolve (Expr.InSet(left, membership, negated)) row
                membership.Release()
                result

    /// スカラーサブクエリの非相関実行に使う先頭行。
    /// 0行は `None`、2行以上は `ConstraintViolation`。
    /// <remarks>
    /// 継続を受け取らず値だけ返す。
    /// `k` をこの関数の内側で呼ぶと、共有ジェネリックで引数個数の違うtail callがportable tailcallヘルパー経由になり、
    /// 入れ子1段ごとにスタックフレームが残る（Windowsの1MiBスタックで落ちる）。
    /// 呼び出し側の継続から `k` を末尾呼び出しする。
    /// </remarks>
    let runScalarSubqueryFirstRow (plan: PlannedQuery) =
        OptimizerExec.exec plan.Context plan.Tree plan.Input
        >>= fun op ->
            match Op.next op with
            | OpStep.OpError er -> err er
            | OpStep.OpDone -> ret None
            | OpStep.OpRow(row, rest) ->
                match Op.next rest with
                | OpStep.OpError er -> err er
                | OpStep.OpDone -> ret (Some row.[0])
                | OpStep.OpRow _ -> DbError.constraintViolation "スカラーサブクエリが 2行以上を返しました" |> err

    /// EXISTSサブクエリの非相関実行。行が1つでもあればTRUE。
    /// <remarks>
    /// スカラーの版と同じ理由で継続を受け取らず、呼び出し側が `k` を末尾呼び出しする。
    /// </remarks>
    let runExistsSubqueryFirstRow (plan: PlannedQuery) =
        OptimizerExec.exec plan.Context plan.Tree plan.Input
        >>= fun op ->
            match Op.next op with
            | OpStep.OpError er -> err er
            | OpStep.OpDone -> ret false
            | OpStep.OpRow _ -> ret true

    /// サブクエリの結果を `IN` の候補集合にする。
    let withMembership (id: string) (plan: PlannedQuery) =
        OptimizerExec.exec plan.Context plan.Tree plan.Input
        >>= fun op ->
            ValueSet.build plan.Context.Budget op
            >>= fun set ->
                ret
                    {
                        Id = id
                        Contains = set.Contains
                        Release = fun () -> (set :> System.IDisposable).Dispose()
                    }

    /// 相関サブクエリのメタデータを登録し、`CorrelatedSubquery` 式を継続へ渡す。
    let registerCorrelatedPlan
        (ctx: ExecContext)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (kind: CorrelatedKind)
        (left: Expr option)
        (refs: int list)
        (run: SqlValue array -> Result<SqlValue, DbError>)
        (k: Expr -> Result<'r, DbError>)
        =
        let id = System.Guid.NewGuid().ToString "N"
        let depths = depthsOf refs

        ctx.CorrelatedPlans.[id] <-
            box
                {
                    Statement = sel
                    Plan = plan
                    Kind = kind
                    Left = left
                    OuterRefs = refs
                    Depths = depths
                }

        k (Expr.CorrelatedSubquery { Id = id; Run = run; Depths = depths })

    /// EXISTS の相関サブクエリを登録する
    /// （結果は外側行ごとに `runExistsCorrelatedSubquery` が求める）。
    let registerExistsCorrelated
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (refs: int list)
        (k: Expr -> Result<'r, DbError>)
        =
        let cache = correlatedCacheFor ctx scopes refs

        let run row =
            memoizeCorrelated cache (fun row -> runExistsCorrelatedSubquery runner ctx scopes sel plan row) row

        registerCorrelatedPlan ctx sel plan CorrelatedKind.Exists None refs run k
