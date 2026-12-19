// ===========================================================================
// PlanCorrelated — 相関サブクエリの判定・実行・登録と、集合演算の枝スキーマ。
// 依存: DbError / Expr / KeyBuilder / Logical / Op / PlanExec / PlanScope / Predicate / Schema / SqlName / SqlValue / ValueSet
// ===========================================================================

namespace RykDb.Core

/// 相関サブクエリの結果キャッシュの上限。
module private CorrelatedCacheLimits =
    [<Literal>]
    let MaxEntries = 1024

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
        if table.Count < CorrelatedCacheLimits.MaxEntries then
            table.[key] <- value

module internal PlanCorrelated =
    /// EXISTSをValueSetへ置き換えた`Membership.Id`の接頭辞。
    [<Literal>]
    let ExistsMembershipPrefix = "exists:"

    /// 式の列参照が内側スコープ・直近の外側スコープ・その他のどれを指すか。
    type private RefSide =
        | InnerSide
        | OuterSide
        | OtherSide

    /// 式の列参照を集める（非修飾名は修飾子なしとして扱う）。
    let private exprRefsOf =
        Expr.fold
            (fun acc x ->
                match x with
                | Expr.Column c -> c :: acc
                | Expr.Name n -> { Qualifier = None; Name = n } :: acc
                | _ -> acc)
            []

    /// 列参照のスコープを判定する。
    /// 内側に同名のテーブルがある場合は、列が無くても内側（SQLのスコープ規則）。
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
            match e |> exprRefsOf |> List.map (refSideOf inner scopes) with
            | [] -> None
            | sides when List.forall ((=) InnerSide) sides -> Some InnerSide
            | sides when List.forall ((=) OuterSide) sides -> Some OuterSide
            | _ -> None

    /// 1つの列参照が未知（内側でも直近の外側でも解決できない）か。
    let private refHasUnknown (inner: Schema) (scopes: OuterScope list) (r: ColumnRef) =
        Schema.resolve r inner |> Result.isError && PlanScope.shadowedByInner inner r
        || refSideOf inner scopes r = OtherSide

    /// 式に、内側にも直近の外側にも解決できない列参照が含まれるか。
    /// EXISTSの投影を置き換えるときに、未知の列のエラーを隠さないために使う。
    let private hasUnknownRef (inner: Schema) (scopes: OuterScope list) (e: Expr) =
        Expr.fold
            (fun found x ->
                found
                || match x with
                   | Expr.Column c -> refHasUnknown inner scopes c
                   | Expr.Name n -> refHasUnknown inner scopes { Qualifier = None; Name = n }
                   | _ -> false)
            false
            e

    /// 1つの列参照が直近の外側を指すか。
    let private refHasOuter (inner: Schema) (scopes: OuterScope list) (r: ColumnRef) =
        refSideOf inner scopes r = OuterSide

    /// 式に直近の外側スコープへの参照が含まれるか。
    let private hasOuterRef (inner: Schema) (scopes: OuterScope list) (e: Expr) =
        Expr.fold
            (fun found x ->
                found
                || match x with
                   | Expr.Column c -> refHasOuter inner scopes c
                   | Expr.Name n -> refHasOuter inner scopes { Qualifier = None; Name = n }
                   | _ -> false)
            false
            e

    /// 直近の外側スコープの先頭テーブル（FROMの先頭）だけのスキーマ。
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
    /// FROMの先頭テーブルはON / WHEREのどの位置でも利用できるので、
    /// 後続JOINを参照するEXISTSをONの先頭へ持ち上げてしまう事故を防ぐ。
    let private exprUsesOnlyFirstTable (e: Expr) =
        function
        | [] -> false
        | s :: _ ->
            match firstTableSchema s.Schema with
            | None -> false
            | Some first ->
                let refs = exprRefsOf e

                not refs.IsEmpty
                && refs |> List.forall (fun r -> Schema.resolve r first |> Result.isOk)

    /// EXISTSの相関取り出しが使えない句があるか。
    let private hasUnsupportedSetClause (sel: SelectStatement) =
        not sel.SetOperations.IsEmpty
        || not sel.GroupBy.IsEmpty
        || sel.Having.IsSome
        || sel.Limit.IsSome
        || sel.Offset.IsSome
        || not sel.OrderBy.IsEmpty
        || sel.Items |> List.exists (fun i -> Expr.isAggregate i.Expression)

    /// EXISTSの相関取り出しを試す形か（集合演算・集約・LIMIT等を持たない）。
    let private existsCorrelationSupported
        (decorrelate: bool)
        (inner: Schema)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        =
        decorrelate
        && scopes |> List.forall _.Stable
        && not (hasUnsupportedSetClause sel)
        && not (sel.Items |> List.exists (fun i -> hasUnknownRef inner scopes i.Expression))

    /// 1つの連言から「内側式 = 外側式」の候補を取り出す。
    let private equalityCandidateOf (inner: Schema) (scopes: OuterScope list) (i: int) =
        function
        | Expr.Binary(BinaryOp.Eq, a, b) ->
            match exprSideOf inner scopes a, exprSideOf inner scopes b with
            | Some OuterSide, Some InnerSide -> Some(i, a, b)
            | Some InnerSide, Some OuterSide -> Some(i, b, a)
            | _ -> None
        | _ -> None

    /// 連言から「内側式 = 外側式」の候補を1つだけ取り出す。
    let private singleEqualityCorrelation (inner: Schema) (scopes: OuterScope list) (conjuncts: Expr list) =
        let candidates =
            conjuncts
            |> List.indexed
            |> List.choose (fun (i, c) -> equalityCandidateOf inner scopes i c)

        match candidates with
        | [ i, outerExpr, innerExpr ] -> Some(i, outerExpr, innerExpr)
        | _ -> None

    /// 指定位置を除いた連言を返す。
    let private remainingConjunctsOf (skip: int) (conjuncts: Expr list) =
        conjuncts
        |> List.indexed
        |> List.choose (fun (j, c) -> if j = skip then None else Some c)

    /// EXISTSの相関等値から (外側式, 内側キー式, 残りのWHERE) を取り出す。
    /// 対象は単一の `内側式 = 外側式` conjunctだけ。
    /// 残りのconjunctやJOINのONに外側参照が残る場合はNone
    /// （呼び出し側は現行のApplyにフォールバックする）。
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
                    let remaining = remainingConjunctsOf i conjuncts

                    if not (exprUsesOnlyFirstTable outerExpr scopes) then
                        None
                    elif remaining |> List.exists (hasOuterRef inner scopes) then
                        None
                    elif sel.Joins |> List.exists (fun j -> hasOuterRef inner scopes j.On) then
                        None
                    else
                        Some(outerExpr, innerExpr, Predicate.joinConjuncts remaining)

    /// 現在のクエリの行を先頭に差し込んだスコープ列。
    let private withCurrentRow (row: Row) =
        function
        | s :: rest -> { s with Row = Some row } :: rest
        | [] -> []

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

    /// 指定位置の枝の入力スキーマを返す（無ければ全体の入力）。
    let private branchSchemaAt (branches: PlannedQuery list) (fallback: Schema) (i: int) =
        branches
        |> List.tryItem i
        |> Option.map (fun p -> p.Input)
        |> Option.defaultValue fallback

    /// 相関サブクエリの枝ごとの入力スキーマ（コア → 集合演算の枝の順）。
    /// 複合文の枝は入力スキーマが違う。全体を連結したスキーマで外側参照を判定すると、
    /// 枝2に同名の表があるだけで枝1の外側参照を内側と誤判定する。
    /// 枝の数が文と合わないときは全体の入力（保守的）で埋める。
    let private branchSchemasOf (plan: PlannedQuery) (stmt: SelectStatement) =
        let branches = branchLeaves [] [ plan ]
        List.init (1 + stmt.SetOperations.Length) (branchSchemaAt branches plan.Input)

    /// 外側行を差し込んで文を置換し、runnerで実行する。
    let private substituteAndRunCorrelated runner ctx scopes sel plan row =
        let withRow = withCurrentRow row scopes

        PlanScope.substituteStatement (branchSchemasOf plan sel) withRow sel
        >>= runner withRow ctx

    /// Opの先頭行を値として返す（0行はNone、2行以上はエラー）。
    let private scalarFirstRow (op: Op) =
        match Op.next op with
        | OpStep.OpError er -> err er
        | OpStep.OpDone -> ret None
        | OpStep.OpRow(row, rest) ->
            match Op.next rest with
            | OpStep.OpError er -> err er
            | OpStep.OpDone -> ret (Some row.[0])
            | OpStep.OpRow _ -> DbError.constraintViolation "スカラーサブクエリが2行以上を返しました" |> err

    /// スカラー相関サブクエリの実行関数。
    let runScalarCorrelatedSubquery
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (row: Row)
        =
        substituteAndRunCorrelated runner ctx scopes sel plan row
        >>= fun (_, op) -> scalarFirstRow op |> Result.map (Option.defaultValue SqlValue.Null)

    /// Opに1行でもあればTRUEを返す。
    let private existsOfOp (op: Op) =
        match Op.next op with
        | OpStep.OpError er -> err er
        | OpStep.OpDone -> ret (SqlValue.ofBool false)
        | OpStep.OpRow _ -> ret (SqlValue.ofBool true)

    /// EXISTS相関サブクエリの実行関数。
    let private runExistsCorrelatedSubquery
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (row: Row)
        =
        substituteAndRunCorrelated runner ctx scopes sel plan row
        >>= fun (_, op) -> existsOfOp op

    /// ValueSetからIN集合のメタデータを作る。
    let private membershipOf (id: string) (set: ValueSet) =
        {
            Id = id
            Count = set.Count
            HasNull = set.HasNull
            Contains = set.Contains
            Release = fun () -> (set :> System.IDisposable).Dispose()
        }

    /// IN相関サブクエリの実行関数。
    let runInCorrelatedSubquery
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (resolve: Expr -> Row -> Result<SqlValue, DbError>)
        (left: Expr)
        (negated: bool)
        (row: Row)
        =
        substituteAndRunCorrelated runner ctx scopes sel plan row
        >>= fun (_, op) ->
            ValueSet.build ctx.Budget op
            >>= fun set ->
                let membership = membershipOf (System.Guid.NewGuid().ToString "N") set
                let result = resolve (Expr.InSet(left, membership, negated)) row
                membership.Release()
                result

    /// 計画を実行してOpを返す。
    let private execPlanOp (plan: PlannedQuery) =
        PlanExec.exec plan.Context plan.Tree plan.Input

    /// スカラーサブクエリの非相関実行に使う先頭行。
    /// 0行は `None`、2行以上は `ConstraintViolation`。
    /// <remarks>
    /// 継続を受け取らず値だけ返す。
    /// `k` をこの関数の内側で呼ぶと、共有ジェネリックで引数個数の違うtail callがportable tailcallヘルパー経由になり、
    /// 入れ子1段ごとにスタックフレームが残る（Windowsの1MiBスタックで落ちる）。
    /// 呼び出し側の継続から `k` を末尾呼び出しする。
    /// </remarks>
    let runScalarSubqueryFirstRow (plan: PlannedQuery) = execPlanOp plan >>= scalarFirstRow

    /// EXISTSサブクエリの非相関実行。行が1つでもあればTRUE。
    /// <remarks>
    /// スカラーの版と同じ理由で継続を受け取らず、呼び出し側が `k` を末尾呼び出しする。
    /// </remarks>
    let runExistsSubqueryFirstRow (plan: PlannedQuery) =
        execPlanOp plan
        >>= fun op ->
            match Op.next op with
            | OpStep.OpError er -> err er
            | OpStep.OpDone -> ret false
            | OpStep.OpRow _ -> ret true

    /// サブクエリの結果を `IN` の候補集合にする。
    let withMembership (id: string) (plan: PlannedQuery) =
        execPlanOp plan
        >>= fun op -> ValueSet.build plan.Context.Budget op >>= fun set -> ret (membershipOf id set)

    /// 相関サブクエリの依存深さ（1 = 直近の外側行）。
    let private depthsOf = List.map ((+) 1) >> List.sort

    /// 相関サブクエリのメタデータレコードを作る。
    let private correlatedInfoOf sel plan kind left refs depths =
        {
            Statement = sel
            Plan = plan
            Kind = kind
            Left = left
            OuterRefs = refs
            Depths = depths
        }

    /// 相関サブクエリのメタデータを登録し、`CorrelatedSubquery` 式を返す。
    /// 継続は受け取らない。
    let registerCorrelatedPlan
        (ctx: ExecContext)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (kind: CorrelatedKind)
        (left: Expr option)
        (refs: int list)
        (run: Row -> Result<SqlValue, DbError>)
        =
        let id = System.Guid.NewGuid().ToString "N"
        let depths = depthsOf refs
        ctx.CorrelatedPlans.[id] <- box (correlatedInfoOf sel plan kind left refs depths)
        Expr.CorrelatedSubquery { Id = id; Run = run; Depths = depths }

    /// 直近の外側行だけに依存し、DMLでなければメモ化できる。
    let private canMemoize (ctx: ExecContext) (scopes: OuterScope list) (refs: int list) =
        ctx.Decorrelate
        && scopes |> List.forall (fun s -> s.Stable)
        && not refs.IsEmpty
        && List.forall ((=) 0) refs

    /// 直近の外側行だけに依存する相関サブクエリの結果キャッシュを作る。
    /// 深さ2以上（外側の外側）に依存する場合は、外側行だけでは結果が決まらないので使わない。
    /// DMLの式は、先行する行の更新で結果が変わり得るのでメモ化しない。
    let correlatedCacheFor (ctx: ExecContext) (scopes: OuterScope list) (refs: int list) =
        if canMemoize ctx scopes refs then
            Some(CorrelatedResultCache())
        else
            None

    /// キャッシュを引く（無ければ実行して登録する）。
    let private cachedResultOf (run: Row -> Result<SqlValue, DbError>) (row: Row) (c: CorrelatedResultCache) =
        match KeyBuilder.ofValues row with
        | Error _ -> run row
        | Ok key ->
            match c.TryGet key with
            | Some value -> value
            | None ->
                let value = run row
                c.Add(key, value)
                value

    /// 外側行の全体をキーにして相関サブクエリの結果を再利用する。
    let memoizeCorrelated (run: Row -> Result<SqlValue, DbError>) (row: Row) =
        function
        | None -> run row
        | Some(c: CorrelatedResultCache) -> cachedResultOf run row c

    /// EXISTSの相関サブクエリを登録する
    /// （結果は外側行ごとに `runExistsCorrelatedSubquery` が求める）。
    let registerExistsCorrelated
        (runner: OuterScope list -> ExecContext -> SelectStatement -> Result<Schema * Op, DbError>)
        (ctx: ExecContext)
        (scopes: OuterScope list)
        (sel: SelectStatement)
        (plan: PlannedQuery)
        (refs: int list)
        =
        let cache = correlatedCacheFor ctx scopes refs

        let run row =
            memoizeCorrelated (runExistsCorrelatedSubquery runner ctx scopes sel plan) row cache

        registerCorrelatedPlan ctx sel plan CorrelatedKind.Exists None refs run
