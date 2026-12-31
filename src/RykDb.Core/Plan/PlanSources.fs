// ===========================================================================
// PlanSources — 派生テーブル・FROM/JOIN解決・集合演算の計画補助。
// 依存: DbError / Decorrelate / ExecContext / PlanBuilder / PlanBuilderSelect / PlanSetOp / Schema / SelectProjection
// ===========================================================================

namespace RykDb.Core

module internal PlanSources =
    /// 別名を実行文脈へ登録する（無ければそのまま）。
    let private withSourceAlias (schema: TableSchema) (alias: string option) (c: ExecContext) =
        match alias with
        | Some a -> ExecContext.withSchema a schema c
        | None -> c

    /// 1つのテーブル参照を実行文脈と入力スキーマへ登録する。
    let private registerOneSource (derived: Map<string, PlannedQuery>) (c: ExecContext, acc: Schema) (r: TableRef) =
        match derived |> Map.tryFind ((defaultArg r.Alias r.Name).ToLowerInvariant()) with
        | Some plan -> ret (c, Schema.concat acc plan.Output)
        | None ->
            result {
                let realName = r.Name
                let! schema = ExecContext.schemaOf realName c
                let c1 = ExecContext.withSchema realName schema c
                let c2 = withSourceAlias schema r.Alias c1
                return c2, Schema.concat acc (Schema.ofTable realName r.Alias schema)
            }

    /// 文の入力（FROM / JOIN）を実テーブルとして登録する。
    /// 派生テーブルはスキーマだけを連結する（カタログにもctx.Schemasにも登録しない）。
    /// 派生の引き当ては参照名（別名があれば別名）で行う。
    /// 実表名で引くと、実表に別名を付けても他の派生の別名と衝突して別の計画を使う。
    let registerSources (ctx: ExecContext) (derived: Map<string, PlannedQuery>) =
        foldOk (registerOneSource derived) (ctx, Schema.Empty)

    /// 解決済みのソースをFROMとJOINに分ける。
    let private splitFromAndJoins (stmt: SelectStatement) (rewritten: TableSource list) =
        if Option.isSome stmt.From then
            match rewritten with
            | [] -> None, []
            | first :: rest -> Some first, rest
        else
            None, rewritten

    /// 解決済みのFROM/JOINから文を組み直す。
    let rewriteResolvedSources (stmt: SelectStatement) (rewritten: TableSource list) =
        let fromSource, joinSources = splitFromAndJoins stmt rewritten

        let joins =
            List.map2 (fun (j: JoinClause) t -> { j with Table = t }) stmt.Joins joinSources

        { stmt with
            From = fromSource
            Joins = joins
        }

    /// 集合演算の1枝を結合する。
    let private appendSetBranch
        (ctx: ExecContext)
        (acc: PlannedQuery)
        (kind: SetOperationKind option, plan: PlannedQuery)
        =
        match kind with
        | Some kind -> PlanSetOp.appendSetBranch kind ctx acc plan
        | None -> ret acc

    /// 計画済みの集合演算枝を左から結合する。
    let combineSetBranches (ctx: ExecContext) (planned: (SetOperationKind option * PlannedQuery) list) =
        match planned with
        | [] -> DbError.internalError "集合演算の枝が計画されていません" |> err
        | (_, first) :: rest -> foldOk (appendSetBranch ctx) first rest

    /// 複合SELECTの末尾句だけを残した文を作る。
    let compoundTailStmt (stmt: SelectStatement) =
        { stmt with
            Items = []
            From = None
            Joins = []
            Where = None
            GroupBy = []
            Having = None
            SetOperations = []
        }

    /// 複合SELECTの外側スコープを作る。
    let compoundScopes (combined: PlannedQuery) (outer: OuterScope list) =
        {
            Schema = combined.Output
            Row = None
            Stable = outer |> List.forall (fun s -> s.Stable)
        }
        :: outer

    /// テーブル参照の重複判定に使う名前。
    let private sourceNameKey (r: TableRef) =
        (defaultArg r.Alias r.Name).ToLowerInvariant()

    /// 重複するテーブル参照の表示名を返す。
    let duplicateSourceName (sources: TableRef list) =
        sources
        |> List.countBy sourceNameKey
        |> List.tryFind (fun (_, c) -> c > 1)
        |> Option.bind (fun (key, _) ->
            sources
            |> List.tryFind (fun r -> sourceNameKey r = key)
            |> Option.map (fun r -> defaultArg r.Alias r.Name))

    /// FROM / JOINに派生テーブルがあるか。
    let hasDerivedSource (stmt: SelectStatement) =
        (match stmt.From with
         | Some(TableSource.Derived _) -> true
         | _ -> false)
        || stmt.Joins
           |> List.exists (fun j ->
               match j.Table with
               | TableSource.Derived _ -> true
               | _ -> false)

    /// 派生テーブルの出力スキーマへ別名の修飾を付ける。
    let private withQualifier (alias: string) (schema: Schema) =
        {
            Columns = schema.Columns |> Array.map (fun c -> { c with Qualifier = Some alias })
            Tables = [ alias ]
        }

    /// 派生テーブルの計画へ別名の修飾を付ける。
    let qualifyDerivedPlan (alias: string) (plan: PlannedQuery) =
        { plan with
            Output = withQualifier alias plan.Output
        }

    /// FROM / JOINの入力を `TableRef` に読み替える。
    /// `resolveSourcesC` が派生テーブルを実テーブル参照（別名）へ書き換えるので、
    /// ここに来る `Derived` は解決漏れ。
    let private sourceRef =
        function
        | TableSource.Named r -> r
        | TableSource.Derived(_, alias) -> { Name = alias; Alias = None }

    /// 文のFROM / JOINからテーブル参照を列挙する。
    let sourceRefsOf (stmt: SelectStatement) =
        (match stmt.From with
         | Some r -> [ sourceRef r ]
         | None -> [])
        @ (stmt.Joins |> List.map (fun j -> sourceRef j.Table))

    /// 計画結果のレコードを組み立てる。
    let private plannedQueryOf inputSchema ctx2 tree projection =
        {
            Output =
                {
                    Columns = projection.ReferenceHeader
                    Tables = []
                }
            Header =
                {
                    Columns = projection.DisplayHeader
                    Tables = []
                }
            Input = inputSchema
            Context = ctx2
            Tree = tree
        }

    /// 解決済みのSELECTから論理木を組み、計画レコードを返す。
    /// 継続は受け取らない。
    let buildPlanFromResolved
        (ctx: ExecContext)
        (schema: Schema)
        (items: SelectItem list)
        (derived: Map<string, PlannedQuery>)
        (resolved: SelectStatement)
        =
        result {
            let! tree = PlanBuilder.buildLogicalWith ctx resolved derived
            let! tree = Decorrelate.rewrite ctx schema tree
            return plannedQueryOf schema ctx tree (SelectProjection.create schema items)
        }

    /// 複合SELECTの末尾句を結合済みの計画へ適用する。
    /// 継続は受け取らない。
    let applySetTail (combined: PlannedQuery) (tail: SelectStatement) =
        PlanBuilderSelect.applySetOperationTail combined.Output tail combined.Tree
        |> Result.map (fun tree -> { combined with Tree = tree })

    /// 解決済みの各フィールドをSELECTへ戻して継続へ渡す。
    let finishResolvedSelect
        (k: SelectStatement -> Result<'r, DbError>)
        (items: SelectItem list)
        (joins: JoinClause list)
        (whereE: Expr option)
        (groupBy: Expr list)
        (having: Expr option)
        (orderBy: SortKey list)
        (limit: Expr option)
        (offset: Expr option)
        (stmt: SelectStatement)
        =
        k
            { stmt with
                Items = items
                Joins = joins
                Where = whereE
                GroupBy = groupBy
                Having = having
                OrderBy = orderBy
                Limit = limit
                Offset = offset
            }
