// ===========================================================================
// PlanScope — 相関サブクエリの外側スコープと、外側行の値への置換。
// 依存: Expr / Logical / Schema / SqlName / SqlValue
// ===========================================================================

namespace RykDb.Core

/// 相関サブクエリの外側スコープ。
/// 先頭が直近の外側（式を含むクエリの入力）で、後ろへ行くほど外側。
type internal OuterScope =
    {
        Schema: Schema
        /// 実行時に行が確定していないスコープ（計画中のクエリ自身）はNone。
        Row: Row option
        /// 外側クエリが行ごとにDBを変更し得るか（DMLの式はfalse）。
        /// falseの間はEXISTSのValueSet書き換えと結果メモ化を行わない
        /// （同じ外側行でも、先行する行の更新でサブクエリの結果が変わり得る）。
        Stable: bool
    }

module internal PlanScope =
    /// 修飾子が内側スコープのテーブルを指しているか。
    /// 内側に同名のテーブルがあるなら、列が無くても外側へはフォールバックしない（SQLのスコープ規則）。
    let shadowedByInner (inner: Schema) (r: ColumnRef) =
        match r.Qualifier with
        | None -> false
        | Some q -> inner.Tables |> List.exists (SqlName.equal q)

    /// 内側で解決できず、外側スコープに一致する列参照の位置（0 = 直近）を返す。
    /// 外側スコープを先頭から走査して一致位置を返す。
    [<TailCall>]
    let rec private outerScopeIndexLoop (r: ColumnRef) (i: int) =
        function
        | [] -> None
        | s :: rest ->
            match Schema.resolve r s.Schema with
            | Ok _ -> Some i
            | Error _ -> outerScopeIndexLoop r (i + 1) rest

    /// 外側スコープの列参照を解決する。
    let outerScopeIndex (inner: Schema) (scopes: OuterScope list) (r: ColumnRef) =
        if Schema.resolve r inner |> Result.isOk || shadowedByInner inner r then
            None
        else
            outerScopeIndexLoop r 0 scopes

    /// 論理木が直接参照する式を列挙する。
    /// 派生テーブル・集合演算の枝は別スコープなので含めない。
    let private childrenOf =
        function
        | Logical.Filter(e, child) -> [ e ], [ child ]
        | Logical.Project(items, child) -> items |> List.map _.Expression, [ child ]
        | Logical.Join(_, _, on, left, right) -> [ on ], [ left; right ]
        | Logical.SemiJoin(on, left, right)
        | Logical.AntiJoin(on, left, right) -> [ on ], [ left; right ]
        | Logical.MarkJoin(_, whereOn, keyOn, nullKey, left, right) ->
            whereOn :: (Option.toList keyOn @ Option.toList nullKey), [ left; right ]
        | Logical.Aggregate(groupBy, aggs, child) -> groupBy @ (aggs |> List.map (fun (_, _, _, e) -> e)), [ child ]
        | Logical.Having(h, aggs, groupBy, child) ->
            h :: (aggs |> List.map (fun (_, _, _, e) -> e)) @ groupBy, [ child ]
        | Logical.Distinct child -> [], [ child ]
        | Logical.Sort(keys, child) -> keys |> List.map _.Expression, [ child ]
        | Logical.Limit(_, _, child) -> [], [ child ]
        | Logical.Scan _
        | Logical.Values _
        | Logical.Derived _
        | Logical.SetOp _ -> [], []

    /// 入れ子の相関から引き継ぐ外側スコープ位置を返す。
    let private inheritedCorrelatedDepths (c: CorrelatedSubquery) =
        c.Depths |> List.filter (fun d -> d >= 2) |> List.map (fun d -> d - 2)

    /// 論理木が相関している外側スコープの位置（0 = 直近の外側）を集める。
    /// 入れ子の相関サブクエリは、その `Depths` のうち深さ2以上
    /// （このクエリより外側への依存）だけを引き継ぐ。
    /// 集合演算の枝は入力スキーマが枝ごとに違うので、
    /// 作業リストに「その木を評価する入力スキーマ」を一緒に積む。
    /// 式の中の外側参照位置を累積する畳み込み関数を作る。
    let private outerRefsAddExpr (scopes: OuterScope list) (scopeSchema: Schema) =
        Expr.fold (fun acc ->
            function
            | Expr.Column c ->
                match outerScopeIndex scopeSchema scopes c with
                | Some i -> i :: acc
                | None -> acc
            | Expr.Name n ->
                match outerScopeIndex scopeSchema scopes { Qualifier = None; Name = n } with
                | Some i -> i :: acc
                | None -> acc
            | Expr.CorrelatedSubquery c -> inheritedCorrelatedDepths c |> List.fold (fun acc d -> d :: acc) acc
            | _ -> acc)

    /// 論理木を作業リストで辿って外側参照位置を集める。
    [<TailCall>]
    let rec private outerRefsCollect (addExpr: Schema -> 'a -> Expr -> 'a) (acc: 'a) =
        function
        | [] -> acc
        | (scopeSchema, t) :: rest ->
            match t with
            | Logical.SetOp(_, plans) ->
                let branches = plans |> List.map (fun p -> p.Input, p.Tree)
                outerRefsCollect addExpr acc (branches @ rest)
            | _ ->
                let exprs, kids = childrenOf t
                let children = kids |> List.map (fun k -> scopeSchema, k)
                outerRefsCollect addExpr (List.fold (addExpr scopeSchema) acc exprs) (children @ rest)

    /// 相関サブクエリが参照する外側の列を集める。
    let outerRefs (inner: Schema) (scopes: OuterScope list) (tree: Logical) =
        outerRefsCollect (outerRefsAddExpr scopes) [] [ (inner, tree) ] |> List.distinct

    /// 外側参照を外側行の値へ置き換える（内側スコープが優先）。
    /// 解決できない参照はそのまま残し、評価時の `NameError` に委ねる。
    /// 外側スコープを走査して列参照を行の値へ置き換える。
    [<TailCall>]
    let rec private substituteOuterLoop (r: ColumnRef) (scopes: OuterScope list) =
        function
        | [] -> None
        | s :: rest ->
            match Schema.resolve r s.Schema with
            | Ok i ->
                match s.Row with
                | Some row when i >= 0 && i < row.Length ->
                    match row.[i] with
                    | SqlValue.Unloaded -> None
                    | v -> Some(Expr.Value v)
                | _ -> None
            | Error _ -> substituteOuterLoop r scopes rest

    /// 内側で解決できない列参照を外側行の値へ置き換える。
    let private substituteOuterRef (inner: Schema) (scopes: OuterScope list) (r: ColumnRef) =
        if Schema.resolve r inner |> Result.isOk || shadowedByInner inner r then
            None
        else
            substituteOuterLoop r scopes scopes

    /// 外側の列参照を値に置き換える。
    let private substituteOuter (inner: Schema) (scopes: OuterScope list) (e: Expr) =
        Expr.rewrite
            (function
            | Expr.Column c as x -> defaultArg (substituteOuterRef inner scopes c) x
            | Expr.Name n as x -> defaultArg (substituteOuterRef inner scopes { Qualifier = None; Name = n }) x
            | x -> x)
            e

    /// 集合演算の枝を置換するときの作業フレーム。
    /// 枝は必ずコア（`SetOperations` を持たない）だが、
    /// 入れ子の相関も扱えるよう明示スタックで辿る。
    type private SubstituteFrame =
        {
            /// 枝以外を置換済みの文（`SetOperations` は空）。
            Base: SelectStatement
            /// 処理中の枝（`Kind` を保つため元のレコードを保持する）。
            Current: SetOperation
            /// まだ処理していない枝。
            Rest: SetOperation list
            /// `Rest` の各枝に対応する入力スキーマ（足りなければ `Fallback`）。
            RestSchemas: Schema list
            /// 枝のスキーマが分からないときの保守的な入力（その枝の入力）。
            Fallback: Schema
            /// 置換済みの枝（逆順）。
            Done: SetOperation list
        }

    /// 置換の作業状態。
    /// `Visit` は文とその入力スキーマ、および後続の枝（`UNION ALL`）の入力スキーマ。
    type private SubstituteStep =
        | Visit of SelectStatement * Schema * Schema list
        | Completed of SelectStatement

    /// 省略可能な式へ置換を適用する。
    let private substituteOpt (sub: 'a -> Result<'b, 'c>) =
        function
        | None -> ret None
        | Some e -> sub e |> Result.map Some

    /// SELECT項目の式へ置換を適用する。
    let private substituteItemsOf (sub: Expr -> Result<Expr, DbError>) (items: SelectItem list) =
        items
        |> List.map (fun i -> sub i.Expression |> Result.map (fun e -> { i with Expression = e }))
        |> all

    /// JOINのON式へ置換を適用する。
    let private substituteJoinsOf (sub: Expr -> Result<Expr, DbError>) (joins: JoinClause list) =
        joins
        |> List.map (fun j -> sub j.On |> Result.map (fun e -> { j with On = e }))
        |> all

    /// ORDER BYの式へ置換を適用する。
    let private substituteSortsOf (sub: Expr -> Result<Expr, DbError>) (keys: SortKey list) =
        keys
        |> List.map (fun k -> sub k.Expression |> Result.map (fun e -> { k with Expression = e }))
        |> all

    /// SELECT文の各フィールドへ置換を適用する（集合演算の枝は外す）。
    let private substituteStatementFields
        (sub: Expr -> Result<Expr, DbError>)
        (subOpt: Expr option -> Result<Expr option, DbError>)
        (s: SelectStatement)
        =
        result {
            let! items = substituteItemsOf sub s.Items
            let! joins = substituteJoinsOf sub s.Joins
            let! whereE = subOpt s.Where
            let! groupBy = s.GroupBy |> List.map sub |> all
            let! having = subOpt s.Having
            let! orderBy = substituteSortsOf sub s.OrderBy
            let! limit = subOpt s.Limit
            let! offset = subOpt s.Offset

            return
                { s with
                    Items = items
                    Joins = joins
                    Where = whereE
                    GroupBy = groupBy
                    Having = having
                    OrderBy = orderBy
                    Limit = limit
                    Offset = offset
                    SetOperations = []
                }
        }

    /// 枝の入力スキーマを取り出す（無ければFallback）。
    let private schemaAndRestOf (fallback: Schema) =
        function
        | schema :: tail -> schema, tail
        | [] -> fallback, []

    /// 置換済みの枝から文を組み直す（`done'` は直近の枝を先頭に積んだリスト）。
    let private completedStatementOf (frame: SubstituteFrame) (done': SetOperation list) =
        Completed
            { frame.Base with
                SetOperations = done' |> List.rev
            }

    /// 集合演算の枝を明示スタックで降りて置換する。
    [<TailCall>]
    let rec private substituteStatementLoop
        (substituteFields: Schema -> SelectStatement -> Result<SelectStatement, DbError>)
        (frames: SubstituteFrame list)
        =
        function
        | Visit(s, inner, branchSchemas) ->
            match substituteFields inner s with
            | Ok baseStmt ->
                match s.SetOperations with
                | [] -> substituteStatementLoop substituteFields frames (Completed baseStmt)
                | first :: rest ->
                    let firstSchema, restSchemas = schemaAndRestOf inner branchSchemas

                    substituteStatementLoop
                        substituteFields
                        ({
                            Base = baseStmt
                            Current = first
                            Rest = rest
                            RestSchemas = restSchemas
                            Fallback = inner
                            Done = []
                         }
                         :: frames)
                        (Visit(first.Statement, firstSchema, []))
            | Error e -> err e
        | Completed doneStmt ->
            match frames with
            | [] -> ret doneStmt
            | frame :: outerFrames ->
                let done' =
                    { frame.Current with
                        Statement = doneStmt
                    }
                    :: frame.Done

                match frame.Rest with
                | [] -> substituteStatementLoop substituteFields outerFrames (completedStatementOf frame done')
                | next :: rest ->
                    let nextSchema, restSchemas = schemaAndRestOf frame.Fallback frame.RestSchemas

                    substituteStatementLoop
                        substituteFields
                        ({ frame with
                            Current = next
                            Rest = rest
                            RestSchemas = restSchemas
                            Done = done'
                         }
                         :: outerFrames)
                        (Visit(next.Statement, nextSchema, []))

    /// 枝スキーマからコアと集合演算のスキーマを分ける。
    let private coreAndSetOpSchemas (branchSchemas: Schema list) =
        match branchSchemas with
        | schema :: rest -> schema, rest
        | [] -> Schema.Empty, []

    /// SELECT文の各式へ外側参照の置換を適用する（入れ子の文には入らない）。
    let private substituteFields (scopes: OuterScope list) (inner: Schema) (s: SelectStatement) =
        let sub = substituteOuter inner scopes
        substituteStatementFields sub (substituteOpt sub) s

    /// 文の各式に外側参照の置換を適用する。
    /// 入れ子のサブクエリ（`Subquery` / `Exists`）の内部には入らない
    /// （そのスコープは実行時に別途解決する）。
    /// 集合演算の枝は自前の入力スキーマを持つので、`branchSchemas`
    /// （コア → `UNION ALL` の順）の枝ごとのスキーマで外側参照を判定する。
    /// 枝2に外側と同じ名前の表があるだけで、枝1の外側参照を内側と誤判定しない。
    /// 枝は明示スタックで降りて戻りながら組み直す（自己再帰は全経路で末尾）。
    let substituteStatement (branchSchemas: Schema list) (scopes: OuterScope list) (stmt: SelectStatement) =
        let coreSchema, setOpSchemas = coreAndSetOpSchemas branchSchemas
        substituteStatementLoop (substituteFields scopes) [] (Visit(stmt, coreSchema, setOpSchemas))
