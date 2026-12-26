// ===========================================================================
// PlanSetOp — 集合演算の項のグループ化と、計画済みの枝の結合。
// 依存: DbError / Logical / Schema
// ===========================================================================

namespace RykDb.Core

/// 集合演算の項。
/// `INTERSECT` は `UNION` / `EXCEPT` より強く結合するので、
/// 連続する `INTERSECT` を1つの項としてまとめる。
type internal SetTerm =
    {
        /// この項の直前の集合演算（先頭の項だけNone）。
        Kind: SetOperationKind option
        /// 項の先頭のSELECT。
        Head: SelectStatement
        /// 項に続く `INTERSECT` のSELECT（出現順）。
        Intersects: SelectStatement list
    }

module internal PlanSetOp =
    /// 集合演算の枝からORDER BY / LIMIT / OFFSET / 集合演算を除く。
    let clearSetOperations (s: SelectStatement) =
        { s with
            OrderBy = []
            Limit = None
            Offset = None
            SetOperations = []
        }

    /// 項を閉じる（`Intersects` を出現順へ戻す）。
    let private closeSetTerm (term: SetTerm) =
        { term with
            Intersects = List.rev term.Intersects
        }

    /// 集合演算の枝を `INTERSECT` > `UNION` / `EXCEPT` の優先順位で項にまとめる。
    /// 同じ優先順位の `UNION` / `EXCEPT` は左結合なので、出現順のまま項を並べる。
    [<TailCall>]
    let rec private groupSetTermsLoop (current: SetTerm) (done': SetTerm list) =
        function
        | [] -> closeSetTerm current :: done' |> List.rev
        | op: SetOperation :: rest ->
            match op.Kind with
            | SetOperationKind.Intersect ->
                groupSetTermsLoop
                    { current with
                        Intersects = op.Statement :: current.Intersects
                    }
                    done'
                    rest
            | kind ->
                let closed = closeSetTerm current

                groupSetTermsLoop
                    {
                        Kind = Some kind
                        Head = op.Statement
                        Intersects = []
                    }
                    (closed :: done')
                    rest

    /// 集合演算の枝を項にまとめる（先頭の項は `Kind = None`）。
    let groupSetTerms (stmt: SelectStatement) =
        groupSetTermsLoop
            {
                Kind = None
                Head = stmt
                Intersects = []
            }
            []
            stmt.SetOperations

    /// 先頭と列数が異なる最初の枝を返す。
    let private firstWidthMismatch (expected: int) (plans: PlannedQuery list) =
        plans
        |> List.indexed
        |> List.tryFind (fun (_, plan) -> plan.Header.Columns.Length <> expected)

    /// 集合演算の計画レコードを組み立てる。
    let private combinedPlanOf
        (kind: SetOperationKind)
        (ctx: ExecContext)
        (first: PlannedQuery)
        (plans: PlannedQuery list)
        =
        {
            Output = first.Output
            Header = first.Header
            Input = plans |> List.map _.Input |> Schema.concatAll
            Context = ctx
            Tree = Logical.SetOp(kind, plans)
        }

    /// 集合演算の枝を1つの計画へまとめる。
    /// 列数は全枝で一致させる（列名・値の型は先頭の枝に従う）。
    let combineSetOp (kind: SetOperationKind) (ctx: ExecContext) =
        function
        | [] -> DbError.internalError "集合演算の枝が計画されていません" |> err
        | first :: _ as plans ->
            match firstWidthMismatch first.Header.Columns.Length plans with
            | Some(index, plan) ->
                sprintf
                    "%sの列数が一致しません（1番目: %d列、%d番目: %d列）"
                    kind.Name
                    first.Header.Columns.Length
                    (index + 1)
                    plan.Header.Columns.Length
                |> DbError.create ErrorKind.SyntaxError
                |> err
            | None -> ret (combinedPlanOf kind ctx first plans)

    /// 集合演算の枝を1つ追加する。
    /// 直前のノードが同じ種類なら枝を連結して木を浅くする
    /// （`(A UNION ALL B) UNION ALL C` は `A UNION ALL B UNION ALL C` と同じ）。
    let appendSetBranch (kind: SetOperationKind) (ctx: ExecContext) (acc: PlannedQuery) (plan: PlannedQuery) =
        match acc.Tree with
        | Logical.SetOp(prev, plans) when prev = kind -> combineSetOp kind ctx (plans @ [ plan ])
        | _ -> combineSetOp kind ctx [ acc; plan ]
