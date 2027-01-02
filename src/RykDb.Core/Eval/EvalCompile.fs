// ===========================================================================
// EvalCompile — 式のコンパイル済み評価器（式ごとのクロージャ）と深さ判定。
// 依存: DbError / EvalCps / EvalPrepare / EvalValue / Expr / Scalar / SqlName / SqlValue / TruthValue
// 式の種別を追加するときは `EvalCps.step`（`descend` / `arrive`）と `compileEval` の両方を更新する。
// ===========================================================================

namespace RykDb.Core

/// 式のコンパイル済み評価器。
/// 深さが `MaxCompileDepth` 以内の式を、子の評価器を呼ぶクロージャに組む。
/// これを超える式は `EvalCps.evalV` へ回し、呼び出しのネストによるスタック消費を抑える。
/// NULLの伝播と3値論理はSQL標準に合わせる。
module internal EvalCompile =
    /// コンパイル済み評価器として組む式の最大の深さ。
    /// これを超える式はCPS評価機へ回し、呼び出しのネストによるスタック消費を抑える。
    [<Literal>]
    let private MaxCompileDepth = 64

    /// 式の深さ（根から葉までのノード数）を求める本体（明示スタック）。
    [<TailCall>]
    let rec private depthLoop (stack: (Expr * int) list) (best: int) =
        match stack with
        | [] -> best
        | (node, depth) :: rest ->
            let next = depth + 1

            let pushed =
                Expr.children node |> List.fold (fun acc child -> (child, next) :: acc) rest

            depthLoop pushed (max best next)

    /// INリストの候補を先頭から評価し、最初の一致・エラーで打ち切る。
    [<TailCall>]
    let rec private evalInListCandidates
        (xv: SqlValue)
        (negated: bool)
        (candidates: (RowView -> DbResult<SqlValue>) array)
        (view: RowView)
        (i: int)
        (sawUnknown: bool)
        =
        if i >= candidates.Length then
            EvalValue.inListFinalOf negated sawUnknown |> DbOk
        else
            match candidates.[i]view with
            | DbOk v ->
                match EvalValue.truthOf CompareOp.Eq xv v with
                | DbOk TruthValue.True -> not negated |> SqlValue.ofBool |> DbOk
                | DbOk TruthValue.Unknown -> evalInListCandidates xv negated candidates view (i + 1) true
                | DbOk TruthValue.False -> evalInListCandidates xv negated candidates view (i + 1) sawUnknown
                | DbErr er -> DbErr er
            | DbErr er -> DbErr er

    /// CASEのWHEN節を順に評価し、最初に成立したTHENの結果を返す。
    [<TailCall>]
    let rec private evalCaseBranches
        (branches: ((RowView -> DbResult<SqlValue>) * (RowView -> DbResult<SqlValue>)) array)
        (view: RowView)
        (i: int)
        =
        if i >= branches.Length then
            ValueNone
        else
            let whenF, thenF = branches.[i]

            match whenF view with
            | DbOk v ->
                if not (SqlValue.isNull v) && EvalValue.boolOf v then
                    ValueSome(thenF view)
                else
                    evalCaseBranches branches view (i + 1)
            | DbErr er -> ValueSome(DbErr er)

    /// COALESCEの引数を順に評価し、最初の非NULLを返す。
    [<TailCall>]
    let rec private evalCoalesceArgs (fs: (RowView -> DbResult<SqlValue>) array) (view: RowView) (i: int) =
        if i >= fs.Length then
            DbOk SqlValue.Null
        else
            match fs.[i]view with
            | DbOk v ->
                if not (SqlValue.isNull v) then
                    DbOk v
                else
                    evalCoalesceArgs fs view (i + 1)
            | DbErr er -> DbErr er

    /// 関数引数を評価順に配列へ詰める（最初のエラーで打ち切る）。
    [<TailCall>]
    let rec private fillFuncArgs
        (fs: (RowView -> DbResult<SqlValue>) array)
        (buffer: SqlValue array)
        (view: RowView)
        (i: int)
        =
        if i >= fs.Length then
            DbOk buffer
        else
            match fs.[i]view with
            | DbOk v ->
                buffer.[i] <- v
                fillFuncArgs fs buffer view (i + 1)
            | DbErr er -> DbErr er

    /// 式の評価器（`RowView -> DbResult<SqlValue>`）を組む。
    /// ネストは `MaxCompileDepth` 以内であること（呼び出し側で深さを検査する）。
    /// CPS評価機が行ごとに確保していた継続（`Kont`）とリストをなくす。
    /// 子の評価器を組んでから親の評価器を返すため自己再帰は末尾位置にならない
    /// （呼び出しの深さは `MaxCompileDepth` で抑え、深い式は `evaluatorOf` がCPS評価機へ回す）。
    let rec private compileEval (resolve: Prepared) (e: Expr) : RowView -> DbResult<SqlValue> =
        match e with
        | Expr.Literal l ->
            let value = l.ToSqlValue
            fun _ -> DbOk value
        | Expr.Value value -> fun _ -> DbOk value
        | Expr.Column c ->
            match resolve.Resolve c with
            | Ok i -> fun view -> view.ValueAt(i, e)
            | Error er -> fun _ -> DbErr er
        | Expr.Name n ->
            let probeRef = { Qualifier = None; Name = n }

            match resolve.Resolve probeRef with
            | Ok i -> fun view -> view.ValueAt(i, e)
            | Error _ -> fun _ -> sprintf "'%s' は列でも関数でもありません" n |> DbError.name |> DbErr
        | Expr.Unary(op, x) ->
            let fx = compileEval resolve x

            fun view ->
                match fx view with
                | DbOk v -> EvalValue.unaryValueOf op v
                | DbErr er -> DbErr er
        | Expr.Binary(op, a, b) ->
            let fa = compileEval resolve a
            let fb = compileEval resolve b

            fun view ->
                match fa view with
                | DbOk va ->
                    let short =
                        match op with
                        | BinaryOp.And when va = SqlValue.FalseValue -> ValueSome SqlValue.FalseValue
                        | BinaryOp.Or when va = SqlValue.TrueValue -> ValueSome SqlValue.TrueValue
                        | _ -> ValueNone

                    match short with
                    | ValueSome res -> DbOk res
                    | ValueNone ->
                        match fb view with
                        | DbOk vb -> EvalValue.binaryValueOf resolve op va vb
                        | DbErr er -> DbErr er
                | DbErr er -> DbErr er
        | Expr.IsNull(x, negated) ->
            let fx = compileEval resolve x

            fun view ->
                match fx view with
                | DbOk v -> SqlValue.isNull v <> negated |> SqlValue.ofBool |> DbOk
                | DbErr er -> DbErr er
        | Expr.IsTruth(x, expected, negated) ->
            let fx = compileEval resolve x

            fun view ->
                match fx view with
                | DbOk v -> EvalValue.truthOfValue v = expected <> negated |> SqlValue.ofBool |> DbOk
                | DbErr er -> DbErr er
        | Expr.Cast(x, dt) ->
            let fx = compileEval resolve x

            fun view ->
                match fx view with
                | DbOk v ->
                    match SqlValue.cast dt v with
                    | Ok res -> DbOk res
                    | Error er -> DbErr er
                | DbErr er -> DbErr er
        | Expr.Between(x, lo, hi, negated) ->
            let fx = compileEval resolve x
            let flo = compileEval resolve lo
            let fhi = compileEval resolve hi

            fun view ->
                match fx view with
                | DbOk xv ->
                    match flo view with
                    | DbOk lov ->
                        match fhi view with
                        | DbOk hiv -> EvalValue.betweenValueOf xv lov hiv negated
                        | DbErr er -> DbErr er
                    | DbErr er -> DbErr er
                | DbErr er -> DbErr er
        | Expr.InList(x, items, negated) ->
            let fx = compileEval resolve x
            let candidates = items |> List.toArray |> Array.map (compileEval resolve)

            fun view ->
                match fx view with
                | DbOk xv -> evalInListCandidates xv negated candidates view 0 false
                | DbErr er -> DbErr er
        | Expr.InSet(x, set, negated) ->
            let fx = compileEval resolve x

            fun view ->
                match fx view with
                | DbOk v -> EvalValue.inSetValueOf set v negated
                | DbErr er -> DbErr er
        | Expr.Like(x, p, negated, esc) ->
            let fx = compileEval resolve x
            let fp = compileEval resolve p

            match esc with
            | Some escExpr ->
                let fesc = compileEval resolve escExpr

                fun view ->
                    match fx view with
                    | DbOk xv ->
                        match fp view with
                        | DbOk pv ->
                            match fesc view with
                            | DbOk ev -> EvalValue.likeWithEscapeValueOf resolve ev xv pv negated
                            | DbErr er -> DbErr er
                        | DbErr er -> DbErr er
                    | DbErr er -> DbErr er
            | None ->
                fun view ->
                    match fx view with
                    | DbOk xv ->
                        match fp view with
                        | DbOk pv -> EvalValue.likeValueOf resolve xv pv negated
                        | DbErr er -> DbErr er
                    | DbErr er -> DbErr er
        | Expr.Case(branches, elseExpr) ->
            let compiled =
                branches
                |> List.toArray
                |> Array.map (fun (whenExpr, thenExpr) -> compileEval resolve whenExpr, compileEval resolve thenExpr)

            let felse = elseExpr |> Option.map (compileEval resolve)

            fun view ->
                match evalCaseBranches compiled view 0 with
                | ValueSome result -> result
                | ValueNone ->
                    match felse with
                    | Some fe -> fe view
                    | None -> DbOk SqlValue.Null
        | Expr.FuncCall(n, args) ->
            if SqlName.equal n "COALESCE" then
                let fs = args |> List.toArray |> Array.map (compileEval resolve)
                fun view -> evalCoalesceArgs fs view 0
            else
                let fs = args |> List.toArray |> Array.map (compileEval resolve)
                let buffer = Array.zeroCreate<SqlValue> fs.Length

                fun view ->
                    match fillFuncArgs fs buffer view 0 with
                    | DbOk args ->
                        match Scalar.applyFunc n args with
                        | Ok res -> DbOk res
                        | Error er -> DbErr er
                    | DbErr er -> DbErr er
        | Expr.CorrelatedSubquery c ->
            fun view ->
                match c.Run(view.ToArray()) with
                | Ok v -> DbOk v
                | Error er -> DbErr er
        | Expr.Subquery _
        | Expr.Exists _
        | Expr.InSubquery _ -> fun _ -> DbError.create ErrorKind.SyntaxError "サブクエリはここでは使えません" |> DbErr
        | Expr.Star -> fun _ -> DbError.create ErrorKind.SyntaxError "'*' はここでは使えません" |> DbErr
        | Expr.QualifiedStar q -> fun _ -> sprintf "'%s.*' はここでは使えません" q |> DbError.name |> DbErr
        | Expr.Default -> fun _ -> DbError.create ErrorKind.SyntaxError "DEFAULTはINSERTのVALUESでのみ使えます" |> DbErr
        | Expr.AggCall(f, _, _) -> fun _ -> sprintf "%sは集約なのでここでは評価できません" f.Name |> DbError.name |> DbErr

    /// 式のコンパイル済み評価器を返す（同じ式なら作り直さない）。
    /// 深い式はCPS評価機（`EvalCps.evalV`）へ回す。
    let evaluatorOf (resolve: Prepared) (e: Expr) : RowView -> DbResult<SqlValue> =
        let cache = resolve.CompiledEvaluators

        match cache.TryGetValue e with
        | true, compiled -> compiled
        | _ ->
            let built =
                if depthLoop [ (e, 0) ] 0 <= MaxCompileDepth then
                    compileEval resolve e
                else
                    EvalCps.evalV resolve e

            if cache.Count < EvalLimits.CompiledEvalEntries then
                cache.[e] <- built

            built
