// ===========================================================================
// Eval — 式評価機（CPS）と公開入口。
// 依存: DbError / DbResult / EvalPrepare / EvalValue / Expr / Scalar / SqlName / SqlValue / TruthValue
// ===========================================================================

namespace RykDb.Core

/// 式評価機（CPS）と公開入口。
/// 値ヘルパーは `EvalValue`、評価準備は `EvalPrepare` に分離する。
/// NULLの伝播と3値論理はSQL標準に合わせる。
module internal Eval =
    /// 評価対象の行。
    /// JOINのON句では左右の行を連結せずに参照する（構造体なのでヒープ割当なし）。
    [<Struct>]
    type private RowView =
        | Single of Row
        | Joined of Row * Row

        /// 相関サブクエリのrunnerへ渡す実際の行。
        /// JOINのON句で相関サブクエリがある場合だけ連結する（通常は分配なし）。
        member this.ToArray() =
            match this with
            | Single row -> row
            | Joined(l, r) -> Array.append l r

    /// 行の列数。
    let private rowLengthOf =
        function
        | Single r -> r.Length
        | Joined(l, r) -> l.Length + r.Length

    /// 行から列値を引く（JOINは左右を連結せずに読む）。
    let private rowValueAt (row: RowView) (i: int) =
        match row with
        | Single r -> DbOk r.[i]
        | Joined(l, r) -> if i < l.Length then DbOk l.[i] else DbOk r.[i - l.Length]

    /// 行の範囲外アクセスを安全なエラーにする。
    let private valueAt (row: RowView) (i: int) (e: Expr) =
        let length = rowLengthOf row

        if i < 0 || i >= length then
            sprintf "列インデックス%dが範囲外です（%d列中）: %s" i length (Expr.toDisplayString e)
            |> DbError.internalError
            |> DbErr
        else
            rowValueAt row i

    /// 継続（評価待ちの処理）。
    /// CPSの継続はクロージャではなく値として持つ。
    /// 再帰を1つの関数stepの自己再帰にまとめれば末尾呼び出しで回り、
    /// ラムダの継続（継続の数だけフレームが積もる）や相互再帰（1フレーム残る）の問題がない。
    type private Kont =
        /// 単項演算子。
        /// 値が上がってから適用する。
        | KUnary of UnaryOp
        /// IS [NOT] TRUE / FALSE / UNKNOWNの判定。
        | KIsTruth of TruthValue * bool
        /// CASTの変換先。
        | KCast of DataType
        /// 二項演算子の左辺を評価中。
        /// 上がってから右辺へ進む。
        | KBinaryL of BinaryOp * Expr
        /// 二項演算子の右辺を評価中。
        /// 上がってから両辺を結合する。
        | KBinaryR of BinaryOp * SqlValue
        | KIsNull of bool
        /// BETWEENはx → lo → hiの順に評価する。
        | KBetweenX of Expr * Expr * bool
        | KBetweenLo of SqlValue * Expr * bool
        | KBetweenHi of SqlValue * SqlValue * bool
        /// INの左辺を評価中（候補リストと否定）。
        | KInX of Expr list * bool
        /// INの候補1件を評価中（左辺の値, 否定, 残りの候補, UNKNOWNを見たか）。
        | KInArg of SqlValue * bool * Expr list * bool
        /// INの集合に対する判定待ち（集合, 否定）。
        | KInSet of Membership * bool
        | KLikeX of Expr * bool * Expr option
        | KLikeP of SqlValue * bool * Expr option
        /// ESCAPE式の評価中（左辺, パターン, 否定）。
        | KLikeE of SqlValue * SqlValue * bool
        /// CASEのWHENを評価中（当該のWHEN/THEN, 残りの枝, ELSE）。
        | KCaseWhen of (Expr * Expr) * (Expr * Expr) list * Expr option
        /// 関数の引数1個を評価中（関数名, 確定済みの逆順, 残りの引数）。
        | KFuncArg of string * SqlValue list * Expr list
        /// COALESCEの残りの引数（NULLのときだけ次を評価する）。
        | KCoalesce of Expr list

    /// 評価機の状態。
    /// 式を1つ降りるか（Descend）、値が上がってきたか（Arrive）。
    /// ヒープに載せない（呼び出しごとに新しい値を作るだけなのでstructで足りる）。
    [<Struct>]
    type private Step =
        | Descend of expr: Expr
        | Arrive of value: SqlValue

    /// 式評価機。
    /// 降りる／上がるを継続スタックKontでつなぐ（CPS）。
    /// 再帰は相互再帰だけで、呼び出しはすべて末尾位置なので
    /// 式の深さ・INの候補数に依存せずスタックは一定（継続はヒープのリストに積む）。
    /// `resolve` は計画時に作った評価準備（`EvalPrepare.prepare`）で、
    /// 列解決とLIKEのコンパイルを済ませてある。
    [<TailCall>]
    let rec private step (resolve: Prepared) (row: RowView) (kont: Kont list) =
        function
        | Descend e -> descend resolve row kont e
        | Arrive v ->
            match kont with
            | [] -> DbOk v
            | k :: rest -> arrive resolve row rest v k

    /// 式を1つ降りる（評価機のDescend側）。
    and [<TailCall>] private descend (resolve: Prepared) (row: RowView) (kont: Kont list) =
        function
        | Expr.Literal l -> step resolve row kont (Arrive l.ToSqlValue)
        | Expr.Value v -> step resolve row kont (Arrive v)
        | Expr.Subquery _
        | Expr.Exists _
        | Expr.InSubquery _ -> DbErr(DbError.create ErrorKind.SyntaxError "サブクエリはここでは使えません")
        | Expr.CorrelatedSubquery c ->
            match c.Run(row.ToArray()) with
            | Error er -> DbErr er
            | Ok v -> step resolve row kont (Arrive v)
        | Expr.Column c as e -> descendColumn resolve row kont c e
        | Expr.Name n as e -> descendName resolve row kont n e
        | Expr.Star -> DbErr(DbError.create ErrorKind.SyntaxError "'*' はここでは使えません")
        | Expr.QualifiedStar q -> DbErr(sprintf "'%s.*' はここでは使えません" q |> DbError.name)
        | Expr.Unary(op, x) -> step resolve row (KUnary op :: kont) (Descend x)
        | Expr.Binary(op, a, b) -> step resolve row (KBinaryL(op, b) :: kont) (Descend a)
        | Expr.IsNull(x, negated) -> step resolve row (KIsNull negated :: kont) (Descend x)
        | Expr.IsTruth(x, expected, negated) -> step resolve row (KIsTruth(expected, negated) :: kont) (Descend x)
        | Expr.Between(x, lo, hi, negated) -> step resolve row (KBetweenX(lo, hi, negated) :: kont) (Descend x)
        | Expr.InList(x, list, negated) -> step resolve row (KInX(list, negated) :: kont) (Descend x)
        | Expr.InSet(x, set, negated) -> step resolve row (KInSet(set, negated) :: kont) (Descend x)
        | Expr.Like(x, p, negated, esc) -> step resolve row (KLikeX(p, negated, esc) :: kont) (Descend x)
        | Expr.Case(branches, elseE) -> descendCase resolve row kont branches elseE
        | Expr.FuncCall(n, args) -> descendFuncCall resolve row kont n args
        | Expr.Cast(x, dt) -> step resolve row (KCast dt :: kont) (Descend x)
        | Expr.Default -> DbErr(DbError.create ErrorKind.SyntaxError "DEFAULTはINSERTのVALUESでのみ使えます")
        | Expr.AggCall(f, _, _) -> DbErr(sprintf "%sは集約なのでここでは評価できません" f.Name |> DbError.name)

    /// 列参照を解決し、値を1つ上げる（評価機のDescend側）。
    and [<TailCall>] private descendColumn
        (resolve: Prepared)
        (row: RowView)
        (kont: Kont list)
        (c: ColumnRef)
        (e: Expr)
        =
        match resolve.Resolve c with
        | Error er -> DbErr er
        | Ok i ->
            match valueAt row i e with
            | DbErr er -> DbErr er
            | DbOk v -> step resolve row kont (Arrive v)

    /// 名前参照を列として解決し、値を1つ上げる（解決できなければNameError）。
    and [<TailCall>] private descendName (resolve: Prepared) (row: RowView) (kont: Kont list) (n: string) (e: Expr) =
        let probeRef = { Qualifier = None; Name = n }

        match resolve.Resolve probeRef with
        | Error _ -> DbErr(sprintf "'%s' は列でも関数でもありません" n |> DbError.name)
        | Ok i ->
            match valueAt row i e with
            | DbErr er -> DbErr er
            | DbOk v -> step resolve row kont (Arrive v)

    /// CASEの最初のWHEN（無ければELSE）の評価を開始する。
    and [<TailCall>] private descendCase
        (resolve: Prepared)
        (row: RowView)
        (kont: Kont list)
        (branches: (Expr * Expr) list)
        (elseExpr: Expr option)
        =
        match branches with
        | (w, t) :: tail -> step resolve row (KCaseWhen((w, t), tail, elseExpr) :: kont) (Descend w)
        | [] ->
            match elseExpr with
            | Some elseTree -> step resolve row kont (Descend elseTree)
            | None -> step resolve row kont (Arrive SqlValue.Null)

    /// 関数呼び出しの引数評価を開始する（COALESCEはNULLのときだけ次を評価する）。
    and [<TailCall>] private descendFuncCall
        (resolve: Prepared)
        (row: RowView)
        (kont: Kont list)
        (n: string)
        (args: Expr list)
        =
        if SqlName.equal n "COALESCE" then
            match args with
            | a :: tail -> step resolve row (KCoalesce tail :: kont) (Descend a)
            | [] -> step resolve row kont (Arrive SqlValue.Null)
        else
            match args with
            | a :: tail -> step resolve row (KFuncArg(n, [], tail) :: kont) (Descend a)
            | [] ->
                match Scalar.applyFunc n [||] with
                | Error er -> DbErr er
                | Ok v -> step resolve row kont (Arrive v)

    /// 値が1つ上がってきた（評価機のArrive側）。
    and [<TailCall>] private arrive (resolve: Prepared) (row: RowView) (rest: Kont list) (v: SqlValue) =
        function
        | KUnary op ->
            match EvalValue.unaryValueOf op v with
            | DbErr er -> DbErr er
            | DbOk res -> step resolve row rest (Arrive res)
        | KBinaryL(op, b) ->
            match EvalValue.binaryShortOf op v with
            | Some res -> step resolve row rest (Arrive res)
            | None -> step resolve row (KBinaryR(op, v) :: rest) (Descend b)
        | KBinaryR(op, l) ->
            match EvalValue.binaryValueOf resolve op l v with
            | DbErr er -> DbErr er
            | DbOk res -> step resolve row rest (Arrive res)
        | KIsNull negated ->
            let isNull = SqlValue.isNull v
            step resolve row rest (Arrive(SqlValue.ofBool (if negated then not isNull else isNull)))
        | KIsTruth(expected, negated) ->
            let result = EvalValue.truthOfValue v = expected
            step resolve row rest (Arrive(SqlValue.ofBool (if negated then not result else result)))
        | KCast dt ->
            match SqlValue.cast dt v with
            | Error er -> DbErr er
            | Ok res -> step resolve row rest (Arrive res)
        | KBetweenX(lo, hi, negated) -> step resolve row (KBetweenLo(v, hi, negated) :: rest) (Descend lo)
        | KBetweenLo(x, hi, negated) -> step resolve row (KBetweenHi(x, v, negated) :: rest) (Descend hi)
        | KBetweenHi(x, lov, negated) ->
            match EvalValue.betweenValueOf x lov v negated with
            | DbErr er -> DbErr er
            | DbOk res -> step resolve row rest (Arrive res)
        | KInX(list, negated) ->
            match list with
            | [] -> step resolve row rest (Arrive(SqlValue.ofBool negated))
            | cand :: tail -> step resolve row (KInArg(v, negated, tail, false) :: rest) (Descend cand)
        | KInArg(x, negated, tail, sawUnknown) -> arriveInArg resolve row rest v x negated tail sawUnknown
        | KInSet(set, negated) ->
            match EvalValue.inSetValueOf set v negated with
            | DbErr er -> DbErr er
            | DbOk res -> step resolve row rest (Arrive res)
        | KLikeX(p, negated, esc) -> step resolve row (KLikeP(v, negated, esc) :: rest) (Descend p)
        | KLikeP(x, negated, esc) ->
            match esc with
            | None ->
                match EvalValue.likeValueOf resolve x v negated with
                | DbErr er -> DbErr er
                | DbOk res -> step resolve row rest (Arrive res)
            | Some escExpr -> step resolve row (KLikeE(x, v, negated) :: rest) (Descend escExpr)
        | KLikeE(x, pattern, negated) ->
            match EvalValue.likeWithEscapeValueOf resolve v x pattern negated with
            | DbErr er -> DbErr er
            | DbOk res -> step resolve row rest (Arrive res)
        | KCaseWhen((_, t), tail, elseE) -> arriveCaseWhen resolve row rest v t tail elseE
        | KCoalesce remaining -> arriveCoalesce resolve row rest v remaining
        | KFuncArg(n, doneRev, tail) -> arriveFuncArg resolve row rest v n doneRev tail

    /// INリストの候補1件を評価した結果を3値論理で畳み込む。
    and [<TailCall>] private arriveInArg
        (resolve: Prepared)
        (row: RowView)
        (rest: Kont list)
        (v: SqlValue)
        (x: SqlValue)
        (negated: bool)
        (tail: Expr list)
        (sawUnknown: bool)
        =
        match EvalValue.truthOf CompareOp.Eq x v with
        | DbErr er -> DbErr er
        | DbOk TruthValue.True -> step resolve row rest (Arrive(SqlValue.ofBool (not negated)))
        | DbOk tv ->
            let saw = sawUnknown || tv = TruthValue.Unknown

            match tail with
            | [] -> step resolve row rest (Arrive(EvalValue.inListFinalOf negated saw))
            | cand :: more -> step resolve row (KInArg(x, negated, more, saw) :: rest) (Descend cand)

    /// CASEのWHENが真だったときのTHEN評価と、残りのWHEN/ELSEへの継続。
    and [<TailCall>] private arriveCaseWhen
        (resolve: Prepared)
        (row: RowView)
        (rest: Kont list)
        (v: SqlValue)
        (thenExpr: Expr)
        (tail: (Expr * Expr) list)
        (elseExpr: Expr option)
        =
        if not (SqlValue.isNull v) && EvalValue.boolOf v then
            step resolve row rest (Descend thenExpr)
        else
            match tail with
            | (w2, t2) :: more -> step resolve row (KCaseWhen((w2, t2), more, elseExpr) :: rest) (Descend w2)
            | [] ->
                match elseExpr with
                | Some elseTree -> step resolve row rest (Descend elseTree)
                | None -> step resolve row rest (Arrive SqlValue.Null)

    /// COALESCEの残り引数を評価する（NULLのときだけ次を評価する）。
    and [<TailCall>] private arriveCoalesce
        (resolve: Prepared)
        (row: RowView)
        (rest: Kont list)
        (v: SqlValue)
        (remaining: Expr list)
        =
        if not (SqlValue.isNull v) then
            step resolve row rest (Arrive v)
        else
            match remaining with
            | a :: tail -> step resolve row (KCoalesce tail :: rest) (Descend a)
            | [] -> step resolve row rest (Arrive SqlValue.Null)

    /// 関数引数の評価結果を集め、最後にスカラー関数を適用する。
    and [<TailCall>] private arriveFuncArg
        (resolve: Prepared)
        (row: RowView)
        (rest: Kont list)
        (v: SqlValue)
        (n: string)
        (doneRev: SqlValue list)
        (tail: Expr list)
        =
        let acc = v :: doneRev

        match tail with
        | [] ->
            match Scalar.applyFunc n (List.rev acc |> List.toArray) with
            | Error er -> DbErr er
            | Ok res -> step resolve row rest (Arrive res)
        | a :: more -> step resolve row (KFuncArg(n, acc, more) :: rest) (Descend a)

    /// 計画時に作った評価準備で式を評価する（内部ホットパス用）。
    /// 集約呼び出しはここでエラーになる。
    /// 評価機stepを空の継続スタックで始める（末尾再帰のまま深さ・候補数に依存しない）。
    let evalWithV (resolve: Prepared) (row: Row) (e: Expr) =
        step resolve (Single row) [] (Descend e)

    /// 評価準備で式を評価する（公開境界用）。
    let evalWith (resolve: Prepared) (row: Row) (e: Expr) =
        evalWithV resolve row e |> DbResult.toResult

    /// 式を評価する（評価準備を都度作る簡易版）。
    /// 行ごとに呼ぶホットパスでは `prepare` を1回だけ作って `evalWithV` に渡すこと。
    let eval (schema: Schema) =
        EvalPrepare.prepare schema [] |> evalWith

    /// 評価結果をWHEREの真偽へ変換する（UNKNOWNは偽）。
    /// 真偽の解釈は `truthOfValue` に一本化する。
    let private asMatchV (r: DbResult<SqlValue>) =
        match r with
        | DbErr e -> DbErr e
        | DbOk v -> DbOk(EvalValue.truthOfValue v = TruthValue.True)

    /// WHEREの判定（内部ホットパス用）。
    /// UNKNOWNは偽（SQL標準）。
    let matchesWithV (resolve: Prepared) (row: Row) (predicate: Expr) =
        evalWithV resolve row predicate |> asMatchV

    /// JOINのON句（およびresidual）の判定（内部ホットパス用）。
    /// 左右の行を連結せずに、左の列の後ろに右の列が並んでいるものとして評価する。
    /// resolveは `Schema.concat leftSchema rightSchema` とON句の式から作る。
    let matchesJoinedV (resolve: Prepared) (left: Row) (right: Row) (predicate: Expr) =
        step resolve (Joined(left, right)) [] (Descend predicate) |> asMatchV
