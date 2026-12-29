// ===========================================================================
// AggregateState — 集約アキュムレータ（Acc/AggContext）の型・値の畳み込み・確定値変換。
// 依存: DbError / DbResult / SqlLiteral / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal AggregateState =
    /// 集約の1項目分のアキュムレータ。
    /// SUM / AVGはREALが現れるまではdecimal、現れた後はdoubleで累積し、最後に型を決める
    /// （整数・DECIMALの丸め誤差を避ける）。
    type internal Acc =
        {
            Kind: AggFunc
            Count: int64
            SumDecimal: decimal
            SawReal: bool
            SumReal: double
            Min: SqlValue option
            Max: SqlValue option
            /// DISTINCTの重複判定キー（`keyNormalize`）→ 最初に現れた元の値。
            /// 退避時は「キー」と「元の値」を別の列で書く
            /// （再集計はキーで重複排除し、集計値には型・スケールを保った元の値を使う）。
            Seen: Map<SqlValue, SqlValue>
            /// `Seen` の件数。`Map.count` は木全体の走査（O(n)）なので、
            /// 行ごとの上限判定のために件数を別に持つ。
            SeenCount: int
            SeenRuns: string list
        }

    /// 集約の実行状態。
    type internal AggContext =
        {
            Budget: MemoryBudget
            Resolve: Prepared
            GroupBy: Expr list
            Aggs: (AggFunc * bool * bool * Expr) list
            NormalizeKey: SqlValue array -> SqlValue array
            SeenBytes: Acc list -> int64
            Buckets: System.Collections.Generic.Dictionary<SqlValue array, Acc list>
            OutputKeys: System.Collections.Generic.Dictionary<SqlValue array, SqlValue array>
            FirstSeen: System.Collections.Generic.Dictionary<SqlValue array, int64>
        }

    /// 数値以外へのSUMの型エラー。
    let private aggSumTypeError (acc: Acc) (v: SqlValue) =
        sprintf "%sは数値だけを受け付けますが%sです" acc.Kind.Name (SqlLiteral.toSqlLiteral v)
        |> DbError.typeError
        |> DbErr

    /// REAL加算の非有限を検査する。
    let private aggRealSumOf (sum: double) (finiteInputs: bool) =
        if not (System.Double.IsFinite sum) && finiteInputs then
            DbError.constraintViolation "SUMの結果がREALの範囲を超えました" |> DbErr
        else
            DbOk sum

    /// REALの加算（非有限を検査する）。
    let private aggAddReal (acc: Acc) (bump: Acc) (f: double) =
        let sum = acc.SumReal + float acc.SumDecimal + f

        match aggRealSumOf sum (System.Double.IsFinite acc.SumReal && System.Double.IsFinite f) with
        | DbOk sum ->
            { bump with
                SawReal = true
                SumReal = sum
                SumDecimal = 0M
            }
            |> DbOk
        | DbErr e -> DbErr e

    /// DECIMALの加算（範囲超過を検査する）。
    let private aggAddDecimal (a: decimal) (b: decimal) =
        let maxD = System.Decimal.MaxValue
        let minD = System.Decimal.MinValue

        if a > 0M && b > 0M && a > maxD - b || a < 0M && b < 0M && a < minD - b then
            DbError.constraintViolation "SUMの結果がDECIMALの範囲を超えました" |> DbErr
        else
            DbOk(a + b)

    /// INTEGER / DECIMALの加算（SawRealならREALへ切り替える）。
    let private aggAddNumeric (acc: Acc) (bump: Acc) (d: decimal) =
        if acc.SawReal then
            let sum = acc.SumReal + float d

            match aggRealSumOf sum (System.Double.IsFinite acc.SumReal) with
            | DbOk sum -> { bump with SumReal = sum } |> DbOk
            | DbErr e -> DbErr e
        else
            match aggAddDecimal acc.SumDecimal d with
            | DbOk sum -> { bump with SumDecimal = sum } |> DbOk
            | DbErr e -> DbErr e

    /// SUM / AVGの1値加算。
    /// REALは非有限、INTEGER / DECIMALは桁あふれを検査する。
    let private aggAddSum (acc: Acc) (bump: Acc) (v: SqlValue) =
        match v with
        | SqlValue.Real f -> aggAddReal acc bump f
        | SqlValue.Int _
        | SqlValue.Decimal _ ->
            match SqlValueCompare.asNumeric v with
            | Some d -> aggAddNumeric acc bump d
            | None -> DbError.internalError "数値の変換に失敗しました（内部不整合）" |> DbErr
        | _ -> aggSumTypeError acc v

    /// 比較結果が更新条件なら新しい値を採用する（MIN/MAXで共有）。
    let private aggBetterValueOf (better: int -> bool) (cur: SqlValue option) (v: SqlValue) =
        match cur with
        | Some c ->
            match SqlValueCompare.compareValuesV v c with
            | DbOk x -> if better x then DbOk(Some v) else DbOk cur
            | DbErr e -> DbErr e
        | None -> DbOk(Some v)

    /// MINを更新する。
    let private aggAddMin (bump: Acc) (cur: SqlValue option) (v: SqlValue) =
        match aggBetterValueOf (fun x -> x < 0) cur v with
        | DbOk min -> DbOk { bump with Min = min }
        | DbErr e -> DbErr e

    /// MAXを更新する。
    let private aggAddMax (bump: Acc) (cur: SqlValue option) (v: SqlValue) =
        match aggBetterValueOf (fun x -> x > 0) cur v with
        | DbOk max -> DbOk { bump with Max = max }
        | DbErr e -> DbErr e

    /// 1つの値をアキュムレータへ畳み込む。
    let private aggAddValue (acc: Acc) (bump: Acc) (v: SqlValue) =
        match acc.Kind with
        | AggFunc.Count -> DbOk bump
        | AggFunc.Sum
        | AggFunc.Avg -> aggAddSum acc bump v
        | AggFunc.Min -> aggAddMin bump acc.Min v
        | AggFunc.Max -> aggAddMax bump acc.Max v

    /// 1つの値をアキュムレータへ畳み込む（Count加算と値の更新だけを行い、DISTINCTのSeenは触らない）。
    let aggAddRawValue (acc: Acc) (v: SqlValue) =
        aggAddValue acc { acc with Count = acc.Count + 1L } v

    /// アキュムレータをSQL値へ変換する。
    let aggFinishAcc (acc: Acc) =
        match acc.Kind with
        | AggFunc.Count -> SqlValue.Int acc.Count
        | AggFunc.Sum ->
            if acc.Count = 0L then SqlValue.Null
            elif acc.SawReal then SqlValue.vReal acc.SumReal
            else SqlValue.Decimal acc.SumDecimal
        | AggFunc.Avg ->
            if acc.Count = 0L then
                SqlValue.Null
            elif acc.SawReal then
                SqlValue.vReal (acc.SumReal / float acc.Count)
            else
                SqlValue.vReal (float acc.SumDecimal / float acc.Count)
        | AggFunc.Min -> defaultArg acc.Min SqlValue.Null
        | AggFunc.Max -> defaultArg acc.Max SqlValue.Null

    /// 空のアキュムレータを作る。
    let aggEmptyAcc (kind: AggFunc) =
        {
            Kind = kind
            Count = 0L
            SumDecimal = 0M
            SawReal = false
            SumReal = 0.0
            Min = None
            Max = None
            Seen = Map.empty
            SeenCount = 0
            SeenRuns = []
        }

    /// 集約結果が0行のときの行を作る。
    let aggEmptyResult (aggs: (AggFunc * bool * bool * Expr) list) =
        aggs
        |> List.map (fun (f, _, _, _) -> aggFinishAcc (aggEmptyAcc f))
        |> List.toArray
