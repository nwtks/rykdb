// ===========================================================================
// SqlValue — SQL値の型・変換・表示・行操作の公開モジュール。
// 依存: DataType / DbError / SqlLiteral / SqlValueCompare / SqlValueFormat
// ===========================================================================

namespace RykDb.Core

/// SQL値のモジュール。
/// 型 `SqlValue` と同名だが、`ModuleSuffix` で別ファイルに置く。
/// 比較・正規化は `SqlValueCompare`、型・書式・名前比較は `Types` が担う。
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module internal SqlValue =
    /// 共有の `true`。
    /// 行ごとの評価で新しいDUを確保しない。
    let TrueValue = SqlValue.Bool true

    /// 共有の `false`。
    let FalseValue = SqlValue.Bool false

    /// boolを共有済みのSqlValue.Boolへ変換する。
    let inline ofBool (b: bool) = if b then TrueValue else FalseValue

    /// NULLかどうか。
    let inline isNull (v: SqlValue) =
        match v with
        | SqlValue.Null -> true
        | _ -> false

    /// 行を結果として返すときに内部の配列と切り離す（Blobも複製する）。
    /// 結果の境界（`StatementResult` / `RowReader`）は必ずここを通る。
    let copyRow =
        Array.map (function
            | SqlValue.Blob b -> SqlValue.Blob(Array.copy b)
            | other -> other)

    /// 行の不要列を `Unloaded` に置き換える（復号済みの行にマスクを適用する）。
    let maskRow (mask: bool array) (row: SqlValue array) =
        if mask.Length = 0 then
            [||]
        elif row.Length = 0 then
            Array.create mask.Length SqlValue.Unloaded
        else
            Array.mapi
                (fun i v ->
                    if i < mask.Length && not mask.[i] then
                        SqlValue.Unloaded
                    else
                        v)
                row

    /// 復号していない列の最初の位置を探す。
    [<TailCall>]
    let rec private firstUnloaded (i: int) (row: SqlValue array) =
        if i >= row.Length then
            None
        else
            match row.[i] with
            | SqlValue.Unloaded -> Some i
            | _ -> firstUnloaded (i + 1) row

    /// 列マスクのプレースホルダが結果に漏れていないか検査する。
    /// 結果の境界では `LoadedRow.create` がこれを呼ぶ（直接呼ぶのはそこだけ）。
    let ensureLoaded (row: SqlValue array) =
        match firstUnloaded 0 row with
        | None -> ret row
        | Some i -> err (DbError.internalError (sprintf "復号していない列がクエリ結果に含まれています（列位置: %d）" i))

    /// 正のquiet NaNのビットパターン。
    /// .NETのDouble.NaNは符号ビットが立った負のNaNなので、
    /// そのままキーにすると「負のNaN」とみなされ、順序保持が壊れる。
    [<Literal>]
    let private CanonicalNaNBits = 0x7FF8000000000000L

    /// キー符号化に使う正のquiet NaN。
    /// .NETの `Double.NaN` は符号ビットが立つため、そのままキーにすると順序が崩れる。
    let private canonicalNaN = System.BitConverter.Int64BitsToDouble CanonicalNaNBits

    /// 浮動小数点数を単一のビットパターンに正規化する。
    /// - NaNは単一のビットパターンに揃える（キー符号化の順序を一意にする）。
    /// - -0.0は +0.0に揃える
    /// （compareValuesVが両者を等しいと扱うため、キーやDISTINCTの符号化でも同じ値にする）。
    let normalizeFloat (f: float) =
        if System.Double.IsNaN f then canonicalNaN
        elif f = 0.0 then 0.0
        else f

    /// 浮動小数点数を正規化して `SqlValue.Real` にする。
    let inline vReal (v: float) = normalizeFloat v |> SqlValue.Real

    /// 関数・制約メッセージ用の簡潔な表示（SQLリテラルではなく）。
    let toDisplayString =
        function
        | SqlValue.Null -> "NULL"
        | SqlValue.Bool b -> if b then "true" else "false"
        | SqlValue.Int i -> i.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Real f -> f.ToString("R", System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Text s -> s
        | SqlValue.Blob b -> sprintf "<blob %d bytes>" b.Length
        | SqlValue.Date d ->
            d.ToString(SqlValueFormat.DateOnlyFormat, System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Timestamp t ->
            t.UtcDateTime.ToString(
                SqlValueFormat.TimestampDisplayFormat,
                System.Globalization.CultureInfo.InvariantCulture
            )
        | SqlValue.Decimal d -> d.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Uuid g -> g.ToString("D", System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Unloaded -> SqlValueFormat.UnloadedDisplay

    /// int64の下限をfloatで表した値（境界判定用）。
    [<Literal>]
    let private Int64MinAsFloat = -9223372036854775808.0

    /// int64の上限の1つ上をfloatで表した値（境界判定用）。
    [<Literal>]
    let private Int64MaxAsFloat = 9223372036854775808.0

    /// TEXTをDATEとして解釈する（失敗はNone）。
    let private tryParseDate (s: string) =
        match
            System.DateOnly.TryParseExact(
                s,
                SqlValueFormat.DateOnlyFormat,
                System.Globalization.CultureInfo.InvariantCulture,
                System.Globalization.DateTimeStyles.None
            )
        with
        | true, d -> Some d
        | _ -> None

    /// TEXTをTIMESTAMPとして解釈する（失敗はNone）。
    let private tryParseTimestamp (s: string) =
        match
            System.DateTimeOffset.TryParse(
                s,
                System.Globalization.CultureInfo.InvariantCulture,
                System.Globalization.DateTimeStyles.AssumeUniversal
                ||| System.Globalization.DateTimeStyles.AdjustToUniversal
            )
        with
        | true, t -> Some t
        | _ -> None

    /// 暗黙変換の失敗を型エラーにする。
    let private coerceFail (target: DataType) (v: SqlValue) =
        sprintf "'%s' は '%s' に変換できません" (SqlLiteral.toSqlLiteral v) (DataType.toSqlName target)
        |> DbError.typeError
        |> err

    /// BOOLEANへの暗黙変換。
    let private asBoolean (target: DataType) (v: SqlValue) =
        function
        | SqlValue.Bool _ as b -> ret b
        | SqlValue.Int i when i = 0L -> ret FalseValue
        | SqlValue.Int i when i = 1L -> ret TrueValue
        | SqlValue.Real f when f = 0.0 -> ret FalseValue
        | SqlValue.Real f when f = 1.0 -> ret TrueValue
        | _ -> coerceFail target v

    /// INTEGERへの暗黙変換。
    let private asInteger (target: DataType) (v: SqlValue) =
        function
        | SqlValue.Int _ as n -> ret n
        | SqlValue.Bool b -> (if b then 1L else 0L) |> SqlValue.Int |> ret
        | SqlValue.Real f when
            not (System.Double.IsNaN f || System.Double.IsInfinity f)
            && System.Math.Truncate f = f
            && f >= Int64MinAsFloat
            && f < Int64MaxAsFloat
            ->
            int64 f |> SqlValue.Int |> ret
        | SqlValue.Decimal d when
            System.Decimal.Truncate d = d
            && d >= decimal System.Int64.MinValue
            && d <= decimal System.Int64.MaxValue
            ->
            int64 d |> SqlValue.Int |> ret
        | _ -> coerceFail target v

    /// REALへの暗黙変換。
    let private asReal (target: DataType) (v: SqlValue) =
        function
        | SqlValue.Real f -> ret (vReal f)
        | SqlValue.Int i -> float i |> vReal |> ret
        | SqlValue.Bool b -> (if b then 1.0 else 0.0) |> vReal |> ret
        | SqlValue.Decimal d -> float d |> vReal |> ret
        | _ -> coerceFail target v

    /// DECIMALへの暗黙変換（変換対象とエラー表示用の元の値を分けて受け取る）。
    let private asDecimal (target: DataType) (original: SqlValue) (v: SqlValue) =
        if not (SqlValueCompare.isDecimalRepresentable v) then
            coerceFail target original
        else
            match v with
            | SqlValue.Decimal _ -> ret v
            | SqlValue.Int i -> decimal i |> SqlValue.Decimal |> ret
            | SqlValue.Real f -> decimal f |> SqlValue.Decimal |> ret
            | SqlValue.Bool b -> (if b then 1.0M else 0.0M) |> SqlValue.Decimal |> ret
            | _ -> coerceFail target original

    /// DATEへの暗黙変換。
    let private asDate (target: DataType) (v: SqlValue) =
        function
        | SqlValue.Date _ as d -> ret d
        | SqlValue.Timestamp t -> System.DateOnly.FromDateTime t.UtcDateTime |> SqlValue.Date |> ret
        | SqlValue.Text s ->
            match tryParseDate s with
            | Some d -> d |> SqlValue.Date |> ret
            | None -> coerceFail target v
        | _ -> coerceFail target v

    /// TIMESTAMPへの暗黙変換。
    let private asTimestamp (target: DataType) (v: SqlValue) =
        function
        | SqlValue.Timestamp _ as t -> ret t
        | SqlValue.Date d ->
            System.DateTimeOffset(d.ToDateTime System.TimeOnly.MinValue, System.TimeSpan.Zero)
            |> SqlValue.Timestamp
            |> ret
        | SqlValue.Text s ->
            match tryParseTimestamp s with
            | Some t -> t |> SqlValue.Timestamp |> ret
            | None -> coerceFail target v
        | _ -> coerceFail target v

    /// 暗黙変換。
    /// SQLの通常の型強制の規則を表す。
    /// 変換できない場合は型エラーを返す。
    let coerce (target: DataType) (v: SqlValue) =
        if isNull v then
            ret SqlValue.Null
        else
            match target with
            | DataType.Null -> ret SqlValue.Null
            | DataType.Boolean -> asBoolean target v v
            | DataType.Integer -> asInteger target v v
            | DataType.Real -> asReal target v v
            | DataType.Decimal -> asDecimal target v v
            | DataType.Text ->
                match v with
                | SqlValue.Text _ -> ret v
                | _ -> SqlLiteral.toSqlLiteral v |> SqlValue.Text |> ret
            | DataType.Blob ->
                match v with
                | SqlValue.Blob _ -> ret v
                | SqlValue.Text s -> System.Text.Encoding.UTF8.GetBytes s |> SqlValue.Blob |> ret
                | _ -> coerceFail target v
            | DataType.Date -> asDate target v v
            | DataType.Timestamp -> asTimestamp target v v
            | DataType.Uuid ->
                match v with
                | SqlValue.Uuid _ -> ret v
                | SqlValue.Text s ->
                    match System.Guid.TryParse s with
                    | true, g -> g |> SqlValue.Uuid |> ret
                    | _ -> coerceFail target v
                | _ -> coerceFail target v

    /// CASTの変換失敗を型エラーにする。
    let private castTextFail (target: DataType) (v: SqlValue) =
        sprintf "'%s' は '%s' に変換できません" (SqlLiteral.toSqlLiteral v) (DataType.toSqlName target)
        |> DbError.typeError
        |> err

    /// TEXTから数値・BOOLEANへの明示変換（CASTのみ。暗黙変換では行わない）。
    let private castText (target: DataType) (v: SqlValue) (s: string) =
        match target with
        | DataType.Integer ->
            match
                System.Int64.TryParse(
                    s,
                    System.Globalization.NumberStyles.Integer,
                    System.Globalization.CultureInfo.InvariantCulture
                )
            with
            | true, i -> ret (SqlValue.Int i)
            | _ -> castTextFail target v
        | DataType.Real ->
            match
                System.Double.TryParse(
                    s,
                    System.Globalization.NumberStyles.Float,
                    System.Globalization.CultureInfo.InvariantCulture
                )
            with
            | true, f -> ret (vReal f)
            | _ -> castTextFail target v
        | DataType.Decimal ->
            match
                System.Decimal.TryParse(
                    s,
                    System.Globalization.NumberStyles.Number,
                    System.Globalization.CultureInfo.InvariantCulture
                )
            with
            | true, d -> ret (SqlValue.Decimal d)
            | _ -> castTextFail target v
        | DataType.Boolean ->
            match s.Trim().ToUpperInvariant() with
            | "TRUE"
            | "T"
            | "1" -> ret TrueValue
            | "FALSE"
            | "F"
            | "0" -> ret FalseValue
            | _ -> castTextFail target v
        | _ -> coerce target v

    /// CAST用の明示変換。
    /// 暗黙変換 (`coerce`) より広く、TEXTから数値・BOOLEANへの変換も行う。
    let cast (target: DataType) (v: SqlValue) =
        if isNull v then
            ret SqlValue.Null
        else
            match v with
            | SqlValue.Text s -> castText target v s
            | _ -> coerce target v
