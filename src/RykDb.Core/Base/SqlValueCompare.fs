// ===========================================================================
// SqlValueCompare — SQL値の型・正規化・順序比較。
// 依存: Bytes / DataType / DbError / DbResult / SqlValue / SqlValueFormat
// ===========================================================================

namespace RykDb.Core

/// SQL値の型・正規化・比較。
/// `SqlValue` モジュールから再公開する内部モジュール。
module internal SqlValueCompare =
    /// REALをdecimalへ変換できる絶対値の上限。
    /// System.Decimalの最大値（約7.9228e28）より少し小さい安全側の値。
    [<Literal>]
    let DecimalMaxAsFloat = 7.9e28

    /// decimalの最大スケール（最大桁数は29）。
    [<Literal>]
    let DecimalMaxScale = 28

    /// decimalの末尾の0を落とすための除数（スケール28を保つ）。
    /// decimalリテラルをモジュール初期化で直接構築すると、F#コンパイラが
    /// 不正なmaxstackを出力するため、文字列から構築する。
    let DecimalNormalizationDivisor =
        System.Decimal.Parse("1.0000000000000000000000000000", System.Globalization.CultureInfo.InvariantCulture)

    /// REALをdecimalで比較できる絶対値の下限（decimalの最小正値）。
    /// これ未満の極小値はdecimalでは0に潰れるためfloatで比較する。
    [<Literal>]
    let private DecimalMinMagnitudeAsFloat = 1e-28

    /// 値の型。`Unloaded`（列マスクのプレースホルダ）は型を持たないためエラー。
    let inline dataType (v: SqlValue) =
        match v with
        | SqlValue.Null -> ret DataType.Null
        | SqlValue.Bool _ -> ret DataType.Boolean
        | SqlValue.Int _ -> ret DataType.Integer
        | SqlValue.Real _ -> ret DataType.Real
        | SqlValue.Text _ -> ret DataType.Text
        | SqlValue.Blob _ -> ret DataType.Blob
        | SqlValue.Date _ -> ret DataType.Date
        | SqlValue.Timestamp _ -> ret DataType.Timestamp
        | SqlValue.Decimal _ -> ret DataType.Decimal
        | SqlValue.Uuid _ -> ret DataType.Uuid
        | SqlValue.Unloaded -> DbError.internalError "復号していない列の型を参照しました" |> err

    /// 比較エラーの表示用の型名。
    /// `Unloaded` は比較前に弾かれるが、表示側でも例外にしない。
    let private typeNameOf (v: SqlValue) =
        match dataType v with
        | Ok t -> DataType.toSqlName t
        | Error _ -> SqlValueFormat.UnloadedDisplay

    /// REALがdecimalへ安全に変換できる範囲かを返す。
    /// 変換自体が例外を送出し得るため、境界判定をここへ集約する。
    let private fitsDecimal (f: float) =
        not (System.Double.IsNaN f || System.Double.IsInfinity f)
        && System.Math.Abs f <= DecimalMaxAsFloat

    /// REALがdecimalで表せる範囲かを返す。
    let isDecimalRepresentable =
        function
        | SqlValue.Real f -> fitsDecimal f
        | _ -> true

    /// 数値として取り出す。
    /// 非数値、NaN、±Infinity、decimalの範囲外はNone。
    let asNumeric =
        function
        | SqlValue.Int i -> Some(decimal i)
        | SqlValue.Real f when fitsDecimal f -> Some(decimal f)
        | SqlValue.Real _ -> None
        | SqlValue.Decimal d -> Some d
        | _ -> None

    /// TEXTとして取り出す。
    /// それ以外はNone。
    let inline asText (v: SqlValue) =
        match v with
        | SqlValue.Text s -> Some s
        | _ -> None

    /// 10進値を整数で表せるならINTEGERに寄せる。
    let private canonicalDecimal (d: decimal) =
        let stripped = if d = 0M then 0M else d / DecimalNormalizationDivisor

        if
            stripped = System.Decimal.Truncate stripped
            && stripped >= decimal System.Int64.MinValue
            && stripped <= decimal System.Int64.MaxValue
        then
            SqlValue.Int(int64 stripped)
        else
            SqlValue.Decimal stripped

    /// 等値キー用の正規化。
    /// `compareValuesV` が等値とみなす表現差を1つに寄せる:
    /// - 整数値のDECIMALはINTEGERに寄せる（`1.0` / `1.00` / `1` を同じキーに）
    /// - REALは10進と厳密に往復できる値だけ寄せる（丸めが絡む値はREALのまま）
    /// - 深夜0時UTCのTIMESTAMPはDATEに寄せる
    /// 集計値の計算には使わない（元の型を保つ）。
    let keyNormalize =
        function
        | SqlValue.Decimal d -> canonicalDecimal d
        | SqlValue.Real f as v when
            not (System.Double.IsNaN f)
            && not (System.Double.IsInfinity f)
            && System.Math.Abs f <= DecimalMaxAsFloat
            ->
            let d = decimal f
            if float d = f then canonicalDecimal d else v
        | SqlValue.Timestamp t when t.UtcTicks % System.TimeSpan.TicksPerDay = 0L ->
            SqlValue.Date(System.DateOnly.FromDateTime t.UtcDateTime)
        | other -> other

    /// ハッシュ結合で REAL と INTEGER / DECIMAL を同じキーにするための正規化。
    /// `compareRealValue` は decimal で表せる有限 REAL を `decimal f`（15桁）へ丸めて比較するので、
    /// 厳密に往復できるかに関係なくその decimal へ寄せる。
    /// 丸めで一致しただけの値は、結合側が元の等値を residual で再検査して除外する。
    /// 範囲外・非有限の REAL は `keyNormalize` に任せる。
    let keyNormalizeNumeric =
        function
        | SqlValue.Real f when not (System.Double.IsNaN f) && not (System.Double.IsInfinity f) && fitsDecimal f ->
            canonicalDecimal (decimal f)
        | value -> keyNormalize value

    /// 位置iのコードポイントと次の位置を返す（不正サロゲートはU+FFFD）。
    let private codePointAt (s: string) (i: int) =
        let c = s.[i]

        if
            System.Char.IsHighSurrogate c
            && i + 1 < s.Length
            && System.Char.IsLowSurrogate s.[i + 1]
        then
            System.Char.ConvertToUtf32(c, s.[i + 1]), i + 2
        elif System.Char.IsSurrogate c then
            0xFFFD, i + 1
        else
            int c, i + 1

    /// 2文字列をコードポイント順で比較する再帰本体。
    [<TailCall>]
    let rec private compareTextLoop (i: int) (j: int) (x: string) (y: string) =
        if i >= x.Length then
            if j >= y.Length then 0 else -1
        elif j >= y.Length then
            1
        else
            let cx = x.[i]
            let cy = y.[j]

            if cx = cy && not (System.Char.IsSurrogate cx) then
                compareTextLoop (i + 1) (j + 1) x y
            else
                let px, nextX = codePointAt x i
                let py, nextY = codePointAt y j
                let c = compare px py
                if c <> 0 then c else compareTextLoop nextX nextY x y

    /// TEXTをUTF-8符号化順（Unicodeコードポイント順）で比較する。
    /// .NETの序数比較はUTF-16コード単位順で、補助文字とU+E000..U+FFFFの間でUTF-8と逆転する。
    /// 不正なサロゲートはU+FFFDとして扱う。
    let private compareText = compareTextLoop 0 0

    /// 値からdecimalを取り出す（非数値は0）。
    let private decimalOfValue =
        function
        | SqlValue.Int i -> decimal i
        | SqlValue.Decimal d -> d
        | _ -> 0M

    /// 値からfloatを取り出す（非数値は0）。
    let private floatOfValue =
        function
        | SqlValue.Int i -> float i
        | SqlValue.Decimal d -> float d
        | SqlValue.Real f -> f
        | _ -> 0.0

    /// NaNを含まないfloatの比較。
    let private compareFloat (x: float) (y: float) =
        if x < y then -1
        elif x > y then 1
        else 0

    /// REALと他の数値を比較する。
    /// decimalで厳密に表せる範囲はdecimal、極小値と範囲外はfloatで比較する。
    let private compareRealValue (f: float) (other: SqlValue) =
        if System.Double.IsNaN f || System.Double.IsInfinity f then
            DbErr(DbError.typeError "NaNや±Infinityは数値比較できません")
        elif fitsDecimal f && (f = 0.0 || System.Math.Abs f >= DecimalMinMagnitudeAsFloat) then
            DbOk(System.Decimal.Compare(decimal f, decimalOfValue other))
        else
            DbOk(compareFloat f (floatOfValue other))

    /// 比較結果の符号を反転する。
    let private negateInt (c: int) = -c

    /// 数値3型（INTEGER / REAL / DECIMAL）の比較。REALを含むときの規則をここに集約する。
    let private compareNumericValue (a: SqlValue) (b: SqlValue) =
        match a, b with
        | SqlValue.Real fa, SqlValue.Real fb ->
            if System.Double.IsNaN fa && System.Double.IsNaN fb then
                DbOk 0
            elif System.Double.IsNaN fa then
                DbOk 1
            elif System.Double.IsNaN fb then
                DbOk -1
            else
                DbOk(compareFloat fa fb)
        | SqlValue.Real fa, _ -> compareRealValue fa b
        | _, SqlValue.Real fb ->
            match compareRealValue fb a with
            | DbOk v -> DbOk(negateInt v)
            | DbErr e -> DbErr e
        | _ -> DbOk(System.Decimal.Compare(decimalOfValue a, decimalOfValue b))

    /// 値どうしの比較（内部ホットパス用）。
    /// NULLは `TypeError`、NaNはNaNと等しく他の値より大きい。
    /// REALとINTEGER / DECIMALの比較も行う。
    let compareValuesV (a: SqlValue) (b: SqlValue) =
        match a, b with
        | SqlValue.Unloaded, _
        | _, SqlValue.Unloaded -> DbErr(DbError.internalError "復号していない列を比較しようとしました")
        | SqlValue.Null, _
        | _, SqlValue.Null -> DbErr(DbError.typeError "NULLは比較できません")
        | (SqlValue.Int _ | SqlValue.Real _ | SqlValue.Decimal _),
          (SqlValue.Int _ | SqlValue.Real _ | SqlValue.Decimal _) -> compareNumericValue a b
        | SqlValue.Bool x, SqlValue.Bool y ->
            DbOk(
                if x = y then 0
                elif x then 1
                else -1
            )
        | SqlValue.Text x, SqlValue.Text y -> DbOk(compareText x y)
        | SqlValue.Blob x, SqlValue.Blob y -> DbOk(Bytes.compare x y)
        | SqlValue.Uuid x, SqlValue.Uuid y -> DbOk(x.CompareTo y)
        | SqlValue.Date x, SqlValue.Date y -> DbOk(x.CompareTo y)
        | SqlValue.Timestamp x, SqlValue.Timestamp y -> DbOk(System.DateTimeOffset.Compare(x, y))
        | SqlValue.Date x, SqlValue.Timestamp y ->
            let xs =
                System.DateTimeOffset(x.ToDateTime System.TimeOnly.MinValue, System.TimeSpan.Zero)

            DbOk(System.DateTimeOffset.Compare(xs, y))
        | SqlValue.Timestamp x, SqlValue.Date y ->
            let ys =
                System.DateTimeOffset(y.ToDateTime System.TimeOnly.MinValue, System.TimeSpan.Zero)

            DbOk(System.DateTimeOffset.Compare(x, ys))
        | _ ->
            sprintf "型 '%s' と '%s' は比較できません" (typeNameOf a) (typeNameOf b)
            |> DbError.typeError
            |> DbErr

    /// 静的に比較できる型の組み合わせか（`compareValuesV` の型判定と同じ規則）。
    /// NULLは3値論理でNULLになるためどの型とも比べられる。
    /// 値の内容（REALのNaN / ±Infinityなど）は見ない。
    let typesComparable (a: DataType) (b: DataType) =
        match a, b with
        | DataType.Null, _
        | _, DataType.Null -> true
        | (DataType.Integer | DataType.Real | DataType.Decimal), (DataType.Integer | DataType.Real | DataType.Decimal) ->
            true
        | DataType.Boolean, DataType.Boolean -> true
        | DataType.Text, DataType.Text -> true
        | DataType.Blob, DataType.Blob -> true
        | DataType.Uuid, DataType.Uuid -> true
        | DataType.Date, (DataType.Date | DataType.Timestamp) -> true
        | DataType.Timestamp, (DataType.Timestamp | DataType.Date) -> true
        | _ -> false

    /// 比較可能性のクラス。
    /// 同じクラス内は `compareValuesV` で比較できる。
    /// 比較可能性は推移的でない（Intと有限REALは比較でき、有限REALと非有限REALも
    /// 比較できるが、Intと非有限REALは比較できない）ので、互換クラスではなく型で分ける。
    /// 単一の代表値だけだと有限REALの代表値が `INTEGER vs ±Infinity` を見逃すため、
    /// 外部ソート・値集合・マージ結合の事前検査でクラスごとに代表値を持つ。
    let private comparabilityClass =
        function
        | SqlValue.Null -> 0
        | SqlValue.Int _ -> 1
        | SqlValue.Real f -> if System.Double.IsFinite f then 2 else 3
        | SqlValue.Decimal _ -> 4
        | SqlValue.Date _ -> 5
        | SqlValue.Timestamp _ -> 6
        | SqlValue.Bool _ -> 7
        | SqlValue.Text _ -> 8
        | SqlValue.Blob _ -> 9
        | SqlValue.Uuid _ -> 10
        | SqlValue.Unloaded -> 11

    /// クラス別代表値へ1値を足す（新しいクラスなら既存の全クラスと比較する）。
    [<TailCall>]
    let rec private checkRepsAgainst (v: SqlValue) (reps: (int * SqlValue) list) =
        function
        | [] -> DbOk reps
        | (_, representative) :: tail ->
            match compareValuesV representative v with
            | DbErr e -> DbErr e
            | DbOk _ -> checkRepsAgainst v reps tail

    /// NULLかどうか（比較側のローカル判定）。
    let private isNullValue =
        function
        | SqlValue.Null -> true
        | _ -> false

    /// 同じクラスの代表値があれば比較して結果を返し、無ければ全クラスとの比較へ落とす。
    [<TailCall>]
    let rec private addComparabilityRep (cls: int) (v: SqlValue) (original: (int * SqlValue) list) =
        function
        | [] ->
            match checkRepsAgainst v original original with
            | DbOk _ -> DbOk((cls, v) :: original)
            | DbErr e -> DbErr e
        | (c, representative) :: tail ->
            if c = cls then
                match compareValuesV representative v with
                | DbOk _ -> DbOk original
                | DbErr e -> DbErr e
            else
                addComparabilityRep cls v original tail

    /// 比較可能性の代表値表へ1値を足す。比較不能なら最初のエラーを返す。
    /// `List.tryFind` の `Some` 割当を避けるため、クラスの探索と比較を一度の走査で行う。
    let checkComparabilityRep (reps: (int * SqlValue) list) (v: SqlValue) =
        if isNullValue v then
            DbOk reps
        else
            addComparabilityRep (comparabilityClass v) v reps reps

    /// ORDER BY用の全順序比較（内部ホットパス用）。
    /// NULLは他のすべての値より小さいものとして扱う（ASCの先頭、DESCの末尾）。
    /// SQLの3値論理ではNULLは比較不能だが、ソートには全順序が必要なのでここだけ規則を分ける。
    /// NULL以外の型が比較不能な場合はcompareValuesVと同じエラーを返す。
    let compareValuesForSortV (a: SqlValue) (b: SqlValue) =
        match a, b with
        | SqlValue.Null, SqlValue.Null -> DbOk 0
        | SqlValue.Null, _ -> DbOk -1
        | _, SqlValue.Null -> DbOk 1
        | _ -> compareValuesV a b
