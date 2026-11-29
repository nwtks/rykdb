namespace RykDb.Core

/// 意味の違う数値を取り違えないための単位。
/// 紛れやすい同型の組の片側だけに付ける
/// （`manifestNo` は MANIFEST 番号、`txnId` は transaction 番号）。
[<Measure>]
type manifestNo

type internal ManifestNumber = int64<manifestNo>

[<Measure>]
type txnId

/// transaction の識別子。
/// 単位 `txnId` を持つ。
type internal TxnId = uint64<txnId>

/// SSTable / WAL のファイル番号。
/// `ManifestNumber` とは意味が違うが、単位を持たない `int64` のまま名前を付ける。
type internal FileNumber = int64

/// 書き込みの論理時計。
/// commit 時に transaction manager が採番する。
/// `TxnId` とは違うが、単位を持たない `uint64` のまま名前を付ける。
type internal SeqNo = uint64

/// 実行時の値。
/// NULL は他のすべての型と区別できる特別なケースとして持つ。
[<RequireQualifiedAccess>]
type SqlValue =
    | Null
    | Bool of bool
    | Int of int64
    | Real of float
    | Text of string
    | Blob of byte[]
    | Date of System.DateOnly
    | Timestamp of System.DateTimeOffset
    | Decimal of decimal
    | Uuid of System.Guid
    /// 列が必要ないスキャンで復号を省略した値。
    /// エンジン内部の列マスク復号だけで使うプレースホルダであり、
    /// 結果の境界では `LoadedRow` が混入を拒否する（公開 API へは出さない）。
    | Unloaded

[<RequireQualifiedAccess>]
module SqlLiteral =
    /// 実数を SQL リテラル向けの文字列にする（特殊値は名前で表す）。
    let private formatReal (f: double) =
        if System.Double.IsNaN f then
            "NaN"
        elif System.Double.IsPositiveInfinity f then
            "Infinity"
        elif System.Double.IsNegativeInfinity f then
            "-Infinity"
        else
            f.ToString("R", System.Globalization.CultureInfo.InvariantCulture)

    /// バイト列を X'..' 形式のリテラルにする。
    let private formatBlob (b: byte[]) =
        let sb = System.Text.StringBuilder "X'"

        for x in b do
            sb.Append(x.ToString("X2", System.Globalization.CultureInfo.InvariantCulture))
            |> ignore

        sb.Append('\'').ToString()

    /// SQL リテラルとしての表示。
    let toSqlLiteral =
        function
        | SqlValue.Null -> "NULL"
        | SqlValue.Bool b -> if b then "TRUE" else "FALSE"
        | SqlValue.Int i -> i.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Real f -> formatReal f
        | SqlValue.Text s -> "'" + s.Replace("'", "''") + "'"
        | SqlValue.Blob b -> formatBlob b
        | SqlValue.Date d -> d.ToString("yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Timestamp t ->
            t.UtcDateTime.ToString("yyyy-MM-ddTHH:mm:ss.fffffffZ", System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Decimal d -> d.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Uuid g -> g.ToString("D", System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Unloaded -> "<unloaded>"

    /// 再パースしても REAL のままになる文字列にする。
    /// `1` のような整数表記は IntLit として読まれ、除算などの型が変わるため、
    /// 有限値は小数点か指数を必ず含める。
    let private formatRealPersistable (f: double) =
        if System.Double.IsNaN f then
            "CAST('NaN' AS REAL)"
        elif System.Double.IsPositiveInfinity f then
            "CAST('Infinity' AS REAL)"
        elif System.Double.IsNegativeInfinity f then
            "CAST('-Infinity' AS REAL)"
        else
            let s = f.ToString("R", System.Globalization.CultureInfo.InvariantCulture)

            if s.Contains '.' || s.Contains 'E' || s.Contains 'e' then
                s
            else
                s + ".0"

    /// カタログへ保存する式のリテラル。
    /// `toSqlLiteral` と違い、REAL の型と日時・UUID の型を保つ。
    let toPersistentLiteral =
        function
        | SqlValue.Null -> "NULL"
        | SqlValue.Bool b -> if b then "TRUE" else "FALSE"
        | SqlValue.Int i -> i.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Real f -> formatRealPersistable f
        | SqlValue.Text s -> "'" + s.Replace("'", "''") + "'"
        | SqlValue.Blob b -> formatBlob b
        | SqlValue.Date d ->
            sprintf "CAST('%s' AS DATE)" (d.ToString("yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture))
        | SqlValue.Timestamp t ->
            sprintf
                "CAST('%s' AS TIMESTAMP)"
                (t.UtcDateTime.ToString(
                    "yyyy-MM-ddTHH:mm:ss.fffffffZ",
                    System.Globalization.CultureInfo.InvariantCulture
                ))
        | SqlValue.Decimal d ->
            sprintf "CAST('%s' AS DECIMAL)" (d.ToString System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Uuid g ->
            sprintf "CAST('%s' AS UUID)" (g.ToString("D", System.Globalization.CultureInfo.InvariantCulture))
        | SqlValue.Unloaded -> "<unloaded>"

/// バイト列のユーティリティ。
module internal Bytes =
    /// 2配列を先頭から比較する（共通長を超えたら長さで決める）。
    [<TailCall>]
    let rec private compareAt (i: int) (n: int) (a: byte array) (b: byte array) =
        if i >= n then compare a.Length b.Length
        elif a.[i] = b.[i] then compareAt (i + 1) n a b
        else compare (int a.[i]) (int b.[i])

    /// 昇順比較（前方が短いほうが小さい）。
    let compare (a: byte array) (b: byte array) =
        let n = min a.Length b.Length
        compareAt 0 n a b

    /// 指定オフセットの 1バイトを符号なしで読む。
    let private readLE32At (data: byte array) (offset: int) (i: int) = uint32 data.[offset + i]

    /// 生のバイト列の固定オフセットから、リトルエンディアン 32bit を読む。
    let readLE32 (data: byte array) (offset: int) =
        readLE32At data offset 0
        ||| (readLE32At data offset 1 <<< 8)
        ||| (readLE32At data offset 2 <<< 16)
        ||| (readLE32At data offset 3 <<< 24)

/// エントリの並び順（キー昇順・同一キーは SeqNo 降順）の唯一の定義。
/// memtable の `Entry` と SSTable の `SstEntry` は必ずこれを経由する。
module internal KeyOrder =
    /// キー昇順、同一キーなら SeqNo 降順で比較する。
    let compare (keyA: byte array) (seqA: SeqNo) (keyB: byte array) (seqB: SeqNo) =
        match Bytes.compare keyA keyB with
        | 0 -> compare seqB seqA
        | c -> c

/// SQL の識別子比較。
/// テーブル名・列名・索引名・別名は大文字小文字を区別しない。
/// スキーマ・カタログ・実行層で同じ規則を使うため、ここに 1つだけ置く。
module internal SqlName =
    /// 識別子を大文字小文字を無視して比較する。
    let equal (a: string) (b: string) =
        System.String.Equals(a, b, System.StringComparison.OrdinalIgnoreCase)

    /// 済みの名前を積みながら重複を探す再帰本体。
    [<TailCall>]
    let rec private duplicateLoop (seen: string list) =
        function
        | [] -> None
        | name :: tail ->
            if seen |> List.exists (fun s -> equal s name) then
                Some name
            else
                duplicateLoop (name :: seen) tail

    /// 大文字小文字を無視して重複する名前を探す。
    /// 重複があれば最初に見つかった名前を返す。
    let duplicate = duplicateLoop []

/// SQL の 3値論理。
/// 比較結果は TRUE / FALSE だけでなく UNKNOWN を持つ。
[<RequireQualifiedAccess>]
type internal TruthValue =
    | True
    | False
    | Unknown

module internal TruthValue =
    /// SQL の 3値論理の AND。
    /// FALSE が一つでもあれば FALSE、それ以外は UNKNOWN を返す。
    let and2 (a: TruthValue) (b: TruthValue) =
        if a = TruthValue.False || b = TruthValue.False then
            TruthValue.False
        elif a = TruthValue.Unknown || b = TruthValue.Unknown then
            TruthValue.Unknown
        else
            TruthValue.True

    /// SQL の 3値論理の OR。
    /// TRUE が一つでもあれば TRUE。
    let or2 (a: TruthValue) (b: TruthValue) =
        if a = TruthValue.True || b = TruthValue.True then
            TruthValue.True
        elif a = TruthValue.Unknown || b = TruthValue.Unknown then
            TruthValue.Unknown
        else
            TruthValue.False

/// サポートする SQL の型。
[<RequireQualifiedAccess>]
type internal DataType =
    | Null
    | Boolean
    | Integer
    | Real
    | Text
    | Blob
    | Date
    | Timestamp
    | Decimal
    | Uuid

module internal DataType =
    /// SQL の照合順序における型の順位。
    /// 異なる型を並べ替えるときの決定的なタイブレークに使う。
    /// 数値 3種は互いに数値比較されるので、ここでは型タグの符号で決めてよい。
    let internal rank =
        function
        | DataType.Null -> 0
        | DataType.Boolean -> 1
        | DataType.Integer -> 2
        | DataType.Real -> 3
        | DataType.Decimal -> 4
        | DataType.Date -> 5
        | DataType.Timestamp -> 6
        | DataType.Text -> 7
        | DataType.Blob -> 8
        | DataType.Uuid -> 9

    /// 型を 1バイトのタグにする（カタログの永続化に使う）。
    /// rank の順に単調増加させてあるので、復元不能でも比較はできる。
    let inline toTag (t: DataType) = rank t |> byte

    /// タグから型を復元する。
    /// 範囲外なら InternalError。
    let fromTag =
        function
        | 0uy -> ret DataType.Null
        | 1uy -> ret DataType.Boolean
        | 2uy -> ret DataType.Integer
        | 3uy -> ret DataType.Real
        | 4uy -> ret DataType.Decimal
        | 5uy -> ret DataType.Date
        | 6uy -> ret DataType.Timestamp
        | 7uy -> ret DataType.Text
        | 8uy -> ret DataType.Blob
        | 9uy -> ret DataType.Uuid
        | other -> err (sprintf "カタログの型タグ %d は未知です" (int other) |> DbError.corruption)

    /// SQL の型名（DDL の読み書きに使う正準表記）。
    let toSqlName =
        function
        | DataType.Null -> "NULL"
        | DataType.Boolean -> "BOOLEAN"
        | DataType.Integer -> "INTEGER"
        | DataType.Real -> "REAL"
        | DataType.Text -> "TEXT"
        | DataType.Blob -> "BLOB"
        | DataType.Date -> "DATE"
        | DataType.Timestamp -> "TIMESTAMP"
        | DataType.Decimal -> "DECIMAL"
        | DataType.Uuid -> "UUID"

module internal SqlValue =
    /// 共有の `true`。
    /// 行ごとの評価で新しい DU を確保しない。
    let TrueValue = SqlValue.Bool true

    /// 共有の `false`。
    let FalseValue = SqlValue.Bool false

    /// bool を共有済みの SqlValue.Bool へ変換する。
    let inline ofBool (b: bool) = if b then TrueValue else FalseValue

    /// 値の型。`Unloaded`（列マスクのプレースホルダ）は型を持たないためエラー。
    let dataType =
        function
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
        | SqlValue.Unloaded -> err (DbError.internalError "復号していない列の型を参照しました")

    /// 比較エラーの表示用の型名。
    /// `Unloaded` は比較前に弾かれるが、表示側でも例外にしない。
    let private typeNameOf (v: SqlValue) =
        match dataType v with
        | Ok t -> DataType.toSqlName t
        | Error _ -> "<unloaded>"

    /// NULL かどうか。
    let isNull =
        function
        | SqlValue.Null -> true
        | _ -> false

    /// 行を結果として返すときに内部の配列と切り離す（Blob も複製する）。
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

    /// REAL を decimal へ変換できる絶対値の上限。
    /// System.Decimal の最大値（約 7.9228e28）より少し小さい安全側の値。
    [<Literal>]
    let private DecimalMaxAsFloat = 7.9e28

    /// REAL を decimal で比較できる絶対値の下限（decimal の最小正値）。
    /// これ未満の極小値は decimal では 0 に潰れるため float で比較する。
    [<Literal>]
    let private DecimalMinMagnitudeAsFloat = 1e-28

    /// REAL が decimal へ安全に変換できる範囲かを返す。
    /// 変換自体が例外を送出し得るため、境界判定をここへ集約する。
    let private fitsDecimal (f: float) =
        not (System.Double.IsNaN f || System.Double.IsInfinity f)
        && System.Math.Abs f <= DecimalMaxAsFloat

    /// 数値として取り出す。
    /// 非数値、NaN、±Infinity、decimal の範囲外は None。
    let asNumeric =
        function
        | SqlValue.Int i -> Some(decimal i)
        | SqlValue.Real f when fitsDecimal f -> Some(decimal f)
        | SqlValue.Real _ -> None
        | SqlValue.Decimal d -> Some d
        | _ -> None

    /// TEXT として取り出す。
    /// それ以外は None。
    let asText =
        function
        | SqlValue.Text s -> Some s
        | _ -> None

    /// 正の quiet NaN のビットパターン。
    /// .NET の Double.NaN は符号ビットが立った負の NaN なので、
    /// そのままキーにすると「負の NaN」とみなされ、順序保持が壊れる。
    [<Literal>]
    let private CanonicalNaNBits = 0x7FF8000000000000L

    /// キー符号化に使う正の quiet NaN。
    /// .NET の `Double.NaN` は符号ビットが立つため、そのままキーにすると順序が崩れる。
    let private canonicalNaN = System.BitConverter.Int64BitsToDouble CanonicalNaNBits

    /// 浮動小数点数を単一のビットパターンに正規化する。
    /// - NaN は単一のビットパターンに揃える（キー符号化の順序を一意にする）。
    /// - -0.0 は +0.0 に揃える
    /// （compareValuesV が両者を等しいと扱うため、キーや DISTINCT の符号化でも同じ値にする）。
    let normalizeFloat (f: float) =
        if System.Double.IsNaN f then canonicalNaN
        elif f = 0.0 then 0.0
        else f

    /// 浮動小数点数を正規化して `SqlValue.Real` にする。
    let vReal = normalizeFloat >> SqlValue.Real

    /// 10進値を整数で表せるなら INTEGER に寄せる。
    let private canonicalDecimal (d: decimal) =
        let stripped = if d = 0M then 0M else d / 1.0000000000000000000000000000M

        if
            stripped = System.Decimal.Truncate stripped
            && stripped >= decimal System.Int64.MinValue
            && stripped <= decimal System.Int64.MaxValue
        then
            SqlValue.Int(int64 stripped)
        else
            SqlValue.Decimal stripped

    /// 等値キー用の正規化。
    /// `compareValuesV` が等値とみなす表現差を 1つに寄せる:
    /// - 整数値の DECIMAL は INTEGER に寄せる（`1.0` / `1.00` / `1` を同じキーに）
    /// - REAL は 10進と厳密に往復できる値だけ寄せる（丸めが絡む値は REAL のまま）
    /// - 深夜 0時 UTC の TIMESTAMP は DATE に寄せる
    /// 集計値の計算には使わない（元の型を保つ）。
    let keyNormalize =
        function
        | SqlValue.Decimal d -> canonicalDecimal d
        | SqlValue.Real f as v when
            not (System.Double.IsNaN f)
            && not (System.Double.IsInfinity f)
            && System.Math.Abs f <= 7.9e28
            ->
            let d = decimal f
            if float d = f then canonicalDecimal d else v
        | SqlValue.Timestamp t when t.UtcTicks % System.TimeSpan.TicksPerDay = 0L ->
            SqlValue.Date(System.DateOnly.FromDateTime t.UtcDateTime)
        | other -> other

    /// 位置 i のコードポイントと次の位置を返す（不正サロゲートは U+FFFD）。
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

    /// TEXT を UTF-8 符号化順（Unicode コードポイント順）で比較する。
    /// .NET の序数比較は UTF-16 コード単位順で、補助文字と U+E000..U+FFFF の間で UTF-8 と逆転する。
    /// 不正なサロゲートは U+FFFD として扱う。
    let private compareText = compareTextLoop 0 0

    /// 値から decimal を取り出す（非数値は 0）。
    let private decimalOfValue =
        function
        | SqlValue.Int i -> decimal i
        | SqlValue.Decimal d -> d
        | _ -> 0M

    /// 値から float を取り出す（非数値は 0）。
    let private floatOfValue =
        function
        | SqlValue.Int i -> float i
        | SqlValue.Decimal d -> float d
        | SqlValue.Real f -> f
        | _ -> 0.0

    /// NaN を含まない float の比較。
    let private compareFloat (x: float) (y: float) =
        if x < y then -1
        elif x > y then 1
        else 0

    /// REAL と他の数値を比較する。
    /// decimal で疳密に表せる範囲は decimal、極小値と範囲外は float で比較する。
    let private compareRealValue (f: float) (other: SqlValue) =
        if System.Double.IsNaN f || System.Double.IsInfinity f then
            DbErr(DbError.typeError "NaN や ±Infinity は数値比較できません")
        elif fitsDecimal f && (f = 0.0 || System.Math.Abs f >= DecimalMinMagnitudeAsFloat) then
            DbOk(System.Decimal.Compare(decimal f, decimalOfValue other))
        else
            DbOk(compareFloat f (floatOfValue other))

    /// 比較結果の符号を反転する。
    let private negateInt (c: int) = -c

    /// 数値 3型（INTEGER / REAL / DECIMAL）の比較。REAL を含むときの規則をここに集約する。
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
        | _, SqlValue.Real fb -> compareRealValue fb a |> DbResult.map negateInt
        | _ -> DbOk(System.Decimal.Compare(decimalOfValue a, decimalOfValue b))

    /// 値どうしの比較（内部ホットパス用）。
    /// NULL は `TypeError`、NaN は NaN と等しく他の値より大きい。
    /// REAL と INTEGER / DECIMAL の比較も行う。
    let compareValuesV (a: SqlValue) (b: SqlValue) =
        match a, b with
        | SqlValue.Unloaded, _
        | _, SqlValue.Unloaded -> DbErr(DbError.internalError "復号していない列を比較しようとしました")
        | SqlValue.Null, _
        | _, SqlValue.Null -> DbErr(DbError.typeError "NULL は比較できません")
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
    /// NULL は 3値論理で NULL になるためどの型とも比べられる。
    /// 値の内容（REAL の NaN / ±Infinity など）は見ない。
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
    /// 比較可能性は推移的でない（Int と有限 REAL は比較でき、有限 REAL と非有限 REAL も
    /// 比較できるが、Int と非有限 REAL は比較できない）ので、互換クラスではなく型で分ける。
    /// 単一の代表値だけだと有限 REAL の代表値が `INTEGER vs ±Infinity` を見逃すため、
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

    /// クラス別代表値へ 1値を足す（新しいクラスなら既存の全クラスと比較する）。
    [<TailCall>]
    let rec private checkRepsAgainst (v: SqlValue) (reps: (int * SqlValue) list) =
        function
        | [] -> DbOk reps
        | (_, representative) :: tail ->
            match compareValuesV representative v with
            | DbErr e -> DbErr e
            | DbOk _ -> checkRepsAgainst v reps tail

    /// 比較可能性の代表値表へ 1値を足す。比較不能なら最初のエラーを返す。
    let checkComparabilityRep (reps: (int * SqlValue) list) (v: SqlValue) =
        if isNull v then
            DbOk reps
        else
            let cls = comparabilityClass v

            match reps |> List.tryFind (fun (c, _) -> c = cls) with
            | Some(_, representative) ->
                match compareValuesV representative v with
                | DbErr e -> DbErr e
                | DbOk _ -> DbOk reps
            | None ->
                match checkRepsAgainst v reps reps with
                | DbErr e -> DbErr e
                | DbOk _ -> DbOk((cls, v) :: reps)

    /// ORDER BY 用の全順序比較（内部ホットパス用）。
    /// NULL は他のすべての値より小さいものとして扱う（ASC の先頭、DESC の末尾）。
    /// SQL の 3値論理では NULL は比較不能だが、ソートには全順序が必要なのでここだけ規則を分ける。
    /// NULL 以外の型が比較不能な場合は compareValuesV と同じエラーを返す。
    let compareValuesForSortV (a: SqlValue) (b: SqlValue) =
        match a, b with
        | SqlValue.Null, SqlValue.Null -> DbOk 0
        | SqlValue.Null, _ -> DbOk -1
        | _, SqlValue.Null -> DbOk 1
        | _ -> compareValuesV a b

    /// 関数・制約メッセージ用の簡潔な表示（SQL リテラルではなく）。
    let toDisplayString =
        function
        | SqlValue.Null -> "NULL"
        | SqlValue.Bool b -> if b then "true" else "false"
        | SqlValue.Int i -> i.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Real f -> f.ToString("R", System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Text s -> s
        | SqlValue.Blob b -> sprintf "<blob %d bytes>" b.Length
        | SqlValue.Date d -> d.ToString("yyyy-MM-dd", System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Timestamp t ->
            t.UtcDateTime.ToString("yyyy-MM-ddTHH:mm:ss.fffZ", System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Decimal d -> d.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Uuid g -> g.ToString("D", System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Unloaded -> "<unloaded>"

    /// int64 の下限を float で表した値（境界判定用）。
    [<Literal>]
    let private Int64MinAsFloat = -9223372036854775808.0

    /// int64 の上限の 1つ上を float で表した値（境界判定用）。
    [<Literal>]
    let private Int64MaxAsFloat = 9223372036854775808.0

    /// TEXT を DATE として解釈する（失敗は None）。
    let private tryParseDate (s: string) =
        match
            System.DateOnly.TryParseExact(
                s,
                "yyyy-MM-dd",
                System.Globalization.CultureInfo.InvariantCulture,
                System.Globalization.DateTimeStyles.None
            )
        with
        | true, d -> Some d
        | _ -> None

    /// TEXT を TIMESTAMP として解釈する（失敗は None）。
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

    /// REAL が decimal で表せる範囲かを返す。
    let private isDecimalRepresentable =
        function
        | SqlValue.Real f -> fitsDecimal f
        | _ -> true

    /// BOOLEAN への暗黙変換。
    let private asBoolean (target: DataType) (v: SqlValue) =
        function
        | SqlValue.Bool _ as b -> ret b
        | SqlValue.Int i when i = 0L -> ret FalseValue
        | SqlValue.Int i when i = 1L -> ret TrueValue
        | SqlValue.Real f when f = 0.0 -> ret FalseValue
        | SqlValue.Real f when f = 1.0 -> ret TrueValue
        | _ -> coerceFail target v

    /// INTEGER への暗黙変換。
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

    /// REAL への暗黙変換。
    let private asReal (target: DataType) (v: SqlValue) =
        function
        | SqlValue.Real f -> ret (vReal f)
        | SqlValue.Int i -> float i |> vReal |> ret
        | SqlValue.Bool b -> (if b then 1.0 else 0.0) |> vReal |> ret
        | SqlValue.Decimal d -> float d |> vReal |> ret
        | _ -> coerceFail target v

    /// DECIMAL への暗黙変換（変換対象とエラー表示用の元の値を分けて受け取る）。
    let private asDecimal (target: DataType) (original: SqlValue) (v: SqlValue) =
        if not (isDecimalRepresentable v) then
            coerceFail target original
        else
            match v with
            | SqlValue.Decimal _ -> ret v
            | SqlValue.Int i -> decimal i |> SqlValue.Decimal |> ret
            | SqlValue.Real f -> decimal f |> SqlValue.Decimal |> ret
            | SqlValue.Bool b -> (if b then 1.0M else 0.0M) |> SqlValue.Decimal |> ret
            | _ -> coerceFail target original

    /// DATE への暗黙変換。
    let private asDate (target: DataType) (v: SqlValue) =
        function
        | SqlValue.Date _ as d -> ret d
        | SqlValue.Timestamp t -> System.DateOnly.FromDateTime t.UtcDateTime |> SqlValue.Date |> ret
        | SqlValue.Text s ->
            match tryParseDate s with
            | Some d -> d |> SqlValue.Date |> ret
            | None -> coerceFail target v
        | _ -> coerceFail target v

    /// TIMESTAMP への暗黙変換。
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
    /// SQL の通常の型強制の規則を表す。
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

    /// CAST の変換失敗を型エラーにする。
    let private castTextFail (target: DataType) (v: SqlValue) =
        sprintf "'%s' は '%s' に変換できません" (SqlLiteral.toSqlLiteral v) (DataType.toSqlName target)
        |> DbError.typeError
        |> err

    /// TEXT から数値・BOOLEAN への明示変換（CAST のみ。暗黙変換では行わない）。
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

    /// CAST 用の明示変換。
    /// 暗黙変換 (`coerce`) より広く、TEXT から数値・BOOLEAN への変換も行う。
    let cast (target: DataType) (v: SqlValue) =
        if isNull v then
            ret SqlValue.Null
        else
            match v with
            | SqlValue.Text s -> castText target v s
            | _ -> coerce target v

/// 復号済みの行。
/// `SqlValue.Unloaded` を含まないことが構築時に保証される。
/// <remarks>
/// ケースは非公開で、構築は `LoadedRow.create` だけ。
/// 結果の境界はこの型を経由するので、復号していない行が公開 API へ漏れる経路は型で塞がれている。
/// `toArray` の配列は内部で共有する（書き換えないこと）。
/// </remarks>
[<Struct>]
type LoadedRow =
    private
    | LoadedRow of SqlValue array

    /// 列数。
    member this.Length =
        match this with
        | LoadedRow row -> row.Length

    /// 列の値。
    member this.Item
        with get index =
            match this with
            | LoadedRow row -> row.[index]

[<RequireQualifiedAccess>]
module LoadedRow =
    /// 復号済みであることを検査して行を作る。
    /// `SqlValue.Unloaded` が混ざっていれば `InternalError`。
    let internal create = SqlValue.ensureLoaded >> Result.map LoadedRow

    /// 内部配列を取り出す（コピーしない）。
    let toArray (LoadedRow row) = row
