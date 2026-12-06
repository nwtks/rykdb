namespace RykDb.Core

/// 意味の違う数値を取り違えないための単位。
/// 紛れやすい同型の組の片側だけに付ける
/// （`manifestNo` はMANIFEST番号、`txnId` はtransaction番号）。
[<Measure>]
type manifestNo

type internal ManifestNumber = int64<manifestNo>

[<Measure>]
type txnId

/// transactionの識別子。
/// 単位 `txnId` を持つ。
type internal TxnId = uint64<txnId>

/// SSTable / WALのファイル番号。
/// `ManifestNumber` とは意味が違うが、単位を持たない `int64` のまま名前を付ける。
type internal FileNumber = int64

/// 書き込みの論理時計。
/// commit時にtransaction managerが採番する。
/// `TxnId` とは違うが、単位を持たない `uint64` のまま名前を付ける。
type internal SeqNo = uint64

/// 実行時の値。
/// NULLは他のすべての型と区別できる特別なケースとして持つ。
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
    /// 結果の境界では `LoadedRow` が混入を拒否する（公開APIへは出さない）。
    | Unloaded

/// SQL値の表示・永続化で共有する書式。
module internal SqlValueFormat =
    /// DATEの表示形式（InvariantCulture）。
    [<Literal>]
    let DateOnlyFormat = "yyyy-MM-dd"

    /// TIMESTAMPの再パース可能な表示形式（InvariantCulture）。
    [<Literal>]
    let TimestampRoundTripFormat = "yyyy-MM-ddTHH:mm:ss.fffffffZ"

    /// TIMESTAMPの表示用形式（InvariantCulture）。
    [<Literal>]
    let TimestampDisplayFormat = "yyyy-MM-ddTHH:mm:ss.fffZ"

    /// 復号していない列の表示。
    [<Literal>]
    let UnloadedDisplay = "<unloaded>"

/// ファイル名の共通書式。
module internal FileNames =
    /// ファイル番号を6桁でゼロ埋めする。
    let inline numbered (fileNumber: FileNumber) = sprintf "%06d" fileNumber

[<RequireQualifiedAccess>]
module SqlLiteral =
    /// 実数をSQLリテラル向けの文字列にする（特殊値は名前で表す）。
    let private formatReal (f: double) =
        if System.Double.IsNaN f then
            "NaN"
        elif System.Double.IsPositiveInfinity f then
            "Infinity"
        elif System.Double.IsNegativeInfinity f then
            "-Infinity"
        else
            f.ToString("R", System.Globalization.CultureInfo.InvariantCulture)

    /// バイト列をX'..' 形式のリテラルにする。
    let private formatBlob (b: byte[]) =
        let sb = System.Text.StringBuilder "X'"

        for x in b do
            sb.Append(x.ToString("X2", System.Globalization.CultureInfo.InvariantCulture))
            |> ignore

        sb.Append('\'').ToString()

    /// SQLリテラルとしての表示。
    let toSqlLiteral =
        function
        | SqlValue.Null -> "NULL"
        | SqlValue.Bool b -> if b then "TRUE" else "FALSE"
        | SqlValue.Int i -> i.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Real f -> formatReal f
        | SqlValue.Text s -> "'" + s.Replace("'", "''") + "'"
        | SqlValue.Blob b -> formatBlob b
        | SqlValue.Date d ->
            d.ToString(SqlValueFormat.DateOnlyFormat, System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Timestamp t ->
            t.UtcDateTime.ToString(
                SqlValueFormat.TimestampRoundTripFormat,
                System.Globalization.CultureInfo.InvariantCulture
            )
        | SqlValue.Decimal d -> d.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Uuid g -> g.ToString("D", System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Unloaded -> SqlValueFormat.UnloadedDisplay

    /// 再パースしてもREALのままになる文字列にする。
    /// `1` のような整数表記はIntLitとして読まれ、除算などの型が変わるため、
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
    /// `toSqlLiteral` と違い、REALの型と日時・UUIDの型を保つ。
    let toPersistentLiteral =
        function
        | SqlValue.Null -> "NULL"
        | SqlValue.Bool b -> if b then "TRUE" else "FALSE"
        | SqlValue.Int i -> i.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Real f -> formatRealPersistable f
        | SqlValue.Text s -> "'" + s.Replace("'", "''") + "'"
        | SqlValue.Blob b -> formatBlob b
        | SqlValue.Date d ->
            sprintf
                "CAST('%s' AS DATE)"
                (d.ToString(SqlValueFormat.DateOnlyFormat, System.Globalization.CultureInfo.InvariantCulture))
        | SqlValue.Timestamp t ->
            sprintf
                "CAST('%s' AS TIMESTAMP)"
                (t.UtcDateTime.ToString(
                    SqlValueFormat.TimestampRoundTripFormat,
                    System.Globalization.CultureInfo.InvariantCulture
                ))
        | SqlValue.Decimal d ->
            sprintf "CAST('%s' AS DECIMAL)" (d.ToString System.Globalization.CultureInfo.InvariantCulture)
        | SqlValue.Uuid g ->
            sprintf "CAST('%s' AS UUID)" (g.ToString("D", System.Globalization.CultureInfo.InvariantCulture))
        | SqlValue.Unloaded -> SqlValueFormat.UnloadedDisplay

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

    /// 指定オフセットの1バイトを符号なしで読む。
    let private readLE32At (data: byte array) (offset: int) (i: int) = uint32 data.[offset + i]

    /// 生のバイト列の固定オフセットから、リトルエンディアン32bitを読む。
    let readLE32 (data: byte array) (offset: int) =
        readLE32At data offset 0
        ||| (readLE32At data offset 1 <<< 8)
        ||| (readLE32At data offset 2 <<< 16)
        ||| (readLE32At data offset 3 <<< 24)

/// エントリの並び順（キー昇順・同一キーはSeqNo降順）の唯一の定義。
/// memtableの `Entry` とSSTableの `SstEntry` は必ずこれを経由する。
module internal KeyOrder =
    /// キー昇順、同一キーならSeqNo降順で比較する。
    let compare (keyA: byte array) (seqA: SeqNo) (keyB: byte array) (seqB: SeqNo) =
        match Bytes.compare keyA keyB with
        | 0 -> compare seqB seqA
        | c -> c

/// SQLの識別子比較。
/// テーブル名・列名・索引名・別名は大文字小文字を区別しない。
/// スキーマ・カタログ・実行層で同じ規則を使うため、ここに1つだけ置く。
module internal SqlName =
    /// 識別子を大文字小文字を無視して比較する。
    let inline equal (a: string) (b: string) =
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

/// SQLの3値論理。
/// 比較結果はTRUE / FALSEだけでなくUNKNOWNを持つ。
[<RequireQualifiedAccess>]
type internal TruthValue =
    | True
    | False
    | Unknown

module internal TruthValue =
    /// SQLの3値論理のAND。
    /// FALSEが一つでもあればFALSE、それ以外はUNKNOWNを返す。
    let and2 (a: TruthValue) (b: TruthValue) =
        if a = TruthValue.False || b = TruthValue.False then
            TruthValue.False
        elif a = TruthValue.Unknown || b = TruthValue.Unknown then
            TruthValue.Unknown
        else
            TruthValue.True

    /// SQLの3値論理のOR。
    /// TRUEが一つでもあればTRUE。
    let or2 (a: TruthValue) (b: TruthValue) =
        if a = TruthValue.True || b = TruthValue.True then
            TruthValue.True
        elif a = TruthValue.Unknown || b = TruthValue.Unknown then
            TruthValue.Unknown
        else
            TruthValue.False

/// サポートするSQLの型。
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
    /// SQLの照合順序における型の順位。
    /// 異なる型を並べ替えるときの決定的なタイブレークに使う。
    /// 数値3種は互いに数値比較されるので、ここでは型タグの符号で決めてよい。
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

    /// カタログへ保存する型タグ。
    /// SQL照合順の `rank` とは独立に固定する（既存のカタログとの互換性を保つ）。
    [<Literal>]
    let private TagNull = 0uy

    [<Literal>]
    let private TagBoolean = 1uy

    [<Literal>]
    let private TagInteger = 2uy

    [<Literal>]
    let private TagReal = 3uy

    [<Literal>]
    let private TagDecimal = 4uy

    [<Literal>]
    let private TagDate = 5uy

    [<Literal>]
    let private TagTimestamp = 6uy

    [<Literal>]
    let private TagText = 7uy

    [<Literal>]
    let private TagBlob = 8uy

    [<Literal>]
    let private TagUuid = 9uy

    /// 型を1バイトのタグにする（カタログの永続化に使う）。
    /// `rank` はSQL照合順のための値なので、永続形式はこの対応で固定する。
    let inline toTag (t: DataType) =
        match t with
        | DataType.Null -> TagNull
        | DataType.Boolean -> TagBoolean
        | DataType.Integer -> TagInteger
        | DataType.Real -> TagReal
        | DataType.Decimal -> TagDecimal
        | DataType.Date -> TagDate
        | DataType.Timestamp -> TagTimestamp
        | DataType.Text -> TagText
        | DataType.Blob -> TagBlob
        | DataType.Uuid -> TagUuid

    /// タグから型を復元する。
    /// 範囲外ならInternalError。
    let fromTag =
        function
        | TagNull -> ret DataType.Null
        | TagBoolean -> ret DataType.Boolean
        | TagInteger -> ret DataType.Integer
        | TagReal -> ret DataType.Real
        | TagDecimal -> ret DataType.Decimal
        | TagDate -> ret DataType.Date
        | TagTimestamp -> ret DataType.Timestamp
        | TagText -> ret DataType.Text
        | TagBlob -> ret DataType.Blob
        | TagUuid -> ret DataType.Uuid
        | other -> err (sprintf "カタログの型タグ%dは未知です" (int other) |> DbError.corruption)

    /// SQLの型名（DDLの読み書きに使う正準表記）。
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
    /// 行ごとの評価で新しいDUを確保しない。
    let TrueValue = SqlValue.Bool true

    /// 共有の `false`。
    let FalseValue = SqlValue.Bool false

    /// boolを共有済みのSqlValue.Boolへ変換する。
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
        | Error _ -> SqlValueFormat.UnloadedDisplay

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

    /// REALがdecimalへ安全に変換できる範囲かを返す。
    /// 変換自体が例外を送出し得るため、境界判定をここへ集約する。
    let private fitsDecimal (f: float) =
        not (System.Double.IsNaN f || System.Double.IsInfinity f)
        && System.Math.Abs f <= DecimalMaxAsFloat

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
    let asText =
        function
        | SqlValue.Text s -> Some s
        | _ -> None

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
    /// decimalで疳密に表せる範囲はdecimal、極小値と範囲外はfloatで比較する。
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
        | _, SqlValue.Real fb -> compareRealValue fb a |> DbResult.map negateInt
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

    /// 比較可能性の代表値表へ1値を足す。比較不能なら最初のエラーを返す。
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

    /// REALがdecimalで表せる範囲かを返す。
    let private isDecimalRepresentable =
        function
        | SqlValue.Real f -> fitsDecimal f
        | _ -> true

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
        if not (isDecimalRepresentable v) then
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
