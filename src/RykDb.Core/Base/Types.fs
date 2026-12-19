// ===========================================================================
// Types — 意味の異なる数値型の単位・共通型。
// 依存: DbError / SqlValue
// ===========================================================================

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

/// transactionの分離レベル。
[<RequireQualifiedAccess>]
type IsolationLevel =
    /// Snapshot Isolation（既定）。write skewを許す。
    | Snapshot
    /// 読み取り依存をcommit時に検証する直列化可能。
    | Serializable

/// commitの永続化モード。
[<RequireQualifiedAccess>]
type DurabilityMode =
    /// コミットごとにWALをfsyncする（既定）。
    | Full
    /// コミットごとのfsyncはせず、Closeで同期する。
    /// クラッシュで直近のcommitを失い得る。
    | Normal
    /// fsyncしない（テスト用）。クラッシュで任意のcommitを失い得る。
    | Off

/// SSTableのデータブロック圧縮方式。
[<RequireQualifiedAccess>]
type BlockCompression =
    /// 圧縮しない（囲みヘッダーだけ付ける）。
    | None
    /// Deflate（BCL）。
    | Deflate
    /// Brotli（BCL）。
    | Brotli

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
            if seen |> List.exists (equal name) then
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
