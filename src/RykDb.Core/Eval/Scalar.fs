// ===========================================================================
// Scalar — スカラー関数・LIKE・型変換の評価。
// 依存: DbError / SqlLiteral / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal Scalar =
    /// LIKEのトークン。
    /// リテラルはUTF-16のcode unitではなくUnicodeコードポイントで持つ
    /// （`_` の1文字と同じ単位に揃える）。
    type internal LikeToken =
        | LiteralCodePoint of int
        | AnyOne
        | AnyMany

    /// コンパイル済みのLIKEパターン。
    /// リテラルは計画時に `EvalPrepare.prepare` が1回だけコンパイルし、
    /// 行ごとの再コンパイルをしない（列パターンだけは評価のたびにコンパイルする）。
    type internal LikePattern = { Tokens: LikeToken array }

    /// ESCAPEなしを表すコードポイント。
    [<Literal>]
    let NoEscape = -1

    /// 位置iのUnicodeコードポイントと、そのUTF-16幅（1または2）。
    /// 対になっていないサロゲートは1コード単位として返す（範囲外アクセスを避ける）。
    let private codePointAt (text: System.ReadOnlySpan<char>) (i: int) =
        let c = text.[i]

        if
            System.Char.IsHighSurrogate c
            && i + 1 < text.Length
            && System.Char.IsLowSurrogate text.[i + 1]
        then
            struct (System.Char.ConvertToUtf32(c, text.[i + 1]), 2)
        else
            struct (int c, 1)

    /// パターンのspanを作る。
    let private patternSpanOf (pattern: string) = System.MemoryExtensions.AsSpan pattern

    /// エスケープされた次の文字をトークンと消費幅にする。
    let private escapedTokenOf (pattern: string) (i: int) (w: int) : Result<LikeToken * int, DbError> =
        if i + w >= pattern.Length then
            DbError.typeError "LIKEのESCAPEの後に文字がありません" |> err
        else
            let struct (nextCp, nextW) = codePointAt (patternSpanOf pattern) (i + w)
            ret (LiteralCodePoint nextCp, w + nextW)

    /// ワイルドカード文字ならトークンを返す。
    let private wildcardTokenOf =
        function
        | '%' -> Some AnyMany
        | '_' -> Some AnyOne
        | _ -> None

    /// ESCAPEの解釈ループ（末尾再帰）。
    [<TailCall>]
    let rec private compileTokensLoop (i: int) (acc: LikeToken list) (escape: int option) (pattern: string) =
        if i >= pattern.Length then
            ret
                {
                    Tokens = List.rev acc |> List.toArray
                }
        else
            let struct (cp, w) = codePointAt (patternSpanOf pattern) i

            match escape with
            | Some e when cp = e ->
                match escapedTokenOf pattern i w with
                | Ok(token, advance) -> compileTokensLoop (i + advance) (token :: acc) escape pattern
                | Error e' -> err e'
            | _ ->
                match wildcardTokenOf pattern.[i] with
                | Some token -> compileTokensLoop (i + 1) (token :: acc) escape pattern
                | None -> compileTokensLoop (i + w) (LiteralCodePoint cp :: acc) escape pattern

    /// ESCAPEを解釈してパターンをトークン列にする。
    /// ESCAPEの後に文字が無ければTypeError。
    /// ESCAPE文字とエスケープした文字は1コードポイントとして扱う。
    let compileTokens = compileTokensLoop 0 []

    /// テキストを1コードポイント進める（`%` のバックトラック用）。
    let private advanceCodePoint (text: System.ReadOnlySpan<char>) (i: int) =
        let struct (_, w) = codePointAt text i
        i + w

    /// 末尾の連続する `%` を読み飛ばす。
    [<TailCall>]
    let rec private skipTrailingStars (tokens: LikeToken array) (i: int) =
        if i < tokens.Length && tokens.[i] = AnyMany then
            skipTrailingStars tokens (i + 1)
        else
            i

    /// 末尾の`%`をすべて読み飛ばせば照合成功か。
    let private trailingStarsMatch (tokens: LikeToken array) (pi: int) =
        skipTrailingStars tokens pi >= tokens.Length

    /// `%`の位置が最後のトークンか。
    let private isLastStar (m: int) (star: int) = star = m - 1

    /// `%`がバックトラックできるか。
    let private canBacktrack (star: int) (starTi: int) (n: int) = star >= 0 && starTi < n

    /// リテラルが現在位置のコードポイントと一致するか。
    let private literalMatches (cp: int) (text: System.ReadOnlySpan<char>) (ti: int) =
        let struct (c, _) = codePointAt text ti
        c = cp

    /// トークン列によるワイルドカード照合。
    /// 最後の `%` だけを覚えて戻る貪欲法（指数的なバックトラックをしない）。
    /// `%` の位置はint（-1 = なし）で持つ。optionは行ごとに割り当てるため使わない。
    /// spanはローカル関数に捕捉できないため、ループはモジュールスコープに置く。
    /// テキストの位置はUTF-16のcode unit添字だが、進める単位はコードポイント。
    [<TailCall>]
    let rec private goLike
        (ti: int)
        (pi: int)
        (star: int)
        (starTi: int)
        (tokens: LikeToken array)
        (text: System.ReadOnlySpan<char>)
        =
        let n = text.Length
        let m = tokens.Length

        if ti >= n then
            trailingStarsMatch tokens pi
        elif pi >= m then
            if isLastStar m star then
                true
            elif canBacktrack star starTi n then
                let next = advanceCodePoint text starTi
                goLike next (star + 1) star next tokens text
            else
                false
        else
            match tokens.[pi] with
            | AnyMany -> goLike ti (pi + 1) pi ti tokens text
            | AnyOne -> goLike (advanceCodePoint text ti) (pi + 1) star starTi tokens text
            | LiteralCodePoint cp ->
                let struct (_, w) = codePointAt text ti

                if literalMatches cp text ti then
                    goLike (ti + w) (pi + 1) star starTi tokens text
                elif canBacktrack star starTi n then
                    let next = advanceCodePoint text starTi
                    goLike next (star + 1) star next tokens text
                else
                    false

    /// コンパイル済みトークン列で照合する（`EvalPrepare.prepare` がコンパイルした結果を使う）。
    let matchLikeTokens (tokens: LikePattern) (text: System.ReadOnlySpan<char>) = goLike 0 0 -1 0 tokens.Tokens text

    /// サロゲートペアなら2、それ以外なら1。
    let private surrogatePairWidthAt (s: string) (i: int) =
        if
            System.Char.IsHighSurrogate s.[i]
            && i + 1 < s.Length
            && System.Char.IsLowSurrogate s.[i + 1]
        then
            2
        else
            1

    /// ESCAPE句の文字列を1コードポイントとして取り出す。
    /// コードポイントが1個でなければTypeError。
    let escapeCodePoint (s: string) =
        if s.Length = 1 then
            ret (int s.[0])
        elif s.Length = 2 && surrogatePairWidthAt s 0 = 2 then
            ret (System.Char.ConvertToUtf32(s, 0))
        else
            DbError.typeError "LIKEのESCAPEは1文字で指定してください" |> err

    /// 文字列のコードポイント数を先頭から数える再帰ループ。
    [<TailCall>]
    let rec private charLengthLoop (i: int) (n: int) (s: string) =
        if i >= s.Length then
            n
        else
            charLengthLoop (i + surrogatePairWidthAt s i) (n + 1) s

    /// Unicodeのコードポイント数を数える。
    /// `string.Length` はUTF-16のcode unit数なので、
    /// サロゲートペア（BMP外の文字）を1文字として数える。
    let private charLength = charLengthLoop 0 0

    /// 最初のNULLでない引数を探す。
    [<TailCall>]
    let rec private coalesceFunc (args: SqlValue array) (i: int) =
        if i >= args.Length then ret SqlValue.Null
        elif SqlValue.isNull args.[i] then coalesceFunc args (i + 1)
        else ret args.[i]

    /// 引数個数を検証する。
    let private arity (upper: string) (args: SqlValue array) (n: int) =
        if args.Length = n then
            OkUnit
        else
            sprintf "%s関数は%d個の引数が必要ですが、%d個渡されました" upper n args.Length |> DbError.name |> err

    /// 引数を文字列として扱う（NULL以外は表示形式に変換する）。
    let private asStr (v: SqlValue) =
        match SqlValueCompare.asText v with
        | Some t -> t
        | None -> SqlValue.toDisplayString v

    /// 1引数を検証して文字列関数を適用する。
    let private unaryStringFunc (upper: string) (args: SqlValue array) (f: string -> SqlValue) =
        arity upper args 1
        >>= fun () ->
            if SqlValue.isNull args.[0] then
                ret SqlValue.Null
            else
                ret (f (asStr args.[0]))

    /// UPPERを適用する。
    let private upperFunc (upper: string) (args: SqlValue array) =
        unaryStringFunc upper args (fun t -> SqlValue.Text(t.ToUpperInvariant()))

    /// LOWERを適用する。
    let private lowerFunc (upper: string) (args: SqlValue array) =
        unaryStringFunc upper args (fun t -> SqlValue.Text(t.ToLowerInvariant()))

    /// LENGTHを適用する。
    let private lengthFunc (upper: string) (args: SqlValue array) =
        unaryStringFunc upper args (fun t -> SqlValue.Int(int64 (charLength t)))

    /// TRIMを適用する。
    let private trimFunc (upper: string) (args: SqlValue array) =
        unaryStringFunc upper args (fun t -> SqlValue.Text(t.Trim()))

    /// ABSを適用する。
    let private absFunc (upper: string) (args: SqlValue array) =
        arity upper args 1
        >>= fun () ->
            if SqlValue.isNull args.[0] then
                ret SqlValue.Null
            else
                match args.[0] with
                | SqlValue.Int i when i = System.Int64.MinValue -> DbError.constraintViolation "ABSの結果が範囲を超えました" |> err
                | SqlValue.Int i -> ret (SqlValue.Int(abs i))
                | SqlValue.Real f -> ret (SqlValue.vReal (abs f))
                | SqlValue.Decimal d -> ret (SqlValue.Decimal(abs d))
                | other ->
                    sprintf "ABSは数値を受け付けますが%sです" (SqlLiteral.toSqlLiteral other)
                    |> DbError.typeError
                    |> err

    /// ROUNDを適用する。
    let private roundFunc (upper: string) (args: SqlValue array) =
        arity upper args 1
        >>= fun () ->
            match args.[0] with
            | SqlValue.Int i -> ret (SqlValue.Int i)
            | SqlValue.Real f -> ret (System.Math.Round(f, System.MidpointRounding.AwayFromZero) |> SqlValue.vReal)
            | SqlValue.Decimal d -> ret (SqlValue.Decimal(System.Math.Round(d, System.MidpointRounding.AwayFromZero)))
            | SqlValue.Null -> ret SqlValue.Null
            | other ->
                sprintf "ROUNDは数値を受け付けますが%sです" (SqlLiteral.toSqlLiteral other)
                |> DbError.typeError
                |> err

    /// 未知の関数名のエラー。
    let private unknownFunc (name: string) =
        sprintf "未知のスカラー関数 '%s' です" name |> DbError.name |> err

    /// スカラー関数。
    /// 未知の関数はエラー。
    let applyFunc (name: string) (args: SqlValue array) =
        let upper = name.ToUpperInvariant()

        match upper with
        | "COALESCE" -> coalesceFunc args 0
        | "UPPER" -> upperFunc upper args
        | "LOWER" -> lowerFunc upper args
        | "LENGTH" -> lengthFunc upper args
        | "TRIM" -> trimFunc upper args
        | "ABS" -> absFunc upper args
        | "ROUND" -> roundFunc upper args
        | _ -> unknownFunc name
