// ===========================================================================
// Eval.fsのテスト: 式評価（算術・NULL・3値論理・LIKE・スカラー関数）
// ===========================================================================

module RykDb.EvalTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private row2 (a: int64) (b: int64) = [| SqlValue.Int a; SqlValue.Int b |]

let private col (name: string) =
    Expr.Column { Qualifier = None; Name = name }

let private ev (row: Row) (e: Expr) = Eval.eval schema2 row e

let private evI (row: Row) (e: Expr) =
    match ok (ev row e) with
    | SqlValue.Int i -> i
    | v -> failwithf "INTEGER 以外が返りました: %A" v

[<Fact>]
let ``Eval.eval: LIKEの % と _`` () =
    let schema = outSchema [ outCol "s" None (Some DataType.Text) ]

    let test (pattern: string) (text: string) =
        let e = Expr.Like(col "s", Expr.Literal(Literal.String pattern), false, None)

        match ok (Eval.eval schema [| SqlValue.Text text |] e) with
        | SqlValue.Bool b -> b
        | v -> failwithf "BOOLEAN 以外: %A" v

    Assert.True(test "ab%" "abcdef")
    // "%cd" は「cdで終わる」必要があり、"abcdef" は "def" で終わるので不一致。
    Assert.False(test "%cd" "abcdef")
    Assert.True(test "%cd" "abcd")
    Assert.True(test "a_c" "abc")
    Assert.False(test "a_c" "abbc")
    Assert.True(test "%" "anything")
    // `%` の後に何もない（0文字一致）も許す
    Assert.True(test "abc%" "abc")
    // パターンを使い切ってもテキストが残るとき、以前の `%` の位置を進めて再照合する
    // （末尾がリテラルでも `%` が残りを飲み込める）。
    Assert.True(test "%_" "ab")
    Assert.True(test "a%_" "abc")
    Assert.True(test "%a" "baa")
    Assert.True(test "%ab" "xabab")
    Assert.True(test "a%b" "axxb")
    // 進めても一致しないものはFALSEのまま
    Assert.False(test "%ab" "xabz")
    Assert.False(test "a%_" "a")

[<Fact>]
let ``Eval.eval: スカラー関数`` () =
    let schema = outSchema [ outCol "s" None (Some DataType.Text) ]

    let call (name: string) (args: Expr list) =
        ok (Eval.eval schema [| SqlValue.Text "  AbC  " |] (Expr.FuncCall(name, args)))

    match call "UPPER" [ col "s" ] with
    | SqlValue.Text t -> Assert.Equal("  ABC  ", t)
    | v -> failActual "UPPER が文字列ではありません" v

    match call "TRIM" [ col "s" ] with
    | SqlValue.Text t -> Assert.Equal("AbC", t)
    | v -> failActual "TRIM が文字列ではありません" v

    // テキスト以外は表示文字列に落として渡す
    Assert.Equal(SqlValue.Text "5", call "UPPER" [ Expr.Literal(Literal.Int 5L) ])

    // 引数個数の不一致は名前エラー
    expectErrorKind ErrorKind.NameError "引数が足りない" (Eval.eval schema [||] (Expr.FuncCall("UPPER", [])))
    // 未知の関数はエラー
    expectError "未知の関数が OK になっています" (Eval.eval schema [||] (Expr.FuncCall("NOPE", [])))

[<Fact>]
let ``Eval.eval: スカラー関数のLOWER / LENGTH / COALESCE`` () =
    let schema = outSchema [ outCol "s" None (Some DataType.Text) ]

    let call (name: string) (args: Expr list) =
        ok (Eval.eval schema [| SqlValue.Text "  AbC  " |] (Expr.FuncCall(name, args)))

    match call "LOWER" [ col "s" ] with
    | SqlValue.Text t -> Assert.Equal("  abc  ", t)
    | v -> failActual "LOWER が文字列ではありません" v

    match call "LENGTH" [ col "s" ] with
    | SqlValue.Int n -> Assert.Equal(7L, n)
    | v -> failActual "LENGTH が整数ではありません" v

    // サロゲートペアは1文字として数える（UTF-16のcode unitでは4）
    match call "LENGTH" [ Expr.Literal(Literal.String "a\U0001F600b") ] with
    | SqlValue.Int n -> Assert.Equal(3L, n)
    | v -> failActual "LENGTH が整数ではありません" v

    // NULLはNULLのまま伝播する
    Assert.Equal(SqlValue.Null, call "LENGTH" [ Expr.Literal Literal.Null ])

    // COALESCEは最初の非NULLを返し、全部NULLならNULL
    Assert.Equal(SqlValue.Int 5L, call "COALESCE" [ Expr.Literal Literal.Null; Expr.Literal(Literal.Int 5L) ])
    Assert.Equal(SqlValue.Int 7L, call "COALESCE" [ Expr.Literal(Literal.Int 7L); Expr.Literal(Literal.Int 5L) ])
    Assert.Equal(SqlValue.Null, call "COALESCE" [ Expr.Literal Literal.Null; Expr.Literal Literal.Null ])
    Assert.Equal(SqlValue.Null, call "COALESCE" [])

[<Fact>]
let ``Eval.eval: スカラー関数のABS / ROUND`` () =
    let schema = outSchema [ outCol "s" None (Some DataType.Text) ]

    let call (name: string) (args: Expr list) =
        Eval.eval schema [||] (Expr.FuncCall(name, args))

    Assert.Equal(SqlValue.Int 3L, ok (call "ABS" [ Expr.Literal(Literal.Int -3L) ]))
    Assert.Equal(SqlValue.Real 2.5, ok (call "ABS" [ Expr.Literal(Literal.Real -2.5) ]))
    Assert.Equal(SqlValue.Decimal 1.5M, ok (call "ABS" [ Expr.Literal(Literal.Decimal -1.5M) ]))
    Assert.Equal(SqlValue.Null, ok (call "ABS" [ Expr.Literal Literal.Null ]))
    expectErrorKind ErrorKind.TypeError "ABS は数値以外を受け付けない" (call "ABS" [ Expr.Literal(Literal.String "x") ])

    // ROUNDは0.5を遠い方へ丸める（AwayFromZero）
    Assert.Equal(SqlValue.Real 3.0, ok (call "ROUND" [ Expr.Literal(Literal.Real 2.5) ]))
    Assert.Equal(SqlValue.Real 2.0, ok (call "ROUND" [ Expr.Literal(Literal.Real 2.4) ]))
    Assert.Equal(SqlValue.Int 7L, ok (call "ROUND" [ Expr.Literal(Literal.Int 7L) ]))
    Assert.Equal(SqlValue.Null, ok (call "ROUND" [ Expr.Literal Literal.Null ]))
    expectErrorKind ErrorKind.TypeError "ROUND は数値以外を受け付けない" (call "ROUND" [ Expr.Literal(Literal.String "x") ])

[<Fact>]
let ``Eval.eval: 算術はSQLの昇格規則に従う`` () =
    // int + int = int
    Assert.Equal<int64>(7L, evI (row2 3L 4L) (Expr.Binary(BinaryOp.Add, col "a", col "b")))
    // int / intは整数除算（SQLのINTEGERと同じ）
    Assert.Equal<int64>(3L, evI (row2 7L 2L) (Expr.Binary(BinaryOp.Div, col "a", col "b")))

    // 0での除算はエラー
    match ev (row2 1L 0L) (Expr.Binary(BinaryOp.Div, col "a", col "b")) with
    | Error _ -> ()
    | Ok v -> failActual "0 除算が OK になっています" v

[<Fact>]
let ``Eval.eval: NULLが算術に絡むとNULL`` () =
    let r = [| SqlValue.Int 1L; SqlValue.Null |]
    Assert.True(SqlValue.isNull (ok (ev r (Expr.Binary(BinaryOp.Add, col "a", col "b")))))

[<Fact>]
let ``Eval.eval: NULLの比較はNULL（UNKNOWN）であってFALSEではない`` () =
    let r = [| SqlValue.Null; SqlValue.Int 1L |]
    // `NULL = 1` はNULL
    Assert.True(SqlValue.isNull (ok (ev r (Expr.Binary(BinaryOp.Eq, col "a", col "b")))))
    // `NULL <> 1` 도 NULL（FALSEではない）
    Assert.True(SqlValue.isNull (ok (ev r (Expr.Binary(BinaryOp.Ne, col "a", col "b")))))

    // `NULL IS NULL` はTRUE
    match ok (ev r (Expr.IsNull(col "a", false))) with
    | SqlValue.Bool b -> Assert.True b
    | v -> failActual "IS NULL が TRUE になりません" v

[<Fact>]
let ``Eval.eval: 3値論理のAND / OR / NOT`` () =
    // FALSE AND UNKNOWN = FALSE
    let r1 = [| SqlValue.Bool false; SqlValue.Null |]

    match ok (ev r1 (Expr.Binary(BinaryOp.And, col "a", col "b"))) with
    | SqlValue.Bool b -> Assert.False b
    | v -> failActual "FALSE AND NULL が FALSE になりません" v

    // TRUE OR UNKNOWN = TRUE
    let r2 = [| SqlValue.Bool true; SqlValue.Null |]

    match ok (ev r2 (Expr.Binary(BinaryOp.Or, col "a", col "b"))) with
    | SqlValue.Bool b -> Assert.True b
    | v -> failActual "TRUE OR NULL が TRUE になりません" v

    // NOT UNKNOWN = UNKNOWN
    let r3 = [| SqlValue.Null; SqlValue.Int 0L |]
    Assert.True(SqlValue.isNull (ok (ev r3 (Expr.Unary(UnaryOp.Not, col "a")))))

[<Fact>]
let ``Eval.eval: AND / ORは右辺のFALSE / TRUEも3値論理どおり`` () =
    // TRUE AND FALSE = FALSE（boolOf由来の表だと右辺のFALSEがUNKNOWNに化けてNULLになっていた）
    let r1 = [| SqlValue.Bool true; SqlValue.Bool false |]

    match ok (ev r1 (Expr.Binary(BinaryOp.And, col "a", col "b"))) with
    | SqlValue.Bool b -> Assert.False b
    | v -> failActual "TRUE AND FALSE が FALSE になりません" v

    // FALSE OR TRUE = TRUE（右辺のTRUEがUNKNOWNに化けてNULLになっていた）
    let r2 = [| SqlValue.Bool false; SqlValue.Bool true |]

    match ok (ev r2 (Expr.Binary(BinaryOp.Or, col "a", col "b"))) with
    | SqlValue.Bool b -> Assert.True b
    | v -> failActual "FALSE OR TRUE が TRUE になりません" v

    // NULL OR TRUE = TRUE（片方がNULLでもTRUEはTRUEのまま）
    let r3 = [| SqlValue.Null; SqlValue.Bool true |]

    match ok (ev r3 (Expr.Binary(BinaryOp.Or, col "a", col "b"))) with
    | SqlValue.Bool b -> Assert.True b
    | v -> failActual "NULL OR TRUE が TRUE になりません" v

    // NULL AND FALSE = FALSE
    let r4 = [| SqlValue.Null; SqlValue.Bool false |]

    match ok (ev r4 (Expr.Binary(BinaryOp.And, col "a", col "b"))) with
    | SqlValue.Bool b -> Assert.False b
    | v -> failActual "NULL AND FALSE が FALSE になりません" v

[<Fact>]
let ``Eval.eval: 真偽の解釈はWHERE / NOT / CASE / IS UNKNOWNで一致する`` () =
    // 以前はWHERE 5 = 真（Int非0）とNOT 5 = 真（boolOfは非BOOLをfalse扱い）が
    // 同時に成り立っていた。WHERE / NOT / CASE WHEN / IS TRUE / IS UNKNOWNを
    // 同じ規則（BOOLはそのまま、INTEGERは0 = FALSE / 非0 = TRUE、他はUNKNOWN）に揃える。
    let r = row2 5L 0L

    let isTrue (field: string) =
        let resolver = EvalPrepare.prepare schema2 []
        let predicate = Expr.Column { Qualifier = None; Name = field }
        okV (Eval.matchesWithV resolver r predicate)

    Assert.True(isTrue "a", "WHERE 5 は TRUE")
    Assert.False(isTrue "b", "WHERE 0 は FALSE")

    // NOT 5 = FALSE、NOT 0 = TRUE
    match ok (ev r (Expr.Unary(UnaryOp.Not, col "a"))) with
    | SqlValue.Bool b -> Assert.False b
    | v -> failActual "NOT 5 が FALSE になりません" v

    match ok (ev r (Expr.Unary(UnaryOp.Not, col "b"))) with
    | SqlValue.Bool b -> Assert.True b
    | v -> failActual "NOT 0 が TRUE になりません" v

    // CASE WHEN 1 THEN 'a' ELSE 'b' END = 'a'（以前は 'b'）
    let caseExpr =
        Expr.Case(
            [ (Expr.Literal(Literal.Int 1L), Expr.Literal(Literal.String "a")) ],
            Some(Expr.Literal(Literal.String "b"))
        )

    match ok (ev r caseExpr) with
    | SqlValue.Text s -> Assert.Equal<string>("a", s)
    | v -> failActual "CASE WHEN 1 が真になりません" v

    // 1 IS UNKNOWN = FALSE、1 IS TRUE = TRUE（以前はUnknown扱いだった）
    match ok (ev r (Expr.IsTruth(Expr.Literal(Literal.Int 1L), TruthValue.Unknown, false))) with
    | SqlValue.Bool b -> Assert.False b
    | v -> failActual "1 IS UNKNOWN が FALSE になりません" v

    match ok (ev r (Expr.IsTruth(Expr.Literal(Literal.Int 1L), TruthValue.True, false))) with
    | SqlValue.Bool b -> Assert.True b
    | v -> failActual "1 IS TRUE が TRUE になりません" v

    // TEXTなどの非数値はUNKNOWNのまま: WHEREとNOTが同時に真にならない。
    let textRow = [| SqlValue.Text "x"; SqlValue.Null |]
    Assert.False(okV (Eval.matchesWithV (EvalPrepare.prepare schema2 []) textRow (col "a")))

    match ok (ev textRow (Expr.Unary(UnaryOp.Not, col "a"))) with
    | SqlValue.Null -> ()
    | v -> failActual "NOT 'x' が NULL になりません" v

[<Fact>]
let ``Eval.eval: BETWEENの範囲判定とNOT INの一致判定`` () =
    let r = [| SqlValue.Int 5L; SqlValue.Int 1L |]

    // 5 BETWEEN 1 AND 10 = TRUE
    match ok (ev r (Expr.Between(col "a", col "b", Expr.Literal(Literal.Int 10L), false))) with
    | SqlValue.Bool b -> Assert.True b
    | v -> failActual "BETWEEN が TRUE になりません" v

    // 5 NOT IN (1, 2) = TRUE
    let notIn =
        ok (ev r (Expr.InList(col "a", [ Expr.Literal(Literal.Int 1L); Expr.Literal(Literal.Int 2L) ], true)))

    match notIn with
    | SqlValue.Bool b -> Assert.True b
    | v -> failActual "NOT IN が TRUE になりません" v

[<Fact>]
let ``Eval.eval: 算術の型昇格はDECIMAL / REAL / 非数値も扱う`` () =
    let arith2 op (l: Literal) (r: Literal) =
        ok (ev [||] (Expr.Binary(op, Expr.Literal l, Expr.Literal r)))

    // DECIMALどうしはDECIMALのまま
    Assert.Equal(SqlValue.Decimal 4.0M, arith2 BinaryOp.Add (Literal.Decimal 1.5M) (Literal.Decimal 2.5M))
    // INTEGERとREALの混在はREAL
    Assert.Equal(SqlValue.Real 3.5, arith2 BinaryOp.Add (Literal.Real 1.5) (Literal.Int 2L))
    // 減算と剰余
    Assert.Equal(SqlValue.Int 2L, arith2 BinaryOp.Sub (Literal.Int 5L) (Literal.Int 3L))
    Assert.Equal(SqlValue.Int 1L, arith2 BinaryOp.Mod (Literal.Int 7L) (Literal.Int 3L))

    // 0での剰余も除算と同じエラー
    expectError
        "0 での剰余"
        (ev [||] (Expr.Binary(BinaryOp.Mod, Expr.Literal(Literal.Int 7L), Expr.Literal(Literal.Int 0L))))

    // 非数値が混ざるとNULL（エラーではない）
    Assert.True(SqlValue.isNull (arith2 BinaryOp.Add (Literal.String "x") (Literal.Int 1L)))

[<Fact>]
let ``Eval.eval: 数値演算は範囲外でDbErrorを返し、REALは精度を落とさない`` () =
    let arith2 op (l: Literal) (r: Literal) =
        ev [||] (Expr.Binary(op, Expr.Literal l, Expr.Literal r))

    // 整数のオーバーフローは例外ではなく制約違反
    expectErrorKind
        ErrorKind.ConstraintViolation
        "整数加算のオーバーフロー"
        (arith2 BinaryOp.Add (Literal.Int System.Int64.MaxValue) (Literal.Int 1L))

    expectErrorKind
        ErrorKind.ConstraintViolation
        "整数除算のオーバーフロー"
        (arith2 BinaryOp.Div (Literal.Int System.Int64.MinValue) (Literal.Int -1L))

    expectErrorKind
        ErrorKind.ConstraintViolation
        "DECIMAL 乗算のオーバーフロー"
        (arith2 BinaryOp.Mul (Literal.Decimal System.Decimal.MaxValue) (Literal.Decimal 2M))

    expectErrorKind
        ErrorKind.ConstraintViolation
        "整数乗算のオーバーフロー"
        (arith2 BinaryOp.Mul (Literal.Int System.Int64.MaxValue) (Literal.Int 2L))

    expectErrorKind
        ErrorKind.ConstraintViolation
        "整数減算のオーバーフロー"
        (arith2 BinaryOp.Sub (Literal.Int System.Int64.MinValue) (Literal.Int 1L))

    // `Int64.MinValue % -1` は0（.NETの `%` はOverflowExceptionを投げる）
    match ok (arith2 BinaryOp.Mod (Literal.Int System.Int64.MinValue) (Literal.Int -1L)) with
    | SqlValue.Int r -> Assert.Equal<int64>(0L, r)
    | v -> failActual "INTEGER ではありません" v

    // 乗算の桁あふれ判定は |b| < 1を誤検出しない（MaxValue * 0.5は範囲内）
    match ok (arith2 BinaryOp.Mul (Literal.Decimal System.Decimal.MaxValue) (Literal.Decimal 0.5M)) with
    | SqlValue.Decimal r -> Assert.True(r > 3.9e28M && r < 4.0e28M, sprintf "想定外の DECIMAL: %M" r)
    | v -> failActual "DECIMAL ではありません" v

    // 逆に |b| < 1の除算は桁あふれし得る
    expectErrorKind
        ErrorKind.ConstraintViolation
        "DECIMAL 除算のオーバーフロー"
        (arith2 BinaryOp.Div (Literal.Decimal System.Decimal.MinValue) (Literal.Decimal 0.5M))

    // REALはdecimalを経由せずfloatで計算する
    let assertReal (expected: float) (r: Result<SqlValue, DbError>) =
        match ok r with
        | SqlValue.Real actual ->
            Assert.True(
                abs (actual - expected) <= abs expected * 1e-12,
                sprintf "REAL が想定外: expected=%g actual=%g" expected actual
            )
        | v -> failActual "REAL ではありません" v

    assertReal 2e30 (arith2 BinaryOp.Add (Literal.Real 1e30) (Literal.Real 1e30))
    assertReal 1e60 (arith2 BinaryOp.Mul (Literal.Real 1e30) (Literal.Real 1e30))
    assertReal 1e-30 (arith2 BinaryOp.Mul (Literal.Real 1e-30) (Literal.Real 1.0))
    assertReal 1e30 (arith2 BinaryOp.Add (Literal.Real 1e30) (Literal.Int 1L))

[<Fact>]
let ``Eval.eval: ABSと単項マイナスはInt64.MinValueでDbError`` () =
    let minInt = Expr.Literal(Literal.Int System.Int64.MinValue)
    expectErrorKind ErrorKind.ConstraintViolation "ABS(Int64.MinValue)" (ev [||] (Expr.FuncCall("ABS", [ minInt ])))
    expectErrorKind ErrorKind.ConstraintViolation "単項マイナス Int64.MinValue" (ev [||] (Expr.Unary(UnaryOp.Neg, minInt)))

[<Fact>]
let ``Eval.eval: 比較演算子は値としても動く`` () =
    let r = row2 1L 2L
    Assert.Equal(SqlValue.Bool true, ok (ev r (Expr.Binary(BinaryOp.Ne, col "a", col "b"))))
    Assert.Equal(SqlValue.Bool true, ok (ev r (Expr.Binary(BinaryOp.Lt, col "a", col "b"))))
    Assert.Equal(SqlValue.Bool true, ok (ev r (Expr.Binary(BinaryOp.Le, col "a", col "b"))))
    Assert.Equal(SqlValue.Bool false, ok (ev (row2 2L 1L) (Expr.Binary(BinaryOp.Le, col "a", col "b"))))
    Assert.Equal(SqlValue.Bool true, ok (ev (row2 2L 1L) (Expr.Binary(BinaryOp.Ge, col "a", col "b"))))
    Assert.Equal(SqlValue.Bool false, ok (ev r (Expr.Binary(BinaryOp.Gt, col "a", col "b"))))

[<Fact>]
let ``Eval.eval: 単項演算子の + と - は型ごとに動く`` () =
    let un op (l: Literal) = Expr.Unary(op, Expr.Literal l)

    // 単項 + は値をそのまま返す
    Assert.Equal(SqlValue.Int 5L, ok (ev [||] (un UnaryOp.Pos (Literal.Int 5L))))
    // 単項 - は型ごとに符号を反転する
    Assert.Equal(SqlValue.Int -5L, ok (ev [||] (un UnaryOp.Neg (Literal.Int 5L))))
    Assert.Equal(SqlValue.Real -2.5, ok (ev [||] (un UnaryOp.Neg (Literal.Real 2.5))))
    Assert.Equal(SqlValue.Decimal -1.5M, ok (ev [||] (un UnaryOp.Neg (Literal.Decimal 1.5M))))
    // NULLはNULLのまま
    Assert.True(SqlValue.isNull (ok (ev [||] (un UnaryOp.Neg Literal.Null))))
    // 数値以外への - は型エラー
    expectErrorKind ErrorKind.TypeError "- は数値以外を受け付けない" (ev [||] (un UnaryOp.Neg (Literal.String "x")))
    // NOTはWHEREと同じ規則（INTEGERは0 = FALSE / 非0 = TRUE、それ以外の非BOOLはUNKNOWN = NULL）
    Assert.Equal(SqlValue.Bool false, ok (ev [||] (un UnaryOp.Not (Literal.Int 5L))))
    Assert.Equal(SqlValue.Bool true, ok (ev [||] (un UnaryOp.Not (Literal.Int 0L))))
    Assert.True(SqlValue.isNull (ok (ev [||] (un UnaryOp.Not (Literal.String "x")))))

[<Fact>]
let ``Eval.eval: 連結 || と二項LIKE`` () =
    let bin op (l: Literal) (r: Literal) =
        Expr.Binary(op, Expr.Literal l, Expr.Literal r)

    // 非文字列は表示文字列にして連結する
    Assert.Equal(SqlValue.Text "a1", ok (ev [||] (bin BinaryOp.Concat (Literal.String "a") (Literal.Int 1L))))
    // NULLが絡むとNULL
    Assert.True(SqlValue.isNull (ok (ev [||] (bin BinaryOp.Concat Literal.Null (Literal.String "a")))))
    // 二項LIKE（Expr.Likeと同じ意味）
    Assert.Equal(SqlValue.Bool true, ok (ev [||] (bin BinaryOp.Like (Literal.String "abcdef") (Literal.String "a%"))))
    Assert.Equal(SqlValue.Bool false, ok (ev [||] (bin BinaryOp.Like (Literal.String "abcdef") (Literal.String "b%"))))
    Assert.True(SqlValue.isNull (ok (ev [||] (bin BinaryOp.Like Literal.Null (Literal.String "%")))))
    // Expr.LikeでもNULLが絡むとNULL
    Assert.True(
        SqlValue.isNull (
            ok (ev [||] (Expr.Like(Expr.Literal Literal.Null, Expr.Literal(Literal.String "%"), false, None)))
        )
    )

[<Fact>]
let ``Eval.eval: BETWEENのFALSE / UNKNOWN / 型エラー`` () =
    let between (x: Literal) (lo: Literal) (hi: Literal) =
        Expr.Between(Expr.Literal x, Expr.Literal lo, Expr.Literal hi, false)

    // 範囲外はFALSE
    Assert.Equal(SqlValue.Bool false, ok (ev [||] (between (Literal.Int 5L) (Literal.Int 6L) (Literal.Int 10L))))
    // NULLはUNKNOWN（NULLのまま）
    Assert.True(SqlValue.isNull (ok (ev [||] (between Literal.Null (Literal.Int 1L) (Literal.Int 10L)))))
    // 比較できない型は下限側でも上限側でもエラー
    expectErrorKind
        ErrorKind.TypeError
        "BETWEEN の下限が比較不能"
        (ev [||] (between (Literal.String "a") (Literal.Int 1L) (Literal.Int 10L)))

    expectErrorKind
        ErrorKind.TypeError
        "BETWEEN の上限が比較不能"
        (ev [||] (between (Literal.Int 5L) (Literal.Int 1L) (Literal.String "z")))

[<Fact>]
let ``Eval.eval: INの空リスト・型エラー・一致での打ち切り`` () =
    let inList (x: Literal) (cands: Literal list) neg =
        Expr.InList(Expr.Literal x, cands |> List.map Expr.Literal, neg)

    // 空リストはFALSE（否定ならTRUE）
    Assert.Equal(SqlValue.Bool false, ok (ev [||] (inList (Literal.Int 5L) [] false)))
    Assert.Equal(SqlValue.Bool true, ok (ev [||] (inList (Literal.Int 5L) [] true)))
    // 一致した時点でTRUE（残りは見ない）
    Assert.Equal(
        SqlValue.Bool true,
        ok (ev [||] (inList (Literal.Int 5L) [ Literal.Int 1L; Literal.Int 5L; Literal.Int 9L ] false))
    )
    // 比較できない型の候補はエラー
    expectErrorKind
        ErrorKind.TypeError
        "IN は比較不能な型でエラー"
        (ev [||] (inList (Literal.Int 5L) [ Literal.String "a" ] false))

[<Fact>]
let ``Eval.eval: CASEの空枝とELSE無しはNULL`` () =
    // 枝が無ければELSEを評価する
    Assert.Equal(SqlValue.Int 42L, ok (ev [||] (Expr.Case([], Some(Expr.Literal(Literal.Int 42L))))))
    Assert.True(SqlValue.isNull (ok (ev [||] (Expr.Case([], None)))))
    // どのWHENにも当たらずELSEも無ければNULL
    let noMatch =
        Expr.Case([ (Expr.Literal(Literal.Bool false), Expr.Literal(Literal.Int 1L)) ], None)

    Assert.True(SqlValue.isNull (ok (ev [||] noMatch)))

[<Fact>]
let ``Eval.eval: 評価できない式はエラー`` () =
    expectErrorKind ErrorKind.SyntaxError "WHERE に * は置けない" (ev [||] Expr.Star)
    expectErrorKind ErrorKind.NameError "t.* はここでは使えない" (ev [||] (Expr.QualifiedStar "t"))

    expectErrorKind
        ErrorKind.NameError
        "集約は式評価器では評価できない"
        (ev [||] (Expr.AggCall(AggFunc.Count, false, Expr.Literal(Literal.Int 1L))))

[<Fact>]
let ``Eval.eval: 未解決の列と行より長い列参照はエラー`` () =
    // スキーマに無い列は解決できない
    expectErrorKind ErrorKind.NameError "未解決の列参照" (ev (row2 1L 2L) (col "nope"))
    // 行がスキーマより短い場合は範囲外エラー（Column経由 / Name経由）
    expectErrorKind ErrorKind.InternalError "列参照が行より長い" (Eval.eval schema2 [| SqlValue.Int 1L |] (col "b"))
    expectErrorKind ErrorKind.InternalError "裸の名前が行より長い" (Eval.eval schema2 [| SqlValue.Int 1L |] (Expr.Name "b"))

[<Fact>]
let ``Eval.eval: ANDの3値論理とINTEGERの0/非0判定`` () =
    // TRUE AND NULL = UNKNOWN（NULLのまま）
    let r1 = [| SqlValue.Bool true; SqlValue.Null |]
    Assert.True(SqlValue.isNull (ok (ev r1 (Expr.Binary(BinaryOp.And, col "a", col "b")))))

    // INTEGERは0 = FALSE / 非0 = TRUE（WHERE 5がTRUEなのに1 AND 1がNULL、を解消）
    let r2 = [| SqlValue.Int 1L; SqlValue.Bool true |]
    Assert.Equal(SqlValue.Bool true, ok (ev r2 (Expr.Binary(BinaryOp.And, col "a", col "b"))))

    let r3 = [| SqlValue.Int 0L; SqlValue.Bool true |]
    Assert.Equal(SqlValue.Bool false, ok (ev r3 (Expr.Binary(BinaryOp.And, col "a", col "b"))))

[<Fact>]
let ``Eval.eval: IS TRUE / FALSE / UNKNOWN`` () =
    let schema = outSchema [ outCol "b" None (Some DataType.Boolean) ]
    let ev v e = Eval.eval schema [| v |] e

    Assert.Equal(SqlValue.Bool true, ok (ev (SqlValue.Bool true) (Expr.IsTruth(col "b", TruthValue.True, false))))
    Assert.Equal(SqlValue.Bool false, ok (ev (SqlValue.Bool false) (Expr.IsTruth(col "b", TruthValue.True, false))))
    Assert.Equal(SqlValue.Bool false, ok (ev SqlValue.Null (Expr.IsTruth(col "b", TruthValue.True, false))))
    Assert.Equal(SqlValue.Bool true, ok (ev SqlValue.Null (Expr.IsTruth(col "b", TruthValue.True, true))))
    Assert.Equal(SqlValue.Bool true, ok (ev (SqlValue.Bool false) (Expr.IsTruth(col "b", TruthValue.False, false))))
    Assert.Equal(SqlValue.Bool true, ok (ev SqlValue.Null (Expr.IsTruth(col "b", TruthValue.False, true))))
    Assert.Equal(SqlValue.Bool true, ok (ev SqlValue.Null (Expr.IsTruth(col "b", TruthValue.Unknown, false))))
    Assert.Equal(SqlValue.Bool false, ok (ev (SqlValue.Bool true) (Expr.IsTruth(col "b", TruthValue.Unknown, false))))
    Assert.Equal(SqlValue.Bool false, ok (ev SqlValue.Null (Expr.IsTruth(col "b", TruthValue.Unknown, true))))
    Assert.Equal(SqlValue.Bool true, ok (ev (SqlValue.Bool false) (Expr.IsTruth(col "b", TruthValue.Unknown, true))))

[<Fact>]
let ``Eval.eval: CASTはTEXTから数値・BOOLEANへ変換できる`` () =
    let ev e = Eval.eval Schema.Empty [||] e

    Assert.Equal(SqlValue.Int 42L, ok (ev (Expr.Cast(Expr.Literal(Literal.String "42"), DataType.Integer))))
    Assert.Equal(SqlValue.Real 1.5, ok (ev (Expr.Cast(Expr.Literal(Literal.String "1.5"), DataType.Real))))
    Assert.Equal(SqlValue.Bool true, ok (ev (Expr.Cast(Expr.Literal(Literal.String "true"), DataType.Boolean))))
    Assert.Equal(SqlValue.Text "42", ok (ev (Expr.Cast(Expr.Literal(Literal.Int 42L), DataType.Text))))

    expectErrorKind
        ErrorKind.TypeError
        "CAST の変換失敗"
        (ev (Expr.Cast(Expr.Literal(Literal.String "x"), DataType.Integer)))

    Assert.True(SqlValue.isNull (ok (ev (Expr.Cast(Expr.Literal Literal.Null, DataType.Integer)))))

[<Fact>]
let ``Eval.eval: DEFAULTはINSERT以外でエラー`` () =
    expectErrorKind ErrorKind.SyntaxError "DEFAULT 単体" (Eval.eval Schema.Empty [||] Expr.Default)

[<Fact>]
let ``Eval.matchesWithV: リテラル述語は1000回でも結果を確保しない`` () =
    let predicate = Expr.Literal(Literal.Bool true)
    let resolver = EvalPrepare.prepare schema2 [ predicate ]
    let row = row2 1L 2L
    Assert.True(okV (Eval.matchesWithV resolver row predicate))

    let before = System.GC.GetAllocatedBytesForCurrentThread()

    let rec loop i =
        if i >= 1000 then
            ()
        else
            Eval.matchesWithV resolver row predicate |> ignore
            loop (i + 1)

    loop 0
    let allocated = System.GC.GetAllocatedBytesForCurrentThread() - before
    Assert.True(allocated < 1_000L, sprintf "1000 回で %d バイト確保しました" allocated)

[<Fact>]
let ``Eval.eval: DECIMALの減算と符号違いのオーバーフローを扱う`` () =
    let arith2 op (l: Literal) (r: Literal) =
        ev [||] (Expr.Binary(op, Expr.Literal l, Expr.Literal r))

    Assert.Equal(SqlValue.Decimal 3.25M, ok (arith2 BinaryOp.Sub (Literal.Decimal 5.5M) (Literal.Decimal 2.25M)))

    expectErrorKind
        ErrorKind.ConstraintViolation
        "DECIMAL 加算のオーバーフロー"
        (arith2 BinaryOp.Add (Literal.Decimal System.Decimal.MaxValue) (Literal.Decimal 1M))

    expectErrorKind
        ErrorKind.ConstraintViolation
        "DECIMAL 減算（負側）のオーバーフロー"
        (arith2 BinaryOp.Sub (Literal.Decimal System.Decimal.MinValue) (Literal.Decimal 1M))

    expectErrorKind
        ErrorKind.ConstraintViolation
        "DECIMAL 減算（正側）のオーバーフロー"
        (arith2 BinaryOp.Sub (Literal.Decimal System.Decimal.MaxValue) (Literal.Decimal -1M))

    // 整数乗算の桁あふれ判定は負符号の組み合わせも検査する。
    expectErrorKind
        ErrorKind.ConstraintViolation
        "整数乗算（正×負）のオーバーフロー"
        (arith2 BinaryOp.Mul (Literal.Int System.Int64.MaxValue) (Literal.Int -2L))

    expectErrorKind
        ErrorKind.ConstraintViolation
        "整数乗算（負×正）のオーバーフロー"
        (arith2 BinaryOp.Mul (Literal.Int System.Int64.MinValue) (Literal.Int 2L))

    expectErrorKind
        ErrorKind.ConstraintViolation
        "整数乗算（負×負）のオーバーフロー"
        (arith2 BinaryOp.Mul (Literal.Int System.Int64.MinValue) (Literal.Int -1L))

    match ok (arith2 BinaryOp.Mul (Literal.Decimal -2M) (Literal.Decimal 3M)) with
    | SqlValue.Decimal r -> Assert.Equal(-6M, r)
    | v -> failActual "DECIMAL ではありません" v
