// ===========================================================================
// AggExpr — 集約式の共通ヘルパー。
// 依存: DataType / EvalPrepare / Expr / ExprSteps / Schema / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal AggExpr =
    /// 識別子の正規化キー（大小文字を畳み、長さで区切る）。
    let private identKey (s: string) =
        string s.Length + ":" + s.ToUpperInvariant()

    /// 列参照の正規化キー。裸の名前も同じ形にして照合する。
    let private columnKey (qualifier: string option) (name: string) =
        "C" + identKey (defaultArg qualifier "") + identKey name

    /// 実数の正規化キー（-0.0を0に、特殊値は名前で表す）。
    let private canonicalReal (f: float) =
        if System.Double.IsNaN f then
            "NaN"
        elif System.Double.IsPositiveInfinity f then
            "Inf"
        elif System.Double.IsNegativeInfinity f then
            "-Inf"
        elif f = 0.0 then
            "0"
        else
            f.ToString("R", System.Globalization.CultureInfo.InvariantCulture)

    /// SQL値の正規化キー。型タグを必ず付け、表示が同じでも型が違う値を区別する。
    let private valueKey =
        function
        | SqlValue.Null -> "0"
        | SqlValue.Bool b -> if b then "1" else "2"
        | SqlValue.Int i -> "3" + string i
        | SqlValue.Real f -> "4" + canonicalReal f
        | SqlValue.Decimal d -> "5" + d.ToString System.Globalization.CultureInfo.InvariantCulture
        | SqlValue.Text s -> "6" + string s.Length + ":" + s
        | SqlValue.Blob b -> "7" + System.Convert.ToHexString b
        | SqlValue.Date d -> "8" + string d.DayNumber
        | SqlValue.Timestamp t -> "9" + string t.UtcDateTime.Ticks
        | SqlValue.Uuid g -> "A" + g.ToString "D"
        | SqlValue.Unloaded -> "B"

    /// 子の並びを区切り文字で連結し、最後の項目に閉じ文字を付ける手順。
    /// 空なら閉じ文字だけを出す。
    let private separatedSubs (separator: string) (closer: string) =
        let t = ExprSteps.Text
        let sub e cs = ExprSteps.Sub(e, cs)

        function
        | [] -> [ t closer ]
        | items ->
            let n = List.length items

            items
            |> List.mapi (fun i e -> sub e [ t (if i = n - 1 then closer else separator) ])

    /// 正規化キー用のDialect。
    /// 識別子は大小無視、リテラルは型タグ付きで表す。
    let private keyDialect: ExprSteps.Dialect =
        let t = ExprSteps.Text
        let sub e cs = ExprSteps.Sub(e, cs)
        let flag neg = if neg then "1" else "0"

        {
            Column = fun c -> [ t (columnKey c.Qualifier c.Name) ]
            Name = fun n -> [ t (columnKey None n) ]
            Star = [ t "S" ]
            QualifiedStar = fun q -> [ t ("Q" + identKey q) ]
            Unary = fun (op, x) -> [ t ("U" + op.Display + "("); sub x [ t ")" ] ]
            Binary = fun (op, a, b) -> [ t ("B" + op.Display + "("); sub a [ t "," ]; sub b [ t ")" ] ]
            IsNull = fun (neg, x) -> [ t ("I" + flag neg + "("); sub x [ t ")" ] ]
            IsTruth = fun (tv, neg, x) -> [ t ("T" + sprintf "%A" tv + flag neg + "("); sub x [ t ")" ] ]
            Between =
                fun (neg, x, a, b) -> [ t ("W" + flag neg + "("); sub x [ t "," ]; sub a [ t "," ]; sub b [ t ")" ] ]
            InList = fun (neg, x, xs) -> [ t ("N" + flag neg + "("); sub x [ t ";" ] ] @ separatedSubs "," ")" xs
            Like =
                fun (neg, x, p, esc) ->
                    let escSteps =
                        match esc with
                        | Some escExpr -> [ sub escExpr [ t ")" ] ]
                        | None -> [ t "-)" ]

                    [ t ("K" + flag neg + "("); sub x [ t "," ]; sub p [ t "," ] ] @ escSteps
            Case =
                fun (branches, elseE) ->
                    let branchSteps =
                        branches
                        |> List.mapi (fun i (w, v) -> (if i > 0 then [ t ";" ] else []) @ [ sub w [ t ":" ]; sub v [] ])
                        |> List.concat

                    let elseSteps =
                        match elseE with
                        | Some elseExpr -> [ sub elseExpr [] ]
                        | None -> [ t "-" ]

                    [ t "E(" ] @ branchSteps @ [ t ")|" ] @ elseSteps
            FuncCall = fun (n, args) -> [ t ("F" + identKey n + "(") ] @ separatedSubs "," ")" args
            Cast = fun (dt, x) -> [ t ("D" + DataType.toSqlName dt + "("); sub x [ t ")" ] ]
            Default = [ t "X" ]
            AggCall =
                fun (f, distinct, arg) ->
                    [ t ("A" + f.Name + (if distinct then "D" else "N") + "("); sub arg [ t ")" ] ]
            InSet = fun (neg, id, x) -> [ t ("P" + flag neg + identKey id + "("); sub x [ t ")" ] ]
            Opaque = fun e -> [ t ("Z" + sprintf "%A" e) ]
        }

    /// 式の正規化キー。
    /// 表示文字列は大小文字を区別し、リテラルの表示が衝突する（`1` と `1e0`）ため、意味キーには使わない。
    /// 識別子は大小無視、リテラルは型タグ付きで表す。
    let private exprKey (e: Expr) =
        let sb = System.Text.StringBuilder()

        ExprSteps.writeWith
            (fun s -> sb.Append s |> ignore)
            (fun v -> "L" + valueKey v)
            (fun v -> "V" + valueKey v)
            keyDialect
            e

        sb.ToString()

    /// 集約呼び出しの識別キー。
    let private aggKey (f: AggFunc) (distinct: bool) (arg: Expr) =
        Expr.AggCall(f, distinct, arg) |> exprKey

    /// 集約呼び出しの表示文字列（`COUNT(*)` / `SUM(DISTINCT x)`）。
    /// `Expr.Name "COUNT(*)"` のような既存の互換経路だけに使う。
    let private aggDisplayKey (f: AggFunc) (distinct: bool) (arg: Expr) =
        if distinct then
            sprintf "%s(DISTINCT %s)" f.Name (Expr.toDisplayString arg)
        else
            sprintf "%s(%s)" f.Name (Expr.toDisplayString arg)

    /// 集約後の行のスロット番号表。
    /// GROUP BY式が先頭に、集約呼び出しがその後に並ぶ（`OpsAggregate.aggregate` の出力順）。
    /// 行に依存しないので1クエリにつき1回だけ作る。
    /// 表示キーの表は `Expr.Name` の互換経路だけに使う（列やリテラルの照合には使わない）。
    let private aggOffsets (groupBy: Expr list) (aggs: (AggFunc * bool * bool * Expr) list) =
        let groupSlots = groupBy |> List.mapi (fun i e -> exprKey e, i) |> Map.ofList

        let aggSlots =
            aggs
            |> List.mapi (fun i (f, _, distinct, arg) -> aggKey f distinct arg, List.length groupBy + i)
            |> Map.ofList

        let groupDisplays =
            groupBy |> List.mapi (fun i e -> Expr.toDisplayString e, i) |> Map.ofList

        let aggDisplays =
            aggs
            |> List.mapi (fun i (f, _, distinct, arg) -> aggDisplayKey f distinct arg, List.length groupBy + i)
            |> Map.ofList

        let offsets = aggSlots |> Map.fold (fun acc k v -> Map.add k v acc) groupSlots

        let displayOffsets =
            aggDisplays |> Map.fold (fun acc k v -> Map.add k v acc) groupDisplays

        offsets, displayOffsets

    /// 葉（列・リテラル・集約呼び出し）は既存の置換で扱える。
    /// それ以外のGROUP BY式（`age + 1` など）だけ、木全体の表示文字列で照合する。
    let private isLeafExpr =
        function
        | Expr.Literal _
        | Expr.Value _
        | Expr.Column _
        | Expr.Name _
        | Expr.Star
        | Expr.QualifiedStar _
        | Expr.AggCall _ -> true
        | _ -> false

    /// 木全体を置き換える必要があるGROUP BY式のキー -> スロット。
    /// 空なら `substituteAggSlots` は木全体のキーを作らない
    /// （深いHAVING式でO(深さ²)にならないようにするため）。
    let private wholeGroupOffsets =
        List.mapi (fun i e -> e, i)
        >> List.filter (fun (e, _) -> not (isLeafExpr e))
        >> List.map (fun (e, i) -> exprKey e, i)
        >> Map.ofList

    /// 集約後の行のスロットを指す予約名。
    /// ソースに書けない制御文字から始め、ユーザーの識別子と衝突しないようにする。
    let private slotName (i: int) = "\u0001" + string i

    /// スロット参照だけを列に持つスキーマ（列位置 = スロット番号）。
    /// 置換後に残った列参照はここで解決できず、構築時の `checkPrepared` がNameErrorにする。
    let private slotSchema (width: int) =
        { Schema.Empty with
            Columns =
                Array.init width (fun i ->
                    {
                        Name = slotName i
                        Qualifier = None
                        DataType = None
                    })
        }

    /// 正規化キーから集約後行のスロット参照を作る。
    let private aggSlotOf (offsets: Map<string, int>) (key: string) =
        match offsets |> Map.tryFind key with
        | Some i when i >= 0 -> Some(Expr.Column { Qualifier = None; Name = slotName i })
        | _ -> None

    /// 木全体を照合するGROUP BY式のスロット参照を作る。
    let private aggWholeSlotOf (offsets: Map<string, int>) (wholeOffsets: Map<string, int>) (e: Expr) =
        if Map.isEmpty wholeOffsets || isLeafExpr e then
            None
        else
            aggSlotOf offsets (exprKey e)

    /// 集約後の式の葉をスロット参照へ置き換える。
    let private aggRewriteLeaf
        (offsets: Map<string, int>)
        (displayOffsets: Map<string, int>)
        (wholeOffsets: Map<string, int>)
        (e: Expr)
        =
        match aggWholeSlotOf offsets wholeOffsets e with
        | Some l -> l
        | None ->
            match e with
            | Expr.AggCall(f, distinct, arg) ->
                match aggSlotOf offsets (aggKey f distinct arg) with
                | Some l -> l
                | None -> Expr.Literal Literal.Null
            | Expr.Literal l -> Expr.Literal l
            | Expr.Column _ as orig ->
                match aggSlotOf offsets (exprKey orig) with
                | Some l -> l
                | None -> orig
            | Expr.Name n as orig ->
                match aggSlotOf offsets (exprKey orig) with
                | Some l -> l
                | None ->
                    // `HAVING "COUNT(*)"` のような既存の名前経路だけ表示キーで照合する。
                    match aggSlotOf displayOffsets n with
                    | Some l -> l
                    | None -> orig
            | other -> other

    /// 集約後の式を、グループ値・集約値のスロット参照へ置き換える（計画時に1回）。
    /// 置換の構造は行の値に依存しないので、行ごとに組み直す必要はない。
    let private substituteAggSlots
        (offsets: Map<string, int>)
        (displayOffsets: Map<string, int>)
        (wholeOffsets: Map<string, int>)
        =
        aggRewriteLeaf offsets displayOffsets wholeOffsets |> Expr.rewrite

    /// 集約後の行を読む式の一覧を、スロット参照の式と評価準備へ変換する。
    /// 幅は集約後の行幅（GROUP BY数 + 集約数）。
    /// 解決できない参照が残っていれば、行を1つも評価する前にNameErrorを返す。
    let prepareAggExprs (groupBy: Expr list) (aggs: (AggFunc * bool * bool * Expr) list) (exprs: Expr list) =
        let offsets, displayOffsets = aggOffsets groupBy aggs
        let wholeOffsets = wholeGroupOffsets groupBy
        let width = groupBy.Length + aggs.Length

        let substituted =
            all (List.map (substituteAggSlots offsets displayOffsets wholeOffsets) exprs)

        match substituted with
        | Error e -> err e
        | Ok slotExprs ->
            let resolve = EvalPrepare.prepare (slotSchema width) slotExprs

            match EvalPrepare.checkPrepared resolve with
            | Error e -> err e
            | Ok() -> ret (resolve, slotExprs)

    /// 集約の引数が `*` かどうか。
    let private aggIsStarArg =
        function
        | Expr.Star -> true
        | _ -> false

    /// 式中の集約呼び出しを畳み込んで集める。
    let private aggCollectAggs =
        Expr.fold (fun a node ->
            match node with
            | Expr.AggCall(f, distinct, x) -> (f, aggIsStarArg x, distinct, x) :: a
            | _ -> a)

    /// 式中に現れる集約呼び出しの一覧（実行順に揃える）。
    let aggCalls = List.fold aggCollectAggs [] >> List.rev
