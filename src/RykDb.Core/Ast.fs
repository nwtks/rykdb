namespace RykDb.Core

/// リテラル。
[<RequireQualifiedAccess>]
type internal Literal =
    | Null
    | Bool of bool
    | Int of int64
    | Real of float
    | Decimal of decimal
    | String of string
    | Blob of byte[]

    member this.ToSqlValue =
        match this with
        | Null -> SqlValue.Null
        | Bool b -> SqlValue.ofBool b
        | Int i -> SqlValue.Int i
        | Real f -> SqlValue.vReal f
        | Decimal d -> SqlValue.Decimal d
        | String s -> SqlValue.Text s
        | Blob b -> SqlValue.Blob b

/// 列参照。
/// 修飾子の有無を区別したまま保持し、束縛時に解決する。
type internal ColumnRef =
    {
        Qualifier: string option
        Name: string
    }

    member this.Display =
        match this.Qualifier with
        | Some q -> sprintf "%s.%s" q this.Name
        | None -> this.Name

/// 集計関数。
[<RequireQualifiedAccess>]
type internal AggFunc =
    | Count
    | Sum
    | Avg
    | Min
    | Max

    member this.Name =
        match this with
        | Count -> "COUNT"
        | Sum -> "SUM"
        | Avg -> "AVG"
        | Min -> "MIN"
        | Max -> "MAX"

module internal AggFunc =
    /// 関数名（大文字小文字無視）から `AggFunc` を得る。
    /// 未知ならNone。
    let tryParse (name: string) =
        match name.ToUpperInvariant() with
        | "COUNT" -> Some AggFunc.Count
        | "SUM" -> Some AggFunc.Sum
        | "AVG" -> Some AggFunc.Avg
        | "MIN" -> Some AggFunc.Min
        | "MAX" -> Some AggFunc.Max
        | _ -> None

[<RequireQualifiedAccess>]
type internal UnaryOp =
    /// 算術否定
    | Neg
    /// 単項 +
    | Pos
    /// 論理否定
    | Not

    member this.Display =
        match this with
        | Neg -> "-"
        | Pos -> "+"
        | Not -> "NOT"

[<RequireQualifiedAccess>]
type internal BinaryOp =
    | Add
    | Sub
    | Mul
    | Div
    | Mod
    | Concat
    | Eq
    | Ne
    | Lt
    | Le
    | Gt
    | Ge
    | And
    | Or
    | Like

    member this.Display =
        match this with
        | Add -> "+"
        | Sub -> "-"
        | Mul -> "*"
        | Div -> "/"
        | Mod -> "%"
        | Concat -> "||"
        | Eq -> "="
        | Ne -> "<>"
        | Lt -> "<"
        | Le -> "<="
        | Gt -> ">"
        | Ge -> ">="
        | And -> "AND"
        | Or -> "OR"
        | Like -> "LIKE"

/// 比較演算子。
/// <remarks>
/// `BinaryOp` の比較6種だけを型として抜き出したもので、
/// 評価器（`Eval`）が3値論理へ変換するときの演算子表に使う。
/// 文字列タグ（"eq" / "lt" など）で渡すと誤ったタグでも型検査が通るため、
/// 演算子の分岐は必ずこの型で受け取る。
/// </remarks>
[<RequireQualifiedAccess>]
type internal CompareOp =
    | Eq
    | Ne
    | Lt
    | Le
    | Gt
    | Ge

[<RequireQualifiedAccess>]
type internal JoinKind =
    | Inner
    | Left
    /// `CROSS JOIN`。`INNER JOIN ... ON TRUE` と同じ（`ON` は書けない）。
    | Cross

type internal TableRef = { Name: string; Alias: string option }

[<RequireQualifiedAccess>]
type internal SortDirection =
    | Ascending
    | Descending

/// 相関サブクエリの実行時評価器。
/// 外側の行を受け取り、外側参照をその行の値で束縛して実行した結果を返す。
type internal CorrelatedSubquery =
    {
        /// 計画時のメタデータ（`ExecContext.CorrelatedPlans`）を引くための識別子。
        Id: string
        /// 外側の行（深さ1）を受け取ってサブクエリの結果を返す。
        Run: Row -> Result<SqlValue, DbError>
        /// 依存する外側スコープの深さ（1 = 直近の外側行、2 = その外側 …）。
        /// 式を含むクエリより外側への依存だけを、そのクエリの相関として数える。
        Depths: int list
    }

/// INの候補集合（サブクエリの結果）。
/// 計画時に構築し、外側の行ごとに問い合わせる。
/// 集合が大きいときは一時ファイルへ退避する実装が入るので、
/// 評価器は集合の実装を知らずに `Contains` だけを使う。
type internal Membership =
    {
        /// 集合の識別子。
        /// 式のキー（GROUP BY・集約スロットの照合）で集合の同一性を表す。
        /// 内容の異なる2つのINサブクエリが同じキーにならないよう、計画時に1つずつ振る。
        Id: string
        /// 値を含むか（SQLの3値論理。NULLを含む集合ではUNKNOWNがあり得る）。
        Contains: SqlValue -> DbResult<TruthValue>
        /// 集合のリソースを解放する（メモリなら何もしない）。多重呼び出しは安全。
        Release: unit -> unit
    }

/// 式。
/// 束縛後は列参照が解決済みになる。
[<RequireQualifiedAccess; NoComparison; NoEquality>]
type internal Expr =
    | Literal of Literal
    /// 修飾子付きの列参照
    | Column of ColumnRef
    /// 修飾子なしの裸の名前。
    /// スカラー関数の候補。
    | Name of string
    | Unary of UnaryOp * Expr
    | Binary of BinaryOp * Expr * Expr
    /// 否定ならisNegative = true
    | IsNull of Expr * bool
    /// `IS [NOT] TRUE` / `IS [NOT] FALSE` / `IS [NOT] UNKNOWN`。
    /// 第2引数は期待する真理値、第3引数は否定。
    | IsTruth of Expr * TruthValue * bool
    /// low / high。
    /// 否定ならisNegative = true
    | Between of Expr * Expr * Expr * bool
    /// 否定ならisNegative = true
    | InList of Expr * Expr list * bool
    /// 否定ならisNegative = true。
    /// 第4引数はESCAPE式。
    | Like of Expr * Expr * bool * Expr option
    /// (WHEN式, THEN式) の並び。
    /// ELSEがないならNone。
    | Case of (Expr * Expr) list * Expr option
    /// スカラー関数呼び出し
    | FuncCall of string * Expr list
    /// CAST(expr AS type)
    | Cast of Expr * DataType
    /// INSERT ... VALUESのDEFAULT
    | Default
    /// 集計呼び出し。
    /// COUNT(*) はEStarを持つ。
    | AggCall of AggFunc * bool * Expr
    | Star
    /// `t.*`
    | QualifiedStar of string
    /// 実行時の値（サブクエリの結果を式へ埋め込むときに使う）。
    /// リテラルと違いDATE / TIMESTAMP / UUIDも型を保ったまま持てる。
    | Value of SqlValue
    /// スカラーサブクエリ `(SELECT ...)`。
    /// 実行計画の段階で1つの値へ置き換わる。
    | Subquery of SelectStatement
    /// `EXISTS (SELECT ...)`。
    /// 実行計画の段階でTRUE / FALSEへ置き換わる。
    | Exists of SelectStatement
    /// `x [NOT] IN (SELECT ...)`。
    /// 実行計画の段階で `ValueSet` を参照する `InSet` へ置き換わる。
    | InSubquery of Expr * SelectStatement * bool
    /// `x [NOT] IN (集合)`。
    /// `IN (SELECT ...)` の結果を集合として保持する（要素リストへ展開しない）。
    | InSet of Expr * Membership * bool
    /// 相関サブクエリの実行時評価器。
    /// 計画時に外側参照を検出したときだけ現れる
    /// （外側参照のないサブクエリは計画時に値へ置換される）。
    | CorrelatedSubquery of CorrelatedSubquery

and internal JoinClause =
    {
        Kind: JoinKind
        Table: TableSource
        On: Expr
    }

and internal SortKey =
    {
        Expression: Expr
        Direction: SortDirection
    }

and internal SelectItem =
    {
        Expression: Expr
        Alias: string option
    }

/// `REFERENCES親 [(列 [, …])]` の参照先。
/// `ParentColumns` がNoneのときは親テーブルの主キー。
/// 参照先は `CREATE TABLE` の時点で親の主キーへ解決する。
and internal ForeignKeyRef =
    {
        ParentTable: string
        ParentColumns: string list option
    }

and internal ColumnConstraint =
    {
        NotNull: bool
        PrimaryKey: bool
        Unique: bool
        Default: Expr option
        /// 列レベルの `REFERENCES`（外部キー）。
        /// テーブル作成時にテーブルレベルの外部キーへ揃える（カタログには列制約として保存しない）。
        References: ForeignKeyRef option
    }

    static member Empty =
        {
            NotNull = false
            PrimaryKey = false
            Unique = false
            Default = None
            References = None
        }

and internal ColumnDefinition =
    {
        Name: string
        DataType: DataType
        /// 宣言された型引数（`DECIMAL(10, 2)` の10と2など）。
        /// RykDbは精度・位取りに使わないため、カタログには保存しない（再オープン後は空）。
        TypeArguments: (string * int) list
        Constraint: ColumnConstraint
    }

and [<RequireQualifiedAccess>] internal TableConstraint =
    | PrimaryKeyColumns of string list
    | UniqueColumns of string list
    /// `FOREIGN KEY (列 [, …]) REFERENCES親 [(列 [, …])]`
    | ForeignKey of columns: string list * reference: ForeignKeyRef

and internal CreateTable =
    {
        Name: string
        IfNotExists: bool
        Columns: ColumnDefinition list
        Constraints: TableConstraint list
    }

/// `INSERT` の入力。
and [<RequireQualifiedAccess>] internal InsertSource =
    /// `VALUES (...), (...)`。`[ [] ]` は `DEFAULT VALUES`（全列を既定値で埋める）。
    | Values of Expr list list
    /// `INSERT INTO t SELECT ...`。
    /// 選択結果の行を1行ずつ挿入する（実行時に計画・評価する）。
    | Select of SelectStatement

and internal InsertStatement =
    {
        Table: TableRef
        Columns: string list option
        Source: InsertSource
    }

and internal UpdateStatement =
    {
        Table: TableRef
        Assignments: (string * Expr) list
        Where: Expr option
    }

and internal DeleteStatement = { Table: TableRef; Where: Expr option }

/// 集合演算の種類。
/// `INTERSECT` は `UNION` / `EXCEPT` より強く結合し、
/// 同じ優先順位の演算は左から順に適用する。
and [<RequireQualifiedAccess>] internal SetOperationKind =
    /// `UNION ALL`（重複を除かずに連結する）。
    | UnionAll
    /// `UNION`（重複を除いて連結する）。
    | Union
    /// `INTERSECT`（両方に現れる行を返す）。
    | Intersect
    /// `EXCEPT`（左にだけ現れる行を返す）。
    | Except

    /// SQLの表記（`UNION ALL` など）。エラーメッセージに使う。
    member this.Name =
        match this with
        | UnionAll -> "UNION ALL"
        | Union -> "UNION"
        | Intersect -> "INTERSECT"
        | Except -> "EXCEPT"

/// 集合演算で連結する枝。
and internal SetOperation =
    {
        Kind: SetOperationKind
        Statement: SelectStatement
    }

and internal SelectStatement =
    {
        Distinct: bool
        Items: SelectItem list
        From: TableSource option
        Joins: JoinClause list
        Where: Expr option
        GroupBy: Expr list
        Having: Expr option
        OrderBy: SortKey list
        Limit: Expr option
        Offset: Expr option
        /// 集合演算で連結する後続のSELECT（空なら通常のSELECT）。
        SetOperations: SetOperation list
    }

/// FROM / JOINの入力。
/// `Derived` は `FROM (SELECT ...) AS x` の派生テーブル。
/// 計画時に内側のSELECTを論理木へ落とし、実行時に必要になったら1回だけ走らせる。
and [<RequireQualifiedAccess>] internal TableSource =
    /// 実テーブル（別名つき）。
    | Named of TableRef
    /// 派生テーブル。別名は必須（列修飾とJOINのスキーマ特定に使う）。
    | Derived of SelectStatement * alias: string

and internal CreateIndex =
    {
        Name: string
        Table: string
        Columns: string list
        Unique: bool
        IfNotExists: bool
    }

/// `ALTER TABLE` の操作。
/// 行の書き換えが必要なのは列の追加と削除だけ（列名は行の値に含まれない）。
and [<RequireQualifiedAccess>] internal AlterTableAction =
    /// `ADD [COLUMN] 列定義`。既存行はDEFAULT（無ければNULL）で埋める。
    | AddColumn of ColumnDefinition
    /// `DROP [COLUMN] 列名`。主キー列と索引の列は削除できない。
    | DropColumn of string
    /// `RENAME [COLUMN] 旧名TO新名`。カタログの名前だけを書き換える。
    | RenameColumn of string * string
    /// `ALTER [COLUMN] 列SET DEFAULT式`。カタログの既定値だけを書き換える。
    | SetDefault of column: string * value: Expr
    /// `ALTER [COLUMN] 列DROP DEFAULT`。
    | DropDefault of string
    /// `ALTER [COLUMN] 列SET NOT NULL`。既存行にNULLが無いことを検査する。
    | SetNotNull of string
    /// `ALTER [COLUMN] 列DROP NOT NULL`。主キー列には使えない。
    | DropNotNull of string
    /// `RENAME TO新名`。論理名だけを変え、物理keyspaceは変えない。
    | RenameTable of string

and internal AlterIndex = { Name: string; NewName: string }

and internal AlterTable =
    {
        Table: string
        Action: AlterTableAction
    }

and [<RequireQualifiedAccess; NoComparison; NoEquality>] internal Statement =
    | Select of SelectStatement
    /// `EXPLAIN SELECT ...`。実行はせず、論理計画（走査方法・結合アルゴリズム）を返す。
    | Explain of SelectStatement
    /// `EXPLAIN ANALYZE SELECT ...`。実行して走査・結合の実際の行数を推定に添える。
    | ExplainAnalyze of SelectStatement
    | Insert of InsertStatement
    | Update of UpdateStatement
    | Delete of DeleteStatement
    | CreateTable of CreateTable
    | DropTable of string * bool
    | CreateIndex of CreateIndex
    | DropIndex of string * bool
    | AlterIndex of AlterIndex
    /// `SHOW TABLES`。
    | ShowTables
    /// `SHOW INDEXES FROMテーブル`。
    | ShowIndexes of string
    /// `DESCRIBEテーブル`。
    | Describe of string
    /// `SHOW CREATE TABLEテーブル`。
    | ShowCreateTable of string
    | AlterTable of AlterTable
    | Analyze of string option * int option
    /// `BEGIN [TRANSACTION] [READ ONLY]`。
    /// 読み取り専用ならDMLとDDLを拒否し、DDLの可否判定（`TransactionExists`）でも数えない。
    | Begin of readOnly: bool
    | Commit
    | Rollback

/// 式を「手順の列」へ展開する共通の骨格。
/// 表示（Expr.toDisplayString）と正規化キー（AggExpr.exprKey）は同じ走査をする。
/// 違うのは各ノードが出す文字列だけなので、ここでExprの分岐を1つだけ持ち、
/// 文字列はDialectとリテラル書式関数へ分離する。
/// Subのcloserには呼び出し側のnextを含めない（writerが連結するため）。
module internal ExprSteps =
    /// 式1つ分の手順。
    /// Subのcloserを先に与えておくことで、式の出力が終わってから閉じ括弧などを出す順序を、
    /// 末尾再帰のまま表現できる。
    type internal Step =
        /// そのまま出力する文字列
        | Text of string
        /// Expr.Literalの値（表示とキーで書式が違う）
        | Literal of SqlValue
        /// Expr.Valueの値（表示とキーで書式が違う）
        | Value of SqlValue
        /// 式と、その後に続く手順
        | Sub of Expr * Step list

    /// ノードごとの文字列を与える。
    /// レコードなので、Exprにケースを追加したときはすべてのDialectを更新する必要がある。
    type internal Dialect =
        {
            Column: ColumnRef -> Step list
            Name: string -> Step list
            Star: Step list
            QualifiedStar: string -> Step list
            Unary: UnaryOp * Expr -> Step list
            Binary: BinaryOp * Expr * Expr -> Step list
            IsNull: bool * Expr -> Step list
            IsTruth: TruthValue * bool * Expr -> Step list
            Between: bool * Expr * Expr * Expr -> Step list
            InList: bool * Expr * Expr list -> Step list
            Like: bool * Expr * Expr * Expr option -> Step list
            Case: (Expr * Expr) list * Expr option -> Step list
            FuncCall: string * Expr list -> Step list
            Cast: DataType * Expr -> Step list
            Default: Step list
            AggCall: AggFunc * bool * Expr -> Step list
            InSet: bool * string * Expr -> Step list
            Opaque: Expr -> Step list
        }

    /// 式1つ分の手順を、後続の手順の前に展開する（自分では再帰しない）。
    let expand (d: Dialect) (next: Step list) (e: Expr) : Step list =
        match e with
        | Expr.Literal l -> Literal l.ToSqlValue :: next
        | Expr.Value v -> Value v :: next
        | Expr.Column c -> d.Column c @ next
        | Expr.Name n -> d.Name n @ next
        | Expr.Star -> d.Star @ next
        | Expr.QualifiedStar q -> d.QualifiedStar q @ next
        | Expr.Unary(op, x) -> d.Unary(op, x) @ next
        | Expr.Binary(op, a, b) -> d.Binary(op, a, b) @ next
        | Expr.IsNull(x, neg) -> d.IsNull(neg, x) @ next
        | Expr.IsTruth(x, expected, neg) -> d.IsTruth(expected, neg, x) @ next
        | Expr.Between(x, a, b, neg) -> d.Between(neg, x, a, b) @ next
        | Expr.InList(x, xs, neg) -> d.InList(neg, x, xs) @ next
        | Expr.Like(x, p, neg, esc) -> d.Like(neg, x, p, esc) @ next
        | Expr.Case(branches, elseE) -> d.Case(branches, elseE) @ next
        | Expr.FuncCall(n, args) -> d.FuncCall(n, args) @ next
        | Expr.Cast(x, dt) -> d.Cast(dt, x) @ next
        | Expr.Default -> d.Default @ next
        | Expr.AggCall(f, distinct, x) -> d.AggCall(f, distinct, x) @ next
        | Expr.InSet(x, set, neg) -> d.InSet(neg, set.Id, x) @ next
        | Expr.Subquery _
        | Expr.Exists _
        | Expr.InSubquery _
        | Expr.CorrelatedSubquery _ -> d.Opaque e @ next

    /// 手順を末尾再帰で書き出す（式の深さに依存せずスタックは一定）。
    [<TailCall>]
    let rec private writeLoop
        (put: string -> unit)
        (literalText: SqlValue -> string)
        (valueText: SqlValue -> string)
        (d: Dialect)
        =
        function
        | [] -> ()
        | Text s :: rest ->
            put s
            writeLoop put literalText valueText d rest
        | Literal v :: rest ->
            put (literalText v)
            writeLoop put literalText valueText d rest
        | Value v :: rest ->
            put (valueText v)
            writeLoop put literalText valueText d rest
        | Sub(e, closer) :: rest -> writeLoop put literalText valueText d (expand d (closer @ rest) e)

    /// 式を手順へ展開して書き出す。
    let writeWith
        (put: string -> unit)
        (literalText: SqlValue -> string)
        (valueText: SqlValue -> string)
        (d: Dialect)
        (e: Expr)
        =
        writeLoop put literalText valueText d [ Sub(e, []) ]

module internal Expr =
    /// 子のリストを左から順にstepへ渡して組み直す。
    [<TailCall>]
    let rec private mapChildrenListLoop (acc: Expr list) (step: 's -> Expr -> 's * Expr) (state: 's) =
        function
        | [] -> state, List.rev acc
        | x :: rest ->
            let state, x' = step state x
            mapChildrenListLoop (x' :: acc) step state rest

    /// 子のリストを空のアキュムレータから畳み込む。
    let private mapChildrenList (step: 's -> Expr -> 's * Expr) (state: 's) (items: Expr list) =
        mapChildrenListLoop [] step state items

    /// (WHEN, THEN) の対を左から順にstepへ渡して組み直す。
    [<TailCall>]
    let rec private mapChildrenPairsLoop (acc: (Expr * Expr) list) (step: 's -> Expr -> 's * Expr) (state: 's) =
        function
        | [] -> state, List.rev acc
        | (w, t) :: rest ->
            let state, w' = step state w
            let state, t' = step state t
            mapChildrenPairsLoop ((w', t') :: acc) step state rest

    /// 対のリストを空のアキュムレータから畳み込む。
    let private mapChildrenPairs (step: 's -> Expr -> 's * Expr) (state: 's) (items: (Expr * Expr) list) =
        mapChildrenPairsLoop [] step state items

    /// 子を左から右へ1つずつ `step` に渡し、組み直した子で親を作る。
    /// 状態を引き回すので、子の列挙（`children`）と子の差し替え（`plugChildren`）の両方をこの1箇所から導出できる。
    /// ノードを追加したときに直すのはこのmatchだけ。
    let private mapChildrenState (step: 's -> Expr -> 's * Expr) (state: 's) =
        function
        | Expr.Literal _
        | Expr.Column _
        | Expr.Name _
        | Expr.Star
        | Expr.QualifiedStar _
        | Expr.Value _
        | Expr.Subquery _
        | Expr.Exists _
        | Expr.CorrelatedSubquery _
        | Expr.Default as e -> state, e
        | Expr.Unary(op, x) ->
            let state, x' = step state x
            state, Expr.Unary(op, x')
        | Expr.Binary(op, a, b) ->
            let state, a' = step state a
            let state, b' = step state b
            state, Expr.Binary(op, a', b')
        | Expr.IsNull(x, neg) ->
            let state, x' = step state x
            state, Expr.IsNull(x', neg)
        | Expr.IsTruth(x, expected, neg) ->
            let state, x' = step state x
            state, Expr.IsTruth(x', expected, neg)
        | Expr.Between(x, lo, hi, neg) ->
            let state, x' = step state x
            let state, lo' = step state lo
            let state, hi' = step state hi
            state, Expr.Between(x', lo', hi', neg)
        | Expr.InList(x, xs, neg) ->
            let state, x' = step state x
            let state, xs' = mapChildrenList step state xs
            state, Expr.InList(x', xs', neg)
        | Expr.InSubquery(x, sel, neg) ->
            let state, x' = step state x
            state, Expr.InSubquery(x', sel, neg)
        | Expr.InSet(x, set, neg) ->
            let state, x' = step state x
            state, Expr.InSet(x', set, neg)
        | Expr.Like(x, p, neg, esc) ->
            let state, x' = step state x
            let state, p' = step state p

            match esc with
            | None -> state, Expr.Like(x', p', neg, None)
            | Some esc ->
                let state, esc' = step state esc
                state, Expr.Like(x', p', neg, Some esc')
        | Expr.Case(branches, elseE) ->
            let state, branches' = mapChildrenPairs step state branches

            match elseE with
            | None -> state, Expr.Case(branches', None)
            | Some elseExpr ->
                let state, else' = step state elseExpr
                state, Expr.Case(branches', Some else')
        | Expr.FuncCall(n, args) ->
            let state, args' = mapChildrenList step state args
            state, Expr.FuncCall(n, args')
        | Expr.Cast(x, dt) ->
            let state, x' = step state x
            state, Expr.Cast(x', dt)
        | Expr.AggCall(f, star, x) ->
            let state, x' = step state x
            state, Expr.AggCall(f, star, x')

    /// 直接の子式をリストで返す（走査順は左から右）。
    /// 再帰は呼び出し側が行う。
    let children (e: Expr) =
        mapChildrenState (fun acc x -> x :: acc, x) [] e |> fst |> List.rev

    /// 残りの子を順に差し替える `mapChildrenState` のstep。
    let private plugChildrenStep (remaining: 'a list, complete: bool) (original: 'a) =
        match remaining with
        | kid :: tail -> (tail, complete), kid
        | [] -> ([], false), original

    /// `children` の逆変換。子の列を親ノードへ戻して式を組み直す。
    /// 自分では再帰しない（再帰は `rewriteWithC` / `rewrite` が行う）。
    /// <remarks>
    /// 子の個数が `children` と食い違うと `InternalError` で返す
    /// （arityがずれるとここが最初に落ちる。`AstTests` が全ノード種で検査する）。
    /// </remarks>
    let internal plugChildren (kids: Expr list) (e: Expr) =
        let (leftover, complete), parent = mapChildrenState plugChildrenStep (kids, true) e

        if complete && List.isEmpty leftover then
            ret parent
        else
            sprintf "plugChildren: 子の個数が合いません（%d個 / 期待%d個）" (List.length kids) (List.length (children e))
            |> DbError.internalError
            |> err

    /// 書き換え待ちの親ノード。
    /// 子を1つずつ加工してから `plugChildren` で組み立てる。
    /// <remarks>
    /// 継続はラムダではなく値として持つ（`Eval.Kont` / `ExecFrame` と同じ方針）。
    /// `Parent` は子が加工される前の式、`Done` は加工済みの子（`children` の逆順）。
    /// `Rest` が尽きたら `Done` を `plugChildren` に渡して親を組み直す。
    /// </remarks>
    type private RewriteFrame =
        {
            /// 組み立ての雛形（子はまだ加工前）
            Parent: Expr
            /// 加工済みの子（`children` の逆順）
            Done: Expr list
            /// まだ加工していない子（先頭が次の訪問先）
            Rest: Expr list
        }

    /// 書き換え機の状態。
    /// 式を1つ降りるか（`Visit`）、加工済みの式が上がってきたか（`Arrive`）。
    type private RewriteStep =
        | Visit of Expr
        | Arrive of Expr

    /// 書き換え機のループ。
    let rec private rewriteLoop
        (rewriteLeaf: Expr -> (Expr -> Result<'r, DbError>) -> Result<'r, DbError>)
        (k: Expr -> Result<'r, DbError>)
        (frames: RewriteFrame list)
        =
        function
        | Visit x ->
            rewriteLeaf x (fun x2 ->
                match children x2 with
                | [] -> rewriteLoop rewriteLeaf k frames (Arrive x2)
                | c :: rest -> rewriteLoop rewriteLeaf k ({ Parent = x2; Done = []; Rest = rest } :: frames) (Visit c))
        | Arrive v ->
            match frames with
            | [] -> k v
            | frame :: more ->
                match frame.Rest with
                | c :: rest ->
                    let next =
                        { frame with
                            Done = v :: frame.Done
                            Rest = rest
                        }

                    rewriteLoop rewriteLeaf k (next :: more) (Visit c)
                | [] ->
                    match plugChildren (v :: frame.Done |> List.rev) frame.Parent with
                    | Ok parent -> rewriteLoop rewriteLeaf k more (Arrive parent)
                    | Error e -> err e

    /// 葉の書き換え関数で式を組み直す（CPS版）。
    /// <remarks>
    /// `rewriteLeaf` は「書き換えた式を受け取る継続」を取る。
    /// サブクエリの実行のように、葉の書き換えが別の相互再帰を経て値を返す場合でも、
    /// 継続を末尾で呼ぶ限りスタックは式の深さに依存しない。
    /// 組み立ては `plugChildren`（`children` の逆変換）に任せる。
    /// </remarks>
    let rewriteWithC
        (rewriteLeaf: Expr -> (Expr -> Result<'r, DbError>) -> Result<'r, DbError>)
        (k: Expr -> Result<'r, DbError>)
        (root: Expr)
        =
        rewriteLoop rewriteLeaf k [] (Visit root)

    /// 葉の書き換え関数で式を組み直す（末尾再帰。式の深さに依存せずスタックは一定）。
    /// 葉の書き換えが失敗する版（束縛・集約の読み替えなど）。
    let private rewriteWith (rewriteLeaf: Expr -> Result<Expr, DbError>) (e: Expr) =
        rewriteWithC (fun e k -> rewriteLeaf e >>= k) ret e

    /// 葉の書き換え関数で式を組み直す。
    let rewrite (rewriteLeaf: Expr -> Expr) (e: Expr) = rewriteWith (rewriteLeaf >> ret) e

    /// リストを逆順にしてアキュムレータへ積む。
    [<TailCall>]
    let rec private foldRevInto (acc: 'a list) =
        function
        | [] -> acc
        | x :: rest -> foldRevInto (x :: acc) rest

    /// 明示スタックで式をpre-orderにたどり、状態を畳み込む。
    [<TailCall>]
    let rec private foldExprStack (f: 's -> Expr -> 's) (acc: 's) =
        function
        | [] -> acc
        | e :: rest ->
            let acc2 = f acc e
            children e |> List.rev |> foldRevInto rest |> foldExprStack f acc2

    /// 式木を明示スタックでpre-orderにたどり、各ノードについて状態を畳み込む。
    /// 走査順は「根 → 子を左から右へ」。
    let fold (f: 's -> Expr -> 's) (state: 's) (root: Expr) = foldExprStack f state [ root ]

    /// 式中のすべての列参照を列挙する。
    /// 束縛と空き列判定に使う。
    /// 末尾再帰の明示スタック走査。
    let columnRefs =
        fold
            (fun acc e ->
                match e with
                | Expr.Column c -> c :: acc
                | _ -> acc)
            []
        >> List.rev

    /// 式に集計呼び出しが含まれるか。
    /// GROUP BYの妥当性判定に使う。
    /// 短絡評価の早期打ち切りは失われるが、結果は論理ORで同じ。
    let isAggregate =
        fold
            (fun found e ->
                found
                || match e with
                   | Expr.AggCall _ -> true
                   | _ -> false)
            false

    /// 式に相関サブクエリが含まれるか。
    /// WHEREの押し下げや、行の形が変わる位置での拒否判定に使う。
    let hasCorrelated =
        fold
            (fun found e ->
                found
                || match e with
                   | Expr.CorrelatedSubquery _ -> true
                   | _ -> false)
            false

    /// 式にサブクエリ（相関・非相関）が含まれるか。
    /// 列マスクの解析では、外側参照を列挙できないため保守的に全列を必要とする。
    let hasAnySubquery =
        fold
            (fun found e ->
                found
                || match e with
                   | Expr.Subquery _
                   | Expr.Exists _
                   | Expr.InSubquery _
                   | Expr.CorrelatedSubquery _ -> true
                   | _ -> false)
            false

    /// 式に未解決のサブクエリが含まれるか。
    /// 含まれない式はサブクエリ解決で書き換える必要がないため、
    /// 計画時のAST再構築を省略する判定に使う。
    let hasSubquery =
        fold
            (fun found e ->
                found
                || match e with
                   | Expr.Subquery _
                   | Expr.Exists _
                   | Expr.InSubquery _ -> true
                   | _ -> false)
            false

    /// 表示項目をStringBuilderへ書き出す。
    let private displayPut (sb: System.Text.StringBuilder) (s: string) = sb.Append s |> ignore

    /// 式の並びを `, ` で区切り、最後の項目に閉じ括弧を付ける。
    let private separatedItems (closer: string) (items: Expr list) =
        let t = ExprSteps.Text
        let sub e cs = ExprSteps.Sub(e, cs)
        let n = List.length items
        items |> List.mapi (fun i y -> sub y [ t (if i = n - 1 then closer else ", ") ])

    /// 表示用のDialect（EXPLAIN・エラー・カタログ保存）。
    let private displayDialect: ExprSteps.Dialect =
        let t = ExprSteps.Text
        let sub e cs = ExprSteps.Sub(e, cs)

        {
            Column = fun c -> [ t c.Display ]
            Name = fun n -> [ t n ]
            Star = [ t "*" ]
            QualifiedStar = fun q -> [ t q; t ".*" ]
            Unary = fun (op, x) -> [ t "("; t op.Display; t " "; sub x [ t ")" ] ]
            Binary = fun (op, a, b) -> [ t "("; sub a [ t " "; t op.Display; t " " ]; sub b [ t ")" ] ]
            IsNull = fun (neg, x) -> [ t "("; sub x [ t (if neg then " IS NOT NULL)" else " IS NULL)") ] ]
            IsTruth =
                fun (expected, neg, x) ->
                    let label =
                        match expected with
                        | TruthValue.True -> "TRUE"
                        | TruthValue.False -> "FALSE"
                        | TruthValue.Unknown -> "UNKNOWN"

                    let op = if neg then " IS NOT " else " IS "
                    [ t "("; sub x [ t (op + label + ")") ] ]
            Between =
                fun (neg, x, a, b) ->
                    [
                        t "("
                        sub x [ t (if neg then " NOT BETWEEN " else " BETWEEN ") ]
                        sub a [ t " AND " ]
                        sub b [ t ")" ]
                    ]
            InList =
                fun (neg, x, xs) ->
                    let opener = t (if neg then " NOT IN (" else " IN (")

                    match xs with
                    | [] -> [ t "("; sub x [ opener; t "))" ] ]
                    | _ -> [ t "("; sub x [ opener ] ] @ separatedItems "))" xs
            Like =
                fun (neg, x, p, esc) ->
                    let closer =
                        match esc with
                        | None -> [ t ")" ]
                        | Some escExpr -> [ t " ESCAPE "; sub escExpr [ t ")" ] ]

                    [ t "("; sub x [ t (if neg then " NOT LIKE " else " LIKE ") ]; sub p closer ]
            Case =
                fun (branches, elseE) ->
                    let branchSteps =
                        branches
                        |> List.collect (fun (w, v) -> [ t "WHEN "; sub w [ t " THEN " ]; sub v [ t " " ] ])

                    let elseSteps =
                        match elseE with
                        | Some v -> [ t "ELSE "; sub v [ t " " ] ]
                        | None -> []

                    [ t "(CASE " ] @ branchSteps @ elseSteps @ [ t "END)" ]
            FuncCall = fun (n, args) -> [ t n; t "(" ] @ separatedItems ")" args
            Cast = fun (dt, x) -> [ t "CAST("; sub x [ t (" AS " + DataType.toSqlName dt + ")") ] ]
            Default = [ t "DEFAULT" ]
            AggCall =
                fun (f, distinct, x) ->
                    [ t f.Name; t "(" ]
                    @ (if distinct then [ t "DISTINCT " ] else [])
                    @ [ sub x [ t ")" ] ]
            InSet =
                fun (neg, _, x) ->
                    [
                        t "("
                        sub x [ t (if neg then " NOT IN (subquery))" else " IN (subquery))") ]
                    ]
            Opaque =
                fun e ->
                    match e with
                    | Expr.Subquery _ -> [ t "(subquery)" ]
                    | Expr.Exists _ -> [ t "EXISTS (subquery)" ]
                    | Expr.InSubquery _ -> [ t "(subquery)" ]
                    | Expr.CorrelatedSubquery _ -> [ t "(subquery)" ]
                    | _ -> []
        }

    /// 式をテキストへ戻す（EXPLAINやエラーメッセージ用）。
    /// 「式」と「その式を出したあとに吐く文字列」を1本のスタックで表現し、末尾再帰で処理する。
    let toDisplayString (e: Expr) =
        let sb = System.Text.StringBuilder()
        ExprSteps.writeWith (displayPut sb) SqlLiteral.toSqlLiteral SqlLiteral.toSqlLiteral displayDialect e
        sb.ToString()

    /// カタログへ保存する式の文字列。
    /// リテラルは再パースで型が変わらない形（REALは小数点付き）で書く。
    let toPersistentString (e: Expr) =
        let sb = System.Text.StringBuilder()

        ExprSteps.writeWith
            (displayPut sb)
            SqlLiteral.toPersistentLiteral
            SqlLiteral.toPersistentLiteral
            displayDialect
            e

        sb.ToString()
