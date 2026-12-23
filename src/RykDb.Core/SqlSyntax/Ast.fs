// ===========================================================================
// Ast — SQL文・句・式の構文木。
// 依存: SqlValue
// ===========================================================================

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
        /// 集合に含まれる値の個数（NULLを除く）。行数の見積りに使う。
        Count: int
        /// 集合がNULLを含むか。`NOT IN` はNULLを含むとTRUEにならない。
        HasNull: bool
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
        /// 親行の削除時の動作（既定はNoAction）。
        OnDelete: ReferentialAction
        /// 親の主キー更新時の動作（既定はNoAction）。
        OnUpdate: ReferentialAction
    }

/// 外部キーの参照アクション。
and [<RequireQualifiedAccess>] internal ReferentialAction =
    | NoAction
    | Restrict
    | Cascade
    | SetNull

/// IDENTITY列の初期値と増分。
and internal IdentitySpec = { Seed: int64; Increment: int64 }

and internal ColumnConstraint =
    {
        NotNull: bool
        PrimaryKey: bool
        Unique: bool
        Default: Expr option
        /// 列レベルの `REFERENCES`（外部キー）。
        /// テーブル作成時にテーブルレベルの外部キーへ揃える（カタログには列制約として保存しない）。
        References: ForeignKeyRef option
        /// `IDENTITY`。値省略時にカウンタから採番する。
        Identity: IdentitySpec option
        /// 列レベルの `CHECK`。テーブルレベルへ正規化して保存する。
        Check: Expr option
    }

    static member Empty =
        {
            NotNull = false
            PrimaryKey = false
            Unique = false
            Default = None
            References = None
            Identity = None
            Check = None
        }

and internal ColumnDefinition =
    {
        Name: string
        DataType: DataType
        /// 宣言された型引数（`DECIMAL(10, 2)` の10と2など）。
        /// カタログの拡張suffixに保存し、挿入・更新時に検証する。
        TypeArguments: (string * int) list
        Constraint: ColumnConstraint
    }

and [<RequireQualifiedAccess>] internal TableConstraint =
    | PrimaryKeyColumns of string list
    | UniqueColumns of string list
    /// `FOREIGN KEY (列 [, …]) REFERENCES親 [(列 [, …])]`
    | ForeignKey of columns: string list * reference: ForeignKeyRef
    /// `CHECK (式)`。名前付き制約は名前を添える。
    | Check of name: string option * expression: Expr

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

and [<RequireQualifiedAccess>] internal ConflictAction =
    | DoNothing
    | DoUpdate of assignments: (string * Expr) list

and internal ConflictClause =
    {
        /// 冲突ターゲット列（省略時は全てのPK/UNIQUE）。
        Target: string list option
        Action: ConflictAction
    }

and internal InsertStatement =
    {
        Table: TableRef
        Columns: string list option
        Source: InsertSource
        Conflict: ConflictClause option
        Returning: Expr list option
    }

and internal UpdateStatement =
    {
        Table: TableRef
        Assignments: (string * Expr) list
        Where: Expr option
        Returning: Expr list option
    }

and internal DeleteStatement =
    {
        Table: TableRef
        Where: Expr option
        Returning: Expr list option
    }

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
    | AlterTable of AlterTable
    | CreateIndex of CreateIndex
    | DropIndex of string * bool
    | AlterIndex of AlterIndex
    | Analyze of string option * int option
    /// `SHOW TABLES`。
    | ShowTables
    /// `SHOW INDEXES FROMテーブル`。
    | ShowIndexes of string
    /// `DESCRIBEテーブル`。
    | Describe of string
    /// `SHOW CREATE TABLEテーブル`。
    | ShowCreateTable of string
    /// `SHOW STATUS`。診断値の一覧（name / value）を返す。
    | ShowStatus
    /// `CHECKPOINT`。確定済みmemtableをSSTableへflushする。
    | Checkpoint
    /// `VACUUM`。flushし、閾値に関係なく全レベルを強制compactionして古い版とtombstoneを回収する。
    | Vacuum
    /// `BEGIN [TRANSACTION] [READ ONLY] [ISOLATION LEVEL ...]`。
    /// 読み取り専用ならDMLとDDLを拒否し、DDLの可否判定（`TransactionExists`）でも数えない。
    | Begin of readOnly: bool * isolation: IsolationLevel
    | Commit
    | Rollback
    /// `SAVEPOINT name`。
    | Savepoint of string
    /// `ROLLBACK TO [SAVEPOINT] name`。
    | RollbackTo of string
    /// `RELEASE [SAVEPOINT] name`。
    | ReleaseSavepoint of string
