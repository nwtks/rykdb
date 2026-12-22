// ===========================================================================
// Logical — 論理代数のノードと計画情報。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// 走査方法。
[<RequireQualifiedAccess>]
type internal ScanMethod =
    /// 全走査
    | SeqScan
    /// 主キーの等値検索
    | PkLookup of SqlValue array
    /// 主キーの前置等値（複合主キーの先頭から連続する列の等値）。
    /// 例: 主キー `(a, b, c)` に `WHERE a = 1` は `[1]`、`WHERE a = 1 AND b = 2` は `[1; 2]`。
    | PkPrefixScan of columns: string list * prefix: SqlValue array
    /// 複合主キーの等値前置 + 次の列の範囲（両端は包含。厳密な比較は Filter が担う）。
    | PkPrefixRangeScan of columns: string list * lower: SqlValue array * upper: SqlValue array option
    /// 複合主キーの等値前置 + 次の列の IN リスト。keys は前置を含む。
    | PkPrefixInLookup of columns: string list * keys: SqlValue array array
    /// 主キーの末尾からの走査（MAX / ORDER BY DESC 用）。
    /// 第2・3引数はWHEREから導いた下限・上限（包含。厳密な比較はFilterが担う）。
    | RangeScanDesc of table: string * lower: SqlValue array option * upper: SqlValue array option
    /// 索引の末尾からの走査（ORDER BY 索引列 DESC 用）。
    | IndexRangeScanDesc of indexName: string * lower: SqlValue array option * upper: SqlValue array option
    /// 主キーの IN リスト（各要素は主キー全列の値）。NULLは含めない。
    | PkInLookup of SqlValue array array
    /// 索引の IN リスト（各要素は索引の先頭から連続する等値列の値）。
    | IndexInLookup of string * SqlValue array array
    /// 索引の等値検索（単一列索引は1値、複合索引は先頭から連続した等値列の値）
    | IndexLookup of string * SqlValue array
    /// 範囲走査（主キー / 索引の前方一致）
    | RangeScan of string * SqlValue array * SqlValue array option
    /// 索引の範囲走査（索引列の値が [lower, upper] の行）
    | IndexRangeScan of string * SqlValue array * SqlValue array option

/// インデックス入れ子ループで右テーブルを引く方法。
[<RequireQualifiedAccess>]
type internal JoinLookup =
    /// 主キーの等値検索
    | PrimaryKey
    /// 索引による検索（索引名）
    | Index of string

/// 結合アルゴリズム。
[<RequireQualifiedAccess>]
type internal JoinAlgorithm =
    /// 入れ子のループ（cross join + 述語）
    | NestedLoop
    /// ハッシュ結合（右側をハッシュ表にする）
    | HashJoin
    /// マージ結合（両入力がキー順）
    | MergeJoin
    /// インデックス入れ子ループ（右を索引 / 主キーで引く）
    | IndexNestedLoop of JoinLookup

/// 左×右の等値結合キー。
type internal JoinKeys =
    {
        /// 左スキーマ内の列位置
        LeftIndices: int array
        /// 右スキーマ内の列位置
        RightIndices: int array
        /// 左キーの式（`LeftIndices` と同じ長さ、`Some` のキーは式を評価する）
        LeftExprs: Expr option array
        /// 右キーの式（`RightIndices` と同じ長さ、`Some` のキーは式を評価する）
        RightExprs: Expr option array
        /// キーごとに REAL と INTEGER/DECIMAL を数値正規化で比較するか。
        /// true のキーは丸めの誤一致を residual で再検査する。
        FloatKeys: bool array
        /// 等値キー以外のON句
        Residual: Expr option
    }

    member this.HasExpressionKeys =
        this.LeftExprs |> Array.exists Option.isSome
        || this.RightExprs |> Array.exists Option.isSome

/// 論理代数（実行方法をまだ決めていない木）。
[<RequireQualifiedAccess>]
type internal Logical =
    /// テーブル走査
    | Scan of string * ScanMethod
    /// 述語で弾く
    | Filter of Expr * Logical
    /// 射影
    | Project of SelectItem list * Logical
    /// 結合。右部分木に走査方法とWHEREのpushdown結果（Filter）を含む
    | Join of JoinKind * string * Expr * Logical * Logical
    /// セミ結合（`EXISTS`）。出力は左のみで、一致する左行を1回ずつ返す。
    /// 相関サブクエリのdecorrelation（`Decorrelate`）だけが作る。
    | SemiJoin of Expr * Logical * Logical
    /// アンチ結合（`NOT EXISTS`）。出力は左のみで、一致しない左行を返す。
    | AntiJoin of Expr * Logical * Logical
    /// マーク結合（真偽値として使う `EXISTS` / `IN`）。
    /// 左の行にマーカー列（TRUE / FALSE / NULL）を1列足して返す。
    /// 引数: マーカー名, 内側のWHERE（相関を含む）, キー等値（`EXISTS` ではNone）,
    /// NULL条件（`EXISTS` ではNone）, 左, 右。
    /// ハッシュ結合はWHEREの相関キーだけで引き、キー等値とNULL条件は残差で評価する
    /// （INキーの等値をハッシュキーにするとNULL行が候補から消えてUNKNOWNがFALSEになる）。
    | MarkJoin of string * Expr * Expr option * Expr option * Logical * Logical
    /// 集約（groupBy + 集約リスト）
    | Aggregate of Expr list * (AggFunc * bool * bool * Expr) list * Logical
    /// HAVING（集約後の述語）。第3引数は集約呼び出しの一覧
    /// （評価時にhavingFilterに渡すため）。
    | Having of Expr * (AggFunc * bool * bool * Expr) list * Expr list * Logical
    /// DISTINCT
    | Distinct of Logical
    /// 並び替え
    | Sort of SortKey list * Logical
    /// 読み飛ばし + 制限
    | Limit of int * int * Logical
    /// 定数1行（FROMを省略した `SELECT 1` などの入力）
    | Values of Row
    /// FROM / JOINのサブクエリ（派生テーブル）。
    /// 内側の論理木を自前の入力スキーマ・実行文脈で1回だけ実行する。
    | Derived of PlannedQuery
    /// 集合演算（`UNION ALL` / `UNION` / `INTERSECT` / `EXCEPT`）。
    /// 枝ごとに入力スキーマ・実行文脈が異なるので `PlannedQuery` をそのまま持つ。
    /// 出力スキーマは先頭の枝のもの（列名も先頭のSELECTに従う）。
    | SetOp of SetOperationKind * PlannedQuery list

/// 派生テーブル（FROM / JOINのサブクエリ）の計画結果。
/// 計画時には実行せず、外側のオペレータ木がこのノードに到達した時点で実行する。
/// <remarks>
/// `Input` と `Context` を別に持つのは、内側SELECTが外側と違う入力スキーマ
/// （FROMのテーブル構成）と、内側の別名スキーマを登録した文脈で走るため。
/// 外側のctxで内側を実行すると、内側のテーブル別名を引けない。
/// </remarks>
and internal PlannedQuery =
    {
        /// 外側から参照するときの出力スキーマ。
        /// 列名は参照名（`SELECT t.id` なら `id`）、派生テーブルでは別名で修飾済み。
        Output: Schema
        /// 結果表示用のスキーマ（列名は式の表示名）。
        Header: Schema
        /// 内側SELECTの入力スキーマ
        Input: Schema
        /// 内側SELECTを実行する文脈（外側と同じsnapshot / transaction）
        Context: ExecContext
        /// 内側SELECTの論理木
        Tree: Logical
    }

/// 1つのテーブルが持つスキーマと、その識別名。
type internal TableBinding =
    {
        /// SELECT句での名前（別名があれば別名）
        Ref: TableRef
        /// 実際のテーブル名（keyspace名に使う）
        RealName: string
        Schema: TableSchema
    }

/// 右を引く方法の候補（計画と実行で共通の形）。
type internal JoinLookupCandidate =
    {
        Lookup: JoinLookup
        Columns: string list
        PrefixNDV: int64 list
    }

/// マージ結合のキー対応（両側の走査順の列名）。
type internal MergeKeyOrder =
    {
        LeftKeys: string list
        RightKeys: string list
    }
