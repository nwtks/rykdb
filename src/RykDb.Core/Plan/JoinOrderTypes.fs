// ===========================================================================
// JoinOrderTypes — 結合順のデータ型（計画結果・候補・辺・木）。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// DPの結果（順序とコスト）。
type internal JoinOrderPlan = { Order: string list; Cost: float }

/// bushy計画の木（葉はテーブル名、節は結合）。
[<RequireQualifiedAccess>]
type internal JoinOrderTree =
    | Leaf of string
    | Branch of left: JoinOrderTree * right: JoinOrderTree

/// 結合順のINL候補索引。
type internal JoinOrderIndex =
    {
        IndexName: string
        IndexColumns: string list
        PrefixNDV: int64 list
        Unique: bool
    }

/// 結合順の候補。
/// `Rows` は走査の推定行数、`Position` はFROM内の位置。
type internal JoinOrderItem =
    {
        Name: string
        Rows: float
        Position: int
        /// このテーブルが持つ索引（INLの可否とコスト判定用）。
        Indexes: JoinOrderIndex list
        /// 1行あたりの管理メモリ概算（スピル判定用）。
        RowBytes: float
        /// 走査が自然に返す列順（マージ結合の可否判定用）。
        NaturalOrder: string list option
        /// 右部分木を索引で引ける形か（`Scan` か `Filter` の連なり）。
        /// 実行時のインデックス入れ子ループは右部分木を実行しないので、
        /// 実行しない形（派生テーブルなど）は `false` にしてINLを候補にしない。
        Lookupable: bool
    }

/// 結合述語1本。`Selectivity` がNoneなら既定の0.1を使う。
type internal JoinOrderEdge =
    {
        Refs: Set<string>
        Selectivity: float option
        /// テーブル名 -> その側の結合キー列（複合キーは別の辺に分かれる）。
        KeyColumns: Map<string, string>
        /// ハッシュ結合の等値キーにできるか（型違いの正規化キーを含む）。
        Hashable: bool
    }

/// DPの状態。
/// `Order` は `items` の添字を追加順に並べたもの。
type internal PlanState =
    {
        Cost: float
        Rows: float
        RowBytes: float
        /// 左深木の出力順（先頭走査の自然順を引き継ぐ）。
        /// 先頭が実際に走査のときだけ意味がある（マージ結合は左が `Scan` のときだけ実行される）。
        Ordered: string list option
        /// 左の入力が走査か（結合を重ねた後はfalse）。
        ScanInput: bool
        Order: int list
    }
