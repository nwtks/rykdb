// ===========================================================================
// CatalogTypes — カタログの永続化対象の型。
// 依存: なし
// ===========================================================================

namespace RykDb.Core

/// 外部キーの定義（永続化の対象）。
/// 子テーブルが持つ（親の側は持たない）。
type internal ForeignKeyDefinition =
    {
        /// 子テーブル側の列名（宣言順）
        Columns: string list
        ParentTable: string
        /// 親テーブル側の列名（親の主キーと同順。作成時に解決済み）
        ParentColumns: string list
        /// 親行の削除時の動作（旧形式はNoAction）。
        OnDelete: ReferentialAction
        /// 親の主キー更新時の動作（旧形式はNoAction）。
        OnUpdate: ReferentialAction
    }

/// テーブルの定義（永続化の対象）。
type internal TableDefinition =
    {
        Name: string
        Columns: ColumnDefinition list
        /// 主キーになる列名（位置ではなく名前を保持する。DDL変更に強い）
        PrimaryKeyColumns: string list
        /// このテーブルが参照している外部キー
        ForeignKeys: ForeignKeyDefinition list
        /// 物理keyspace名の上書き（RENAME後も行の置き場所を変えない）。
        /// Noneは論理名から導出する（`t:<Name>`）。
        StorageName: string option
        /// テーブルレベルのCHECK制約（旧形式は空）。
        Checks: (string option * Expr) list
    }

/// 索引の定義（永続化の対象）。
type internal IndexDefinition =
    {
        IndexName: string
        TableName: string
        Columns: string list
        Unique: bool
        /// 物理keyspace名の上書き（RENAME後も索引エントリを同じ場所に残す）。
        /// Noneは論理名から導出する（`i:<IndexName>`）。
        StorageName: string option
    }

/// 列の統計。
type internal ColumnStats =
    {
        Name: string
        /// NULLを除いた異なり値数。
        NDV: int64
        Nulls: int64
        /// 数値型の最小値・最大値（数値以外はNone）。
        Min: float option
        Max: float option
        /// 数値型の等頻度ヒストグラムの境界（昇順。空なら未収集）。
        Histogram: float list
        /// 頻出値（SQLリテラルの表記）と行数。多い順に先頭のみ。
        /// 等値の選択性はこの値を優先する（空ならNDVだけ）。
        Mcv: (string * int64) list
    }

/// 2列の組み合わせの異なり数（列間の相関を見積るため）。
type internal ColumnPairStats =
    {
        /// 列名（スキーマの宣言順で左）。
        Left: string
        /// 列名（スキーマの宣言順で右）。
        Right: string
        /// 両方がNULLでない行での異なる組の数。
        NDV: int64
    }

/// 索引の統計。
type internal IndexStats =
    {
        Name: string
        Columns: string list
        /// 先頭k列の異なる組の数（k = 1..Columns.Length）。
        PrefixNDV: int64 list
    }

/// `ANALYZE` が収集するテーブル統計。
/// <remarks>
/// 統計の基本は `ANALYZE` で取る。DMLのCOMMITではmin/maxなどの限られた増分更新だけを行い、
/// コミットしたDMLが触った行数を `Changes` に積む。
/// `Changes` は `EXPLAIN` の「推定が古い」表示と、自動ANALYZEの判定に使う（`ANALYZE` で0に戻る）。
/// </remarks>
type internal TableStats =
    {
        Table: string
        RowCount: int64
        /// 統計の根拠にした標本行数（RowCountと同じなら全件。0は旧形式/不明）。
        SampleRows: int64
        /// 主キー先頭k列の異なる組の数（k = 1..Columns.Length）。空は未収集。
        PrimaryKeyPrefixNDV: int64 list
        Columns: ColumnStats list
        Indexes: IndexStats list
        /// 2列の組み合わせの異なる組（最大8列の範囲で収集）。空は未収集。
        ColumnPairs: ColumnPairStats list
        /// テキスト列の前方一致見積り用の値標本（列名と値の等間隔な並び、最大128件）。
        /// 空は未収集。
        TextSamples: (string * string list) list
        /// 統計を収集した時刻（UTC）。
        AnalyzedAt: System.DateTimeOffset option
        /// この統計を取った後にコミットされたDMLの行数（0なら新鮮）。
        Changes: int64
        /// 1行の管理メモリ概算の平均（0なら未計測）。
        RowBytes: float
    }
