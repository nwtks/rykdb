// ===========================================================================
// PlanExplainNodeTypes — EXPLAINの作業項目と子項目の生成。
// 依存: ExecContext / Logical / Schema
// ===========================================================================

namespace RykDb.Core

/// EXPLAINの作業項目。
type internal ExplainItem =
    {
        Indent: int
        Tree: Logical
        Schema: Schema
        /// このノードを実行するときの文脈
        /// （派生テーブルの内側は別の文脈を持つ）。
        Context: ExecContext
    }

module internal PlanExplainNodeTypes =
    /// EXPLAINの作業項目を作る。
    let explainChildItem (indent: int) (tree: Logical) (schema: Schema) (context: ExecContext) =
        {
            Indent = indent
            Tree = tree
            Schema = schema
            Context = context
        }

    /// 子ノードの作業項目を作る。
    let explainChildOf (tree: Logical) (schema: Schema) (item: ExplainItem) =
        explainChildItem (item.Indent + 1) tree schema item.Context
