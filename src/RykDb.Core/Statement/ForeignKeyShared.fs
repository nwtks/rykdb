// ===========================================================================
// ForeignKeyShared — 外部キー定義・検査で共有する型と列ヘルパー。
// 依存: Catalog / DbError / SqlName / SqlValue / TableSchema
// ===========================================================================

namespace RykDb.Core

/// 子行の外部キー検査の準備結果。
/// 文単位で1回だけ準備し、行ごとに使い回す
/// （親スキーマ・列位置・maskを行ごとに作り直さない）。
type internal ChildCheck =
    {
        /// 外部キー定義（列名・親テーブル）。
        Definition: ForeignKeyDefinition
        /// 子行から外部キーの値を取り出す位置。
        ChildPositions: int list
        /// 親テーブルの実行用スキーマ。
        Parent: TableSchema
        /// 存在確認だけに使うmask（全列false）。
        ProbeMask: Mask
    }

/// 親行の削除を止める子側の参照検査。
/// 文単位で1回だけ準備し、削除行ごとに使い回す
/// （子スキーマ・列位置・maskを行ごとに作り直さない）。
type internal ParentDeleteCheck =
    {
        /// 子テーブル（索引を載せた実行用スキーマ）。
        Child: TableSchema
        /// 子が参照している親の列名（エラーメッセージ用）。
        ParentColumns: string list
        /// 親行から参照値を取り出す位置。
        ParentPositions: int list
        /// 外部キーの列が前置になっている索引（あれば）。
        Index: IndexSchema option
        /// 外部キーの列が子の主キーと同順か。
        PrimaryKeyMatches: bool
        /// 存在確認だけに使うmask（全列false）。
        ProbeMask: Mask
        /// 子の全走査で使うmask（外部キー列 + 主キー）。
        ScanMask: Mask
        /// 子行から外部キーの値を取り出す位置。
        ChildPositions: int list
        /// 親行の削除時の参照アクション。
        Action: ReferentialAction
    }

module internal ForeignKeyShared =
    /// 主キー列名（キーの符号化順 = 列の定義順）。
    let primaryKeyNames (schema: TableSchema) =
        TableSchema.primaryKeyColumns schema |> List.ofArray

    /// 大文字小文字を無視した列名リストの一致。
    let sameNames (a: string list) (b: string list) =
        a.Length = b.Length && List.forall2 SqlName.equal a b

    /// 復号されていない列があるか。
    let private hasUnloaded =
        Array.exists (function
            | SqlValue.Unloaded -> true
            | _ -> false)

    /// 列位置のリストから行の値を取り出す。
    /// 列マスクで復号されていない列があればInternalError（呼び出し側のmask漏れ）。
    let valuesAt (positions: int list) (row: Row) =
        let values = positions |> List.map (fun i -> row.[i]) |> List.toArray

        if hasUnloaded values then
            DbError.internalError "外部キーの列が復号されていません" |> err
        else
            ret values
