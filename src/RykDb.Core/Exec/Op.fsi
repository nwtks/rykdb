// ===========================================================================
// Op — 1行取り出すpull演算子（one-shot）のシグネチャ。
// 依存: DbError / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// 1行取り出すpull演算子（one-shot）。
type internal Op

[<Struct; NoEquality; NoComparison; RequireQualifiedAccess>]
type internal OpStep =
    | OpDone
    | OpError of error: DbError
    | OpRow of row: Row * next: Op

module internal Op =
    /// 空の演算子。
    val Empty: Op
    /// 1行だけの演算子。
    val ofRow: Row -> Op
    /// 1行と「その次」を返す。
    val emit: Row -> Op -> Op
    /// 「次に1行を返す関数」から演算子を作る。
    val compute: (unit -> OpStep) -> Op
    /// 状態と共有ステップ関数から演算子を作る。
    val ofState: obj -> obj -> (obj -> obj -> OpStep) -> Op
    /// 配列を順に返す演算子。
    val ofArray: Row array -> Op
    /// ResizeArrayをコピーせず順に返す演算子。
    val ofResizeArray: ResizeArray<Row> -> Op
    /// 1行取り出す。
    val next: Op -> OpStep
    /// ソースの次の1行を引き出して継続に渡す。
    val pull: (Row -> Op -> OpStep) -> Op -> Op
    /// 行を1つ変換する。
    val map: (Row -> DbResult<Row>) -> Op -> Op
    /// 述語で弾く。
    val filter: (Row -> DbResult<bool>) -> Op -> Op
    /// 先頭n行だけ。
    val take: int -> Op -> Op
    /// 先頭n行を読み飛ばす。
    val skip: int -> Op -> Op
    /// 2つの演算子を順に連結する（左をすべて出してから右）。
    val append: Op -> Op -> Op
    /// 一定間隔でキャンセルを確認する（キャンセル済みなら `Cancelled` を返す）。
    val cancellable: System.Threading.CancellationToken -> int -> Op -> Op
    /// 全行を上限つきで配列にmaterializeする。
    val toArrayLimited: int64 -> int64 -> Op -> Result<Row array, DbError>
    /// 全行を配列にmaterializeする（無制限）。
    val toArray: Op -> Result<Row array, DbError>
