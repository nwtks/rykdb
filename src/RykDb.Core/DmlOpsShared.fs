// ===========================================================================
// DmlOpsShared — INSERT / UPDATE / DELETEが共有する検査と小道具。
// ===========================================================================

namespace RykDb.Core

/// 文単位のUNIQUE検査ガード。
/// `BaseSlots` は文開始時のtxnスロット（行ごとの `Transaction.slotsOf` を避ける）。
/// `Added` は文内で挿入したUNIQUEキー → PK（後続行との重複をO(log n)で見つける）。
/// 不変 `Map` なので、文の再帰へ引き回しても可変状態は増えない。
type internal UniqueGuard =
    {
        BaseSlots: Map<string, (byte array * SqlValue array option) list>
        Added: Map<string, Map<byte array, SqlValue array>>
    }

module internal DmlOpsShared =
    /// 行の書き換えを積むときの1行あたりの管理メモリ上乗せ（バイト）。
    /// 演算子の退避・ハッシュ表用の `ValueCodec.RowOverheadBytes` とは構造が違うため別値。
    [<Literal>]
    let RowOverheadBytes = 24L

    /// UNIQUE索引ごとの文開始時スロット（索引名 -> txnスロット）。
    /// 行ごとに `Transaction.slotsOf`（`Map.toList` と `Bytes.compare` の再ソート）を呼ばないよう、
    /// 文の開始時に1回だけ変換して使い回す。
    let baseSlotsOf (ctx: ExecContext) (indexes: IndexSchema list) =
        indexes
        |> List.map (fun idx -> idx.Name, Transaction.slotsOf idx.Storage ctx.Txn)
        |> Map.ofList

    /// 主キー列だけtrueのマスクを作る。
    let primaryKeyMask (schema: TableSchema) =
        Array.init schema.Columns.Length (fun i -> List.contains i schema.PrimaryKey)

    /// WHEREを評価するときの対象スキーマ（UPDATE / DELETEで共通）。
    let targetSchemaOf (schema: TableSchema) = Schema.ofTable schema.Name None schema

    /// WHEREの述語。
    /// WHEREが無ければ「全部通過」（UPDATE / DELETEで共通）。
    let matchesWhere (resolve: Prepared) (row: SqlValue array) =
        function
        | Some w -> Eval.matchesWithV resolve row w
        | None -> DbOk true

    /// 行のバイト数を見積もる。
    let rowByteCount (row: SqlValue array) = int64 (ValueCodec.managedRowBytes row)

    /// gatherで埋まった `(列位置, 値)` の対を、列順の行へ戻す。
    /// 埋まっていない位置はfallbackに委ねる
    /// （INSERTはDEFAULT / NULL、UPDATEは元の値）。
    let scatter (width: int) (filled: (int * SqlValue) list) (fallback: int -> SqlValue) =
        let values = Map.ofList filled

        Array.init width (fun i ->
            match Map.tryFind i values with
            | Some v -> v
            | None -> fallback i)

    /// 対象行の確保バイト数が上限を超えないことを検査する。
    let checkRowLimit (kind: string) (limitBytes: int64) (bytes: int64) =
        if bytes > limitBytes then
            sprintf "%sの対象行がtransactionの上限（%dバイト）を超えました" kind limitBytes
            |> DbError.capacity
            |> err
        else
            ret ()
