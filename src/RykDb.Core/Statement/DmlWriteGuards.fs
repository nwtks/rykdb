// ===========================================================================
// DmlWriteGuards — INSERT / UPDATE / DELETEが共有する検査と小道具。
// 依存: Bytes / DbError / Eval / EvalValue / Expr / KeyBuilder / RowAccess / Schema / SqlValue / Transaction / TruthValue / ValueCodec
// ===========================================================================

namespace RykDb.Core

/// 文単位のUNIQUE検査ガード。
/// `BaseSlots` は文開始時のtxnスロット（行ごとの `Transaction.slotsOf` を避ける）。
/// `Added` は文内で挿入したUNIQUEキー → PK（後続行との重複をO(log n)で見つける）。
/// 不変 `Map` なので、文の再帰へ引き回しても可変状態は増えない。
type internal UniqueGuard =
    {
        BaseSlots: Map<string, (byte array * Row option) list>
        Added: Map<string, Map<byte array, SqlValue array>>
    }

module internal DmlWriteGuards =
    /// 行の書き換えを積むときの1行あたりの管理メモリ上乗せ（バイト）。
    /// 演算子の退避・ハッシュ表用の `ValueCodec.RowOverheadBytes` とは構造が違うため別値。
    [<Literal>]
    let RowOverheadBytes = 24L

    /// 索引エントリの値。
    /// 索引列 + 主キーはキーに埋め込んであるので、値は空にする
    /// （行全体の複製を避ける。読み取りはキーから復号する）。
    let private EmptyIndexValue: SqlValue array = Array.empty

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
    let matchesWhere (resolve: Prepared) (row: Row) =
        function
        | Some w -> Eval.matchesWithV resolve row w
        | None -> DbOk true

    /// CHECK制約を検査する。
    /// SQL標準に従い、FALSEのときだけ違反（TRUE / UNKNOWNは通過）。
    let checkConstraints (checks: (string option * Expr) list) (schema: Schema) (row: Row) =
        checks
        |> foldOk
            (fun () (name, expr) ->
                result {
                    let! value = Eval.eval schema row expr

                    if EvalValue.truthOfValue value = TruthValue.False then
                        let label = name |> Option.defaultWith (fun () -> Expr.toDisplayString expr)
                        return! sprintf "CHECK制約に違反: %s" label |> DbError.constraintViolation |> err
                    else
                        return ()
                })
            ()

    /// 行のバイト数を見積もる。
    let rowByteCount (row: Row) = int64 (ValueCodec.managedRowBytes row)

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
            |> DbErr
        else
            DbOk()

    /// 指定位置の値を取り出す。
    let private valuesAt (positions: int list) (row: SqlValue array) =
        positions |> List.map (fun i -> row.[i])

    /// キーにNULLが含まれるか。
    let private hasNullKeyOf = List.exists SqlValue.isNull

    /// UNIQUE索引のキーを作る（NULLを含む場合はNone）。
    let private uniqueKeyOf (access: IndexAccess) (values: SqlValue array) =
        let keyValues = valuesAt access.Columns values
        if hasNullKeyOf keyValues then None else Some keyValues

    /// UNIQUE予約キーを作る。
    let private reservationKeyOf (access: IndexAccess) (values: Row) =
        match uniqueKeyOf access values with
        | Some keyValues -> KeyBuilder.ofValues keyValues |> Result.map Some
        | None -> Ok None

    /// UNIQUE索引値の予約を増減する（NULLは予約しない）。
    let private changeUniqueReservationAt
        (change: string -> byte array -> Transaction -> Transaction)
        (txn: Transaction)
        (access: IndexAccess)
        (value: Row option)
        =
        result {
            match value with
            | Some(values: Row) ->
                let! key = reservationKeyOf access values

                match key with
                | Some key -> return change access.Index.Name key txn
                | None -> return txn
            | None -> return txn
        }

    /// txn内で消えたUNIQUE値の予約を解放する（最終状態に残らない値は競合しない）。
    let private releaseUniqueValuesAt =
        changeUniqueReservationAt Transaction.releaseUnique

    /// UNIQUE索引値を予約する。
    let private reserveUniqueValuesAt =
        changeUniqueReservationAt Transaction.reserveUnique

    /// UNIQUE値の予約を入れ替える。
    let private reserveUniqueOf (txn: Transaction) (access: IndexAccess) (oldRow: Row option) (newRow: Row option) =
        result {
            if access.Index.Unique then
                let! afterOld = releaseUniqueValuesAt txn access oldRow
                return! reserveUniqueValuesAt afterOld access newRow
            else
                return txn
        }

    /// 索引列の値を取り出す。
    let private indexValuesOf (access: IndexAccess) (row: Row) =
        access.Columns |> List.map (fun i -> row.[i])

    /// 主キー列の値を取り出す。
    let private primaryValuesOf (access: IndexAccess) (row: Row) =
        access.Primary |> List.map (fun i -> row.[i])

    /// 準備済み位置から索引キーを作る（行ごとの列名解決を避ける）。
    let private indexKeyAt (access: IndexAccess) (row: Row) =
        KeyBuilder.ofIndexAndPrimary (indexValuesOf access row) (primaryValuesOf access row)

    /// キーが同じならtxnをそのまま返す。
    let private txnIfSameKeyOf (txn: Transaction) (space: string) (oldKey: byte array) (newKey: byte array) =
        if Bytes.compare oldKey newKey = 0 then
            txn
        else
            let removed = Transaction.remove space oldKey txn
            Transaction.put space newKey EmptyIndexValue removed

    /// 索引キーが変わったときだけ削除して追加する。
    let private replaceIndexKeyOf (txn: Transaction) (access: IndexAccess) (oldRow: Row) (newRow: Row) =
        result {
            let! oldKey = indexKeyAt access oldRow
            let! newKey = indexKeyAt access newRow
            return txnIfSameKeyOf txn (RowAccess.indexSpace access.Index) oldKey newKey
        }

    /// 索引キーを削除する。
    let private removeIndexKeyOf (txn: Transaction) (access: IndexAccess) (row: Row) =
        indexKeyAt access row
        |> Result.map (fun key -> Transaction.remove (RowAccess.indexSpace access.Index) key txn)

    /// 索引キーを追加する。
    let private putIndexKeyOf (txn: Transaction) (access: IndexAccess) (row: Row) =
        indexKeyAt access row
        |> Result.map (fun key -> Transaction.put (RowAccess.indexSpace access.Index) key EmptyIndexValue txn)

    /// キー変更の4パターンを反映する。
    let private applyKeyChangeOf (txn: Transaction) (access: IndexAccess) (oldRow: Row option) (newRow: Row option) =
        match oldRow, newRow with
        | Some oldValue, Some newValue -> replaceIndexKeyOf txn access oldValue newValue
        | Some row, None -> removeIndexKeyOf txn access row
        | None, Some row -> putIndexKeyOf txn access row
        | None, None -> ret txn

    /// 1つの索引について旧行→新行の差分を反映する。
    let private applyOneIndexChange (txn: Transaction) (access: IndexAccess) (oldRow: Row option) (newRow: Row option) =
        result {
            let! reserved = reserveUniqueOf txn access oldRow newRow
            return! applyKeyChangeOf reserved access oldRow newRow
        }

    /// 旧行と新行の差分を索引へ反映する。
    /// 同じ索引キーなら上書きだけ行い、キーが変わった場合だけ旧キーを削除する。
    let private applyIndexChange
        (txn: Transaction)
        (accesses: IndexAccess list)
        (oldRow: Row option)
        (newRow: Row option)
        =
        accesses
        |> foldOk (fun current access -> applyOneIndexChange current access oldRow newRow) txn

    /// 索引差分を反映して上限を検査する。
    let applyAndCheckOf (txn: Transaction) (accesses: IndexAccess list) (oldRow: Row option) (newRow: Row option) =
        result {
            let! changed = applyIndexChange txn accesses oldRow newRow
            return! Transaction.checkLimit changed
        }
