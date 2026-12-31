// ===========================================================================
// InsertConflictTarget — ON CONFLICTの対象列と衝突元の照合・検証。
// 依存: DbError / SqlName / TableSchema
// ===========================================================================

namespace RykDb.Core

/// ON CONFLICTが扱う衝突元。
[<RequireQualifiedAccess>]
type internal ConflictSource =
    | ConflictPk
    | ConflictIndex of IndexSchema

module internal InsertConflictTarget =
    /// 列名リストの一致（大文字小文字を無視）。
    let private sameColumnNames (a: string list) (b: string list) =
        a.Length = b.Length && List.forall2 SqlName.equal a b

    /// ON CONFLICTの対象が衝突元に一致するか。
    let conflictTargetMatches (schema: TableSchema) (target: string list option) (source: ConflictSource) =
        match target with
        | Some cols ->
            match source with
            | ConflictSource.ConflictPk -> sameColumnNames cols (TableSchema.primaryKeyColumns schema |> List.ofArray)
            | ConflictSource.ConflictIndex idx -> sameColumnNames cols idx.Columns
        | None -> true

    /// ON CONFLICTの対象列を検証する（行を処理する前に呼ぶ）。
    let validateConflictTarget (schema: TableSchema) (conflict: ConflictClause) =
        match conflict.Target with
        | Some cols ->
            result {
                do!
                    match SqlName.duplicate cols with
                    | Some name -> sprintf "ON CONFLICTの列%sが重複しています" name |> DbError.name |> err
                    | None -> OkUnit

                do! cols |> List.map (TableSchema.requireIndexOf schema) |> all |> Result.map ignore

                let matchesPk =
                    sameColumnNames cols (TableSchema.primaryKeyColumns schema |> List.ofArray)

                let matchesUnique =
                    schema.Indexes
                    |> List.exists (fun idx -> idx.Unique && sameColumnNames cols idx.Columns)

                if matchesPk || matchesUnique then
                    return ()
                else
                    return!
                        sprintf "ON CONFLICTの対象（%s）に一致する主キーまたはUNIQUE制約がありません" (System.String.Join(", ", cols))
                        |> DbError.constraintViolation
                        |> err
            }
        | None -> OkUnit

    /// 衝突した制約の違反エラー。
    let conflictViolation (schema: TableSchema) =
        function
        | ConflictSource.ConflictPk -> sprintf "PRIMARY KEY制約に違反: %s" schema.Name |> DbError.constraintViolation
        | ConflictSource.ConflictIndex idx -> sprintf "UNIQUE制約に違反: %s" idx.Name |> DbError.constraintViolation
