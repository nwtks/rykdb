// ===========================================================================
// StatementResult — 文の実行結果（復号済みの行だけを保持する境界型）。
// 依存: LoadedRow / SqlLiteral
// ===========================================================================

namespace RykDb.Core

/// 文の実行結果。
/// <remarks>
/// コンストラクタは非公開。構築は `Empty` / `Create` / `Affected` / `OfRows` だけ。
/// `Create` は復号済みの `LoadedRow` だけを受け取るので、 `SqlValue.Unloaded` を含む結果は型として作れない。
/// </remarks>
[<Sealed>]
type StatementResult internal (rowsAffected: int, columns: string array, rows: Row array) =
    static member Empty = StatementResult(0, [||], [||])

    /// 更新・削除などの対象件数（SELECTでは行数）。
    member _.RowsAffected = rowsAffected

    /// 列名（行を持たない結果では空）。
    member _.Columns = columns

    /// 復号済みの行（`LoadedRow` で検証済み）。
    member _.Rows = rows

    member _.ToDisplayLines() =
        if Array.isEmpty columns then
            [ sprintf "(%d rows)" rowsAffected ]
        else
            let header = System.String.Join(" | ", columns)

            let body =
                rows
                |> Array.map (Array.map SqlLiteral.toSqlLiteral >> String.concat ", " >> fun s -> "  " + s)

            header :: System.String('-', header.Length) :: Array.toList body

module internal StatementResult =
    /// 復号済みの行から作る（結果行の正規の構築経路）。
    let create (rowsAffected: int) (columns: string array) (rows: LoadedRow array) =
        StatementResult(rowsAffected, columns, rows |> Array.map _.toArray)

    /// 行を持たない結果（DML / DDL / バッチの集約）。
    let affected (rowsAffected: int) =
        StatementResult(rowsAffected, [||], [||])

    /// 生の行から作る。復号済みかを検査する。
    let ofRows (rowsAffected: int) (columns: string array) (rows: Row array) =
        rows
        |> Array.map LoadedRow.create
        |> all
        |> Result.map (fun loaded ->
            StatementResult(rowsAffected, columns, loaded |> List.toArray |> Array.map _.toArray))
