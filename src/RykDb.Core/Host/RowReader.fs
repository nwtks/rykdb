// ===========================================================================
// RowReader — SELECT結果を1行ずつ読むリーダーと読み取り状態。
// 依存: DbError / LoadedRow / Op / SqlValue
// ===========================================================================

namespace RykDb.Core

/// `RowReader` の読み取り状態。
/// <remarks>
/// 「読んでいる / 読み終えた / 閉じた」を1つの値で表す。
/// `Reading` だけが走査とsnapshotを保持している（他2状態は解放済み）。
/// </remarks>
[<NoEquality; NoComparison>]
type private RowReaderState =
    /// 読み取り中。
    | Reading of Op
    /// 読み取りを終えた（リソースは解放済み）。
    | Exhausted
    /// `Dispose` / 読み取りエラーでリソースを解放した。
    | Closed

/// SELECT結果を1行ずつ読むリーダー。
/// <remarks>
/// `Session.TryOpenReader` が返す。
/// 読み終わるか `Dispose` するまでsnapshotと走査リソースを保持する。
/// 1つのインスタンスを複数スレッドから同時に使ってはならない。
/// </remarks>
type RowReader internal (columns: string array, op: Op, release: unit -> unit) =
    /// リーダーの状態（Reading / Exhausted / Closed）。
    let mutable state = Reading op

    /// リソースを解放して次の状態にする。
    /// `Reading` 以外（既に解放済み）なら何もしないので、
    /// `release` は1回しか呼ばれない。
    let releaseTo (next: RowReaderState) =
        match state with
        | Reading _ ->
            state <- next
            release ()
        | Exhausted
        | Closed -> ()

    /// 列名。
    member _.Columns = columns

    /// 次の行を読む。
    /// 終端では `Ok None` を返し、リソースを自動で解放する。
    /// 明示的に `Dispose` した後に呼ぶとエラーになる。
    member _.TryRead() =
        match state with
        | Exhausted -> ret None
        | Closed -> err (DbError.internalError "RowReaderは閉じられています")
        | Reading current ->
            match Op.next current with
            | OpStep.OpError e ->
                releaseTo Closed
                err e
            | OpStep.OpDone ->
                releaseTo Exhausted
                ret None
            | OpStep.OpRow(row, nxt) ->
                match LoadedRow.create (SqlValue.copyRow row) with
                | Error e ->
                    releaseTo Closed
                    err e
                | Ok loaded ->
                    state <- Reading nxt
                    ret (Some loaded)

    /// ファイナライザ（リソースを解放する）。
    override _.Finalize() =
        try
            releaseTo Closed
        with _ ->
            ()

    interface System.IDisposable with
        /// リソースを解放し、ファイナライザを抑制する。
        member this.Dispose() =
            releaseTo Closed
            System.GC.SuppressFinalize this
