// ===========================================================================
// CoordinatorPins — 公開状態CAS・ファイル番号採番・Version/ファイルのpin管理。
// 依存: Version
// ===========================================================================

namespace RykDb.Core

/// VersionCoordinatorの共通処理。
/// 公開状態CAS・ファイル番号採番・ファイル/Versionのpin・retire・release・sweep。
module internal CoordinatorPins =
    /// `disposableOnce` が解放済みかを持つキー。
    [<Literal>]
    let private OnceGuardKey = "done"

    /// installGateを取ってfを実行する。
    let withGate (installGate: System.Threading.SemaphoreSlim) (f: unit -> 'T) =
        installGate.Wait()

        try
            f ()
        finally
            installGate.Release() |> ignore

    /// CASで公開する次の状態を作る。
    let private nextPublishedStateOf (update: PublishedState -> PublishedState) (current: PublishedState) =
        let updated =
            update
                { current with
                    Generation = current.Generation + 1L
                }

        { updated with
            Version =
                { updated.Version with
                    NextFileNumber = max updated.Version.NextFileNumber current.Version.NextFileNumber
                }
        }

    /// 状態をCASで更新するループ本体。
    [<TailCall>]
    let rec publish
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        (update: PublishedState -> PublishedState)
        =
        let current = stateCell.[stateKey]
        let next = nextPublishedStateOf update current

        if stateCell.TryUpdate(stateKey, next, current) then
            next
        else
            publish stateCell stateKey update

    /// ファイル番号を進めた状態。
    let private stateWithNextFileNumberOf (current: PublishedState) (number: FileNumber) =
        { current with
            Version =
                { current.Version with
                    NextFileNumber = number + 1L
                }
        }

    /// ファイル番号を1つ予約するループ本体。
    [<TailCall>]
    let rec allocateFileNumber
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        =
        let current = stateCell.[stateKey]
        let number = current.Version.NextFileNumber
        let next = stateWithNextFileNumberOf current number

        if stateCell.TryUpdate(stateKey, next, current) then
            number
        else
            allocateFileNumber stateCell stateKey

    /// pin数を1増やしたファイル状態。
    let private pinnedFileStateOf (state: FileRefState) = { state with Pins = state.Pins + 1 }

    /// 新規pinのファイル状態。
    let private initialPinnedFile = { Pins = 1; Retired = false }

    /// ファイルのpin数を増やすループ本体。
    [<TailCall>]
    let rec private pinFile
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        =
        match fileRefs.TryGetValue fileNumber with
        | true, state ->
            if not (fileRefs.TryUpdate(fileNumber, pinnedFileStateOf state, state)) then
                pinFile fileRefs fileNumber
        | false, _ ->
            if not (fileRefs.TryAdd(fileNumber, initialPinnedFile)) then
                pinFile fileRefs fileNumber

    /// pin数を1増やしたVersion参照数。
    let private bumpedPinCountOf (count: int) = count + 1

    /// Versionの参照を増やすループ本体。
    [<TailCall>]
    let rec private pinVersion
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (version: Version)
        =
        match versionPins.TryGetValue version with
        | true, count ->
            if not (versionPins.TryUpdate(version, bumpedPinCountOf count, count)) then
                pinVersion versionPins fileRefs version
        | false, _ ->
            if versionPins.TryAdd(version, 1) then
                Version.allFiles version |> List.iter (fun f -> pinFile fileRefs f.FileNumber)
            else
                pinVersion versionPins fileRefs version

    /// pin数を1減らしたファイル状態。
    let private unpinnedFileStateOf (state: FileRefState) = { state with Pins = state.Pins - 1 }

    /// pin数0のファイル状態。
    let private zeroPinnedFileStateOf (state: FileRefState) = { state with Pins = 0 }

    /// retired済み・pin0のファイル状態。
    let private retiredEmptyFile = { Pins = 0; Retired = true }

    /// 参照状態を削除してファイルを消す（失敗したらretired状態で戻す）。
    let private deleteRemovedFileOf
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        (state: FileRefState)
        =
        if fileRefs.TryRemove(System.Collections.Generic.KeyValuePair(fileNumber, state)) then
            if not (deleteFile fileNumber) then
                fileRefs.TryAdd(fileNumber, retiredEmptyFile) |> ignore

            true
        else
            false

    /// retiredファイルを削除し、失敗したら状態を戻す。
    let private removeRetiredFile
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        (state: FileRefState)
        =
        deleteRemovedFileOf deleteFile fileRefs fileNumber (zeroPinnedFileStateOf state)

    /// ファイルの参照を減らすループ本体。
    [<TailCall>]
    let rec private releaseFile
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        =
        match fileRefs.TryGetValue fileNumber with
        | true, state ->
            if state.Pins <= 0 then
                false
            elif not (fileRefs.TryUpdate(fileNumber, unpinnedFileStateOf state, state)) then
                releaseFile deleteFile fileRefs fileNumber
            elif state.Pins > 1 then
                false
            elif state.Retired then
                removeRetiredFile deleteFile fileRefs fileNumber state
            else
                fileRefs.TryRemove(System.Collections.Generic.KeyValuePair(fileNumber, zeroPinnedFileStateOf state))
                |> ignore

                false
        | false, _ -> false

    /// retiredにしたファイル状態。
    let private retiredFileStateOf (state: FileRefState) = { state with Retired = true }

    /// ファイルをretiredにするループ本体。
    [<TailCall>]
    let rec retireFile
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (fileNumber: FileNumber)
        =
        match fileRefs.TryGetValue fileNumber with
        | true, state ->
            if state.Retired then
                ()
            elif not (fileRefs.TryUpdate(fileNumber, retiredFileStateOf state, state)) then
                retireFile fileRefs fileNumber
        | false, _ ->
            if not (fileRefs.TryAdd(fileNumber, retiredEmptyFile)) then
                retireFile fileRefs fileNumber

    /// retiredかつ参照0のファイル1つを削除する。
    let private sweepOneFile
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (pair: System.Collections.Generic.KeyValuePair<FileNumber, FileRefState>)
        =
        if pair.Value.Retired && pair.Value.Pins = 0 then
            deleteRemovedFileOf deleteFile fileRefs pair.Key pair.Value |> ignore

    /// retiredかつ参照0のファイルを削除する（失敗したら次回に再試行）。
    let sweepFiles
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        =
        fileRefs.ToArray() |> Array.iter (sweepOneFile deleteFile fileRefs)

    /// Version参照数を1減らす。
    let private decrementedPinCountOf (count: int) = count - 1

    /// Versionの全ファイル参照を解放してsweepする。
    let private releaseVersionFiles
        (deleteFile: FileNumber -> bool)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (version: Version)
        =
        Version.allFiles version
        |> List.iter (fun f -> releaseFile deleteFile fileRefs f.FileNumber |> ignore)

        sweepFiles deleteFile fileRefs

    /// Versionの参照を減らすループ本体。
    [<TailCall>]
    let rec private releaseVersion
        (deleteFile: FileNumber -> bool)
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (version: Version)
        =
        match versionPins.TryGetValue version with
        | true, count when count > 1 ->
            if not (versionPins.TryUpdate(version, decrementedPinCountOf count, count)) then
                releaseVersion deleteFile versionPins fileRefs version
        | true, 1 ->
            if versionPins.TryRemove(System.Collections.Generic.KeyValuePair(version, 1)) then
                releaseVersionFiles deleteFile fileRefs version
            else
                releaseVersion deleteFile versionPins fileRefs version
        | _ -> ()

    /// 二重Disposeで参照数を2回減らさないための1回限りの解放。
    let private disposableOnce (release: unit -> unit) =
        let guard = System.Collections.Concurrent.ConcurrentDictionary<string, bool>()

        { new System.IDisposable with
            member _.Dispose() =
                if guard.TryAdd(OnceGuardKey, true) then
                    release ()
        }

    /// 現在状態をpinしたleaseを作る。
    let private leaseForStateOf
        (deleteFile: FileNumber -> bool)
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        (state: PublishedState)
        =
        state, disposableOnce (fun () -> releaseVersion deleteFile versionPins fileRefs state.Version)

    /// 現在Versionをpinしたleaseを取得するループ本体。
    [<TailCall>]
    let rec acquireCall
        (deleteFile: FileNumber -> bool)
        (stateCell: System.Collections.Concurrent.ConcurrentDictionary<string, PublishedState>)
        (stateKey: string)
        (versionPins: System.Collections.Concurrent.ConcurrentDictionary<Version, int>)
        (fileRefs: System.Collections.Concurrent.ConcurrentDictionary<FileNumber, FileRefState>)
        =
        let state = stateCell.[stateKey]
        pinVersion versionPins fileRefs state.Version

        if obj.ReferenceEquals(stateCell.[stateKey], state) then
            leaseForStateOf deleteFile versionPins fileRefs state
        else
            releaseVersion deleteFile versionPins fileRefs state.Version
            acquireCall deleteFile stateCell stateKey versionPins fileRefs
