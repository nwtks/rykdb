// ===========================================================================
// StorageEngineRead — StorageEngineの読み取り経路。
// 依存: EngineScan / FileMetaData / Memtable / SqlValue / SstEntry / SstReader / Version
//
// 探索は「memtable -> L0（新しい順）-> L1以降（レベル順）」の順。
// 各ステップでBloom filterとVersionSetのkey rangeで枝刈りする。
// 可視性（SeqNo <= snapshot）はgetAtMaskedとEngineScanのvisibleフィルタで判定する。
// ===========================================================================

namespace RykDb.Core

module internal StorageEngineRead =
    /// バックグラウンドcompaction用の走査。
    /// ファイルの先頭から全件を遅延して読む。
    /// compactionはキー・SeqNo・削除タグしか見ないので、値は復号せずスライスのまま渡す。
    let openScan (dir: string) (f: FileMetaData) =
        FileMetaData.readInfo dir f
        >>= fun info -> ret (SstRange.rangeScanPartialRaw [||] 0 info)

    /// ファイルの読み取り用メタデータを引き、キャッシュを紐づける。
    let private readInfoIn (f: FileMetaData) (engine: StorageEngine) =
        FileMetaData.readInfo engine.Dir f
        |> Result.map (fun info ->
            { info with
                Cache = Some engine.Runtime.Cache
            })

    /// 1ファイルを列マスク付きでルックアップする。
    let private lookupAtMasked
        (key: byte array)
        (mask: Mask)
        (visible: uint64 option)
        (engine: StorageEngine)
        (f: FileMetaData)
        =
        readInfoIn f engine >>= SstLookup.lookupMasked key mask visible

    /// 列マスク付きポイントルックアップのファイル走査本体。
    [<TailCall>]
    let rec private probeAtMasked (key: byte array) (mask: Mask) (visible: uint64 option) (engine: StorageEngine) =
        function
        | [] -> ret None
        | f :: rest ->
            match lookupAtMasked key mask visible engine f with
            | Ok(Some e) -> ret (Some e)
            | Ok None -> probeAtMasked key mask visible engine rest
            | Error e -> err e

    /// memtableの行へ列マスクを適用する。
    let private maskedMemEntry (mask: Mask) (e: Entry) =
        SstEntry.make e.Key e.SeqNo (e.Value |> ValueOption.map (Row.maskRow mask))

    /// このengineが読むmemtable（active + 凍結、新しい順）。
    let private memsOf (engine: StorageEngine) =
        engine.Mem :: (engine.Frozen |> List.rev |> List.map _.Mem)

    /// 複数memtableから可視な最新版を選ぶループ本体。
    [<TailCall>]
    let rec private visibleMemEntryLoop (key: byte array) (visible: uint64 option) (best: Entry option) =
        function
        | [] -> best
        | mem :: rest ->
            match Memtable.getVisible key visible mem with
            | Some e ->
                match best with
                | Some b when b.SeqNo >= e.SeqNo -> visibleMemEntryLoop key visible best rest
                | _ -> visibleMemEntryLoop key visible (Some e) rest
            | None -> visibleMemEntryLoop key visible best rest

    /// active + 凍結memtableから可視版を引く。
    let private visibleMemEntry (key: byte array) (visible: uint64 option) (engine: StorageEngine) =
        visibleMemEntryLoop key visible None (memsOf engine)

    /// 列マスク付きのポイントルックアップ。
    let getAtMasked (key: byte array) (mask: Mask) (visible: uint64 option) (engine: StorageEngine) =
        match visibleMemEntry key visible engine with
        | Some e -> ret (Some(maskedMemEntry mask e))
        | None ->
            Version.filesForPointLookup key engine.Version
            |> probeAtMasked key mask visible engine

    /// 1ファイル分のキーをまとめて引き、見つからなかったキーを次の候補へ回す。
    let private probeGroupMasked
        (results: SstEntry option array)
        (mask: Mask)
        (visible: uint64 option)
        (engine: StorageEngine)
        (items: (FileMetaData * (int * byte array * FileMetaData list)) list)
        (work: (int * byte array * FileMetaData list) list)
        =
        match items with
        | [] -> ret work
        | (f, _) :: _ ->
            let entries = items |> List.map snd
            let batchKeys = entries |> List.map (fun (_, key, _) -> key) |> List.toArray

            readInfoIn f engine
            >>= fun info ->
                SstLookupMany.lookupManyMasked batchKeys mask visible info
                >>= fun found ->
                    List.zip entries (found |> Array.toList)
                    |> List.fold
                        (fun acc2 ((i, key, rest), e) ->
                            acc2
                            >>= (fun acc3 ->
                                match e with
                                | Some entry ->
                                    results.[i] <- Some entry
                                    ret acc3
                                | None ->
                                    match rest with
                                    | [] -> ret acc3
                                    | _ -> ret ((i, key, rest) :: acc3)))
                        (ret work)

    /// 1ラウンドのファイル走査（ミスしたキーを次の候補ファイルへ回す）。
    let private probeFilesMaskedRound
        (results: SstEntry option array)
        (mask: Mask)
        (visible: uint64 option)
        (engine: StorageEngine)
        (work: (int * byte array * FileMetaData list) list)
        =
        work
        |> List.choose (fun (i, key, files) ->
            match files with
            | f :: rest -> Some(f, (i, key, rest))
            | [] -> None)
        |> List.groupBy (fun (f, _) -> f.FileNumber)
        |> List.fold (fun acc (_, items) -> acc >>= probeGroupMasked results mask visible engine items) (ret [])

    /// 候補ファイルごとにキーをまとめて引き、ミスしたキーは次の候補ファイルへ進める。
    [<TailCall>]
    let rec private probeFilesMasked
        (results: SstEntry option array)
        (mask: Mask)
        (visible: uint64 option)
        (engine: StorageEngine)
        (work: (int * byte array * FileMetaData list) list)
        =
        match probeFilesMaskedRound results mask visible engine work with
        | Ok [] -> ret results
        | Ok nextWork -> probeFilesMasked results mask visible engine nextWork
        | Error e -> err e

    /// 複数キーのポイントルックアップ。
    /// まず全キーをmemtableで引き、残りは候補ファイルごとにまとめてブロック単位で引く
    /// （同じファイルに入るキーは `SstLookupMany.lookupManyMasked` で1回のブロック読みへ集約する）。
    let getManyMasked (keys: byte array array) (mask: Mask) (visible: uint64 option) (engine: StorageEngine) =
        let results = Array.zeroCreate<SstEntry option> keys.Length

        keys
        |> Array.mapi (fun i key ->
            match visibleMemEntry key visible engine with
            | Some e ->
                results.[i] <- Some(maskedMemEntry mask e)
                None
            | None -> Some(i, key, Version.filesForPointLookup key engine.Version))
        |> Array.choose id
        |> Array.toList
        |> probeFilesMasked results mask visible engine

    /// 範囲ルックアップ。
    let private scanAtWith
        (startKey: byte array)
        (limit: int)
        (maskOpt: Mask option)
        (visible: uint64 option)
        (engine: StorageEngine)
        =
        EngineScan.scanAtWithMemsWithCache
            engine.Dir
            engine.Version
            (memsOf engine)
            startKey
            limit
            maskOpt
            visible
            (Some engine.Runtime.Cache)

    /// 範囲ルックアップ（`needsValues = true` なら値を復号し、falseなら空の行を返す）。
    let scanAtValues (startKey: byte array) (limit: int) (visible: uint64 option) (needsValues: bool) =
        scanAtWith startKey limit (if needsValues then None else Some [||]) visible

    /// 範囲ルックアップ（列マスクに従って必要な列だけ復号する）。
    let scanAtMasked (startKey: byte array) (limit: int) (mask: Mask) = scanAtWith startKey limit (Some mask)

    /// 末尾からの逆順ルックアップ。
    let private scanDescAtWith
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (maskOpt: Mask option)
        (visible: uint64 option)
        (engine: StorageEngine)
        =
        EngineScan.scanDescAtWithMemsWithCache
            engine.Dir
            engine.Version
            (memsOf engine)
            startKey
            endKey
            limit
            maskOpt
            visible
            (Some engine.Runtime.Cache)

    /// 末尾からの逆順ルックアップ（`needsValues = false` なら値を復号しない）。
    let scanDescAtValues
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (visible: uint64 option)
        (needsValues: bool)
        (engine: StorageEngine)
        =
        scanDescAtWith startKey endKey limit (if needsValues then None else Some [||]) visible engine

    /// 末尾からの逆順ルックアップ（列マスク付き）。
    let scanDescAtMasked
        (startKey: byte array option)
        (endKey: byte array option)
        (limit: int)
        (mask: Mask)
        (visible: uint64 option)
        (engine: StorageEngine)
        =
        scanDescAtWith startKey endKey limit (Some mask) visible engine
