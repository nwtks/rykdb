// ===========================================================================
// SessionConfig — 設定ファイル（JSON）と環境変数から SessionOptions を作る。
// 依存: DbError / SessionOptions
//
// 設定ファイルはフラットなJSONオブジェクト（例: {"memLimitBytes": 134217728}）。
// 環境変数は `RYKDB_` + キーのUPPER_SNAKE（例: RYKDB_MEM_LIMIT_BYTES）。
// 優先順位は 環境変数 > 設定ファイル > 呼び出し側が渡した既定値。
// ===========================================================================

namespace RykDb.Core

module SessionConfig =
    /// 環境変数の接頭辞。
    [<Literal>]
    let private EnvPrefix = "RYKDB_"

    /// JSONキー（camelCase）から環境変数名を作る（例: maxResultRows -> RYKDB_MAX_RESULT_ROWS）。
    let private envKeyOf (jsonKey: string) =
        let sb = System.Text.StringBuilder EnvPrefix

        jsonKey
        |> Seq.iteri (fun i c ->
            if System.Char.IsUpper c && i > 0 then
                sb.Append '_' |> ignore

            sb.Append(System.Char.ToUpperInvariant c) |> ignore)

        sb.ToString()

    /// 対応する設定キー（JSON名）。未知キーはエラーにする。
    let private knownKeys =
        [
            "maxResultRows"
            "maxResultBytes"
            "workMemBytes"
            "sortBufferBytes"
            "spillDirectory"
            "decorrelate"
            "autoAnalyzeMinChanges"
            "maxSnapshotAge"
            "maxAutoRetries"
            "ddlWaitTimeoutMs"
            "durabilityMode"
            "commitBatchDelayMicros"
            "blockCompression"
            "blockCacheBytes"
            "backgroundFlush"
            "compactionIntervalMs"
            "compactionMaxBackoffMs"
            "compactionBytesPerSecond"
            "l0SlowdownThreshold"
            "l0StopThreshold"
            "maxFrozenCount"
            "maxFrozenBytes"
            "compactionWorkers"
            "memLimitBytes"
            "l0CompactionTrigger"
            "maxLevelBytes"
            "outputFileTargetBytes"
            "maxCompactionInputFiles"
        ]

    /// 値が不正なときのエラー。
    let private badValue (key: string) (text: string) =
        sprintf "設定 %s の値が不正です: %s" key text |> DbError.typeError

    /// 整数設定値をパースする。
    let private parseInt (key: string) (text: string) =
        match System.Int32.TryParse text with
        | true, v -> ret v
        | _ -> badValue key text |> err

    /// 64bit整数設定値をパースする。
    let private parseInt64 (key: string) (text: string) =
        match System.Int64.TryParse text with
        | true, v -> ret v
        | _ -> badValue key text |> err

    /// 真偽設定値をパースする。
    let private parseBool (key: string) (text: string) =
        match System.Boolean.TryParse text with
        | true, v -> ret v
        | _ -> badValue key text |> err

    /// レベルごとのバイト上限配列をパースする。
    let private parseLevelBytes (key: string) (text: string) =
        let parts = text.Split([| ','; ' ' |], System.StringSplitOptions.RemoveEmptyEntries)

        parts
        |> Array.fold
            (fun acc p ->
                acc
                >>= fun values ->
                    match System.Int64.TryParse(p.Trim()) with
                    | true, v -> ret (v :: values)
                    | _ -> badValue key text |> err)
            (ret [])
        |> Result.map List.rev
        |> Result.map List.toArray

    /// 永続化モードをパースする。
    let private parseDurabilityMode (key: string) (text: string) =
        match text.Trim().ToLowerInvariant() with
        | "full" -> ret DurabilityMode.Full
        | "normal" -> ret DurabilityMode.Normal
        | "off" -> ret DurabilityMode.Off
        | _ -> badValue key text |> err

    /// ブロック圧縮方式をパースする。
    let private parseCompression (key: string) (text: string) =
        match text.Trim().ToLowerInvariant() with
        | "none" -> ret BlockCompression.None
        | "deflate" -> ret BlockCompression.Deflate
        | "brotli" -> ret BlockCompression.Brotli
        | _ -> badValue key text |> err

    /// 1項目を適用する。
    let private applySetting (options: SessionOptions) (key: string) (text: string) =
        match key with
        | "maxResultRows" -> parseInt64 key text |> Result.map (fun v -> { options with MaxResultRows = v })
        | "maxResultBytes" -> parseInt64 key text |> Result.map (fun v -> { options with MaxResultBytes = v })
        | "workMemBytes" -> parseInt64 key text |> Result.map (fun v -> { options with WorkMemBytes = v })
        | "sortBufferBytes" ->
            parseInt64 key text
            |> Result.map (fun v -> { options with SortBufferBytes = v })
        | "spillDirectory" ->
            ret
                { options with
                    SpillDirectory = Some text
                }
        | "decorrelate" -> parseBool key text |> Result.map (fun v -> { options with Decorrelate = v })
        | "autoAnalyzeMinChanges" ->
            parseInt64 key text
            |> Result.map (fun v ->
                { options with
                    AutoAnalyzeMinChanges = v
                })
        | "maxSnapshotAge" -> parseInt64 key text |> Result.map (fun v -> { options with MaxSnapshotAge = v })
        | "maxAutoRetries" -> parseInt key text |> Result.map (fun v -> { options with MaxAutoRetries = v })
        | "ddlWaitTimeoutMs" ->
            parseInt64 key text
            |> Result.map (fun v -> { options with DdlWaitTimeoutMs = v })
        | "durabilityMode" ->
            parseDurabilityMode key text
            |> Result.map (fun v -> { options with DurabilityMode = v })
        | "commitBatchDelayMicros" ->
            parseInt key text
            |> Result.map (fun v ->
                { options with
                    CommitBatchDelayMicros = v
                })
        | "blockCompression" ->
            parseCompression key text
            |> Result.map (fun v -> { options with BlockCompression = v })
        | "blockCacheBytes" ->
            parseInt64 key text
            |> Result.map (fun v -> { options with BlockCacheBytes = v })
        | "backgroundFlush" -> parseBool key text |> Result.map (fun v -> { options with BackgroundFlush = v })
        | "compactionIntervalMs" ->
            parseInt key text
            |> Result.map (fun v ->
                { options with
                    CompactionIntervalMs = v
                })
        | "compactionMaxBackoffMs" ->
            parseInt key text
            |> Result.map (fun v ->
                { options with
                    CompactionMaxBackoffMs = v
                })
        | "compactionBytesPerSecond" ->
            parseInt64 key text
            |> Result.map (fun v ->
                { options with
                    CompactionBytesPerSecond = v
                })
        | "l0SlowdownThreshold" ->
            parseInt key text
            |> Result.map (fun v -> { options with L0SlowdownThreshold = v })
        | "l0StopThreshold" -> parseInt key text |> Result.map (fun v -> { options with L0StopThreshold = v })
        | "maxFrozenCount" -> parseInt key text |> Result.map (fun v -> { options with MaxFrozenCount = v })
        | "maxFrozenBytes" -> parseInt64 key text |> Result.map (fun v -> { options with MaxFrozenBytes = v })
        | "compactionWorkers" ->
            parseInt key text
            |> Result.map (fun v -> { options with CompactionWorkers = v })
        | "memLimitBytes" -> parseInt key text |> Result.map (fun v -> { options with MemLimitBytes = v })
        | "l0CompactionTrigger" ->
            parseInt key text
            |> Result.map (fun v -> { options with L0CompactionTrigger = v })
        | "maxLevelBytes" ->
            parseLevelBytes key text
            |> Result.map (fun v -> { options with MaxLevelBytes = v })
        | "outputFileTargetBytes" ->
            parseInt64 key text
            |> Result.map (fun v ->
                { options with
                    OutputFileTargetBytes = v
                })
        | "maxCompactionInputFiles" ->
            parseInt key text
            |> Result.map (fun v ->
                { options with
                    MaxCompactionInputFiles = v
                })
        | _ -> sprintf "不明な設定キーです: %s" key |> DbError.name |> err

    /// JSONの値1つを文字列へ直す（数値は生テキスト、真偽は true/false、配列はカンマ区切り）。
    let private jsonValueText (key: string) (e: System.Text.Json.JsonElement) =
        match e.ValueKind with
        | System.Text.Json.JsonValueKind.Number -> ret (Some(e.GetRawText()))
        | System.Text.Json.JsonValueKind.String -> ret (Some(e.GetString()))
        | System.Text.Json.JsonValueKind.True -> ret (Some "true")
        | System.Text.Json.JsonValueKind.False -> ret (Some "false")
        | System.Text.Json.JsonValueKind.Array ->
            e.EnumerateArray()
            |> Seq.fold
                (fun acc x ->
                    acc
                    >>= fun parts ->
                        match x.ValueKind with
                        | System.Text.Json.JsonValueKind.Number -> ret (x.GetRawText() :: parts)
                        | System.Text.Json.JsonValueKind.String -> ret (x.GetString() :: parts)
                        | _ -> sprintf "設定 %s の配列要素は数値または文字列でなければなりません" key |> DbError.typeError |> err)
                (ret [])
            |> Result.map (fun parts -> Some(System.String.Join(",", List.rev parts)))
        | _ -> ret None

    /// 設定ファイルのJSONテキストを (キー, 値) の列へ解析する（未知キーはエラー）。
    let private parseConfigJson (text: string) =
        try
            use doc = System.Text.Json.JsonDocument.Parse text

            if doc.RootElement.ValueKind <> System.Text.Json.JsonValueKind.Object then
                DbError.typeError "設定ファイルはJSONオブジェクトでなければなりません" |> err
            else
                doc.RootElement.EnumerateObject()
                |> Seq.fold
                    (fun acc p ->
                        acc
                        >>= fun entries ->
                            jsonValueText p.Name p.Value
                            |> Result.map (fun value -> (p.Name, value) :: entries))
                    (ret [])
                |> Result.map List.rev
                >>= fun entries ->
                    let unknown =
                        entries
                        |> List.map fst
                        |> List.filter (fun k -> not (List.contains k knownKeys))

                    if not (List.isEmpty unknown) then
                        sprintf "不明な設定キーです: %s" (System.String.Join(", ", unknown))
                        |> DbError.name
                        |> err
                    else
                        ret entries
        with :? System.Text.Json.JsonException as e ->
            sprintf "設定ファイルのJSONが不正です: %s" e.Message
            |> DbError.create ErrorKind.TypeError
            |> err

    /// 解析済みの設定項目を順に適用する。
    let private applyConfigEntries (baseOptions: SessionOptions) (entries: (string * string option) list) =
        entries
        |> List.fold
            (fun acc (key, value) ->
                acc
                >>= fun options ->
                    match value with
                    | Some text -> applySetting options key text
                    | None -> badValue key "<unsupported>" |> err)
            (ret baseOptions)

    /// 設定ファイルを読んで、各項目を順に適用する。
    let internal fromFile (baseOptions: SessionOptions) (path: string) =
        protect (fun () -> System.IO.File.ReadAllText path)
        >>= parseConfigJson
        >>= applyConfigEntries baseOptions

    /// 環境変数（`RYKDB_*`）で設定を上書きする。
    /// 既定では `System.Environment.GetEnvironmentVariable` を読む。
    let private applyEnvironmentWith (getEnv: string -> string option) (options: SessionOptions) =
        knownKeys
        |> List.fold
            (fun acc key ->
                acc
                >>= fun options ->
                    match getEnv (envKeyOf key) with
                    | Some text when not (System.String.IsNullOrWhiteSpace text) ->
                        applySetting options key (text.Trim())
                    | _ -> ret options)
            (ret options)

    /// 設定ファイルと環境変数から SessionOptions を作る。
    /// 優先順位は 環境変数 > 設定ファイル > `baseOptions`。
    let load (baseOptions: SessionOptions) (configPath: string option) (getEnv: string -> string option) =
        match configPath with
        | Some path -> fromFile baseOptions path
        | None -> ret baseOptions
        >>= applyEnvironmentWith getEnv
