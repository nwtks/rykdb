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
    let private KnownKeys =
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
        result {
            let! values =
                text.Split([| ','; ' ' |], System.StringSplitOptions.RemoveEmptyEntries)
                |> Array.fold
                    (fun acc p ->
                        result {
                            let! values = acc

                            match System.Int64.TryParse(p.Trim()) with
                            | true, v -> return v :: values
                            | _ -> return! badValue key text |> err
                        })
                    (ret [])

            return values |> List.rev |> List.toArray
        }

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
        result {
            match key with
            | "maxResultRows" ->
                let! v = parseInt64 key text
                return { options with MaxResultRows = v }
            | "maxResultBytes" ->
                let! v = parseInt64 key text
                return { options with MaxResultBytes = v }
            | "workMemBytes" ->
                let! v = parseInt64 key text
                return { options with WorkMemBytes = v }
            | "sortBufferBytes" ->
                let! v = parseInt64 key text
                return { options with SortBufferBytes = v }
            | "spillDirectory" ->
                return
                    { options with
                        SpillDirectory = Some text
                    }
            | "decorrelate" ->
                let! v = parseBool key text
                return { options with Decorrelate = v }
            | "autoAnalyzeMinChanges" ->
                let! v = parseInt64 key text

                return
                    { options with
                        AutoAnalyzeMinChanges = v
                    }
            | "maxSnapshotAge" ->
                let! v = parseInt64 key text
                return { options with MaxSnapshotAge = v }
            | "maxAutoRetries" ->
                let! v = parseInt key text
                return { options with MaxAutoRetries = v }
            | "ddlWaitTimeoutMs" ->
                let! v = parseInt64 key text
                return { options with DdlWaitTimeoutMs = v }
            | "durabilityMode" ->
                let! v = parseDurabilityMode key text
                return { options with DurabilityMode = v }
            | "commitBatchDelayMicros" ->
                let! v = parseInt key text

                return
                    { options with
                        CommitBatchDelayMicros = v
                    }
            | "blockCompression" ->
                let! v = parseCompression key text
                return { options with BlockCompression = v }
            | "blockCacheBytes" ->
                let! v = parseInt64 key text
                return { options with BlockCacheBytes = v }
            | "backgroundFlush" ->
                let! v = parseBool key text
                return { options with BackgroundFlush = v }
            | "compactionIntervalMs" ->
                let! v = parseInt key text

                return
                    { options with
                        CompactionIntervalMs = v
                    }
            | "compactionMaxBackoffMs" ->
                let! v = parseInt key text

                return
                    { options with
                        CompactionMaxBackoffMs = v
                    }
            | "compactionBytesPerSecond" ->
                let! v = parseInt64 key text

                return
                    { options with
                        CompactionBytesPerSecond = v
                    }
            | "l0SlowdownThreshold" ->
                let! v = parseInt key text
                return { options with L0SlowdownThreshold = v }
            | "l0StopThreshold" ->
                let! v = parseInt key text
                return { options with L0StopThreshold = v }
            | "maxFrozenCount" ->
                let! v = parseInt key text
                return { options with MaxFrozenCount = v }
            | "maxFrozenBytes" ->
                let! v = parseInt64 key text
                return { options with MaxFrozenBytes = v }
            | "compactionWorkers" ->
                let! v = parseInt key text
                return { options with CompactionWorkers = v }
            | "memLimitBytes" ->
                let! v = parseInt key text
                return { options with MemLimitBytes = v }
            | "l0CompactionTrigger" ->
                let! v = parseInt key text
                return { options with L0CompactionTrigger = v }
            | "maxLevelBytes" ->
                let! v = parseLevelBytes key text
                return { options with MaxLevelBytes = v }
            | "outputFileTargetBytes" ->
                let! v = parseInt64 key text

                return
                    { options with
                        OutputFileTargetBytes = v
                    }
            | "maxCompactionInputFiles" ->
                let! v = parseInt key text

                return
                    { options with
                        MaxCompactionInputFiles = v
                    }
            | _ -> return! sprintf "不明な設定キーです: %s" key |> DbError.name |> err
        }

    /// JSON配列の要素を文字列へ直す（数値と文字列だけを許す）。
    let private jsonArrayTexts (key: string) (e: System.Text.Json.JsonElement) =
        e.EnumerateArray()
        |> Seq.fold
            (fun acc x ->
                result {
                    let! parts = acc

                    match x.ValueKind with
                    | System.Text.Json.JsonValueKind.Number -> return x.GetRawText() :: parts
                    | System.Text.Json.JsonValueKind.String -> return x.GetString() :: parts
                    | _ -> return! sprintf "設定 %s の配列要素は数値または文字列でなければなりません" key |> DbError.typeError |> err
                })
            (ret [])

    /// JSONの値1つを文字列へ直す（数値は生テキスト、真偽は true/false、配列はカンマ区切り）。
    let private jsonValueText (key: string) (e: System.Text.Json.JsonElement) =
        result {
            match e.ValueKind with
            | System.Text.Json.JsonValueKind.Number -> return Some(e.GetRawText())
            | System.Text.Json.JsonValueKind.String -> return Some(e.GetString())
            | System.Text.Json.JsonValueKind.True -> return Some "true"
            | System.Text.Json.JsonValueKind.False -> return Some "false"
            | System.Text.Json.JsonValueKind.Array ->
                let! parts = jsonArrayTexts key e
                return Some(System.String.Join(",", List.rev parts))
            | _ -> return None
        }

    /// JSONオブジェクトのプロパティを (キー, 値) の列へ解析する。
    let private jsonPropertyEntries (root: System.Text.Json.JsonElement) =
        root.EnumerateObject()
        |> Seq.fold
            (fun acc p ->
                result {
                    let! entries = acc
                    let! value = jsonValueText p.Name p.Value
                    return (p.Name, value) :: entries
                })
            (ret [])

    /// 設定ファイルのJSONテキストを (キー, 値) の列へ解析する（未知キーはエラー）。
    let private parseConfigJson (text: string) =
        try
            use doc = System.Text.Json.JsonDocument.Parse text

            result {
                if doc.RootElement.ValueKind <> System.Text.Json.JsonValueKind.Object then
                    return! DbError.typeError "設定ファイルはJSONオブジェクトでなければなりません" |> err
                else
                    let! entries = jsonPropertyEntries doc.RootElement
                    let entries = List.rev entries

                    let unknown =
                        entries
                        |> List.map fst
                        |> List.filter (fun k -> not (List.contains k KnownKeys))

                    if not (List.isEmpty unknown) then
                        return!
                            sprintf "不明な設定キーです: %s" (System.String.Join(", ", unknown))
                            |> DbError.name
                            |> err
                    else
                        return entries
            }
        with :? System.Text.Json.JsonException as e ->
            sprintf "設定ファイルのJSONが不正です: %s" e.Message
            |> DbError.create ErrorKind.TypeError
            |> err

    /// 解析済みの設定項目を順に適用する。
    let private applyConfigEntries (baseOptions: SessionOptions) (entries: (string * string option) list) =
        entries
        |> List.fold
            (fun acc (key, value) ->
                result {
                    let! options = acc

                    match value with
                    | Some text -> return! applySetting options key text
                    | None -> return! badValue key "<unsupported>" |> err
                })
            (ret baseOptions)

    /// 設定ファイルを読んで、各項目を順に適用する。
    let internal fromFile (baseOptions: SessionOptions) (path: string) =
        result {
            let! text = protect (fun () -> System.IO.File.ReadAllText path)
            let! entries = parseConfigJson text
            return! applyConfigEntries baseOptions entries
        }

    /// 環境変数（`RYKDB_*`）で設定を上書きする。
    /// 既定では `System.Environment.GetEnvironmentVariable` を読む。
    let private applyEnvironmentWith (getEnv: string -> string option) (options: SessionOptions) =
        KnownKeys
        |> List.fold
            (fun acc key ->
                result {
                    let! options = acc

                    match getEnv (envKeyOf key) with
                    | Some text when not (System.String.IsNullOrWhiteSpace text) ->
                        return! applySetting options key (text.Trim())
                    | _ -> return options
                })
            (ret options)

    /// 設定ファイルと環境変数から SessionOptions を作る。
    /// 優先順位は 環境変数 > 設定ファイル > `baseOptions`。
    let load (baseOptions: SessionOptions) (configPath: string option) (getEnv: string -> string option) =
        result {
            let! options =
                match configPath with
                | Some path -> fromFile baseOptions path
                | None -> ret baseOptions

            return! applyEnvironmentWith getEnv options
        }
