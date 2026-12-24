// ===========================================================================
// SessionConfig — 設定ファイル（JSON）と環境変数
// ===========================================================================

module RykDb.SessionConfigTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private withConfigFile (tag: string) (content: string) (f: string -> unit) =
    withDir tag (fun dir ->
        let path = System.IO.Path.Combine(dir, "config.json")
        System.IO.File.WriteAllText(path, content)
        f path)

[<Fact>]
let ``SessionConfig.fromFile: JSONの項目を反映する`` () =
    withConfigFile
        "cfg-file"
        """{"memLimitBytes": 1048576, "compactionWorkers": 2, "backgroundFlush": false, "durabilityMode": "normal"}"""
        (fun path ->
            let loaded = ok (SessionConfig.fromFile SessionOptions.Default path)
            Assert.Equal(1048576, loaded.MemLimitBytes)
            Assert.Equal(2, loaded.CompactionWorkers)
            Assert.False loaded.BackgroundFlush
            Assert.Equal(DurabilityMode.Normal, loaded.DurabilityMode))

[<Fact>]
let ``SessionConfig.fromFile: 配列のmaxLevelBytesを読む`` () =
    withConfigFile "cfg-levels" """{"maxLevelBytes": [0, 1000, 2000, 3000, 4000, 5000, 6000]}""" (fun path ->
        let loaded = ok (SessionConfig.fromFile SessionOptions.Default path)
        Assert.Equal<int64 array>([| 0L; 1000L; 2000L; 3000L; 4000L; 5000L; 6000L |], loaded.MaxLevelBytes))

[<Fact>]
let ``SessionConfig.fromFile: 未知のキーはエラー`` () =
    withConfigFile "cfg-unknown" """{"unknownSetting": 1}""" (fun path ->
        match SessionConfig.fromFile SessionOptions.Default path with
        | Error e -> Assert.Equal(ErrorKind.NameError, e.Kind)
        | Ok _ -> Assert.Fail "未知のキーはエラーになるはず")

[<Fact>]
let ``SessionConfig.fromFile: 型が不正な値はエラー`` () =
    withConfigFile "cfg-bad-value" """{"memLimitBytes": "abc"}""" (fun path ->
        match SessionConfig.fromFile SessionOptions.Default path with
        | Error e -> Assert.Equal(ErrorKind.TypeError, e.Kind)
        | Ok _ -> Assert.Fail "不正な値はエラーになるはず")

[<Fact>]
let ``SessionConfig.fromFile: 配列要素の型が不正ならエラー`` () =
    withConfigFile "cfg-bad-array" """{"maxLevelBytes": [true]}""" (fun path ->
        match SessionConfig.fromFile SessionOptions.Default path with
        | Error e -> Assert.Equal(ErrorKind.TypeError, e.Kind)
        | Ok _ -> Assert.Fail "配列要素の型が不正ならエラーになるはず")

[<Fact>]
let ``SessionConfig.fromFile: 存在しないファイルはエラー`` () =
    withDir "cfg-missing" (fun dir ->
        let path = System.IO.Path.Combine(dir, "nope.json")

        match SessionConfig.fromFile SessionOptions.Default path with
        | Error _ -> ()
        | Ok _ -> Assert.Fail "存在しないファイルはエラーになるはず")

[<Fact>]
let ``SessionConfig.load: 環境変数が設定ファイルより優先される`` () =
    withConfigFile "cfg-priority" """{"memLimitBytes": 111, "blockCacheBytes": 222}""" (fun path ->
        let getEnv name =
            if name = "RYKDB_MEM_LIMIT_BYTES" then Some "333" else None

        let loaded = ok (SessionConfig.load SessionOptions.Default (Some path) getEnv)
        Assert.Equal(333, loaded.MemLimitBytes)
        Assert.Equal(222L, loaded.BlockCacheBytes))
