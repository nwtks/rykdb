// ===========================================================================
// Observability.fs（運用観測の境界）
// ===========================================================================

module RykDb.ObservabilityTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

[<Fact>]
let ``OperationKind.name: 全種別に名前がある`` () =
    Assert.Equal("commit", OperationKind.name OperationKind.Commit)
    Assert.Equal("commit_conflict", OperationKind.name OperationKind.CommitConflict)
    Assert.Equal("flush", OperationKind.name OperationKind.Flush)
    Assert.Equal("compaction", OperationKind.name OperationKind.Compaction)
    Assert.Equal("backup", OperationKind.name OperationKind.Backup)
    Assert.Equal("verify", OperationKind.name OperationKind.Verify)
    Assert.Equal("ddl", OperationKind.name OperationKind.Ddl)
    Assert.Equal("analyze", OperationKind.name OperationKind.Analyze)

[<Fact>]
let ``Observability.record: リスナーなしでも例外にならない`` () =
    Observability.recordCount OperationKind.Commit 3L
    Observability.recordDuration OperationKind.Flush 1.5

[<Fact>]
let ``Observability.log: コールバックへ構造化ログを渡す`` () =
    let entries = System.Collections.Generic.List<LogEntry>()
    let obs = { OnLog = Some(fun e -> entries.Add e) }
    Observability.info OperationKind.Flush "flushしました" [ ("elapsedMs", box 12.5) ] obs
    Assert.Equal(1, entries.Count)
    Assert.Equal("info", entries.[0].Level)
    Assert.Equal("flush", entries.[0].Operation)
    Assert.Equal("flushしました", entries.[0].Message)

[<Fact>]
let ``Observability.log: コールバックの例外を握る`` () =
    let obs =
        {
            OnLog = Some(fun _ -> failwith "boom")
        }

    // 例外が脱出しないこと
    Observability.error OperationKind.Backup "失敗" [] obs

[<Fact>]
let ``Observability: commitとDDLとANALYZEを記録する`` () =
    withDir "obs-ops" (fun dir ->
        let entries = System.Collections.Generic.List<LogEntry>()

        let options =
            { SessionOptions.Default with
                Observability = { OnLog = Some(fun e -> entries.Add e) }
            }

        let session = ok (Session.OpenWith(dir, options))

        try
            ok (session.Execute "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
            |> ignore

            ok (session.Execute "INSERT INTO t VALUES (1, 10)") |> ignore
            ok (session.Execute "ANALYZE t") |> ignore
            Assert.Contains(entries, fun e -> e.Operation = "ddl" && e.Level = "info")
            Assert.Contains(entries, fun e -> e.Operation = "commit" && e.Level = "info")
            Assert.Contains(entries, fun e -> e.Operation = "analyze" && e.Level = "info")
        finally
            session.Close() |> ignore)

[<Fact>]
let ``DbError.codeOfKindとkindOfCode: 往復する`` () =
    for kind in
        [
            ErrorKind.SyntaxError
            ErrorKind.NameError
            ErrorKind.TypeError
            ErrorKind.ConstraintViolation
            ErrorKind.NotFound
            ErrorKind.AlreadyExists
            ErrorKind.CapacityError
            ErrorKind.CorruptionError
            ErrorKind.ConflictError
            ErrorKind.IoError
            ErrorKind.Cancelled
            ErrorKind.InternalError
        ] do
        Assert.Equal(kind, DbError.kindOfCode (DbError.codeOfKind kind))

[<Fact>]
let ``DbError.create: 安定コードを持つ`` () =
    let e = DbError.create ErrorKind.ConflictError "競合"
    Assert.Equal("RYKDB_CONFLICT", e.Code)
    Assert.Equal(ErrorKind.ConflictError, DbError.kindOfCode e.Code)
