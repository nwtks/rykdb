// ===========================================================================
// PlanExplain.fsのテスト（論理木のEXPLAIN行組み立て）
// ===========================================================================

module RykDb.PlanExplainTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

let private exec (s: Session) (sql: string) = ok (s.Execute sql) |> ignore

let private seed (s: Session) (table: string) (count: int) =
    let values =
        [ for i in 0 .. count - 1 -> sprintf "(%d, %d)" i i ] |> String.concat ", "

    exec s (sprintf "INSERT INTO %s VALUES %s" table values)

let private numberAfter (key: string) (line: string) =
    let m = System.Text.RegularExpressions.Regex.Match(line, key + "=([0-9]+)")
    if m.Success then Some(int64 m.Groups.[1].Value) else None

[<Fact>]
let ``PlanExplain.explain: 論理木を1行1ノードで表示する`` () =
    withStore "pl-explain" (fun store ->
        let ctx = ctxOf store

        let stmt =
            selectOf
                [ { Expression = Expr.Star; Alias = None } ]
                (Some { Name = "people"; Alias = None })
                []
                (Some(Expr.Binary(BinaryOp.Gt, pCol "age", Expr.Literal(Literal.Int 30L))))

        let tree = ok (PlanBuilder.buildLogicalWith ctx stmt Map.empty)

        Assert.Equal<string list>(
            [ "Project(*)"; "  Filter((people.age > 30))"; "    Scan(people, SeqScan)" ],
            PlanExplain.explain tree Schema.Empty ctx
        ))

/// 4表の較正ケース。DPと貪欲で計画が分かれ、推定行数が実測と一致し、
/// 推定I/Oが繰り返し走査を反映することを固定する（時間は計測しない）。
[<Fact>]
let ``PlanExplain.explainWithCounts: 較正ケースで計画・推定行数・推定I/Oを比較する`` () =
    withDir "pl-calib" (fun dir ->
        let session = ok (Session.OpenWithSync(dir, SessionOptions.Default))

        try
            for table in [ "j1"; "j2"; "j3"; "j4" ] do
                exec session (sprintf "CREATE TABLE %s (id INTEGER PRIMARY KEY, v INTEGER)" table)

            let sql =
                "SELECT COUNT(*) FROM j1 JOIN j2 ON TRUE JOIN j3 ON TRUE JOIN j4 ON j3.id = j4.id"

            for n2, expectedRows in [ 10, 10000L; 100, 100000L ] do
                for table, count in [ "j1", 1; "j2", n2; "j3", 1000; "j4", 1000 ] do
                    exec session (sprintf "DELETE FROM %s" table)
                    seed session table count

                for table in [ "j1"; "j2"; "j3"; "j4" ] do
                    exec session (sprintf "ANALYZE %s" table)

                let stmt =
                    match Parser.parseStatementsWith [||] sql with
                    | Ok [ Statement.Select s ] -> s
                    | _ -> failwith "SELECT 1文ではありません"

                let run strategy =
                    let plan = ok (session.PrepareSelectWith(strategy, stmt))

                    let counts =
                        System.Collections.Generic.Dictionary<obj, int64> HashIdentity.Reference

                    let times = System.Collections.Generic.Dictionary<obj, int64> HashIdentity.Reference
                    let op = ok (PlanExec.execWithCounts plan.Context counts times plan.Tree plan.Input)
                    let rows = ok (Op.toArrayLimited System.Int64.MaxValue System.Int64.MaxValue op)

                    let actual tree =
                        match counts.TryGetValue(box tree) with
                        | true, n -> Some n
                        | _ -> None

                    let elapsed tree =
                        match times.TryGetValue(box tree) with
                        | true, n -> Some n
                        | _ -> None

                    let lines =
                        PlanExplain.explainWithCounts actual elapsed plan.Tree plan.Input plan.Context

                    plan.Context.Scope.DisposeAll()
                    lines, rows.Length

                let dpLines, dpRows = run JoinOrderStrategy.Dp
                let greedyLines, greedyRows = run JoinOrderStrategy.Greedy
                Assert.Equal(1L, dpRows)
                Assert.Equal(1L, greedyRows)

                let topJoin (lines: string list) =
                    lines |> List.find (fun l -> l.Contains "Join(") |> fun l -> l.Trim()

                Assert.Equal(Some expectedRows, numberAfter "actual" (topJoin dpLines))
                Assert.Equal(Some expectedRows, numberAfter "actual" (topJoin greedyLines))
                Assert.NotEqual<string>(topJoin dpLines, topJoin greedyLines)

                for lines in [ dpLines; greedyLines ] do
                    for line in lines |> List.filter (fun l -> l.Contains "Join(") do
                        let rows = numberAfter "rows" line
                        let actual = numberAfter "actual" line
                        Assert.True(rows.IsSome && actual.IsSome && rows.Value = actual.Value, line)
                        Assert.True((numberAfter "io" line).IsSome, line)

                Assert.NotEqual(numberAfter "io" (topJoin dpLines), numberAfter "io" (topJoin greedyLines))
        finally
            session.Close() |> ignore)
