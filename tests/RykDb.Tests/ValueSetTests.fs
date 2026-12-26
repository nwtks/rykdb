// ===========================================================================
// ValueSet.fsのテスト: INサブクエリの値集合（構築・ライフサイクル）
// ===========================================================================

module RykDb.ValueSetTests

open Xunit
open RykDb.Core
open RykDb.TestHelpers

/// 作業メモリと退避先を指定したバジェット。
let private budgetIn (dir: string) (bytes: int64) =
    { MemoryBudget.Default with
        Work = bytes
        Sort = bytes
        Directory = Some dir
    }

/// 1列のOpを作る。
let private opOf (values: SqlValue list) =
    values |> List.map (fun v -> [| v |]) |> List.toArray |> Op.ofArray

let private build (budget: MemoryBudget) (values: SqlValue list) =
    ok (ValueSet.build budget (opOf values))

let private contains (set: ValueSet) (v: SqlValue) = okV (set.Contains v)

let private dispose (set: ValueSet) = (set :> System.IDisposable).Dispose()

[<Fact>]
let ``ValueSet: 空集合はFALSE、NULLだけの集合はUNKNOWN`` () =
    withDir "valueset-empty" (fun dir ->
        let budget = budgetIn dir (1024L * 1024L)
        let empty = build budget []
        Assert.Equal(TruthValue.False, contains empty (SqlValue.Int 1L))
        // 空集合ではNULLもFALSE（既存のINと同じ）。
        Assert.Equal(TruthValue.False, contains empty SqlValue.Null)

        let nulls = build budget [ SqlValue.Null ]
        Assert.Equal(TruthValue.Unknown, contains nulls SqlValue.Null)
        Assert.Equal(TruthValue.Unknown, contains nulls (SqlValue.Int 1L))

        dispose empty
        dispose nulls)

[<Fact>]
let ``ValueSet: 型をまたぐ数値の等値をSQLと同じに扱う`` () =
    withDir "valueset-numeric" (fun dir ->
        let budget = budgetIn dir (1024L * 1024L)

        let set =
            build budget [ SqlValue.Int 1L; SqlValue.Decimal 2.5M; SqlValue.vReal 3.0 ]

        // Int 1とDecimal 1.0はSQLでは等しい。
        Assert.Equal(TruthValue.True, contains set (SqlValue.Int 1L))
        Assert.Equal(TruthValue.True, contains set (SqlValue.Decimal 1.0M))
        Assert.Equal(TruthValue.True, contains set (SqlValue.vReal 1.0))
        Assert.Equal(TruthValue.True, contains set (SqlValue.Decimal 2.5M))
        Assert.Equal(TruthValue.True, contains set (SqlValue.Int 3L))
        Assert.Equal(TruthValue.False, contains set (SqlValue.Int 4L))

        dispose set)

[<Fact>]
let ``ValueSet: 退避した集合はScanScopeの早期終了でもファイルが残らない`` () =
    withDir "valueset-spill-scope" (fun dir ->
        let scope = ScanScope()

        let budget =
            { budgetIn dir 1L with
                Scope = Some scope
            }

        let set = build budget [ for i in 0..199 -> SqlValue.Text(sprintf "v%03d" i) ]
        Assert.NotEmpty(System.IO.Directory.GetFiles dir)
        Assert.Equal(TruthValue.True, contains set (SqlValue.Text "v123"))
        Assert.Equal(TruthValue.False, contains set (SqlValue.Text "nope"))

        // 明示的にDisposeしなくても台帳の破棄で消える。
        scope.DisposeAll()
        Assert.Empty(System.IO.Directory.GetFiles dir)
        dispose set)

[<Fact>]
let ``ValueSet: DisposeはScanScopeの登録を外す`` () =
    // 相関INのように外側行ごとに集合を作る用途で、索引とBloomの参照が
    // クエリ終了まで残らないことを確認する。
    withDir "valueset-scope-forget" (fun dir ->
        let scope = ScanScope()

        let budget =
            { budgetIn dir 1L with
                Scope = Some scope
            }

        let set = build budget [ for i in 0..199 -> SqlValue.Text(sprintf "v%03d" i) ]
        Assert.Equal<int>(1, scope.ActiveCount)

        dispose set
        Assert.Equal<int>(0, scope.ActiveCount))

[<Fact>]
let ``ValueSet: 破棄済みの集合を参照するとInternalErrorになる`` () =
    withDir "valueset-after-dispose" (fun dir ->
        let set =
            build (budgetIn dir 1L) [ for i in 0..199 -> SqlValue.Text(sprintf "v%03d" i) ]

        dispose set

        match set.Contains(SqlValue.Text "v123") with
        | DbErr e -> Assert.Equal(ErrorKind.InternalError, e.Kind)
        | DbOk v -> failActual "破棄後のContains" v

        // 2回目のDisposeも安全。
        dispose set)

[<Fact>]
let ``ValueSet: 比較できない型が混ざるとTypeError`` () =
    let mixed = [ SqlValue.Int 1L; SqlValue.Text "x" ]
    expectErrorKind ErrorKind.TypeError "比較できない型の集合が OK になっています" (ValueSet.build MemoryBudget.Unlimited (opOf mixed))

[<Fact>]
let ``ValueSet: 退避した集合でも比較できない型はTypeError`` () =
    withDir "valueset-spill-type" (fun dir ->
        let mixed = [ for i in 0..99 -> SqlValue.Int(int64 i) ] @ [ SqlValue.Text "x" ]
        expectErrorKind ErrorKind.TypeError "比較できない型の集合が OK になっています" (ValueSet.build (budgetIn dir 1L) (opOf mixed))
        Assert.Empty(System.IO.Directory.GetFiles dir))
