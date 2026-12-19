// ===========================================================================
// ValueSetStorage.fsのテスト: 退避値集合のブロック索引・Bloom候補・SQL等値
// ===========================================================================

module RykDb.ValueSetStorageTests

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
let ``ValueSet: 上限を超えて退避してもメモリと同じ判定になる`` () =
    withDir "valueset-spill" (fun dir ->
        let values = [ for i in 0..499 -> SqlValue.Int(int64 i) ] @ [ SqlValue.Null ]
        let memory = build (budgetIn dir (1024L * 1024L)) values
        let spilled = build (budgetIn dir 1L) values
        let probes = [ for i in -5 .. 505 -> SqlValue.Int(int64 i) ] @ [ SqlValue.Null ]

        for p in probes do
            Assert.Equal(contains memory p, contains spilled p)

        // 退避したファイルはDisposeで消える。
        Assert.NotEmpty(System.IO.Directory.GetFiles dir)
        dispose spilled
        Assert.Empty(System.IO.Directory.GetFiles dir)

        dispose memory)

[<Fact>]
let ``ValueSet: 退避しても型・スケール違いの等値を取りこぼさない`` () =
    // Bloomのキーを符号化バイト1つに固定すると、`Int 1` と `Decimal 1.0` のような
    // SQLでは等しい値で偽陰性になり得る（退避時だけ0行になる静かな誤答）。
    withDir "valueset-spill-numeric" (fun dir ->
        let values =
            [
                SqlValue.Decimal 1.0M
                SqlValue.Decimal 2.50M
                SqlValue.Int 3L
                SqlValue.vReal 4.0
            ]

        let spilled = build (budgetIn dir 1L) values
        Assert.Equal(TruthValue.True, contains spilled (SqlValue.Int 1L))
        Assert.Equal(TruthValue.True, contains spilled (SqlValue.vReal 1.0))
        Assert.Equal(TruthValue.True, contains spilled (SqlValue.Decimal 1.00M))
        Assert.Equal(TruthValue.True, contains spilled (SqlValue.Decimal 2.5M))
        Assert.Equal(TruthValue.True, contains spilled (SqlValue.Decimal 3.0M))
        Assert.Equal(TruthValue.True, contains spilled (SqlValue.Int 4L))
        Assert.Equal(TruthValue.False, contains spilled (SqlValue.Int 5L))
        dispose spilled)

[<Fact>]
let ``ValueSet: 退避してもDATEと同日00:00 UTCのTIMESTAMPを等値に扱う`` () =
    withDir "valueset-spill-temporal" (fun dir ->
        let spilled = build (budgetIn dir 1L) [ SqlValue.Date(System.DateOnly(2024, 1, 2)) ]

        let midnight =
            System.DateTimeOffset(System.DateTime(2024, 1, 2, 0, 0, 0), System.TimeSpan.Zero)

        Assert.Equal(TruthValue.True, contains spilled (SqlValue.Timestamp midnight))

        // 0時以外は別の値。
        let noon =
            System.DateTimeOffset(System.DateTime(2024, 1, 2, 12, 0, 0), System.TimeSpan.Zero)

        Assert.Equal(TruthValue.False, contains spilled (SqlValue.Timestamp noon))
        dispose spilled)
