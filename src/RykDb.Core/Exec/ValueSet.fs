// ===========================================================================
// ValueSet — `x [NOT] IN (SELECT ...)` の値集合（メモリ / 退避ファイルの保持と構築）。
// 依存: BloomFilter / ExtSort / MemoryBudget / Op / SpillSpool / SpillRun / SqlValue / SqlValueCompare / TruthValue / ValueCodec / ValueKey / ValueSetSearch / ValueSetStorage / Writer
//
// 上限内はソート済み配列を二分探索する。
// 超えたら符号化値を一時ファイルへ書き出し、ブロックごとの先頭値（疎な索引）で
// ブロックを特定してそのブロックだけを読む。
// 等値判定はSQLの比較（`SqlValue.compareValuesV`）に合わせ、
// 符号化バイトの一致では `Int 1` と `Decimal 1.0` が別物になる問題を避ける。
// NULLは保存せず `HasNull` だけを持つ。
// 一時ファイルは `ScanScope` に登録し、早期終了・エラーでも閉じて消す。
// ===========================================================================

namespace RykDb.Core

/// INサブクエリの値集合。
/// <remarks>
/// 作業メモリに収まる間はソート済み配列、超えたら一時ファイル + 疎な索引で保持する。
/// NULLは保存せず `HasNull` だけを持つ（SQLの `IN` ではNULLは一致しない）。
/// </remarks>
[<Sealed>]
type internal ValueSet internal (storage: ValueSetStorage, hasNull: bool) =
    /// メモリ上のソート済み配列を二分探索する。
    let searchArrayRows (rows: SqlValue array) (v: SqlValue) =
        ValueSetSearch.searchRowsLoop rows v 0 (rows.Length - 1)

    /// ストレージが空か。
    let isEmptyStorage =
        function
        | ValueSetStorage.InMemory rows -> rows.Length = 0
        | ValueSetStorage.OnDisk store -> store.IsEmpty

    /// ストレージから検索結果を得る。
    let foundIn (storage: ValueSetStorage) (v: SqlValue) =
        match storage with
        | ValueSetStorage.InMemory rows -> searchArrayRows rows v
        | ValueSetStorage.OnDisk store -> store.Contains v

    /// 検索結果をSQLの3値論理へ変換する。
    let truthOfFound (hasNull: bool) =
        function
        | Error e -> DbErr e
        | Ok true -> DbOk TruthValue.True
        | Ok false -> DbOk(if hasNull then TruthValue.Unknown else TruthValue.False)

    /// 値を含むか（SQLの3値論理）。
    /// 空集合はFALSE、要素にNULLがあって見つからない場合はUNKNOWN。
    member _.Contains(v: SqlValue) =
        if isEmptyStorage storage && not hasNull then
            DbOk TruthValue.False
        elif SqlValue.isNull v then
            DbOk TruthValue.Unknown
        else
            foundIn storage v |> truthOfFound hasNull

    /// 集合の値の個数（NULLを除く）。
    member _.Count =
        match storage with
        | ValueSetStorage.InMemory rows -> rows.Length
        | ValueSetStorage.OnDisk store -> store.Count

    /// 集合がNULLを含むか。
    member _.HasNull = hasNull

    interface System.IDisposable with
        member _.Dispose() =
            match storage with
            | ValueSetStorage.InMemory _ -> ()
            | ValueSetStorage.OnDisk store -> (store :> System.IDisposable).Dispose()

/// 値集合の構築。
module internal ValueSet =
    /// 1ブロックあたりの行数。索引のメモリは「値の個数 / BlockRows」に比例する。
    [<Literal>]
    let private BlockRows = 512

    /// `HashSet<SqlValue>` の1エントリあたりの上乗せ（バケット・ノード・参照）。
    [<Literal>]
    let private HashSetEntryOverheadBytes = 48L

    /// 値の全順序比較（ソート用）。比較不能は検出済みなので0に倒す。
    let private compareValues (a: SqlValue array) (b: SqlValue array) =
        match SqlValueCompare.compareValuesForSortV a.[0] b.[0] with
        | DbOk c -> c
        | DbErr _ -> 0

    /// 比較不能な型が混ざっていないかを早い段階で検査する。
    /// 代表値1つでは推移的でない組合せ（Int vs ±Infinity）を見逃すため、
    /// 型クラスごとの代表値で全組合せを検査する。
    let private checkComparable (reps: (int * SqlValue) list) (row: SqlValue array) =
        SqlValueCompare.checkComparabilityRep reps row.[0]

    /// 代表値の集合へ1値を追加する。
    let private addComparableRepOf (acc: Result<(int * SqlValue) list, DbError>) (v: SqlValue) =
        match acc with
        | Error e -> Error e
        | Ok reps ->
            match SqlValueCompare.checkComparabilityRep reps v with
            | DbErr e -> Error e
            | DbOk reps' -> Ok reps'

    /// 全値の比較可能性を検査する。
    let private checkAllComparable = Array.fold addComparableRepOf (Ok [])

    /// 値配列を比較順に整列する。
    let private sortValuesOf = Array.sortWith (fun a b -> compareValues [| a |] [| b |])

    /// メモリ上の集合をソート済み配列にする。
    let private sortedArray (set: System.Collections.Generic.HashSet<SqlValue>) =
        let values = set |> Seq.toArray

        match values with
        | [||] -> Ok values
        | _ ->
            match checkAllComparable values with
            | Error e -> Error e
            | Ok _ -> Ok(sortValuesOf values)

    /// 1値のフレーム長（varint長 + 符号化）。
    let private frameLength (v: SqlValue) =
        let payload = ValueCodec.encodedValuesLength [| v |]
        int64 (Writer.varintLength (uint64 payload)) + int64 payload

    /// 1ブロックの行をsinkへ書き出す本体。
    [<TailCall>]
    let rec private writeIndexedRows (sink: Sink) (rows: SqlValue array) (i: int) (pos: int64) =
        if i >= rows.Length then
            Ok pos
        else
            match SpillRun.writeRow [| rows.[i] |] sink with
            | Error e -> Error e
            | Ok() -> writeIndexedRows sink rows (i + 1) (pos + frameLength rows.[i])

    /// 書き出した行からブロック索引を作る。
    let private blockOf (rows: SqlValue array) (offset: int64) =
        {
            First = rows.[0]
            Offset = offset
            Count = rows.Length
        }

    /// 1ブロックを書き出し、ブロック一覧と次のオフセットを返す。
    let private writeIndexedBlock (sink: Sink) (blocks: ValueBlock list) (rows: SqlValue array) (offset: int64) =
        match writeIndexedRows sink rows 0 offset with
        | Error e -> Error e
        | Ok pos -> Ok(blockOf rows offset :: blocks, pos)

    /// Bloomに1値を追加する（符号化できない値は無視）。
    let private addIndexedBloom (bloom: BloomFilter.BloomBuilder) (v: SqlValue) =
        match ValueKey.encode v with
        | Ok keys -> keys |> List.iter bloom.Add
        | Error _ -> ()

    /// バッファが1ブロックに達したか。
    let private blockFullOf (n: int) = n + 1 >= BlockRows

    /// 残りのバッファを書き出してループを終える。
    let private finishWriteLoopOf
        (sink: Sink)
        (blocks: ValueBlock list)
        (buf: SqlValue array)
        (n: int)
        (offset: int64)
        (hasNull: bool)
        =
        if n = 0 then
            Ok(List.rev blocks, hasNull)
        else
            writeIndexedBlock sink blocks (Array.sub buf 0 n) offset
            |> Result.map (fun (blocks', _) -> blocks', hasNull)

    /// ソート済みの行を索引付きファイルへ書き出すループ本体。
    [<TailCall>]
    let rec private writeIndexedLoop
        (sink: Sink)
        (bloom: BloomFilter.BloomBuilder)
        (hasNull: bool)
        (blocks: ValueBlock list)
        (buf: SqlValue array)
        (n: int)
        (offset: int64)
        (cur: Op)
        =
        match Op.next cur with
        | OpStep.OpError e -> Error e
        | OpStep.OpDone -> finishWriteLoopOf sink blocks buf n offset hasNull
        | OpStep.OpRow(row, nxt) ->
            if SqlValue.isNull row.[0] then
                writeIndexedLoop sink bloom true blocks buf n offset nxt
            else
                addIndexedBloom bloom row.[0]
                buf.[n] <- row.[0]

                if blockFullOf n then
                    match writeIndexedBlock sink blocks buf offset with
                    | Error e -> Error e
                    | Ok(blocks', offset') ->
                        writeIndexedLoop sink bloom hasNull blocks' (Array.zeroCreate BlockRows) 0 offset' nxt
                else
                    writeIndexedLoop sink bloom hasNull blocks buf (n + 1) offset nxt

    /// 索引付きstoreを組み立てる。
    let private indexedStoreOf
        (budget: MemoryBudget)
        (path: string)
        (blocks: ValueBlock list)
        (bloom: BloomFilter.BloomBuilder)
        =
        new IndexedValues(path, Array.ofList blocks, bloom.Build(), budget.Scope)

    /// storeを走査台帳へ登録する。
    let private registerStoreOf (budget: MemoryBudget) (store: IndexedValues) =
        match budget.Scope with
        | Some scope -> scope.Register(box store, store)
        | None -> ()

    /// sinkを閉じて索引付きValueSetを組み立てる。
    let private finishIndexedWrite
        (budget: MemoryBudget)
        (path: string)
        (sink: Sink)
        (blocks: ValueBlock list)
        (bloom: BloomFilter.BloomBuilder)
        (hasNull: bool)
        =
        match SpillRun.closeSinkResult sink with
        | Error e ->
            SpillRun.unlink path
            err e
        | Ok() ->
            let store = indexedStoreOf budget path blocks bloom
            registerStoreOf budget store
            Ok(new ValueSet(ValueSetStorage.OnDisk store, hasNull))

    /// 索引付きファイルへの書き出しを実行する。
    let private writeIndexedToSink
        (budget: MemoryBudget)
        (path: string)
        (sink: Sink)
        (bloom: BloomFilter.BloomBuilder)
        (initialHasNull: bool)
        (sorted: Op)
        =
        match writeIndexedLoop sink bloom initialHasNull [] (Array.zeroCreate BlockRows) 0 0L sorted with
        | Error e ->
            SpillRun.closeSink sink
            SpillRun.unlink path
            err e
        | Ok(blocks, hasNull) -> finishIndexedWrite budget path sink blocks bloom hasNull

    /// ソート済みの行を索引付きファイルへ書き出す。
    /// NULLは書き出さず、`HasNull` だけを立てる（比較不能な値を二分探索に混ぜない）。
    let private writeIndexed (budget: MemoryBudget) (total: int) (initialHasNull: bool) (sorted: Op) =
        let path = SpillRun.runPath budget.Directory (System.Guid.NewGuid().ToString "N") 0
        let bloom = BloomFilter.BloomBuilder(total, BloomFilter.DefaultFalsePositiveRate)

        match SpillRun.openSink path with
        | Error e -> err e
        | Ok sink -> writeIndexedToSink budget path sink bloom initialHasNull sorted

    /// spoolを忘れる（成功時も失敗時も共通）。
    let private forgetSpoolOf (budget: MemoryBudget) (spool: RowSpool) =
        SpillSpool.forgetSpool budget.Scope spool

    /// spoolを開いてソートする（失敗時は後始末する）。
    let private sortedSpoolOf (budget: MemoryBudget) (spool: RowSpool) =
        match
            SpillSpool.reopen budget.Scope spool
            >>= ExtSort.sortRowsWithLimit budget [] checkComparable compareValues None
        with
        | Error e ->
            SpillSpool.deleteSpool spool
            forgetSpoolOf budget spool
            err e
        | Ok sorted ->
            forgetSpoolOf budget spool
            ret sorted

    /// ここまでの集合を1列のOpにする。
    let private chunkOpOf (set: System.Collections.Generic.HashSet<SqlValue>) =
        set |> Seq.map (fun v -> [| v |]) |> Seq.toArray |> Op.ofArray

    /// 上限を超えたので、ここまでの集合と残りの入力を一時ファイルへ退避する。
    let private spillToDisk
        (budget: MemoryBudget)
        (set: System.Collections.Generic.HashSet<SqlValue>)
        (hasNull: bool)
        (rest: Op)
        =
        SpillSpool.spool budget (Op.append (chunkOpOf set) rest)
        >>= fun spool ->
            let total = set.Count + SpillSpool.spoolCount spool

            sortedSpoolOf budget spool
            >>= fun sorted -> writeIndexed budget total hasNull sorted

    /// HashSetの1エントリの概算バイト数。
    let private entryBytesOf (key: SqlValue) =
        int64 (ValueCodec.managedBytes key) + HashSetEntryOverheadBytes

    /// 作業メモリ上限を超えたか。
    let private workExceededOf (budget: MemoryBudget) (used: int64) (size: int64) =
        MemoryBudget.exceeded (budget.Work, used + size)

    /// 入力を走査して値集合を溜める本体。
    [<TailCall>]
    let rec private scanValues
        (budget: MemoryBudget)
        (set: System.Collections.Generic.HashSet<SqlValue>)
        (used: int64)
        (hasNull: bool)
        (cur: Op)
        =
        match Op.next cur with
        | OpStep.OpError e -> Error e
        | OpStep.OpDone ->
            sortedArray set
            |> Result.map (fun rows -> new ValueSet(ValueSetStorage.InMemory rows, hasNull))
        | OpStep.OpRow(row, nxt) ->
            let v = row.[0]

            if SqlValue.isNull v then
                scanValues budget set used true nxt
            else
                let key = SqlValueCompare.keyNormalize v

                if set.Add key then
                    let size = entryBytesOf key

                    if workExceededOf budget used size then
                        spillToDisk budget set hasNull nxt
                    else
                        scanValues budget set (used + size) hasNull nxt
                else
                    scanValues budget set used hasNull nxt

    /// `src`（1列の行）から値集合を作る。
    /// 作業メモリを超えたら一時ファイルへ退避する。
    let build (budget: MemoryBudget) (src: Op) =
        let set = System.Collections.Generic.HashSet<SqlValue>()
        scanValues budget set 0L false src
