// ===========================================================================
// ValueSet — `x [NOT] IN (SELECT ...)` の値集合（作業メモリ上限つき）。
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

/// 退避した値集合の1ブロック（メモリ上の索引）。
type internal ValueBlock =
    {
        /// ブロック先頭の値（二分探索の境界）。
        First: SqlValue
        /// ファイル内の開始位置（バイト）。
        Offset: int64
        /// ブロックの行数。
        Count: int
    }

/// Bloomのキー候補。
/// SQLの等値（`SqlValue.compareValuesV`）は型・DECIMALのスケール・
/// DATE/TIMESTAMPを跨ぐため、1つの符号化に固定すると表現違いの等値で偽陰性になる。
/// 等値になり得る表現をすべてキーにする。
module internal ValueKey =
    /// 末尾の0を落とす（`1.0` と `1.00` を同じ尺度にする）。
    let private normalizeDecimal (d: decimal) =
        if d = 0M then
            0M
        else
            d / SqlValueCompare.DecimalNormalizationDivisor

    /// 値をdecimalとして見る（数値型のみ）。
    let private asDecimalOf =
        function
        | SqlValue.Int i -> Some(decimal i)
        | SqlValue.Decimal d -> Some d
        | SqlValue.Real f when
            not (System.Double.IsNaN f)
            && not (System.Double.IsInfinity f)
            && System.Math.Abs f <= SqlValueCompare.DecimalMaxAsFloat
            ->
            Some(decimal f)
        | _ -> None

    /// decimalと等値になり得るReal表現。
    let private realEquivalentOf (d: decimal) =
        let f = float d

        if not (System.Double.IsNaN f) && not (System.Double.IsInfinity f) && decimal f = d then
            [ SqlValue.vReal f ]
        else
            []

    /// decimalと等値になり得るInt表現。
    let private intEquivalentOf (d: decimal) =
        if
            d = System.Decimal.Truncate d
            && d >= decimal System.Int64.MinValue
            && d <= decimal System.Int64.MaxValue
        then
            [ SqlValue.Int(int64 d) ]
        else
            []

    /// 数値として等値になり得る他の型・スケールの表現。
    let private numericEquivalents (v: SqlValue) =
        match asDecimalOf v with
        | None -> []
        | Some d -> SqlValue.Decimal(normalizeDecimal d) :: realEquivalentOf d @ intEquivalentOf d

    /// DATEとTIMESTAMP（同日00:00 UTC）は等値なので、両方の表現を候補にする。
    let private temporalEquivalents =
        function
        | SqlValue.Date d ->
            let ts =
                System.DateTimeOffset(d.ToDateTime System.TimeOnly.MinValue, System.TimeSpan.Zero)

            [ SqlValue.Timestamp ts ]
        | SqlValue.Timestamp t when t.UtcTicks % System.TimeSpan.TicksPerDay = 0L ->
            [ SqlValue.Date(System.DateOnly.FromDateTime t.UtcDateTime) ]
        | _ -> []

    /// 値自身と、SQLの等値が成り立つ他の表現。
    let private values (v: SqlValue) =
        v :: (numericEquivalents v @ temporalEquivalents v)

    /// Bloomに登録する候補キーの符号化列。
    let encode =
        values
        >> List.map (fun x -> ValueCodec.writeValues [| x |] Writer.Empty |> Result.map Writer.toArray)
        >> all

    /// 候補キーのハッシュ列（重複なし）。
    let hashes =
        encode
        >> Result.map (
            List.map (fun bytes -> bytes |> Hashing.hashBytes |> Hashing.mix)
            >> List.distinct
        )

/// IndexedValues / ValueSetのブロック読みと二分探索の共通処理。
module private ValueSetSearch =
    /// ソート済み配列を二分探索する本体。
    [<TailCall>]
    let rec searchRowsLoop (rows: SqlValue array) (v: SqlValue) (lo: int) (hi: int) =
        if lo > hi then
            Ok false
        else
            let mid = (lo + hi) / 2

            match SqlValueCompare.compareValuesV rows.[mid] v with
            | DbErr e -> Error e
            | DbOk 0 -> Ok true
            | DbOk c ->
                if c < 0 then
                    searchRowsLoop rows v (mid + 1) hi
                else
                    searchRowsLoop rows v lo (mid - 1)

/// ソート済みファイルに置いた値集合。
/// <remarks>
/// 読み取り用のストリームと直近1ブロックをキャッシュする。
/// 1つのクエリの評価スレッドから順に呼ばれる前提（`RowReader` と同じ）。
/// </remarks>
[<Sealed>]
type internal IndexedValues(path: string, blocks: ValueBlock array, bloom: BloomFilter, scope: ScanScope option) =
    /// 直近ブロックのキャッシュを保護するロック。
    let gate = obj ()

    /// 読み取り用ストリーム（初回アクセスで開く）。
    let mutable reader: System.IO.Stream option = None

    /// 直近に読んだブロックの番号。
    let mutable cachedIndex = -1

    /// 直近に読んだブロックの行。
    let mutable cachedRows: SqlValue array = [||]

    /// 破棄済みか。
    let mutable disposed = false

    /// 保持している値の個数（NULLを除く）。
    let totalCount = blocks |> Array.sumBy _.Count

    /// 退避ブロックの行を配列へ読み込む。
    [<TailCall>]
    let rec readBlockFill (block: ValueBlock) (src: Source) (rows: SqlValue array) (i: int) =
        if i >= block.Count then
            Ok rows
        else
            match SpillRun.readRow src with
            | Error e -> Error e
            | Ok None -> Error(DbError.corruption "ValueSet: 退避したブロックが途中で終わりました")
            | Ok(Some row) ->
                rows.[i] <- row.[0]
                readBlockFill block src rows (i + 1)

    /// 退避ブロックの行を二分探索する。
    let searchIndexedRows (rows: SqlValue array) (v: SqlValue) =
        ValueSetSearch.searchRowsLoop rows v 0 (rows.Length - 1)

    /// vを含み得る最後のブロックを二分探索する。
    [<TailCall>]
    let rec findBlockIndex (blocks: ValueBlock array) (v: SqlValue) (lo: int) (hi: int) (best: int option) =
        if lo > hi then
            Ok best
        else
            let mid = (lo + hi) / 2

            match SqlValueCompare.compareValuesV blocks.[mid].First v with
            | DbErr e -> Error e
            | DbOk c ->
                if c <= 0 then
                    findBlockIndex blocks v (mid + 1) hi (Some mid)
                else
                    findBlockIndex blocks v lo (mid - 1) best

    /// Bloomが値を含み得るか（候補ハッシュのいずれかがヒット）。
    let bloomMayContain (bloom: BloomFilter) (v: SqlValue) =
        match ValueKey.hashes v with
        | Error e -> Error e
        | Ok hashes -> Ok(hashes |> List.exists (BloomFilter.mightContain bloom))

    /// ストリームを閉じる。
    let closeReader () =
        match reader with
        | Some s ->
            protect (fun () -> s.Dispose()) |> ignore
            reader <- None
        | None -> ()

    /// ストリームを開く（既に開いていれば再利用する）。
    let openReader () =
        match reader with
        | Some s -> s
        | None ->
            let fs =
                new System.IO.FileStream(
                    path,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.Read,
                    System.IO.FileShare.Read
                )

            let s = new System.IO.BufferedStream(fs, SpillRun.BufferSize)
            reader <- Some s
            s

    /// ストリームをブロック先頭へ位置づける。
    let seekToBlock (s: System.IO.Stream) (block: ValueBlock) =
        s.Seek(block.Offset, System.IO.SeekOrigin.Begin) |> ignore
        new Source(s)

    /// 指定ブロックがキャッシュに残っているか。
    let isCachedBlock (index: int) =
        cachedIndex = index && not (Array.isEmpty cachedRows)

    /// ブロックをファイルから読んで行配列にする。
    let readBlockRows (block: ValueBlock) =
        let s = openReader ()
        let src = seekToBlock s block
        let rows = Array.zeroCreate<SqlValue> block.Count
        readBlockFill block src rows 0 |> Result.map (fun _ -> rows)

    /// ブロックを読む（直近のブロックはキャッシュ）。
    let readBlock (index: int) =
        if isCachedBlock index then
            Ok cachedRows
        else
            match readBlockRows blocks.[index] with
            | Error e -> Error e
            | Ok rows ->
                cachedIndex <- index
                cachedRows <- rows
                Ok rows

    /// Bloomと先頭値の二分探索で候補ブロックを引く。
    let candidateBlockOf (v: SqlValue) =
        match bloomMayContain bloom v with
        | Error e -> Error e
        | Ok false -> Ok None
        | Ok true -> findBlockIndex blocks v 0 (blocks.Length - 1) None

    /// 空か（NULLだけの集合は空だが、`ValueSet` 側が `HasNull` で区別する）。
    member _.IsEmpty = blocks.Length = 0

    /// 保持している値の個数（NULLを除く）。
    member _.Count = totalCount

    /// 値を含むか（SQLの等値）。
    member _.Contains(v: SqlValue) =
        lock gate (fun () ->
            match candidateBlockOf v with
            | Error e -> Error e
            | Ok None -> Ok false
            | Ok(Some index) ->
                match readBlock index with
                | Error e -> Error e
                | Ok rows -> searchIndexedRows rows v)

    interface System.IDisposable with
        member this.Dispose() =
            lock gate (fun () ->
                if not disposed then
                    disposed <- true
                    closeReader ()
                    SpillRun.unlink path

                    match scope with
                    | Some s -> s.Forget(box this)
                    | None -> ())

[<RequireQualifiedAccess; NoEquality; NoComparison>]
type internal ValueSetStorage =
    /// メモリ上（NULLを含まないソート済み配列）。
    | InMemory of rows: SqlValue array
    /// 一時ファイル（NULLを含まないソート済み）。
    | OnDisk of store: IndexedValues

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
    let private forgetSpoolOf (budget: MemoryBudget) (spool: RowSpool) = Spill.forgetSpool budget.Scope spool

    /// spoolを開いてソートする（失敗時は後始末する）。
    let private sortedSpoolOf (budget: MemoryBudget) (spool: RowSpool) =
        match
            Spill.reopen budget.Scope spool
            >>= ExtSort.sortRows budget [] checkComparable compareValues
        with
        | Error e ->
            Spill.deleteSpool spool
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
        Spill.spool budget (Op.append (chunkOpOf set) rest)
        >>= fun spool ->
            let total = set.Count + Spill.spoolCount spool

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
