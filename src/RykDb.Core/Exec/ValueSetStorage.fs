// ===========================================================================
// ValueSetStorage — 値集合のストレージ（メモリ配列・一時ファイルのブロック索引・Bloom候補）。
// 依存: BloomFilter / DbError / Hashing / SpillRun / SqlValue / SqlValueCompare / ValueCodec / Writer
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
module internal ValueSetSearch =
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

/// 退避ファイルの読み取り状態。
[<RequireQualifiedAccess; NoEquality; NoComparison>]
type internal IndexedReaderState =
    /// まだストリームを開いていない。
    | Idle
    /// ストリームを開き、直近のブロックをキャッシュしている。
    | Open of reader: System.IO.Stream * cachedIndex: int * cachedRows: SqlValue array
    /// 破棄済み（ストリームは閉じ、ファイルも削除済み）。
    | Disposed

/// ソート済みファイルに置いた値集合。
/// <remarks>
/// 読み取り用のストリームと直近1ブロックをキャッシュする。
/// 1つのクエリの評価スレッドから順に呼ばれる前提（`RowReader` と同じ）。
/// `Dispose` は別スレッドから来ても状態を壊さないよう、
/// ブロック読み取りを含む操作をゲートで直列化する。
/// </remarks>
[<Sealed>]
type internal IndexedValues(path: string, blocks: ValueBlock array, bloom: BloomFilter, scope: ScanScope option) =
    /// 読み取り状態へのアクセスと `Dispose` を直列化するロック。
    let gate = obj ()

    /// 読み取り用ストリーム・直近ブロックのキャッシュ・破棄状態。
    let mutable state = IndexedReaderState.Idle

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

    /// 破棄済みの状態で参照されたときのエラー。
    let disposedError () =
        DbError.internalError "ValueSet: 破棄済みの集合を参照しました"

    /// ストリームを開く。
    let openStream () =
        protect (fun () ->
            let fs =
                new System.IO.FileStream(
                    path,
                    System.IO.FileMode.Open,
                    System.IO.FileAccess.Read,
                    System.IO.FileShare.Read
                )

            new System.IO.BufferedStream(fs, SpillRun.BufferSize))

    /// ストリームをブロック先頭へ位置づける。
    let seekToBlock (s: System.IO.Stream) (block: ValueBlock) =
        protect (fun () -> s.Seek(block.Offset, System.IO.SeekOrigin.Begin) |> ignore)

    /// ブロックをファイルから読んで行配列にする。
    let readBlockRows (s: System.IO.Stream) (block: ValueBlock) =
        match seekToBlock s block with
        | Error e -> Error e
        | Ok() ->
            let src = new Source(s)
            let rows = Array.zeroCreate<SqlValue> block.Count
            readBlockFill block src rows 0 |> Result.map (fun _ -> rows)

    /// ブロックを読む（直近のブロックはキャッシュ）。
    /// この呼び出しで開いたストリームの読み取りに失敗したら閉じる。
    let readBlock (index: int) =
        match state with
        | IndexedReaderState.Disposed -> Error(disposedError ())
        | IndexedReaderState.Open(_, cachedIndex, cachedRows) when cachedIndex = index && not (Array.isEmpty cachedRows) ->
            Ok cachedRows
        | IndexedReaderState.Open(reader, _, _) ->
            match readBlockRows reader blocks.[index] with
            | Error e -> Error e
            | Ok rows ->
                state <- IndexedReaderState.Open(reader, index, rows)
                Ok rows
        | IndexedReaderState.Idle ->
            match openStream () with
            | Error e -> Error e
            | Ok reader ->
                match readBlockRows reader blocks.[index] with
                | Error e ->
                    protect (fun () -> reader.Dispose()) |> ignore
                    Error e
                | Ok rows ->
                    state <- IndexedReaderState.Open(reader, index, rows)
                    Ok rows

    /// 破棄後の後始末（状態更新・ファイル削除・台帳解除）。
    let finishDispose (key: obj) =
        state <- IndexedReaderState.Disposed
        SpillRun.unlink path

        match scope with
        | Some s -> s.Forget key
        | None -> ()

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
    /// 破棄済みなら `InternalError` を返す（破棄後の参照は利用側のバグ）。
    member _.Contains(v: SqlValue) =
        lock gate (fun () ->
            match state with
            | IndexedReaderState.Disposed -> Error(disposedError ())
            | _ ->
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
                match state with
                | IndexedReaderState.Disposed -> ()
                | IndexedReaderState.Idle -> finishDispose (box this)
                | IndexedReaderState.Open(reader, _, _) ->
                    protect (fun () -> reader.Dispose()) |> ignore
                    finishDispose (box this))

[<RequireQualifiedAccess; NoEquality; NoComparison>]
type internal ValueSetStorage =
    /// メモリ上（NULLを含まないソート済み配列）。
    | InMemory of rows: SqlValue array
    /// 一時ファイル（NULLを含まないソート済み）。
    | OnDisk of store: IndexedValues
