namespace RykDb.Core

/// 1つの SSTable のメタデータ。
type internal FileMetaData =
    {
        FileNumber: FileNumber
        Level: int
        /// このファイルが持つ最小キー
        Smallest: byte array
        /// このファイルが持つ最大キー
        Largest: byte array
        EntryCount: int64
        /// ファイルサイズ（バイト）
        Size: int64
        /// このファイルに含まれる SeqNo の最大値。
        /// 起動時の NextSeqNo 復元に使う
        /// （GC は `Compaction.gcGroup` が activeSnapshot と版ごとの SeqNo で判定する）。
        MaxSeqNo: SeqNo
        /// 読み取り用のメタデータ（footer / index / Bloom / meta の解析結果）。
        /// MANIFEST には保存しない（ファイル内容から導出できる）。
        ReadInfo: SstReadInfo option
    }

module internal FileMetaData =
    /// SSTable ファイルの拡張子。
    [<Literal>]
    let SstExtension = ".sst"

    /// キー範囲も件数も未確定の空メタデータ。
    /// デコード途中の「番号とレベルだけ分かった」状態や、「compaction なし」の報告に使う
    /// （フィールドは上書きする）。
    let Zero =
        {
            FileNumber = 0L
            Level = 0
            Smallest = [||]
            Largest = [||]
            EntryCount = 0L
            Size = 0L
            MaxSeqNo = 0UL
            ReadInfo = None
        }

    /// SSTable のファイル名（6桁の番号と拡張子）。
    let private fileName (fileNumber: FileNumber) =
        sprintf "%06d%s" fileNumber SstExtension

    /// SSTable のフルパス。
    let path (dir: string) (fileNumber: FileNumber) =
        System.IO.Path.Combine(dir, fileName fileNumber)

    /// 書き出し結果から SSTable のメタデータを組み立てる。
    let private ofChunk (dir: string) (fileNumber: FileNumber) (level: int) (info: SstWriteInfo) =
        {
            FileNumber = fileNumber
            Level = level
            Smallest = info.FirstKey
            Largest = info.LastKey
            EntryCount = info.EntryCount
            Size = info.Size
            MaxSeqNo = info.MaxSeqNo
            ReadInfo =
                Some
                    {
                        Path = path dir fileNumber
                        Index = info.Index
                        MinKey = info.FirstKey
                        MaxKey = info.LastKey
                        Bloom = info.Bloom
                        EntryCount = info.EntryCount
                        MaxSeqNo = info.MaxSeqNo
                    }
        }

    /// 失敗時に部分ファイルを削除する。
    let private deletePartial (target: string) =
        protect (fun () ->
            if System.IO.File.Exists target then
                System.IO.File.Delete target)
        |> ignore

    /// エントリ列を SSTable としてファイルへストリーム書きし、メタデータを返す。
    /// ブロックと Bloom filter は 1個ずつ組み立てて書くので、ファイル全体分のメモリを持たない。
    /// 入力の `seq` は 1回だけ列挙する
    /// （memtable の flush が全件を配列にしないため）。
    /// `expectedEntries` は Bloom filter のビット数を決める見積り。
    /// 失敗時（キー順違反・書き込み失敗・空の入力）は部分ファイルを消してからエラーを返す。
    let writeSstable
        (dir: string)
        (fileNumber: FileNumber)
        (level: int)
        (bloomFalsePositiveRate: float)
        (expectedEntries: int)
        (entries: SstEntry seq)
        =
        let target = path dir fileNumber

        let written =
            protect (fun () ->
                use fs =
                    new System.IO.FileStream(
                        target,
                        System.IO.FileMode.Create,
                        System.IO.FileAccess.Write,
                        System.IO.FileShare.None,
                        64 * 1024,
                        System.IO.FileOptions.SequentialScan
                    )

                SstableWriter.writeTo fs bloomFalsePositiveRate expectedEntries entries
                |> Result.map (fun info ->
                    fs.Flush true
                    info))
            >>= id

        match written with
        | Error e ->
            deletePartial target
            err e
        | Ok info when info.EntryCount = 0L ->
            deletePartial target
            err (DbError.internalError "Sstable: 空のエントリ列は書き出せません")
        | Ok info -> ret (ofChunk dir fileNumber level info)

    /// ファイルを 1つ削除する（存在しなければ何もしない）。
    let private deleteFile (dir: string) (fileNumber: FileNumber) =
        protect (fun () ->
            let p = path dir fileNumber

            if System.IO.File.Exists p then
                System.IO.File.Delete p)

    /// ファイルを実際に削除する。
    let deleteObsolete (dir: string) =
        foldOk (fun () f -> deleteFile dir f.FileNumber) ()

    /// このファイルが [key] を持ち得るか（Bloom より粗い判定）。
    let mightContain (key: byte array) (f: FileMetaData) =
        Bytes.compare f.Smallest key <= 0 && Bytes.compare key f.Largest <= 0

/// LSM のレベル設定。
module internal Levels =
    /// レベル数。
    /// L0 が flush 出力、L1〜L6 が compaction の出力先。
    [<Literal>]
    let Count = 7

    /// 最下位レベル。
    [<Literal>]
    let Max = 6

/// LSM のバージョン（レベルごとのファイル集合のスナップショット）。
/// ファイル追加・削除は新しい Version を返すので、読み取り中に状態が書き換わることはない。
type internal Version =
    {
        /// [level] が、そのレベルのファイル（キーの昇順に並べる）
        Files: FileMetaData array array
        NextFileNumber: FileNumber
    }

module internal Version =
    /// 空の Version（全レベル空、次のファイル番号 1）。
    let Empty =
        {
            Files = Array.create Levels.Count [||]
            NextFileNumber = 1L
        }

    /// 指定レベルのファイル列。
    let filesAt (level: int) (v: Version) = v.Files.[level]

    /// ファイルを追加した新しい Version を返す。
    let addFile (f: FileMetaData) (v: Version) =
        let levelFiles = filesAt f.Level v

        let merged =
            Array.append [| f |] levelFiles
            |> Array.sortWith (fun a b -> Bytes.compare a.Smallest b.Smallest)

        { v with
            Files = v.Files |> Array.mapi (fun i l -> if i = f.Level then merged else l)
        }

    /// ファイルを削除した新しい Version を返す。
    let deleteFiles (targets: FileMetaData list) (v: Version) =
        let targetNumbers = targets |> List.map _.FileNumber |> Set.ofList

        let newFiles =
            v.Files
            |> Array.map (Array.filter (fun f -> not (Set.contains f.FileNumber targetNumbers)))

        { v with Files = newFiles }

    /// キー以上の Smallest を持つ最初の位置を二分探索する。
    [<TailCall>]
    let rec private search (key: byte array) (files: FileMetaData array) (lo: int) (hi: int) =
        if lo >= hi then
            lo
        else
            let mid = lo + (hi - lo) / 2

            if Bytes.compare files.[mid].Smallest key <= 0 then
                search key files (mid + 1) hi
            else
                search key files lo mid

    /// レベル内で key を含み得るファイルを 1つ返す。
    /// L1 以降は Smallest 昇順・非重複なので二分探索できる。
    let private findLevelFile (key: byte array) (files: FileMetaData array) =
        let index = search key files 0 files.Length

        if index > 0 && FileMetaData.mightContain key files.[index - 1] then
            Some files.[index - 1]
        else
            None

    /// ポイントルックアップで consulted すべきファイル（新しい順）。
    /// L0 はキー域が重なり得るので範囲内の全ファイルを番号降順に返す。
    /// L1 以降は 1ファイル = 1キー域なので、レベルごとの二分探索で候補を絞る。
    let filesForPointLookup (key: byte array) (v: Version) =
        let l0 =
            v.Files.[0]
            |> Array.filter (FileMetaData.mightContain key)
            |> Array.sortByDescending _.FileNumber
            |> Array.toList

        let higher =
            [ 1 .. Levels.Count - 1 ]
            |> List.collect (fun level ->
                match findLevelFile key v.Files.[level] with
                | Some f -> [ f ]
                | None -> [])

        l0 @ higher

    /// すべてのファイル（レベル昇順、同レベルはキー昇順）。
    let allFiles (v: Version) =
        v.Files |> Array.collect id |> Array.toList

/// 1回のバージョン変更。
type internal VersionEdit =
    {
        AddedFiles: FileMetaData list
        DeletedFiles: FileMetaData list
    }

module internal VersionEdit =
    /// ファイル追加だけの編集を作る。
    let addFile f =
        {
            AddedFiles = [ f ]
            DeletedFiles = []
        }

    /// VersionEdit のファイル変更を適用する（削除してから追加）。
    let apply (version: Version) (edit: VersionEdit) =
        let afterDelete = Version.deleteFiles edit.DeletedFiles version

        edit.AddedFiles
        |> List.fold (fun current file -> Version.addFile file current) afterDelete

    /// VersionEdit の追加ファイルを符号化する。
    let private encodeAdded (f: FileMetaData) =
        Writer.build
            [
                Writer.varint (uint64 f.FileNumber)
                Writer.varint (uint64 f.Level)
                Writer.varint (uint64 f.EntryCount)
                Writer.varint (uint64 f.Size)
                Writer.varint f.MaxSeqNo
                Writer.lengthPrefixed f.Smallest
                Writer.lengthPrefixed f.Largest
            ]

    /// VersionEdit の削除ファイルを符号化する。
    let private encodeDeleted (f: FileMetaData) =
        Writer.build [ Writer.varint (uint64 f.FileNumber); Writer.varint (uint64 f.Level) ]

    /// VersionEdit をバイト列にする。
    let encode (edit: VersionEdit) =
        let steps =
            (edit.AddedFiles
             |> List.collect (fun f -> [ Writer.varint 1UL; Writer.writeBytes (encodeAdded f) ]))
            @ (edit.DeletedFiles
               |> List.collect (fun f -> [ Writer.varint 2UL; Writer.writeBytes (encodeDeleted f) ]))

        Writer.build [ Writer.build steps |> Writer.lengthPrefixed ]

    /// VersionEdit の符号化された int64 を読む（上限超過は CorruptionError）。
    let private readInt64 (label: string) (c: Cursor) =
        Reader.readVarint c
        >>= fun (v, c) ->
            if v > uint64 System.Int64.MaxValue then
                err (sprintf "VersionEdit: %s が大きすぎます" label |> DbError.corruption)
            else
                ret (int64 v, c)

    /// VersionEdit のファイル番号を読む。
    let private readFileNumber = readInt64 "ファイル番号"

    /// VersionEdit のレベルを読む（範囲外は CorruptionError）。
    let private readLevel (c: Cursor) =
        Reader.readVarint c
        >>= fun (v, c) ->
            if v > uint64 Levels.Max then
                err (sprintf "VersionEdit: レベル %d が範囲外です" v |> DbError.corruption)
            else
                ret (int v, c)

    /// VersionEdit の追加ファイル 1件を読む。
    let private decodeAdded (c: Cursor) =
        result {
            let! num, c = readFileNumber c
            let! lvl, c = readLevel c
            let! cnt, c = readInt64 "エントリ数" c
            let! size, c = readInt64 "ファイルサイズ" c
            let! maxSeq, c = Reader.readVarint c
            let! smallest, c = Reader.readLengthPrefixed c
            let! largest, c = Reader.readLengthPrefixed c

            return
                c,
                {
                    FileNumber = num
                    Level = lvl
                    Smallest = smallest
                    Largest = largest
                    EntryCount = cnt
                    Size = size
                    MaxSeqNo = maxSeq
                    ReadInfo = None
                }
        }

    /// VersionEdit の削除ファイル 1件を読む。
    let private decodeDeleted (c: Cursor) =
        result {
            let! num, c = readFileNumber c
            let! lvl, c = readLevel c

            return
                c,
                { FileMetaData.Zero with
                    FileNumber = num
                    Level = lvl
                }
        }

    /// VersionEdit のレコード 1件を読む（追加なら isAdded=true）。
    let private decodeStep (c: Cursor) =
        result {
            let! tag, c = Reader.readVarint c

            let! c, file =
                if tag = 1UL then
                    decodeAdded c
                elif tag = 2UL then
                    decodeDeleted c
                else
                    err (sprintf "VersionEdit: 不明なタグ %d" tag |> DbError.corruption)

            return c, file, tag = 1UL
        }

    /// VersionEdit の全レコードを読む。
    [<TailCall>]
    let rec private readFiles (c: Cursor) (added: FileMetaData list) (deleted: FileMetaData list) =
        if Cursor.atEnd c then
            ret (List.rev added, List.rev deleted)
        else
            match decodeStep c with
            | Ok(c', f, isAdded) ->
                if isAdded then
                    readFiles c' (f :: added) deleted
                else
                    readFiles c' added (f :: deleted)
            | Error e -> err e

    /// バイト列から VersionEdit を復元する（要素 1件のリスト）。
    let decode (data: byte array) =
        result {
            let! body, _ = Cursor.create data |> Reader.readLengthPrefixed
            let! added, deleted = readFiles (Cursor.create body) [] []

            return
                [
                    {
                        AddedFiles = added
                        DeletedFiles = deleted
                    }
                ]
        }

/// MANIFEST に反映済みの現在状態
/// （background compaction が共有する）。
type internal PublishedState =
    {
        Version: Version
        /// 有効な manifest 番号
        ManifestNumber: ManifestNumber
        /// commit 時に更新される GC 境界。0 は「全版を残す」。
        ActiveSnapshot: uint64
        /// 直近の compaction の失敗（成功したら None）。
        LastCompactionError: DbError option
        /// publish のたびに増える世代番号。
        Generation: int64
    }

module internal PublishedState =
    /// 初期状態（Generation 0、GC 境界 0 = 全版を残す）。
    let initial (version: Version) (manifestNumber: ManifestNumber) =
        {
            Version = version
            ManifestNumber = manifestNumber
            ActiveSnapshot = 0UL
            LastCompactionError = None
            Generation = 0L
        }
