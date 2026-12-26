// ===========================================================================
// VersionSet — VersionとSSTableメタデータの管理。
// 依存: Bytes / Cursor / DbError / FileNames / IoBuffer / Reader / SstFormat / SstReader / SstWriter / Writer
// ===========================================================================

namespace RykDb.Core

/// 1つのSSTableのメタデータ。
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
        /// このファイルに含まれるSeqNoの最大値。
        /// 起動時のNextSeqNo復元に使う
        /// （GCは `CompactionGC.gcGroup` がactiveSnapshotと版ごとのSeqNoで判定する）。
        MaxSeqNo: SeqNo
        /// 読み取り用のメタデータ（footer / index / Bloom / metaの解析結果）。
        /// MANIFESTには保存しない（ファイル内容から導出できる）。
        ReadInfo: SstReadInfo option
    }

module internal FileMetaData =
    /// SSTableファイルの拡張子。
    [<Literal>]
    let SstExtension = ".sst"

    /// キー範囲も件数も未確定の空メタデータ。
    /// デコード途中の「番号とレベルだけ分かった」状態や、「compactionなし」の報告に使う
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

    /// SSTableのファイル名（6桁の番号と拡張子）。
    let private fileName (fileNumber: FileNumber) =
        FileNames.numbered fileNumber + SstExtension

    /// SSTableのフルパス。
    let path (dir: string) (fileNumber: FileNumber) =
        System.IO.Path.Combine(dir, fileName fileNumber)

    /// 読み取り用メタデータを返す。
    /// flush / compactionが作ったファイルは `ReadInfo` を持っている。
    /// MANIFESTから復元したファイル（テストの手組みを含む）は、ここで1回だけ解析する。
    let readInfo (dir: string) (f: FileMetaData) =
        match f.ReadInfo with
        | Some info -> ret info
        | None -> SstReader.openPartial (path dir f.FileNumber)

    /// 書き出し結果からSSTableのメタデータを組み立てる。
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
                        FormatVersion = SstFormat.CurrentVersion
                        Cache = None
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

    /// エントリ列をSSTableとしてファイルへストリーム書きし、メタデータを返す。
    /// ブロックとBloom filterは1個ずつ組み立てて書くので、ファイル全体分のメモリを持たない。
    /// 入力の `seq` は1回だけ列挙する
    /// （memtableのflushが全件を配列にしないため）。
    /// `expectedEntries` はBloom filterのビット数を決める見積り。
    /// 失敗時（キー順違反・書き込み失敗・空の入力）は部分ファイルを消してからエラーを返す。
    let writeSstableWithOptions
        (dir: string)
        (fileNumber: FileNumber)
        (level: int)
        (bloomFalsePositiveRate: float)
        (expectedEntries: int)
        (compression: BlockCompression)
        (sync: IStorageSync)
        (cache: BlockCache option)
        (entries: SstEntry seq)
        =
        let target = path dir fileNumber
        cache |> Option.iter (fun c -> c.InvalidatePath target)

        let written =
            protect (fun () ->
                use fs =
                    new System.IO.FileStream(
                        target,
                        System.IO.FileMode.Create,
                        System.IO.FileAccess.Write,
                        System.IO.FileShare.None,
                        IoBuffer.Bytes,
                        System.IO.FileOptions.SequentialScan
                    )

                SstWriter.writeToWithCompression fs compression bloomFalsePositiveRate expectedEntries entries
                |> Result.map (fun info ->
                    fs.Flush true
                    info))
            >>= id
            >>= fun info -> sync.SyncDirectory dir |> Result.map (fun () -> info)

        match written with
        | Ok info when info.EntryCount = 0L ->
            deletePartial target
            DbError.internalError "Sstable: 空のエントリ列は書き出せません" |> err
        | Ok info -> ret (ofChunk dir fileNumber level info)
        | Error e ->
            deletePartial target
            err e

    /// ファイルを1つ削除する（存在しなければ何もしない）。
    let private deleteFile (dir: string) (fileNumber: FileNumber) =
        protect (fun () ->
            let p = path dir fileNumber

            if System.IO.File.Exists p then
                System.IO.File.Delete p)

    /// ファイルを実際に削除する。
    let deleteObsolete (dir: string) =
        foldOk (fun () f -> deleteFile dir f.FileNumber) ()

    /// このファイルが [key] を持ち得るか（Bloomより粗い判定）。
    let mightContain (key: byte array) (f: FileMetaData) =
        Bytes.compare f.Smallest key <= 0 && Bytes.compare key f.Largest <= 0

/// LSMのレベル設定。
module internal Levels =
    /// レベル数。
    /// L0がflush出力、L1〜L6がcompactionの出力先。
    [<Literal>]
    let Count = 7

    /// 最下位レベル。
    [<Literal>]
    let Max = 6

/// LSMのバージョン（レベルごとのファイル集合のスナップショット）。
/// ファイル追加・削除は新しいVersionを返すので、読み取り中に状態が書き換わることはない。
type internal Version =
    {
        /// [level] が、そのレベルのファイル（キーの昇順に並べる）
        Files: FileMetaData array array
        NextFileNumber: FileNumber
    }

module internal Version =
    /// 空のVersion（全レベル空、次のファイル番号1）。
    let Empty =
        {
            Files = Array.create Levels.Count [||]
            NextFileNumber = 1L
        }

    /// 指定レベルのファイル列。
    let filesAt (level: int) (v: Version) = v.Files.[level]

    /// ファイルを追加した新しいVersionを返す。
    let addFile (f: FileMetaData) (v: Version) =
        let levelFiles = filesAt f.Level v

        let merged =
            Array.append [| f |] levelFiles
            |> Array.sortWith (fun a b -> Bytes.compare a.Smallest b.Smallest)

        { v with
            Files = v.Files |> Array.mapi (fun i l -> if i = f.Level then merged else l)
        }

    /// ファイルを削除した新しいVersionを返す。
    let deleteFiles (targets: FileMetaData list) (v: Version) =
        let targetNumbers = targets |> List.map _.FileNumber |> Set.ofList

        let newFiles =
            v.Files
            |> Array.map (Array.filter (fun f -> not (Set.contains f.FileNumber targetNumbers)))

        { v with Files = newFiles }

    /// キー以上のSmallestを持つ最初の位置を二分探索する。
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

    /// レベル内でkeyを含み得るファイルを1つ返す。
    /// L1以降はSmallest昇順・非重複なので二分探索できる。
    let private findLevelFile (key: byte array) (files: FileMetaData array) =
        let index = search key files 0 files.Length

        if index > 0 && FileMetaData.mightContain key files.[index - 1] then
            Some files.[index - 1]
        else
            None

    /// ポイントルックアップでconsultedすべきファイル（新しい順）。
    /// L0はキー域が重なり得るので範囲内の全ファイルを番号降順に返す。
    /// L1以降は1ファイル = 1キー域なので、レベルごとの二分探索で候補を絞る。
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
    /// 追加ファイルのタグ。
    [<Literal>]
    let private TagAdded = 1UL

    /// 削除ファイルのタグ。
    [<Literal>]
    let private TagDeleted = 2UL

    /// ファイル追加だけの編集を作る。
    let addFile f =
        {
            AddedFiles = [ f ]
            DeletedFiles = []
        }

    /// VersionEditのファイル変更を適用する（削除してから追加）。
    let apply (version: Version) (edit: VersionEdit) =
        let afterDelete = Version.deleteFiles edit.DeletedFiles version

        edit.AddedFiles
        |> List.fold (fun current file -> Version.addFile file current) afterDelete

    /// VersionEditの追加ファイルを符号化する。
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

    /// VersionEditの削除ファイルを符号化する。
    let private encodeDeleted (f: FileMetaData) =
        Writer.build [ Writer.varint (uint64 f.FileNumber); Writer.varint (uint64 f.Level) ]

    /// VersionEditをバイト列にする。
    let encode (edit: VersionEdit) =
        let steps =
            (edit.AddedFiles
             |> List.collect (fun f -> [ Writer.varint TagAdded; Writer.writeBytes (encodeAdded f) ]))
            @ (edit.DeletedFiles
               |> List.collect (fun f -> [ Writer.varint TagDeleted; Writer.writeBytes (encodeDeleted f) ]))

        Writer.build [ Writer.build steps |> Writer.lengthPrefixed ]

    /// VersionEditの符号化されたint64を読む（上限超過はCorruptionError）。
    let private readInt64 (label: string) (c: Cursor) =
        Reader.readVarint c
        >>= fun (v, c) ->
            if v > uint64 System.Int64.MaxValue then
                sprintf "VersionEdit: %sが大きすぎます" label |> DbError.corruption |> err
            else
                ret (int64 v, c)

    /// VersionEditのファイル番号を読む。
    let private readFileNumber = readInt64 "ファイル番号"

    /// VersionEditのレベルを読む（範囲外はCorruptionError）。
    let private readLevel (c: Cursor) =
        Reader.readVarint c
        >>= fun (v, c) ->
            if v > uint64 Levels.Max then
                sprintf "VersionEdit: レベル%dが範囲外です" v |> DbError.corruption |> err
            else
                ret (int v, c)

    /// VersionEditの追加ファイル1件を読む。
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

    /// VersionEditの削除ファイル1件を読む。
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

    /// VersionEditのレコード1件を読む（追加ならisAdded=true）。
    let private decodeStep (c: Cursor) =
        result {
            let! tag, c = Reader.readVarint c

            let! c, file =
                if tag = TagAdded then
                    decodeAdded c
                elif tag = TagDeleted then
                    decodeDeleted c
                else
                    sprintf "VersionEdit: 不明なタグ%d" tag |> DbError.corruption |> err

            return c, file, tag = TagAdded
        }

    /// VersionEditの全レコードを読む。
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

    /// バイト列からVersionEditを復元する（要素1件のリスト）。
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
