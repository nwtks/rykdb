// ===========================================================================
// AnalyzeResult — ANALYZE結果の表示行。
// 依存: SqlValue / StatementResult
// ===========================================================================

namespace RykDb.Core

module internal AnalyzeResult =
    /// ANALYZEの結果の見出し。
    let private columns =
        [|
            "table"
            "rows"
            "columns"
            "ndv"
            "nulls"
            "ranges"
            "indexes"
            "histograms"
            "mcv"
            "pairs"
            "row_bytes"
            "analyzed_at"
        |]

    /// 列ごとのNDVを `名前=値` の並びにする。
    let private columnNdvText (s: TableStats) =
        s.Columns
        |> List.map (fun c -> sprintf "%s=%d" c.Name c.NDV)
        |> String.concat ","

    /// 列ごとのNULL数を `名前=値` の並びにする。
    let private columnNullsText (s: TableStats) =
        s.Columns
        |> List.map (fun c -> sprintf "%s=%d" c.Name c.Nulls)
        |> String.concat ","

    /// 列の数値範囲を表示用文字列にする。
    let private columnRangeText (c: ColumnStats) =
        match c.Min, c.Max with
        | Some lo, Some hi -> sprintf "%s=[%g,%g]" c.Name lo hi
        | _ -> ""

    /// 列の数値範囲を並べる。
    let private columnRangesText (s: TableStats) =
        s.Columns
        |> List.map columnRangeText
        |> List.filter ((<>) "")
        |> String.concat ","

    /// 索引ごとのprefix NDVを並べる。
    let private indexPrefixText (s: TableStats) =
        s.Indexes
        |> List.map (fun i -> sprintf "%s=%A" i.Name i.PrefixNDV)
        |> String.concat ","

    /// ヒストグラムを持つ列の件数を並べる。
    let private histogramText (s: TableStats) =
        s.Columns
        |> List.filter (fun c -> not (List.isEmpty c.Histogram))
        |> List.map (fun c -> sprintf "%s:%d" c.Name (List.length c.Histogram))
        |> String.concat ","

    /// MCVを持つ列の件数を並べる。
    let private mcvText (s: TableStats) =
        s.Columns
        |> List.filter (fun c -> not (List.isEmpty c.Mcv))
        |> List.map (fun c -> sprintf "%s:%d" c.Name (List.length c.Mcv))
        |> String.concat ","

    /// 列ペアのNDVを `左,右=NDV` の並びにする。
    let private pairNdvText (s: TableStats) =
        s.ColumnPairs
        |> List.map (fun p -> sprintf "%s,%s=%d" p.Left p.Right p.NDV)
        |> String.concat ";"

    /// 解析時刻をISO 8601で表す。
    let private analyzedAtText (s: TableStats) =
        match s.AnalyzedAt with
        | Some t -> t.UtcDateTime.ToString("o", System.Globalization.CultureInfo.InvariantCulture)
        | None -> ""

    /// ANALYZEの結果1行。
    let private row (s: TableStats) =
        [|
            SqlValue.Text s.Table
            SqlValue.Int s.RowCount
            SqlValue.Int(int64 s.Columns.Length)
            SqlValue.Text(columnNdvText s)
            SqlValue.Text(columnNullsText s)
            SqlValue.Text(columnRangesText s)
            SqlValue.Text(indexPrefixText s)
            SqlValue.Text(histogramText s)
            SqlValue.Text(mcvText s)
            SqlValue.Text(pairNdvText s)
            SqlValue.Int(int64 (System.Math.Round s.RowBytes))
            SqlValue.Text(analyzedAtText s)
        |]

    /// ANALYZEの結果（見出しと1テーブル1行）を作る。
    let rows = List.map row >> Array.ofList >> StatementResult.ofRows 0 columns
