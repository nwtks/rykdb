// ===========================================================================
// StatsMath — 標本・NDV・ヒストグラムの数値計算。
// 依存: Hashing
// ===========================================================================

namespace RykDb.Core

module internal StatsMath =
    /// 線形合同法の乗数（reservoir sampling用）。
    [<Literal>]
    let LcgMultiplier = 6364136223846793005L

    /// 線形合同法の加数。
    [<Literal>]
    let LcgIncrement = 1442695040888963407L

    /// ANALYZEの標本数の上限。
    [<Literal>]
    let MaxSampleRows = 100_000

    /// 列ペアNDV用の行reservoir（全体の先頭ではなく一様標本）。
    /// ANALYZEの所要時間を抑えるため、列NDVの標本より小さくする。
    [<Literal>]
    let PairSampleRows = 4096

    /// 列ペアNDVを取る列数の上限（8列なら28組）。
    [<Literal>]
    let PairMaxColumns = 8

    /// ヒストグラムの標本数。
    [<Literal>]
    let HistogramSamples = 1024

    /// ヒストグラムのバケット数。
    [<Literal>]
    let HistogramBuckets = 32

    /// テキスト標本の最大件数。
    [<Literal>]
    let TextSampleLimit = 128

    /// 等頻度の境界位置を選ぶ。
    let histogramBoundaries (buckets: int) (values: float array) =
        let last = values.Length - 1

        [
            for k in 0..buckets -> values.[int (System.Math.Round(float k * float last / float buckets))]
        ]

    /// 標本から等頻度ヒストグラムの境界を選ぶ（`buckets + 1` 個）。
    /// 値の分布が偏っていても、境界が同じ割合の行を区切るのでCDFの推定がぶれにくい。
    /// 標本が少ないときは全標本をそのまま返す。
    let equiDepthHistogram (buckets: int) (samples: float list) =
        match samples |> List.sort with
        | [] -> []
        | sorted ->
            let values = Array.ofList sorted

            if values.Length <= buckets then
                List.ofArray values
            else
                histogramBoundaries buckets values

    /// 線形合同法の次の乱数（reservoir sampling用）。
    let nextRandom (state: int64) = state * LcgMultiplier + LcgIncrement

    /// 標本の件数を全体の件数へスケールする。
    let scaleCount (sampleSize: int64) (totalRows: int64) (n: int64) =
        if sampleSize <= 0L then
            n
        else
            (n * totalRows + sampleSize / 2L) / sampleSize

    /// reservoirの置換位置を求める。
    /// LCGの状態をそのまま `% bound` に使うと下位ビットの周期が短く、
    /// 置換されるスロットが偏る（昇順の主キーでヒストグラムが低値側に寄る）。
    /// `Hashing.mix` で攪拌してから剰余を取る。
    let randomIndex (state: int64) (bound: int64) =
        int (Hashing.mix (uint64 state) % uint64 bound)

    /// 2回以上現れた値を多い順に最大mcvLimit個返す（件数は標本→全体へスケール）。
    let frequentValues
        (mcvLimit: int)
        (totalRows: int64)
        (sampleSize: int64)
        (counts: System.Collections.Generic.Dictionary<string, int64>)
        =
        counts
        |> Seq.filter (fun kv -> kv.Value >= 2L)
        |> Seq.map (fun kv -> kv.Key, scaleCount sampleSize totalRows kv.Value)
        |> Seq.sortByDescending (fun (value, rows) -> rows, value)
        |> Seq.truncate mcvLimit
        |> List.ofSeq

    /// 標本のNULL件数を全体の件数へスケールする（標本が空なら0）。
    let scaleNulls (totalRows: int64) (sampleSize: int64) (nulls: int64) =
        if sampleSize <= 0L then
            0L
        else
            (nulls * totalRows + sampleSize / 2L) / sampleSize

    /// 標本の1回値・2回値の数を数える。
    let singletonDoubletonOf (counts: System.Collections.Generic.Dictionary<string, int64>) =
        counts
        |> Seq.fold
            (fun (f1: int64, f2: int64) kv ->
                if kv.Value = 1L then f1 + 1L, f2
                elif kv.Value = 2L then f1, f2 + 1L
                else f1, f2)
            (0L, 0L)

    /// Chao1推定量（重複があれば補正、全値が1回なら線形スケール）。
    let ndvEstimateOf (sampled: int64) (singletons: int64) (doubletons: int64) (totalRows: int64) (sampleSize: int64) =
        if doubletons > 0L then
            float sampled + float singletons * float singletons / (2.0 * float doubletons)
        elif singletons = sampled then
            float sampled * float totalRows / float sampleSize
        else
            float sampled + float singletons * float (singletons - 1L) / 2.0

    /// 標本の異なり値数を全体へ推定する。
    /// 単純な線形スケール（観測NDV × 全体行数 ÷ 標本行数）は、
    /// 観測NDVが標本サイズに近い列（重複の多い列）で大きく過大評価する。
    /// 重複があればChao1推定量、全値が1回ずつなら線形スケールを使う。
    /// 結果は観測値以上・全体の行数以下に収める。
    let estimateNdv
        (totalRows: int64)
        (sampleSize: int64)
        (counts: System.Collections.Generic.Dictionary<string, int64>)
        =
        let sampled = int64 counts.Count

        if sampleSize <= 0L || sampleSize >= totalRows || sampled <= 0L then
            sampled
        else
            let singletons, doubletons = singletonDoubletonOf counts
            let estimate = ndvEstimateOf sampled singletons doubletons totalRows sampleSize
            let rounded = int64 (System.Math.Round estimate)
            min totalRows (max sampled rounded)
