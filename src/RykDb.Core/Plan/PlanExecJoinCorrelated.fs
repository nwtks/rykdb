// ===========================================================================
// PlanExecJoinCorrelated — 相関サブクエリ向けの行写像と述語変換。
// 依存: Expr / Schema / SqlValue
// ===========================================================================

namespace RykDb.Core

module internal PlanExecJoinCorrelated =
    /// 評価行を論理スキーマ（FROM順）の行へ写す関数。
    /// 評価スキーマの列がすべて論理スキーマに属するときだけ作る
    /// （集約後など行の形が違うスキーマでは `None`）。
    /// 評価行に無い論理列は `SqlValue.Unloaded` で埋め、外側参照として解決させない
    /// （結合途中の行から後続テーブルを参照した場合は評価時のNameErrorになる）。
    /// 評価列の位置から、論理列を読むための逆写像を作る。
    let private remapSource (width: int) (positions: int array) =
        let source = Array.create width -1
        positions |> Array.iteri (fun fromIdx toIdx -> source.[toIdx] <- fromIdx)
        source

    /// 逆写像が恒等なら写像は不要。
    let private isIdentityRemap = Array.mapi (fun i p -> i = p) >> Array.forall id

    /// 逆写像から行を写す関数を作る（範囲外はUnloaded）。
    let private remapRow (source: int array) (row: Row) =
        Array.init source.Length (fun i ->
            let j = source.[i]

            if j >= 0 && j < row.Length then
                row.[j]
            else
                SqlValue.Unloaded)

    /// 評価列を論理スキーマで解決した位置（解決不能は -1）。
    let private resolvedPositions (logical: Schema) (evaluated: Schema) =
        evaluated.Columns
        |> Array.map (fun c ->
            match
                Schema.resolve
                    {
                        Qualifier = c.Qualifier
                        Name = c.Name
                    }
                    logical
            with
            | Ok i -> i
            | Error _ -> -1)

    /// 評価列→論理列の逆写像から行の写しを作る（恒等ならNone）。
    let private remapOfPositions (width: int) (positions: int array) =
        let source = remapSource width positions

        if isIdentityRemap source then
            None
        else
            Some(remapRow source)

    /// 評価用スキーマから論理スキーマへ行を写す関数を作る（恒等ならNone）。
    let private rowRemap (logical: Schema) (evaluated: Schema) =
        let positions = resolvedPositions logical evaluated

        if positions |> Array.exists (fun i -> i < 0) then
            None
        else
            remapOfPositions logical.Columns.Length positions

    /// 相関サブクエリの実行へ行の写しを挟む。
    let private rewriteCorrelatedRun (remap: Row -> Row) (e: Expr) =
        Expr.rewrite
            (fun x ->
                match x with
                | Expr.CorrelatedSubquery c ->
                    Expr.CorrelatedSubquery
                        { c with
                            Run = fun row -> c.Run(remap row)
                        }
                | _ -> x)
            e
        |> function
            | Ok rewritten -> rewritten
            | Error _ -> e

    /// 行の写しが有るときだけ相関サブクエリへ挟む。
    let private adaptCorrelatedWith (remap: (Row -> Row) option) (e: Expr) =
        match remap with
        | None -> e
        | Some remap -> rewriteCorrelatedRun remap e

    /// 式に含まれる相関サブクエリへ、評価行を論理スキーマ（FROM順）へ写す処理を挟む。
    /// 結合順を並べ替えても、相関サブクエリの外側参照が正しい列を読むようにする。
    /// 相関サブクエリを含まない式には何もしない（行ごとの割当を増やさない）。
    let adaptCorrelated (logical: Schema) (evaluated: Schema) (e: Expr) =
        if Expr.hasCorrelated e then
            adaptCorrelatedWith (rowRemap logical evaluated) e
        else
            e
