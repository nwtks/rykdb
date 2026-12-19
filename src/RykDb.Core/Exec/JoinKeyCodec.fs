// ===========================================================================
// JoinKeyCodec — 結合キーの符号化・NULL判定・残差述語の判定。
// 依存: DbError / Eval / EvalPrepare / KeyBuilder / Schema / SqlValue / SqlValueCompare
// ===========================================================================

namespace RykDb.Core

module internal JoinKeyCodec =

    /// 退避した右を左ブロックごとに流すときの左ブロック行数。
    let SpilledBlockRows = 64

    /// 行の末尾にNULLを足した新しい行を作る。
    /// `Array.create` + `Array.append` の2回の割当を避ける。
    let padWithNulls (row: Row) (width: int) =
        let combined = Array.zeroCreate<SqlValue>(row.Length + width)
        Array.blit row 0 combined 0 row.Length
        Array.fill combined row.Length width SqlValue.Null
        combined

    /// 結合キーの値だけを取り出す（キー配列を作る）。
    let keyOf (row: Row) = Array.map (fun i -> row.[i])

    /// 結合キーをSQLの等値（`DISTINCT` / `ValueSet` と同じ `keyNormalize`）で符号化する。
    /// 型が違うキー（INTEGERとDECIMAL）でも同じ値なら同じキーになる。
    let encodeNormalizedKey (row: Row) (keys: int array) =
        KeyBuilder.ofValues (keys |> Array.map (fun i -> SqlValueCompare.keyNormalize row.[i]))

    /// ハッシュ結合用の結合キー符号化。
    /// `floatKeys` がtrueのキーは REAL と INTEGER/DECIMAL を `keyNormalizeNumeric` で寄せる。
    /// この丸めは `compareValuesV` より粗いので、呼び出し側は元の等値を residual で再検査する。
    /// 非有限の REAL は比較自体が TypeError なので、ここでも同じエラーを返す。
    let encodeHashKey (row: Row) (keys: int array) (floatKeys: bool array) =
        if floatKeys |> Array.exists id then
            keys
            |> Array.mapi (fun i k ->
                if floatKeys.[i] then
                    match row.[k] with
                    | SqlValue.Real f when System.Double.IsNaN f || System.Double.IsInfinity f ->
                        err (DbError.typeError "NaNや±Infinityは数値比較できません")
                    | value -> ret (SqlValueCompare.keyNormalizeNumeric value)
                else
                    ret (SqlValueCompare.keyNormalize row.[k]))
            |> all
            >>= KeyBuilder.ofValues
        else
            encodeNormalizedKey row keys

    /// 等値結合のキーがNULLを含むか（SQLではNULLは一致しない）。
    let hasNullKey (row: Row) =
        Array.exists (fun i -> SqlValue.isNull row.[i])

    /// residualのON表現をリストにする。
    let residualExprs =
        function
        | None -> []
        | Some p -> [ p ]

    /// 等値キー以外のON句（residual）を評価する。
    /// 左右の行を連結せずに評価する。
    let residualMatches (resolve: Prepared) (lrow: Row) (rrow: Row) =
        function
        | None -> DbOk true
        | Some p -> Eval.matchesJoinedV resolve lrow rrow p

    /// ON句・residualの列参照を検査する。
    /// 入力が0行でも未知の列は演算子の構築時にNameErrorにする。
    let checkExprs (leftSchema: Schema) (rightSchema: Schema) (exprs: Expr list) =
        EvalPrepare.checkPrepared (EvalPrepare.prepare (Schema.concat leftSchema rightSchema) exprs)

    /// residual（等値キー以外のON句）の列参照を検査する。
    let checkResidual (leftSchema: Schema) (rightSchema: Schema) =
        function
        | None -> Ok()
        | Some p -> checkExprs leftSchema rightSchema [ p ]
