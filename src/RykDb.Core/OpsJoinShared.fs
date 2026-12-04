// ===========================================================================
// OpsJoinShared — 結合の共通ヘルパー。
// ===========================================================================

namespace RykDb.Core

module internal OpsJoinShared =

    /// 退避した右を左ブロックごとに流すときの左ブロック行数。
    let SpilledBlockRows = 64

    /// 行の末尾にNULLを足した新しい行を作る。
    /// `Array.create` + `Array.append` の2回の割当を避ける。
    let padWithNulls (row: SqlValue array) (width: int) =
        let combined = Array.zeroCreate<SqlValue>(row.Length + width)
        Array.blit row 0 combined 0 row.Length
        Array.fill combined row.Length width SqlValue.Null
        combined

    /// 結合キーの値だけを取り出す（キー配列を作る）。
    let keyOf (row: SqlValue array) = Array.map (fun i -> row.[i])

    /// 結合キーをSQLの等値（`DISTINCT` / `ValueSet` と同じ `keyNormalize`）で符号化する。
    /// 型が違うキー（INTEGERとDECIMAL）でも同じ値なら同じキーになる。
    let encodeNormalizedKey (row: SqlValue array) (keys: int array) =
        KeyBuilder.ofValues (keys |> Array.map (fun i -> SqlValue.keyNormalize row.[i]))

    /// 等値結合のキーがNULLを含むか（SQLではNULLは一致しない）。
    let hasNullKey (row: SqlValue array) =
        Array.exists (fun i -> SqlValue.isNull row.[i])

    /// residualのON表現をリストにする。
    let residualExprs =
        function
        | None -> []
        | Some p -> [ p ]

    /// 等値キー以外のON句（residual）を評価する。
    /// 左右の行を連結せずに評価する。
    let residualMatches (resolve: Prepared) (lrow: SqlValue array) (rrow: SqlValue array) =
        function
        | None -> DbOk true
        | Some p -> Eval.matchesJoinedV resolve lrow rrow p

    /// ON句・residualの列参照を検査する。
    /// 入力が0行でも未知の列は演算子の構築時にNameErrorにする。
    let checkExprs (leftSchema: Schema) (rightSchema: Schema) (exprs: Expr list) =
        Eval.checkPrepared (Eval.prepare (Schema.concat leftSchema rightSchema) exprs)

    /// residual（等値キー以外のON句）の列参照を検査する。
    let checkResidual (leftSchema: Schema) (rightSchema: Schema) =
        function
        | None -> Ok()
        | Some p -> checkExprs leftSchema rightSchema [ p ]
