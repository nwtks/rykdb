// ===========================================================================
// Predicate — ANDの平坦化と再結合。
// 依存: Expr
// ===========================================================================

namespace RykDb.Core

module internal Predicate =
    /// 未処理の式のスタックを辿って `AND` を平坦化する。
    /// conjunctは逆順で積み、最後に `List.rev` する（末尾再帰・O(n)）。
    [<TailCall>]
    let rec private flattenLoop (acc: Expr list) =
        function
        | [] -> List.rev acc
        | Expr.Binary(BinaryOp.And, a, b) :: rest -> flattenLoop acc (a :: b :: rest)
        | x :: rest -> flattenLoop (x :: acc) rest

    /// `AND` を平坦化してconjunctのリストにする。
    /// <remarks>
    /// 両方の再帰が末尾位置にあるので、深い `AND` チェーンでもスタックが積み上がらない。
    /// </remarks>
    let splitConjuncts (e: Expr) = flattenLoop [] [ e ]

    /// conjunctを全部 `AND` で繋ぎ直す。
    let joinConjuncts =
        function
        | [] -> None
        | [ x ] -> Some x
        | x :: rest -> Some(List.fold (fun acc p -> Expr.Binary(BinaryOp.And, acc, p)) x rest)
