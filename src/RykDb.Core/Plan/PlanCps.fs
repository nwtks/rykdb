// ===========================================================================
// PlanCps — CPSのリスト走査。
// 依存: DbError
// ===========================================================================

namespace RykDb.Core

module internal PlanCps =
    /// CPSのリスト走査。
    /// 1件ずつ `f` に渡し、書き換え結果を積み直して最後に継続 `k` へ渡す。
    /// 継続呼び出しが末尾になるので、リスト長に依存せずスタックは積み上がらない。
    [<TailCall>]
    let rec traverseC
        (k: 'a list -> Result<'r, DbError>)
        (f: ('a -> Result<'r, DbError>) -> 'a -> Result<'r, DbError>)
        (acc: 'a list)
        (pending: 'a list)
        =
        match pending with
        | [] -> k (List.rev acc)
        | x :: rest -> f (fun x2 -> traverseC k f (x2 :: acc) rest) x

    /// CPSのリスト走査（要素の型が変わる版）。
    /// `traverseC` は入出力が同じ型のときだけ使える。
    /// 自己再帰は `f` へ渡すラムダの中にあるので、
    /// 監査上は非末尾として扱われる（`traverseC` と同じ）。
    [<TailCall>]
    let rec mapC
        (k: 'b list -> Result<'r, DbError>)
        (f: ('b -> Result<'r, DbError>) -> 'a -> Result<'r, DbError>)
        (acc: 'b list)
        (pending: 'a list)
        =
        match pending with
        | [] -> k (List.rev acc)
        | x :: rest -> f (fun y -> mapC k f (y :: acc) rest) x
