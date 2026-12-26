// ===========================================================================
// SpillTypes — 退避の共有契約（作業メモリ予算と RowSpool）。
// 依存: ScanScope
// ===========================================================================

namespace RykDb.Core

/// クエリが使ってよいメモリ作業領域とスピル先。
/// <remarks>
/// バイト数は管理メモリの概算で、負値は「無制限（スピルしない）」を意味する。
/// </remarks>
type internal MemoryBudget =
    {
        /// 演算子が作業用に保持してよい量（`ValueCodec.managedRowBytes` の合計）。
        Work: int64
        /// 1回のソートで受け皿に溜めてよい量。
        Sort: int64
        /// 一時ファイルの置き場所（`None` はOSの一時ディレクトリ）。
        Directory: string option
        /// このクエリの走査台帳。早期終了で開いたrunを閉じて消すために使う。
        Scope: ScanScope option
    }

module internal MemoryBudget =
    /// 既定（作業256MiB / ソート受け皿64MiB / OSの一時ディレクトリ）。
    let Default =
        {
            Work = 256L * 1024L * 1024L
            Sort = 64L * 1024L * 1024L
            Directory = None
            Scope = None
        }

    /// 上限なし（一切スピルしない）。
    let Unlimited =
        {
            Work = -1L
            Sort = -1L
            Directory = None
            Scope = None
        }

    /// 上限を超えたか（負の上限は無制限）。
    let exceeded (limit: int64, used: int64) = limit >= 0L && used > limit

/// 何度でも先頭から読める行の並び。
/// 上限内ならメモリ、超過したらrunファイルへ退避する。
[<RequireQualifiedAccess>]
type internal RowSpool =
    /// メモリに収まっている行。
    | Memory of Row array
    /// runファイルへ退避した行（パスの並びは入力順）。
    /// `bytes` は書き出し時の管理メモリ概算。会計しない経路は -1（不明）。
    | Disk of paths: string list * count: int * bytes: int64
