# 開発で踏んだ落とし穴

この文書は、RykDbの実装で実際に発生したバグと再発防止策をまとめたもの。
設計・仕様・現在の実装の説明は[`architecture.md`](architecture.md)へ置き、
ここには実際に踏んだ障害とその対策だけを書く。
不変条件は [`invariants.md`](invariants.md)、
コーディング規約は [`coding-conventions.md`](coding-conventions.md)、
検証手順は [`development.md`](development.md) を参照する。

## 1. 基本原則

- 履歴のある不具合は、まず再現テストを追加する。
- 失敗は例外ではなく `Result<'T, DbError>` またはホットパス用の `DbResult<'T>`で返す。
- 同じ走査・再帰・スキーマ解決を複数箇所に実装しない。
- 可変コレクションは演算子・解析・退避処理ごとの作業領域に閉じ込める。
  モジュールスコープやクエリ間で共有しない。
- 内部に保持する配列・キー・行は複製する。
- クエリの状態は値として進める。
- 要素数や深さに比例する反復は末尾再帰またはCPSにする。
- WALへのcommit到達をcommit pointとする。
  後続のflushやcompactionの失敗でcommit済みの内容を巻き戻さない。
- 壊れたデータや不整合を空結果・既定値に変換しない。
- 回帰テスト、ビルド、型監査、TailAuditを実行する。

## 2. Pull演算子と再帰

### 2.1 `Op.Step`は遅延ではない

`Op.Step(row, nextOp)`の第2引数は継続であり、次の行を遅延生成する関数ではない。
厳格評価のため、再帰呼び出しを第2引数へ直接渡すと全行分の連鎖を構築するか無限再帰になる。

既知の有限連鎖には`Op.emit`を使う。
それ以外の継続は`Op.compute`で遅延生成する。

```fsharp
// 非推奨
let rec loop () =
    Op.emit row (loop ())

// 推奨
let rec loop () =
    Op.compute (fun () -> OpStep.OpRow(row, loop ()))
```

### 2.2継続を別ループへ付け替えない

filter、map、joinは現在のループを進める継続を使う。
述語を通した後に元の継続を捨てて別ループを作り直すと、行の重複や欠落が起きる。
特にJOINでは結合済みの左行に対する次の右行を元の右走査ではなく現在の結合ループへ渡す。

### 2.3結合演算子に再帰を載せない

`next cur >>= fun ... -> go ...`の形はフレームを要素数ぶん積む。
走査は次の状態を返して末尾再帰で進める。

```fsharp
let rec go cur =
    match Op.next cur with
    | OpStep.OpError error -> err error
    | OpStep.OpDone -> ret ()
    | OpStep.OpRow(row, next) ->
        add row
        go next
```

再帰呼び出しの後に処理を残さない。
`Result.map`、`>>=`、レシーバ内で自己再帰しない。

### 2.4可変な走査状態は演算子ごとに作る

DISTINCT、集約、ハッシュ結合の`seen`、グループ表、右側ハッシュ表をモジュールスコープへ置くとクエリ間で共有される。
演算子を構築する関数の中で作り、その`Op`の中だけで保持する。

### 2.5エラーを空行へ変換しない

式評価やJOINのON評価の失敗を`Op.Empty`へ変換すると一致なしに見えてエラーが消える。
`OpError`として呼び出し元まで伝播する。

### 2.6 `Op`はone-shot

`Op.next cur`を呼んだ後は元の`cur`ではなく返された`nxt`を使う。
同じ値を再利用すると重複、欠落、無限ループのいずれかになる。

構築は`Op.Empty`、`ofRow`、`ofArray`、`emit`、`compute`だけを使う。
共用体のケースは`Op.fsi`で隠す。

## 3. 計画・実行・スキーマ

### 3.1子へ渡すスキーマを区別する

Sort、Aggregate、Joinには次の2種類のスキーマがある。

- 子を読む側のスキーマ、つまり子の出力
- 子を実行する側のスキーマ、つまり現在の入力

下へ渡すのは現在の入力スキーマ。
集約後のヘッダを子へ渡すと集約引数やGROUP BY列を解決できない。

入れ子JOINは元のスキーマから右テーブル名を除く方法ではなく、`outputOf ctx inSchema leftTree`で左部分木の実レイアウトを求める。

### 3.2 JOINの右部分木を捨てない

WHERE pushdownで右部分木の`Filter`を実行せずスキャンへ直接入れると、右テーブルだけの述語と横断述語が失われる。

- INNER JOINだけを安全にpushdownする。
  LEFT JOINの右側述語は結合後に置く。
- `ScanPlanner.impliedByScan`が走査で保証済みの等値述語を`Filter`から除く。
- INLでは右部分木を実行しないため、吸収済みの等値を`JoinStrategy.absorbedPredicates`で`Expr`へ再構成してresidualへ戻す。
- 再構成した列を右の列マスクへ含める。
  含めないと`Unloaded`と比較して結果を誤る。再構成できない場合はINLを選ばない。

### 3.3 ORDER BYと集約出力

集約後の出力では修飾列名が残ることがある。
修飾名を優先し、解決できない場合だけ修飾なしへフォールバックする。

`ORDER BY 1`は式ではなく実装側で項目へ置き換える。
項目番号は1始まりとし、範囲外は構文エラーにする。

集約後の`COUNT(*)`、集約別名、序数、GROUP BY式は列参照として評価できない。
`AggExpr.prepareAggExprs`で、`SELECT`、`HAVING`、`ORDER BY`に共通してGROUP BY値と集約値のスロット参照へ置換する。

### 3.4セミ/アンチ結合（EXISTSのdecorrelation）

ValueSetで表せない相関`EXISTS` / `NOT EXISTS`は、`Decorrelate.rewrite`が`Logical.SemiJoin` / `Logical.AntiJoin`へ置き換える。

踏んだ落とし穴：

- ハッシュ表のキーは`byte array`なので`HashIdentity.Structural`で作る。
  既定の配列比較は参照等価で、同じキーでも一致せず静かに0行になる。
- 剥がした射影（`SELECT nope ...`）の未知の列も検査する。
  置き換えると投影を評価しないので、検査しないと`NameError`が消える。
- 結合述語にサブクエリ（入れ子の相関）が残る形は置き換えない。
  内側の計画時に解決済みでなければ、`Run`が受け取る行の形が変わってしまう。
- 内側の木に外側参照が残る（後続JOINを参照する等）場合も置き換えない。
  従来どおりApplyが`NameError`を返す。
- キーの等値は`keyNormalize`で判定する。素の`KeyBuilder`は型タグを持つので、
  `INTEGER 1`と`DECIMAL 1.0`をそのまま積むと静かに0行になる。
- INLの別名・索引・統計は内側の文脈（`plan.Context`）で引く。
  外側の文脈には内側の別名が無く、`tableOf`が`None`になってINLが選ばれない。
- INLの右マスクにはresidualの参照列を足す（`d.id > o.v` の `d.id` など）。
  足さないと`Unloaded`と比較することになる。

回帰は`SqlReference: 相関EXISTS / NOT EXISTSはセミ・アンチ結合へ書き換えられる` /
`SqlReference: 退避した右を持つセミ・アンチ結合も同じ結果を返す` /
`SqlReference: 型が違う相関INはセミ結合でハッシュになる` /
`SqlReference: 統計がある相関セミ結合は索引で引く`。

### 3.5スカラー相関集約と正のINのdecorrelation

- `COUNT`は一致なしで`NULL`ではなく`0`。
  `LeftJoin` + `Aggregate`ではグループが無いと右側が`NULL`になるので、`COUNT`だけ`COALESCE(結果, 0)`で包む。
  `SUM`/`AVG`/`MIN`/`MAX`は`NULL`のままが正しい。
- 生成列は`__corr<n>_key` / `__corr<n>_val`と出現順で一意にする。
  表示名（`MAX(x.v)`）を使うと同じ文に同じ形のサブクエリが2つあるとき列名が衝突する。
- 内側に`GROUP BY` / `HAVING` / `LIMIT` / `OFFSET` / `DISTINCT` / 集合演算があると書き換えない
  （グループが複数になり得る・評価位置が変わる）。
- 集約結果の型は分かる範囲で埋める。
  型が無いと相関キーの等値がハッシュ結合のキーにならず、入れ子ループに落ちる。
- 正の`IN`はセミ結合にする。
- `NOT IN`は内側にNULLがあると不一致が`FALSE`ではなく`UNKNOWN`になる。
  単純なアンチ結合では意味が変わるので、`ON`に`左辺IS NULL OR内側列IS NULL OR左辺 = 内側列`を足したNULL-awareアンチ結合にする。
  - 「左辺がNULLのときは、内側の集合が空なら`TRUE`（残す）」を忘れない。
    アンチ結合は「ONがTRUEになる内側行が無い」ときに行を残すので、左辺NULLをONへ入れると集合が空のときだけ残る。
  - 内側の相関がNULLのときは内側WHEREが`UNKNOWN`になって集合が空になる。
    ハッシュ結合がNULLキーを一致させない性質とそのまま揃う。

回帰は`SqlReference: スカラー相関集約はLeftJoin + Aggregateへ書き換えられる` /
`SqlReference: 正の相関INはセミ結合へ、NOT INはNULL-awareアンチ結合へ書き換えられる` /
`SqlReference: 相関NOT INはNULL-awareアンチ結合へ書き換えられる`。

### 3.6マーク結合（SELECT句・OR配下の相関）

`WHERE`をセミ/アンチ結合へ潰せない位置の相関`EXISTS` / `IN`は`Logical.MarkJoin`にする。

踏んだ落とし穴：

- ハッシュキーは内側`WHERE`（`whereOn`）からだけ取る。
  `IN`のキー等値まで混ぜると、相関が非等値のときにキーが作れず入れ子ループへ落ちる
  （1000×1000で464ms → 42ms）。
- 相関が非等値のときは`IN`のキー（`keyOn`）で内側を引く（`HashJoin(in)`）。
  キーの符号化は`SqlValueCompare.keyNormalize`（`DISTINCT` / `ValueSet`と同じ）なので、`INTEGER 1`と`DECIMAL 1.0`は同じキーになる。
  `KeyBuilder`の素の符号化は型タグを持つため、そのまま使うと型違いが静かに0行になる。
  `IN`のNULLはキーがNULLの行を別に持ち、`whereOn`を通るかで判定する。
- `IN`のキー等値とNULL条件は残差として候補ごとに評価する。
  マーカーの値は「一致 = `TRUE`」「一致なし & NULL条件 = `NULL`」「それ以外 = `FALSE`」。
- 右が作業メモリを超えたら、セミ/アンチ結合と同じく左64行ブロック×右ストリームへ落とす。
  ハッシュ表は作れないので、ここで`InternalError`を返さないこと。
- NULL条件に「左辺が`NULL`」を忘れると、`IN`が`NULL`ではなく`FALSE`になる。
  内側が空でない限り`NULL`なので、`内側IS NULL OR左辺IS NULL`を候補行ごとに見る。
- 内外のスキーマが同じ列名を持つと、無修飾の外側列が内側へ吸われる。
  ベンチやテストで相関を意図するときは別名を付ける（付け忘れると相関なしと判定される）。
- 集合演算や派生テーブルを枝に持つ内側は、外側参照をその枝の入力スキーマで判定する。
  ここを「解決可能」と誤判定すると、外側参照がマーク結合の書き換えへ漏れて`列 'x' が存在しません`になる。

`EXPLAIN`は`MarkJoin(HashJoin, as __mark0, where=..., in=..., null=...) [EXISTS/IN->MARK]`を出す。
`EXPLAIN ANALYZE`は各ノードの実測行数を`actual=`で出し、
書き換えで作ったノードには`[EXISTS->SEMI]` / `[IN->SEMI]` / `[NOT-IN->ANTI]` /
`[NOT-EXISTS->ANTI]` / `[SCALAR->LEFT]` / `[EXISTS/IN->MARK]`を付ける。

回帰は`SqlReference: SELECT句とOR配下の相関サブクエリはマーク結合になる` /
`SqlReference: 非等値相関のINマーカーはキーで引く` /
`SqlReference: 型が違うINマーカーもキーで引く` /
`SqlReference: 退避した右を持つマーク結合も同じ結果を返す` /
`結合: INのキーで引くマーク結合は3値のマーカーを返す`。

### 3.7 DMLの候補絞り込み（相関EXISTS / IN）

`UPDATE` / `DELETE` の `WHERE` に相関 `EXISTS` / `IN` があると、`dmlCandidateScan` のOpをセミ/アンチ結合で包んで候補を絞り、
その連言は行ごとの再評価から外す（セミ/アンチ結合と厳密に同じ判定になるため）。

- 自己参照も絞る。
  `UPDATE` / `DELETE` は候補を文の開始時点の状態で評価してから書き込むので、文内の先行行の更新は見えない
  （`SqlReference: DMLは候補を集めてから適用するので文内の更新は見えない` で固定）。
  この評価順が変わると、絞り込みも再評価の打ち切りも意味を変える。
- 列マスクは元の `WHERE` から作る。
  絞った `WHERE` から作ると、相関キーの列がマスクから落ちて`SqlValue.Unloadedは符号化できません` になる
  （`deleteMaskFor` は `Expr.hasAnySubquery` も見るため）。
  `DmlOpsUpdate.updateWith` / `DmlOpsDelete.deleteWith` は「元の `WHERE`（型検査と列マスク）」と「評価する `WHERE`」を別に受ける。
- 内側の計画は `OptimizerExec.exec right.Context right.Tree right.Input` でOpにする。
  外側の文脈で `tableOf` を引くと別名が解決できない（セミ結合のINLと同じ罠）。
- 効果の実測（Release・CLI起動込み、2000行の `DELETE ... WHERE EXISTS`）:
  絞らない3.56秒 → 絞って再評価しない1.90秒（全行一致）。
  400行一致では3.34秒 → 1.90秒。

回帰は `SqlReference: DMLの相関サブクエリはdecorrelationの有無で結果が変わらない`
（同一データの2セッションで `Decorrelate` の有無を比較。自己参照・`SET` のスカラーも含む）/
`SqlReference: DMLは候補を集めてから適用するので文内の更新は見えない`。

### 3.8未知の名前を黙らせない

未知の修飾列、未知の`t.*`、重複する識別名は`NameError`または`SyntaxError`にする。
識別子比較は`SqlName.equal`を共通利用する。

未対応の`RIGHT`、`FULL`、`NATURAL`、`OUTER`、`LATERAL`を裸の別名として読むと、
`CROSS`や集合演算の語が別名として吸収され、後続の構文が別の文として解釈される。
`UNION` / `INTERSECT` / `EXCEPT`も裸の別名にしない。

- 未対応構文は明示エラーにする。
- `CROSS JOIN`の`ON` / `USING`は受理しない
  （条件を付けるなら`INNER JOIN ... ON`へ案内する）。
- 集合演算は文の区切り規則へ通す
  （`INTERSECT ALL` / `EXCEPT ALL`は未対応の明示エラー）。
- `LATERAL`は`parseSourceC`と`JOIN LATERAL`の入口で拾う。
- カンマ結合は`parseJoinsLoop`で専用エラーにする。

### 3.9結合アルゴリズム

結合アルゴリズムの選択と結合順の見積りを別々の条件にすると、
DPが前提にしたコストと実際の実行アルゴリズムが食い違う。
両者は同じ条件にする。

- マージ結合は左右が結合キーで昇順かつ左が走査可能な場合だけ選ぶ。
- 結合キーの連言位置が左右で一致しない場合はマージ結合を選ばない。
- ハッシュ結合と索引結合は等値列の型が一致する場合だけ使う。
- 等値キーがない辺は直積とresidualを持つ入れ子ループとして見積る。
- INLは右部分木が走査可能な場合だけ選ぶ。
  派生テーブルはINLにしない。

型が異なる等値は結合キーではなくresidualとして評価する。

### 3.10 `SELECT *`のスキーマを保持する

結合順を並べ替えても行の論理スキーマはFROM順とする。
物理レイアウトと論理スキーマを混同しない。

`OpsProject.project`には展開用スキーマ`inSchema`と評価用スキーマ`outputOf`の両方を渡す。
両者を取り違えるとヘッダと値がずれ、特に`INSERT ... SELECT *`で誤った列へ書き込む。

### 3.11ハッシュ結合の収容判定にspoolを使わない

右パーティションが作業メモリに収まるかを知るためにspoolすると、
収まらない場合に作ったrunを捨てて再分割するため、右全体の読み書きが余分に発生する。

- `Op.toArrayLimited -1 budget.Work`で直接読み込み、
  容量超過を表す`CapacityError`で判断する。
- 既に退避済みなら`Spill.spoolBytes`（書き出し時に記録した管理メモリ概算）で、
  読み切る前に再分割を決める。
- `Spill.spool`の戻り値で判定しない（収まる場合も収まらない場合もrunを作る）。

### 3.12結合グループの退避はメモリ側を内側にする

マージ結合で左行ごとに右グループのrunを先頭から読み直すと、
左がメモリに収まっていてもO(左行数 × 右行数)のI/Oになる。
右が退避したときは特に大きい。

- 左がメモリ・右が退避なら、右を外側に1回だけ流し、左を内側にする
  （`mergeJoinRightOuter`）。
- 退避入れ子ループは左を64行のブロックに溜め、右をブロックごとに1回だけ流す
  （`spilledBlockLoad`）。
- `LEFT`は一致フラグを持ち、未一致の左行を最後にNULL拡張する。
- 回帰: `結合: マージ結合は左がメモリ・右が退避でも結果が同じ` /
  `結合: 退避入れ子ループは右行優先でブロックを流す` /
  `結合: 退避入れ子ループは複数ブロックでも全行を返す`。

### 3.13左が小さくても16本のrunを書かない

右が退避すると、左が数行でも`hashPartitionSide`で16本のrunを書いていた。

- `hashPartitionLeft`がメモリ上の16バケットへ溜め、収まれば`RowSpool.Memory`で返す。
- 溢れた行を書き出すときは、上限超過のきっかけになった行も`Op.emit row nxt`で渡す
  （`nxt`から始めると1行失われる）。
- 再分割では`hashRepartitionOne`のMemory分岐も同じsaltで16本へ分ける
  （片側だけ1本だと`hashJoinStep`の`Array.map2`が長さ不一致で落ちる）。
- 回帰: `結合: 左が小さく右が退避しても左はrunに書かない`。

### 3.14 UNIQUE検査で行ごとにtxnスロットを並べ替えない

`RowDml.scanByIndexPrefixWithTxnMask`が行ごとに`Transaction.slotsOf`を呼ぶと、
`Map.toList`と`Bytes.compare`による再ソートが行数分走り、
一括INSERTがO(n² log n)になる。

- 文の開始時に`DmlOpsShared.UniqueGuard`を作り、`BaseSlots`を1回だけ変換する。
- 文内で確定したキーは不変Mapの`Added`へ積み、後続行はそこを先に見る。
- ストア走査は`RowDml.scanByIndexPrefixWithSlots`に`BaseSlots`を渡す。
- UPDATEのUNIQUE検査も`DmlOpsShared.baseSlotsOf`で文開始時のスロットを1回だけ作り、
  変更行ごとの`Transaction.slotsOf`を避ける。索引列を代入しないUPDATEでは作らない。
- 主キーの重複は`UniqueGuard`ではなく、同じ文の先行行を含む累積`Transaction`で検査する
  （`checkUnique`が`txn`を受け取る。ガードはUNIQUE索引だけを追跡する）。
- 回帰: `SqlReference: 明示transactionのINSERTは前の文のUNIQUE値も見る` /
  `SqlReference: 同じINSERT文内の主キー重複はエラー` /
  `SqlReference: INSERT ... SELECTの生成行が主キー重複ならエラー`。

### 3.15親DELETEのFK検査を常に子の全走査にしない

複数行の親DELETEを常に「親キーの集合 + 子の全走査1回」で検査すると、
索引付きの子でも2行の削除で子の索引全体を読む。

- 子を索引（または主キー）で引けるなら、親が`ForeignKey.MaxParentLookups`（16）以下は
  行ごとのprefix lookup + `LIMIT 1`で検査する。
- 索引を持たない子と16行超は全走査1回にする（行ごとの全走査を繰り返さない）。
- 回帰: `ForeignKey.checkParentDeletes: 少行の親DELETEは子を全走査しない`
  （子20行と2000行の確保量差で経路を検査）。

### 3.16数値リテラルの直後の識別子

数値リテラル直後の識別子を別名として扱うと、
`0x1F`が`0 AS x1F`、`1_000`が`1 AS _000`として通ることがある。
字句解析で`SyntaxError`にする。

### 3.17 `IF EXISTS`は文種で綴りを固定する

`IF [NOT] EXISTS`の`NOT`を省略可能にすると、`DROP TABLE IF NOT EXISTS`が
`IF EXISTS`と同じ意味になり、テーブルを削除してしまう。

- CREATEは`IF NOT EXISTS`だけを受理する。
- DROPは`IF EXISTS`だけを受理する。
- 逆の綴りは`SyntaxError`にする。
- 回帰: `Parser: IF EXISTSとIF NOT EXISTSを取り違えない` /
  `SqlReference: CREATE TABLE IF EXISTSは エラー（IF NOT EXISTSを使う）`。

### 3.18 LEFT JOINを跨ぐINNERの繰り上げはONの参照で決める

`LEFT JOIN`より後ろのINNERを前へ動かすと、`LEFT`の右を見るONでは
NULL拡張の前後で一致判定が変わる。
動かせるのは、ONの参照がその`LEFT JOIN`より前の表だけで閉じているときだけである。

- `JoinBuildStep.hoistAcrossLeft`は、先頭INNER区間を種にして参照が閉じたものだけを
  繰り上げ、残りは元の順に並べ直す。
- 直積になるINNER（先頭区間を1つも参照しないON）も繰り上げない。
- 回帰: `SqlReference: LEFT JOINを跨ぐINNERはLEFTより前に繰り上げる` /
  `SqlReference: LEFTの右を参照するINNERは繰り上げない`。

### 3.19集約スロットのキー

集約スロットの対応付けに表示文字列を使わない。
識別子は大小文字を無視し、リテラルは型タグ付きの正規化キーにする。

表示文字列は衝突する。
例えば`1`と`1e0`は表示上同じになり得る。

### 3.20 0行でも計画時検査を行う

行評価だけで検査すると空の結果に対する列数不一致や不正なLIKE ESCAPEが成功する。

- INSERT SELECTの列数を計画時に検査する。
- LIKEの定数パターンとESCAPEを計画時に検査する。
- 名前解決、集約式、射影式は演算子構築時に検査する。

### 3.21走査を打ち切ったら閉じる

`ScanScope`に任せられるのはscopeへ登録した走査だけ。
LIMIT終端や索引キーの復号エラーでその場で閉じないと、SSTableのFileStreamが最終化まで残る。

`SstScan.dispose`は冪等にする。
ストレージのlimit終端とDMLの索引復号エラーで継続を閉じる。

## 4. LSM・WAL・MANIFEST

### 4.1ポイント検索と範囲検索

ポイント検索に`rangeScan`を使わない。
`rangeScan`は範囲走査であり、10万行規模ではポイント検索より桁違いに遅くなる。
memtableには`getVisible`、ストレージにはlookupを使う。

範囲走査ではファイル選択後も`startKey`より前のエントリをスキップする。
prefix走査では先頭がprefix外でもないか検証する。

### 4.2ファイル番号とレベル

`NextFileNumber`はディスク上の最大番号より大きくする。
MANIFESTへ反映する前に出力ファイルを削除すると、再オープン時に参照先が消える。

### 4.3複数keyspaceの原子性

テーブルと全索引の更新は1つの`Entry array`へまとめ、`StorageEngine.writeBatch`を1回だけ呼ぶ。
テーブルだけが先に見える状態や、索引だけが失敗する状態を作らない。

### 4.4 MANIFESTとSSTableの整合性

MANIFESTが参照するSSTableが欠落したら`CorruptionError`にする。
欠落を黙ってVersionから除いて空DBとして扱わない。

編集履歴を遡り、参照SSTableがすべて存在する最後のVersionを選ぶ。
古いMANIFESTが参照するcompaction入力はロールバックのために残す。

孤児はmtimeを更新して退避し、保持期間を過ぎたものだけ起動時に削除する。

### 4.5 flushとcompactionの失敗

maybeFlushはflush成功後のcompaction失敗でもflush済みengineを返す。
flush失敗時だけpre-flush engineへ戻す。

compactionを停止する場合も入力走査を閉じ、出力の削除とハンドル解放を両方行う。
停止確認は出力境界だけでなく、同一キーグループを畳む`gather`の各ステップで行う。

直近のcompaction失敗は`VersionCoordinator.LastCompactionError`へ保持する。
次のwriteでもworkerへ再試行を通知する。

### 4.6 MANIFEST番号の追随

Unknown installの判定でMANIFESTを読み直した場合、復元された`manifestNumber`を公開する。

読み直したMANIFESTがcompaction出力を参照しているなら削除しない。
これを行わないとflushやcompactionが旧CURRENTへ追記し、再オープン時に出力がVersionへ載らない。

### 4.7細工されたSSTable

ブロック内のキーは直前キー以上にする。
同一キーの複数版は許す。

- ブロック先頭は前ブロックの`LastKey`以上。
- Footerの`MaxSeqNo`は非負。
- `EntryCount = 0`と索引が空は同時に成立する。
- Metaは空テーブル以外の解析失敗を`CorruptionError`にする。

### 4.8走査資源の後始末

遅延走査は継続を捨てることが破棄経路になる。
最初の値だけをラップして`Dispose`すると後続の継続でleaseが残る。

`withResource`で継続を包み、自然終端、破棄、エラーのどこで止まっても1回だけ解放する。

### 4.9 背景flushの凍結memtable

background flushで上限を超えたactive memtableは`FrozenMemtable`として`PublishedState.Frozen`へ移す。
読み取りはactiveと凍結memtableを同じマージへ含め、ポイント検索も複数memtableから最新の可視版を選ぶ。
片方だけを見ると、commit直後にデータが消えたように見えたり、rollback済みに見えたりする。

workerは凍結memtableのSSTableを`installGate`の外で書き、`installGate`内でMANIFESTへ反映する。
`Frozen`からの除去とVersion更新は同じ公開更新で行う。
Versionだけ新しくして凍結分を残すと重複し、逆に先に凍結分を消すとデータを失う。
`FlushNow`と`Close`は凍結分を古い順にflushし、失敗時は未flush分を残す。

回帰: `Phase2StorageTests.fs`の`BackgroundFlush`テスト。

### 4.10 IStorageSyncの同期呼び出し

`SstableWriter`の書き出しは`IStorageSync`を直接呼ばない。
`FileMetaData.writeSstableWithOptions`は書き込み後に`SyncDirectory`を呼ぶ。
ディレクトリ同期を差し替えるテストで`SyncFile`だけをフックすると何も起きない。
同様にMANIFESTとWALの作成・rotateは`SyncDirectory`、WALのcommit fsyncは`SyncFile`を通る。
同期バックエンドを注入するテストは、どちらの操作がどこで呼ばれるかを確認してフックする。

`SupportsDirectorySync = false`のバックエンドを`DurabilityProfile.PowerLoss`へ渡すと
`SessionOptions.validate`がエラーにする。
プロファイルはopen時に一度だけ解決する。

### 4.11 Backup/Restoreの検証

`Backup.RestoreFrom`は一時ディレクトリでDBを開いて全ブロックを検証してからrenameする。
検証せずにrenameすると、壊れたバックアップを正常なDBとして公開してしまう。
バックアップ先・リストア先が既に存在する場合は拒否し、失敗時は一時ディレクトリを消す。
`BackupTo`は確定済みVersionのSSTableだけをコピーし、接続の未commit transactionを含めない。

## 5. MVCC・transaction

### 5.1 SeqNo

putとdeleteには異なるSeqNoを使う。
同一キー・同一SeqNoではtombstoneが負ける規則になるため、
書き込みごとに`NextSeqNo`から採番する。

再オープン時はディスク上の最大SeqNoから`NextSeqNo`と`LastCommitSeqNo`を復元する。
復元しないと既存行が未来の版に見える。

### 5.2 UNIQUEの論理予約

物理索引キーは主キーまで含むため、同じUNIQUE値を持つ別主キーの競合を検出できない。
transactionごとに`@unique:<index>:<encoded value>`を論理予約キーとして保持し、
commit時の競合検査へ含める。
予約キーはWALとSSTableへ書かない。

参照カウントで管理し、値が消えたら解放する。
`RowDml.applyIndexChange`は旧値を解放してから新値を予約する。

予約を解放しないと、次のような誤競合が起きる。

- INSERT (1,'x') → UPDATE email='y'
- 別transactionがINSERT (2,'x')

最終状態に重複がないため競合しない。

### 5.3 DDL

後始末ジャーナル（`.drop-cleanup`）はspace単位で解除する。
DROPの成功時に全体を消すと、別の未完了DROPの対象まで失う。

CREATE INDEXもbackfillの前に索引keyspaceをジャーナルへ書き、
カタログ保存後に取り消す。
backfillで書いたエントリはカタログ保存前に落ちると孤児になる。
ジャーナルがあればopen時に「カタログに無いkeyspace」として回収される。
起動時はカタログに現れたspace（保存に成功したCREATE INDEX）を掃除せず外す。

### 5.4既定値のNULLと保存形

`NOT NULL`列の`DEFAULT`がNULLになると、行を埋めた時点で`NOT NULL`違反を作る。
`CREATE TABLE`と`ALTER ... ADD COLUMN`の両方を`validateColumnDefault`で検査し、
評価結果がNULLなら拒否する。
ALTERの行の書き換えは`Transaction.put`を直接使うので、
DMLの`TableSchema.validateRow`は通らない。
この検査が唯一の防壁になる。

`DEFAULT`をDDLで評価するのは検査のためだけで、保存はしない。
実際の値はINSERT / ALTERの行埋めで再評価する。

`DEFAULT`の保存に`Expr.toDisplayString`を使うと、`DEFAULT 1.0 / 2`が`(1 / 2)`になり、
再オープン後に整数除算の0へ変わる。REALは小数点付きで保存する。
サブクエリは`(subquery)`と表示されて復元できないため、DEFAULTでは拒否する。

### 5.5 ALTERの上限は統計で事前に見る

ALTERのADD / DROP COLUMNは全行を1 transactionに溜めるため、256MiBを超えると途中で落ちる。
`ANALYZE`の`RowCount * RowBytes`が上限以上なら走査を始めずに`CapacityError`を返す。
RENAME COLUMNは行を書き換えないので事前判定の対象外。

### 5.6 RENAMEは物理keyspaceを変えない

`ALTER TABLE RENAME TO`で行を移すと大量行で上限に当たる。
カタログの`StorageName`に旧物理名を固定し、論理名だけを変える。

旧名を再作成すると派生物理名`t:<旧名>`が再び使われるため、
CREATE側で使われていない名前を割り当てる（`#2`以降）。
割り当てないと同じ物理keyspaceを2つのテーブルが共有し、行が混ざる。

暗黙UNIQUE索引の名前はテーブル名を含む。
テーブル改名で索引名を改名しないと、旧名の再作成時に暗黙索引名が衝突し、
新しいテーブルの索引が既存索引を上書きする。

大文字小文字だけの改名もカタログのキーが変わる。
保存差分は名前の完全一致も見ないと、旧キーを消したまま新キーを書かない。

### 5.7 DDL後の採番

カタログ保存と失敗したDDLの後始末はTransactionを介さずengineの`NextSeqNo`から採番する。
書き込み前に`TransactionManager.synchronize`でmanagerを高水位へ合わせる。

合わせないと過去のSeqNoを再利用し、同じキーに同じSeqNoの版ができる。

高水位は`RowStore.lastSeqNo`がengineの`NextSeqNo`、
書込みに成功した最大SeqNo（`RootRuntime.SeqNoHighWater`）、
公開済みVersionの`MaxSeqNo`の最大値として求める。
失敗したDDLのチャンクflushはディスクに書かれるが、ホストのManagerは保存されない。
engineだけを見ると、次のcommitがflush済みの索引エントリやtombstoneを下回るSeqNoを振り、
後の索引再作成で古いエントリが勝ってしまう。
同期ストアはVersionを公開しないため、`SeqNoHighWater`が唯一の記録になる。

### 5.8放棄されたtransaction

finalizerは任意のスレッドで走り、`writeGate`を待つと他のオブジェクトの回収を遅らせる。

finalizerから公開状態やmanagerを直接変更しない。

`RegistrationLease`のfinalizerは`TxnId`を`ConcurrentQueue`へ積むだけとする。
`DatabaseHost.serialized`が`writeGate`内で回収する。

回収は冪等な`abortId`にする。
二重通知やcommit済みのTxnIdでも壊さない。

### 5.9 COMMIT失敗時のtransaction

write-write競合や書き込みバッファの上限超過は再COMMITしても成功しない。
失敗したtransactionを開いたまま残すと、その接続は次の`Begin`でtransaction中と誤認する。

`ConflictError`または`CapacityError`のときは`Engine.executeRollback`でabortし、
`CommitOutcome.RolledBack`を返す。
競合以外のI/O失敗ではtransactionを残す。

transactionがない状態のROLLBACKは成功、COMMITだけがエラーになる。

### 5.10 fsync失敗のCOMMIT

commitの実行・publish・lease解放を完了した後にgate外でfsyncを待つ。
fsyncが失敗してもcommitは適用済みで、再オープン時のWAL再生で復元できる。

`DatabaseHost.Commit`は適用済みと永続化失敗を`CommitOutcome.CommittedUnsynced`へまとめる。
`Session`は接続ローカルをtransaction外へ進めてからエラーを返す。

暗黙commitも適用済みだがエラーになり得る。
以後の文は`CommitDurability`の失敗状態で失敗する。

fsync失敗後はSQLのROLLBACKだけを受け付ける。
ROLLBACKはWALを進めないため接続transactionを閉じられる。
BEGINとDDL/DML/SELECTは従来どおり失敗する。

## 6. 索引・結合・SQL意味論

### 6.1索引選択

索引選択には`TableSchema`と`IndexSchema`を同期させる。
Catalogへ載せないと実行時に索引を見つけられず、失敗または空結果になる。

CREATE INDEXは既存行をbackfillし、失敗時にはカタログへ載せない。
再実行時に残骸を消してやり直せるようにする。

DELETEは主キーと全索引へtombstoneを書く。
索引を更新しないと削除済み行が索引から復活する。

### 6.2 DROPと後始末

DROP後始末はカタログ削除前にジャーナルへ記録し、一定件数ずつtombstoneを消す。

- カタログ保存失敗時にジャーナルを消さない。
- 復旧時の後始末が失敗してもopenは続ける。
  ジャーナルを残して次回再試行する。
- 再オープン時にジャーナルを読み、未完了の削除を再開する。
- 壊れたDROPジャーナルでもopenは続ける。

孤児は保持期間を設け、起動時に期限切れを削除する。

### 6.3 IN、LIKE、3値論理

`IN`は一致があればTRUE、一致せずNULL比較があればUNKNOWN、一致せずNULLだけならFALSEとする。
エラーや不足をfalseへ変換しない。

LIKEのバックトラックではstar位置とtext位置の両方が進まない遷移を作らない。
進行不能なら失敗を返す。

定数LIKEパターンは演算子ごとにキャッシュし、行ごとに再コンパイルしない。

### 6.4 ORDER BYの比較不能

`compareValuesForSortV`が`TypeError`になる組合せを0として比較しない。
INTEGERと±Infinityなど、型クラスが異なる組合せを検出する。

比較可能性の型クラスは有限REAL、非有限REAL、DECIMAL、DATE、TIMESTAMPなどを分け、
新しいクラスが現れたら既存クラスとすべて比較する。
ORDER BY、値集合、マージ結合で共通の判定を使う。

### 6.5マージ結合のキー対応

左右を列名で独立に並べ替えると、`ON a.id = b.k AND a.k = b.id`のようなクロス名等値が反転する。

並べ替えた左の順に右の列が連言位置で対応するか検証し、
対応しない場合はハッシュ結合へフォールバックする。

### 6.6索引の等値prefix

TEXTとBLOBは埋め込みの`0x00`をエスケープするため、
短い値の符号化は続きのある値のbyte prefixになる。
`startsWithPrefix`だけで等値判定すると別の値を拾う。

等値prefixは`[prefix, prefix ++ 0xFF)`の範囲へ切る。
索引キーの後ろに主キーが続くため、主キーの型タグはすべて0xFF未満とする。

この規則をBLOBの等値、UNIQUE、外部キーの子行検索で共通利用する。

## 7. メモリ・退避・列読み込み

### 7.1配列の所有権

memtable、transaction、内部バッファへ渡すキー、行、BLOBは複製する。
呼び出し側の配列変更が内部状態へ伝播しないようにする。

`StatementResult.Rows`と`RowReader`は内部配列とは別の配列とBLOBを返す。
`SqlValue.copyRow`で行とBLOBを複製する。

### 7.2列マスク

列マスクで復号しなかった列は`SqlValue.Unloaded`で表す。
SQLのNULLではない。

比較、ソート、DISTINCT、符号化、型問い合わせへ`Unloaded`を渡さない。
最終結果境界でロード済み行へ変換する。

必要な列だけを復号する。

- 定数SELECT、`COUNT(*)`、DELETE、索引lookupは参照列だけを復号する。
- 非被覆索引は主キーで本体をfetchする。
- 被覆列だけを参照する述語はfetch前に評価できる。
- conjunctをpreFilterへ移しても元のWHEREへ残して再評価する。

範囲走査の上限は`opOfScan`で打ち切る。
返した行を再読み込みして主キーを再符号化しない。

### 7.3 DISTINCT集約の退避

finalizeは`SeenRuns`だけでなく、最後のスピル以降に`Seen`へ溜まった値もrunへ書き出してから集計する。
書き出さないと、最後のスピル以降の値が結果に含まれない。

退避したDISTINCT集約では正規化キーではなく元の値を保持する。

- Mapは`正規化キー → 最初に現れた元の値`
- 重複判定は正規化キー
- runには元の値を書き込む
- finalizeは全runを同時にopenせず、1本ずつ読む

### 7.4退避値集合のBloom

ValueSetのBloomはSQL等値の全表現をキーへ含める。
数値のInt、Decimal、厳密往復可能なReal、およびDATEと同日00:00UTCのTIMESTAMPをキーにする。

符号化バイトだけをキーにすると型やDECIMALスケールが異なる等値を取りこぼす。

### 7.5 spillのcloseとflush

成功経路では`SpillRun.closeSinkResult`または`PartitionWriter.Close`のResultを確認する。
後始末専用の`Sink.Dispose`だけ失敗を握り潰してよい。

最終flushが失敗した場合はEOFではなく`IoError`へする。

### 7.6 runの行長

`SpillRun.readRow`は行長を読んだ時点で確保前に検査する。

- `Int32.MaxValue`を超える値
- seekableならファイル残量を超える値

は確保せず`CorruptionError`にする。

列マスク復号の読み飛ばしと固定長値の読み取りも境界を検査する。
スピル専用の`readValuesSparse`だけが`Unloaded`を許す。

### 7.7上限判定で開いたrun

上限判定で開いたrunは容量超過時に途中で捨てない。
`Spill.loadSpoolLimited`で同期読みし、超過しても`closeSource`する。

`Spill.spool`を`reopen`で読む経路では`forgetSpool`で元の登録を外す。

## 8. 並行実行・接続・通信

### 8.1 DatabaseHostが所有者

RowStoreを開くのはhostだけ。
SessionごとにRowStoreを開くと二重オープンやcommitの非可視が起きる。

通常のSessionとTCPセッションはhostを共有し、hostだけが閉じる。

### 8.2二重オープン

プロセス間は`.rykdb.format`を`FileShare.None`でロックする。
同一プロセスは正規化rootの台帳で二重オープンを拒否する。

オープン途中に失敗してもロックと台帳の登録を解放する。

### 8.3 Session.Close

closed状態を先に確定し、実行中のreaderが0になるまで待ってからrollbackとcloseを行う。
読取り側のtransactionはローカルtransactionへ書き戻さない。

接続ごとの`Session.readers`だけでは他接続の読み取りを守れない。
`DatabaseHost`も読み取りleaseを数え、`DatabaseHost.Close` / `SessionPool.Close`は
全接続の読み取りが終わるまで待ってからストアを閉じる。
待たずに閉じると、走査中のSSTableが消え得る。

### 8.4 read snapshotとファイルpin

committed stateを捕捉してから別にpinすると、捕捉とpinの間にcommitが入り、
pinしたVersionが捕捉時のsnapshotより後のGC境界を持ち得る。
そのVersionでは、そのsnapshotで見えていた版が既に落ちている。

`AcquireReadSnapshot`はcommitted stateを捕捉し、現在のVersionをpinし、
`PublishedState.LastCommitSeqNo`が捕捉したsnapshotを超えていなければ採用する。
超えていればleaseを返して取り直す（`DatabaseHost.snapshotNeedsRetry`）。
文ごとのsnapshot登録は実行中だけではなく、バッチ全体の実行中をregistryへ固定する。

文の終端でsnapshot登録とVersion pinを解放する。

- ❌ `PublishedState.ActiveSnapshot`だけを見て「捕捉後のcommit」を判定する。
  `ActiveSnapshot`は新しい登録で下がるため、境界 C+2 のcompactionが C の版を落とした後、
  C+1 の登録で境界が C+1 に下がると、`C+1 > C+1` が偽になって取り直さない。
  古いsnapshotで行が消える（実測: 一時テストで 0 行）。
- ✅ `PublishedState.LastCommitSeqNo`（公開済みcommitの単調増加値）で判定する。
  `ActiveSnapshot`の比較は防御として残す。
- 回帰: `DatabaseHost: 読み取りsnapshotはGC境界が下がっても捕捉後のcommitを取り直す`。

### 8.5 background compaction

compaction workerは`TaskCreationOptions.LongRunning`で専用スレッドへ起動する。
スレッドプールの空きに依存しない。

同期compaction（`DatabaseHost.openWith` / `Session.OpenWithSync`、テスト・ベンチ専用）は
coordinatorを持たず、読み取りのVersion pinもない。
`DeferDeletes = true`が入力を起動時まで残すため直列利用では動くが、
compactionと並行読み取りの安全は保証しない。公開APIはbackground compactionだけを使う。

workerの起動状態とIdle、Busy、Pendingは`WorkerState`の1セルで管理する。
busyとpendingを別セルで読むとIdle判定が完了前にtrueになる。

shutdownではpermitに関係なくsignalを発行する。

### 8.6 group commitとfsync

fsync失敗を待機者だけに返さず、失敗位置とエラーを共有する。
以後のcommitも同じfsyncエラーを返す。

`WalState`を`CommitDurability.Register`した後にgate外で`Await`する。
登録漏れを起こさない。

`DatabaseHost`の既定durabilityは`IStorageEngine.SyncWal`から作る。
`Wal.sync root`を直接呼ぶと、エンジンを差し替えてもディスクWALを同期してしまう。

DDLのCatalog保存、backfill、DROP後始末はdeferred書き込みにする。
Catalog保存をhost経由で行うと同じWAL位置を2回fsyncする。

- ✅ fsync失敗は`CommitDurability.Recover`（公開は`Session.RecoverDurability`）で解除する。
  失敗状態では書き込みを受け付けないのでWALは変わっておらず、
  最後に失敗した位置をfsyncし直せば回復する。失敗位置が不明ならエラー。
- 回帰: `DatabaseHost: fsync失敗後でもRecoverDurabilityで書き込みを再開できる` /
  `CommitDurability: Recoverは最後に失敗した位置を同期し直す`。

### 8.7 Session境界の例外

想定外の例外を`executeStatementsCore`で`InternalError`へ変換する。
`TryOpenReader`はleaseを`finally`で返す。

snapshot登録も`try/finally`で解除する。
解除漏れはGC境界を固定し、以後の版を捨てられなくする。

### 8.8読み取り専用transaction

`BEGIN READ ONLY`はsnapshot登録の種別を`ReadOnlyTransaction`にし、
`TransactionManager.Active`には入れない。

- 登録種別でDDLの可否を判定するので、`ReadOnlyTransaction`を`Transaction`と同じにすると長いレポートがDDLを`ConflictError`で止める。
- `Active`に入れるとcomit対象のtransactionとして扱われ、不要な採番と競合検査が走る。
- COMMIT / ROLLBACKはsnapshot登録を外すだけにする。
  `serialized`を通すと他の接続の書き込み待ちが入る（レポートの終了が書き込みに引きずられる）。

### 8.9競合履歴の上限とsnapshot登録の再利用

`LastCommitted`はactive snapshotが古い間は伸び続けていた。
長い書き込みtransactionが居ると、その間の全commitのキーが残り、履歴が伸び続けた。

- `MaxLastCommittedKeys`を超えたcommitは今回のキーだけを残し、`ConflictFloor`を進める。
  floorより古いsnapshotの書き込みは`ConflictError`になる（読み取り専用は対象外）。
  floorを進めても、floor以降に始まったtransactionの競合判定は変わらない。
- `activeSnapshot`は`Active`全件を畳まず、`ActiveSnapshotCounts`の最小キーで求める。
  `beginTxn`・`commit`・`abortId`で必ず同時に更新する。

読み取りバッチはsnapshot登録を1つだけ持ち、文の実行はそれを再利用する。
`ExecState.Registration`があればEngineは登録を作らない。
バッチの登録を文ごとに作り直すと、登録・解除のコストが倍になる。
`SnapshotRegistry`はbucketを削除しないので、登録・解除にロックを取らない。

### 8.10 自動ANALYZEは接続ローカルを書き戻さない

自動`ANALYZE`は`Session.writeGate`の外で走る（文の実行が終わってから続けて実行するが、gateは文の実行だけを囲む）。

- ❌ ANALYZE開始時に`currentLocal()`で捕捉した状態を、終了後に`setLocalTxn`で書き戻す。
  走査中に同じ接続で`BEGIN`すると、捕捉済みの`Active = None`で上書きされ、
  transactionが静かに失われる（以後のDMLがautocommitになり、COMMITは「コミットするtransactionがありません」）。
  `COMMIT`の後に書き戻すと、managerから消えたtransactionが接続に復活する。
  `Close`の後なら`LocalSession.Closed`を`Open`へ戻してしまう。
- ✅ transaction外の`TxnState`は常に`None`（`StatsDeltas`は空）なので、
  自動ANALYZEは接続ローカルを書かない。統計はホストの確定状態にだけ載る。
- 回帰: `Session: 自動ANALYZEは走査中のBEGINを上書きしない`
  （テーブルkeyspaceの走査だけをゲートで止め、走査中の`Begin()`が終了後も`InTransaction`のままであることを検査する。
  修正を外すと落ちることを実測済み）。
- 同じ接続の複数スレッドが同時に自動ANALYZEを始めないよう、`Session`の実行中フラグで1本化する
  （統計は冪等なので実害はないが、二重走査を避ける）。

### 8.11 読み取りsnapshotの再取得上限

- 捕捉→pinの間にcommitが続くと、`LastCommitSeqNo`の比較で再取得が繰り返される。
  上限（`SnapshotRetryLimit = 8`）を超えたら`writeGate`の内側で捕捉する。
  commit/DDLは`writeGate`を取るので、捕捉とpinの間に入れず必ず前進する。
  無制限に`Thread.Yield`を回すと、高頻度commit下でCPUを浪費する。
- 回帰: `DatabaseHost: 捕捉が連続して古ければwriteGate下で捕捉する`。

### 8.12 放棄transactionの回収とTxnIdの飽和

- 回収は書き込み（`DatabaseHost.serialized`）だけでなく、読み取りのsnapshot取得
  （`DatabaseHost.enterRead`）でも行う。書き込みが無いと`Active`が残り、GC境界が古いままになる。
- `TxnId`は`UInt64.MaxValue`で回るので、本番経路は`beginTxnChecked` / `beginReadOnlyChecked`を使う。
  上限なら`CapacityError`にして`Active`のキー衝突を防ぐ。

回帰: `DatabaseHost: 放棄されたtransactionは読み取りでもmanagerから回収される` /
`TransactionManager.beginTxnChecked: TxnIdが上限ならCapacityError`。

### 8.13 サーバの停止とクエリのキャンセル

- 停止時はまず接続が共有するキャンセルトークンをキャンセルする。
  長い走査が`Cancelled`で終わり、読み取りleaseが解放されてから`SessionPool.Close`する。
  キャンセルしないと、`host.Close`の読み取りdrainが走査の終了まで待ち続ける。

## 9. F#とビルド

### 9.1名前衝突

共用体ケース名とレコードフィールド名を衝突させない。
`Result.Ok`を独自型のケース名として使わない。

レコード型を追加したら既存の同名フィールドを検索し、用途の明確な名前へする。

型と同じ名前のモジュールを別ファイルへ置くときは、
`[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]`を付ける。
付けないとFS0250（モジュールと型が同一アセンブリの別の部分で同名）になる。
`Ast.fs`の`Expr`型と`Expr.fs`の`Expr`モジュールがこの例である。
モジュール内で`Expr`と書くと型に解決されるので、型名の限定は要らない。

### 9.2宣言の位置

namespace直下へ値を置かずmoduleへ入れる。
moduleスコープへDUを`let`束縛しない。
`type`宣言を使う。

`let private rec`ではなく`let rec private`を書く。

### 9.3名前付き引数

`f(x = y, msg)`は比較式ではなく名前付き引数になる。
比較式は二重括弧で囲む。

### 9.4 privateと`.fsi`

`private`でも同じアセンブリの別ファイルから参照できる場合がある。
隠すべきunion caseやレコードフィールドは`.fsi`へ移す。

### 9.5 TailCall属性

自己再帰がすべて末尾位置にある関数だけに`[<TailCall>]`を付ける。
`>>=`、引数位置、ラムダ内に再帰が残る場合は末尾再帰へ分解する。

ローカル`let rec`には属性を付けられないため、モジュールレベルへhoistする。

CPSの継続`k`を別の関数へ渡し、その関数の内側で`k`を呼ぶと、
共有ジェネリックでは引数個数の違う`tail.`がportable tailcallヘルパー経由になり、
1段ごとにスタックフレームが残る。
深いサブクエリの実行がWindowsの1MiBスタックで落ちた原因はこれで、
値だけを返すヘルパーにして呼び出し側の継続から`k`を末尾呼び出しすると解消する
（`PlanCorrelated.runScalarSubqueryFirstRow` / `runExistsSubqueryFirstRow`）。
インラインの継続を`k`引数付きのヘルパーへ切り出すと同じ退行になる
（`Plan.scalarSubqueryResult` / `inSubqueryResult` / `buildPlanFromResolved`は値だけを返す）。
回帰: `SqlReference: 深いサブクエリの入れ子も実行できる`
（Windowsと同じ1MiBスタックの専用スレッドで実行する）。

### 9.6 buildとtest

`dotnet build`と`dotnet test`を並行実行しない。
MSBuildのincremental stateとファイルロックが競合する。

### 9.7 SDK更新

TailAuditはソリューション外のため、SDK更新後に個別へリビルドする。

```bash
dotnet build tools/TailAudit/TailAudit.fsproj -t:Rebuild
```

### 9.8 FSharp.Core

`DisableImplicitLibraryPacksFolder=true`でNuGetから復元する。
古いFSharp.Coreキャッシュを消し、lockファイルを再評価する。

```bash
dotnet restore --force-evaluate
```

### 9.9演算子の優先順位

`|>`は`>>=`より優先順位が低い。
パイプの右側へ関数を合成すると別の結合になる。

```fsharp
// 非推奨
exprs |> List.map (substitute f) |> all >>= fun slotExprs -> ...

// 推奨
let substituted = all (List.map (substitute f) exprs)

match substituted with
| Error error -> err error
| Ok slotExprs -> ...
```

カスタム演算子の優先順位は先頭文字で決まる。
`>>=`は`>`と同じ比較系で、`|>`より強い。

### 9.10レコードフィールド名

レコードフィールド名はメンバー解決を横取りする。
`Membership.Contains`というフィールドがある状態で`Set<int>`へ`xs.Contains`を使うと、
F#が`xs`を`Membership`へ推論する。

集合と辞書ではモジュール関数、例えば`Set.contains p xs`を使う。

## 10. テストとデバッグ

### 10.1テストディレクトリ

テストディレクトリは`withDir`だけでは作られない。
`Directory.CreateDirectory`で明示的に作り、`try/finally`で削除する。

### 10.2 SIGABRT

件数ではなくスタックを疑う。
末尾再帰、`>>=`、CPS、deep ASTの経路を確認する。

```bash
dotnet test --logger "console;verbosity=detailed"
```

テストプロセスが**exit code 139**（SIGSEGV）で落ちる場合は、
`Op.compute (fun () -> ... Op.next (loop ...) ...)` の形の自己再帰も疑う。
`Op.next`は`Compute`をその場で呼ぶため、`loop`が引数位置にあると末尾呼び出しにならず、
1行ごとにフレームが積まれる（同値が長く続く集約・重複除去で起きやすい）。

### 10.3ガード

禁止事項や`.fsi`の検査は、意図的な違反を組み込んで一度失敗させる。
常に緑になるガードは機能していない可能性がある。

### 10.4 Windowsのファイルハンドル

SSTable走査は終端、エラー、Disposeで閉じる。
Linuxでもclose漏れを再現できるテストを用意する。

### 10.5 Fantomas後の再ビルド

整形後は必ず再ビルドする。
改行や括弧の変化がF#コンパイラのFS0020を表面化することがある。

### 10.6 spillの残留ファイル

全体テストが残留ファイル検査で落ちたら、テストホストの途中クラッシュを疑う。
対象ディレクトリを特定して残留ファイルを掃除したら、対象テストと全体テストを再実行する。

## 11. 実装時チェックリスト

変更の種類ごとに確認する。対象外の項目を無理に適用しない。

### 11.1 Pull演算子・再帰

- [ ] `Op.Step`の第2引数を遅延せず構築していないか
- [ ] 継続を別ループへ付け替えていないか
- [ ] 再帰へ`>>=`や`Result.map`を載せていないか
- [ ] 可変状態をモジュールスコープで共有していないか
- [ ] 式評価エラーを`Op.Empty`へ変換していないか
- [ ] `Op.next cur`の次へ`nxt`を渡しているか
- [ ] `Op.compute`の継続内で`Op.next (loop ...)`と自己再帰していないか
- [ ] `List.fold Op.append`が左結合で`next`を深くしていないか（`List.foldBack`にする）
- [ ] キャンセル確認を走査の行境界に置いているか（結果行だけを見ると、全行を捨てる走査が止まらない）
- [ ] トークンが無効なときに`Op`を包んでいないか（通常経路の割当を増やさない）
- [ ] 退避runをone-shotとして扱っているか
- [ ] 要素数に比例する走査を末尾再帰またはCPSで実装しているか

### 11.2計画・実行

- [ ] 下へ渡すスキーマが現在の入力スキーマか
- [ ] 入れ子JOINへ左部分木の実出力スキーマを渡しているか
- [ ] JOINの右部分木とpushdown Filterを実行しているか
- [ ] INLで吸収済み述語と右の列マスクを残しているか
- [ ] JOINを並べ替えても`SELECT *`がFROM順か
- [ ] 集約ノードをラップを降りて探しているか
- [ ] HAVINGだけに現れる集約を集めているか
- [ ] GROUP BY式を木全体でスロットへ置換しているか
- [ ] ORDER BYの修飾名・別名・序数を計画時に解決しているか
- [ ] DISTINCTが射影の後、LIMIT/OFFSETが射影とDISTINCTの後か
- [ ] 相関サブクエリの再計画・メモ化・EXISTSのValueSet/セミ結合書き換えの条件を確認しているか
- [ ] 未対応SQL語を別名へ吸収していないか
- [ ] 0行でも列数、名前解決、集約式、LIKEパターンを検査しているか
- [ ] テーブル名と別名の重複を大小文字を区別せず検出しているか
- [ ] 比較不能な型の組合せを行数に関係なく拒否しているか
- [ ] 結合の見積りと実行時アルゴリズムの条件が揃っているか
- [ ] LEFT JOINを跨ぐINNERの繰り上げ条件を満たしているか
- [ ] マージ結合のキーが連言位置で対応しているか
- [ ] ハッシュ結合のbuild側と退避経路を検証しているか
- [ ] UNIQUE検査で文開始時のスロットを再利用しているか
- [ ] 親DELETEの外部キー検査を行数に応じて切り替えているか

### 11.3 Storage・MVCC

- [ ] ポイント検索へ`rangeScan`を使っていないか
- [ ] SSTable走査のstartKeyとファイル枝刈りを両方適用しているか
- [ ] ファイル番号を巻き戻していないか
- [ ] MANIFEST反映が終わるまで入力、旧WAL、旧MANIFESTを削除していないか
- [ ] `CURRENT.A`/`CURRENT.B`の片方が壊れても他方で開けるか
- [ ] MANIFESTローテーション後の失敗でも新しい番号を返しているか
- [ ] 走査資源を継続の破棄でも解放しているか
- [ ] SSTableのキー順、Footer、ブロック境界を検証しているか
- [ ] WALがフレーム単位であり、commit済みprefixだけ再生するか
- [ ] WALヘッダーとフレームヘッダーのCRCを検証しているか
- [ ] 複数keyspaceを1回のWAL/batchへまとめているか
- [ ] 古いsnapshotとtombstoneをGCで消していないか
- [ ] 再オープン時に最大SeqNoを復元しているか
- [ ] UNIQUE予約を競合検査へ含め、解放漏れがないか
- [ ] fsync失敗時も適用済みCOMMITを失わずtransactionを閉じるか
- [ ] SeqNo上限に達したcommitを拒否しているか

### 11.4索引・JOIN・SQL意味論

- [ ] 索引の先頭から連続する等値列だけを選んでいるか
- [ ] CatalogへIndexSchemaを載せているか
- [ ] CREATE INDEXがbackfillと再試行を含むか
- [ ] CREATE INDEXがbackfill前に索引keyspaceをジャーナルへ書き、保存後に取り消すか
- [ ] DELETEが主キーと全索引へtombstoneを書くか
- [ ] DROPのカタログと後始末ジャーナルを正しい順序で更新するか
- [ ] 後始末ジャーナルをspace単位で解除しているか（別のDROPを巻き込まないか）
- [ ] `IF NOT EXISTS` / `IF EXISTS`のno-opが排他を取らずに返るか
- [ ] RENAMEが行を移さず、物理名を`StorageName`に固定しているか
- [ ] 旧名の再作成で物理名と暗黙索引名が衝突しないか
- [ ] 大文字小文字だけの改名でカタログの新キーを書き、旧キーを消しているか
- [ ] 行を書き換えないALTER（RENAME / ALTER COLUMN）で統計を捨てていないか
- [ ] `SHOW` / `DESCRIBE`が読み取りとして扱われ、WALを書かないか
- [ ] `IN`と`LIKE`が3値論理と進捗を守るか
- [ ] 相関サブクエリへ外側行をFROM順で詰め替えているか
- [ ] 集約呼び出しをWHERE、ON、GROUP BYへ置かず検査しているか
- [ ] `COUNT(*)`以外の集約へ`*`を許していないか
- [ ] REAL演算とSUM/AVGで非有限を作っていないか
- [ ] TEXT、REAL、NULLの比較規則を揃えているか
- [ ] 比較可能性の型クラスをORDER BY、値集合、マージ結合で共有しているか
- [ ] DISTINCTとGROUP BYの退避キーがSQL等値と一致するか
- [ ] 集約スロットのキーに表示文字列を使っていないか
- [ ] 集約後のSELECT、HAVING、ORDER BYがスロット置換を通るか
- [ ] 0行でも計画時の列数、名前解決、パターン検査を通るか
- [ ] INLで右の吸収済み述語と列マスクを復元しているか
- [ ] CASTと暗黙変換を分けているか
- [ ] 真偽の解釈を同じ関数へ統一しているか
- [ ] 外部キーを参照先の主キーへ解決し、型と列順を検証しているか
- [ ] 統計とJOIN順の見積りが実行時アルゴリズムと一致するか
- [ ] `SET NOT NULL`が既存行のNULLを実際の列位置で検査しているか

### 11.5メモリ・並行・通信

- [ ] 管理メモリ上限とファイルサイズ見積りを混同していないか
- [ ] 上限超過時に退避runへ移行できるか
- [ ] 走査をcloseせずに捨てていないか
- [ ] 内部へ格納する配列と結果へ返す配列を複製しているか
- [ ] `Unloaded`をNULLとして扱っていないか
- [ ] 必要な列だけを復号しているか
- [ ] read snapshotの捕捉とVersion pinのGC境界を再検証しているか
- [ ] 明示transaction内の文がDatabaseHost.writeGateを取っていないか
- [ ] 読み取りがDDLの共有ロックを取っていないか
- [ ] hostのCloseが全接続の読み取りを待っているか
- [ ] ANALYZEの適用が収集後のカタログ変更を検証しているか
- [ ] 読み取り専用transactionがDDL判定と`Active`から外れているか
- [ ] 競合履歴の上限で`ConflictFloor`を進め、古いsnapshotの書き込みを拒否しているか
- [ ] snapshot登録を文ごとに作り直していないか
- [ ] 切断時に接続ごとのtransactionだけrollbackしているか
- [ ] STREAMを`END`または`ERR`まで読み切っているか
- [ ] fsync失敗を全Sessionへ伝播しているか
- [ ] fsync失敗後もSQLのROLLBACKを受け付けるか
- [ ] DDL書き込みをdeferredにしてfsyncを1回へまとめているか
- [ ] 退避値集合のBloomキーがSQL等値の表現を網羅するか
- [ ] DISTINCT集約のfinalizeが最後の`Seen`もrunへ含めるか
- [ ] 集約の`Seen`使用量を全体予算へ計上しているか
- [ ] Session境界で例外を`InternalError`へ変換しleaseと`readers`を解放しているか
- [ ] runの行長を確保前に検査しているか
- [ ] 上限判定で開いたrunを必ず閉じているか

### 11.6 F#・テスト

- [ ] 同名レコード、ケース、フィールドで型推論を誤らせていないか
- [ ] `.fsi`で公開表現を制限しているか
- [ ] `[<TailCall>]`と`<Tailcalls>true</Tailcalls>`を正しく使っているか
- [ ] buildとtestを並行実行していないか
- [ ] `[<Fact>]`を関数形で定義しているか
- [ ] ガードを意図的な違反で一度失敗させているか
- [ ] Fantomas後に再ビルドしているか
- [ ] TailAuditと回帰テストを単独実行しているか
