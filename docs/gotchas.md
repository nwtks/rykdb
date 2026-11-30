# 開発で踏んだ落とし穴

この文書は、RykDb の実装で実際に発生したバグと再発防止策をまとめたもの。
設計は [`architecture.md`](architecture.md)、
不変条件は [`invariants.md`](invariants.md)、
コーディング規約は [`coding-conventions.md`](coding-conventions.md)、
検証手順は [`development.md`](development.md) を参照する。

## 1. 基本原則

- 履歴のある不具合は、まず再現テストを追加する。
- 失敗は例外ではなく `Result<'T, DbError>` またはホットパス用の `DbResult<'T>`で返す。
- 同じ走査・再帰・スキーマ解決を複数箇所に実装しない。
- 可変コレクションは演算子・解析・退避処理ごとの作業領域に閉じ込む。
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

### 2.2 継続を別ループへ付け替えない

filter、map、joinは現在のループを進める継続を使う。
述語を通した後に元の継続を捨てて別ループを作り直すと、行の重複や欠落が起きる。
特にJOINでは結合済みの左行に対する次の右行を元の右走査ではなく現在の結合ループへ渡す。

### 2.3 結合演算子に再帰を載せない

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

### 2.4 可変な走査状態は演算子ごとに作る

DISTINCT、集約、ハッシュ結合の`seen`、グループ表、右側ハッシュ表を
モジュールスコープへ置くとクエリ間で共有される。
演算子を構築する関数の中で作り、その`Op`の中だけで保持する。

### 2.5 エラーを空行へ変換しない

式評価やJOINのON評価の失敗を`Op.Empty`へ変換すると一致なしに見えてエラーが消える。
`OpError`として呼び出し元まで伝播する。

### 2.6 `Op`はone-shot

`Op.next cur`を呼んだ後は元の`cur`ではなく返された`nxt`を使う。
同じ値を再利用すると重複、欠落、無限ループのいずれかになる。

構築は`Op.Empty`、`ofRow`、`ofArray`、`emit`、`compute`だけを使う。
共用体のケースは`Op.fsi`で隠す。

### 2.7 配列化と退避

`Op.toArray`や外部走査では複数の行配列を途中で実体化しない。
制限を超えたらスプールしてストリーミングで走査を完了する。

DISTINCTと集約のキーは文字列化しない。
`ValueCodec.writeValues`で符号化したバイト列を使う。
退避時は最初の出現順を保ち、メモリ上限を超えた値をパーティションへ退避する。

## 3. 計画・実行・スキーマ

### 3.1 子へ渡すスキーマを区別する

Sort、Aggregate、Joinには次の2種類のスキーマがある。

- 子を読む側のスキーマ、つまり子の出力
- 子を実行する側のスキーマ、つまり現在の入力

下へ渡すのは現在の入力スキーマ。
集約後のヘッダを子へ渡すと集約引数やGROUP BY列を解決できない。

入れ子JOINは元のスキーマから右テーブル名を除く方法ではなく、
`outputOf ctx inSchema leftTree`で左部分木の実レイアウトを求める。

### 3.2 JOINの右部分木を捨てない

WHERE pushdownで右部分木の`Filter`を実行せずスキャンへ直接入れると、
右テーブルだけの述語と横断述語が失われる。

- INNER JOINだけを安全にpushdownする。
  LEFT JOINの右側述語は結合後に置く。
- `Analyzer.impliedByScan`が走査で保証済みの等値述語を`Filter`から除く。
- INLでは右部分木を実行しないため、吸収済みの等値を`Analyzer.absorbedPredicates`で`Expr`へ再構成してresidualへ戻す。
- 再構成した列を右の列マスクへ含める。
  含めないと`Unloaded`と比較して結果を誤る。再構成できない場合はINLを選ばない。

### 3.3 JOINの対応付けは表名ではなく位置と別名で行う

自己結合では同じ実テーブル名が複数あり得る。
JOINの対応付けはbindingsの位置で行う。
同じテーブル名を別名なしで複数指定する場合は`NameError`にする。

### 3.4 集約ノードをラップから探す

集約ノードは`Limit`、`Distinct`、`Project`、`Sort`、`Filter`で包まれることがある。
ラップを降りながら`Aggregate`と`Having`を探す。

集約式は集約前に評価する。
HAVINGにしか現れない集約とGROUP BY式も計画時に収集する。
`COUNT(*)`は行数を数え、`COUNT(列)`はNULLを数えない。

### 3.5 ORDER BYと集約出力

集約後の出力では修飾列名が残ることがある。
修飾名を優先し、解決できない場合だけ修飾なしへフォールバックする。

`ORDER BY 1`は式ではなく実装側で項目へ置き換える。
項目番号は1始まりとし、範囲外は構文エラーにする。

集約後の`COUNT(*)`、集約別名、序数、GROUP BY式は列参照として評価できない。
`Ops.prepareAggExprs`で、`SELECT`、`HAVING`、`ORDER BY`に共通して
GROUP BY値と集約値のスロット参照へ置換する。

### 3.6 SQLの処理順序

論理計画は概ね次の順序にする。

```text
FROM/JOIN
→ WHERE
→ GROUP BY/HAVING
→ 集約
→ ORDER BY
→ 射影
→ DISTINCT
→ LIMIT/OFFSET
```

特にDISTINCTは射影の後、LIMITとOFFSETは射影とDISTINCTの後に適用する。

### 3.7 サブクエリは計画と実行を分ける

派生テーブルや相関サブクエリを計画時に実行しない。

- 非相関サブクエリは計画時またはクエリ開始時に1回畳み込む。
- 相関サブクエリは外側行ごとに再計画・実行する。
  ただし単一の等値相関だけを持つ`EXISTS`は、内側キーの`ValueSet`を1回構築する。
  `NOT EXISTS`は`COALESCE(IN, FALSE)`の否定でNULLを保つ。
  深さ1の相関は外側行をキーに結果をメモ化する（上限1024件）。
- 相関述語をFilter pushdownやJOINへ昇格しない。
- 集約後の式、LIMIT、OFFSETに外側スコープを持たせない。

派生テーブルの内側エラーを外側のスキーマへ漏らさず、別計画・別実行にする。

### 3.7b EXISTSの等値相関をINへ置き換える条件

`EXISTS`は単一の`内側式 = 外側式`等値だけを持つ場合に、内側キーの`ValueSet`へ置き換える。
次の場合は置き換えない。

- 内側の投影に集約を含む
  （集約は0行でも1行返るので、キー集合の空と意味が違う）。
- `GROUP BY` / `HAVING` / `LIMIT` / `OFFSET` / 集合演算を持つ。
- 外側式が`FROM`の先頭テーブル以外を参照する
  （後続JOINを参照する`ON`の`EXISTS`を先へ持ち上げないため）。
- 残りの`WHERE`や`JOIN`の`ON`に外側参照が残る。

置き換えは`COALESCE(外側式 IN (集合), FALSE)`、`NOT EXISTS`はその否定にする。
`IN`の`UNKNOWN`（外側NULL、または内側NULLを含む集合で不一致）を`FALSE`に畳むことで、
`EXISTS`の真偽と一致する。
回帰は`SqlReference: EXISTS の等値相関は NULL と NOT EXISTS を保つ`。
`SessionOptions.Decorrelate = false`で書き換えとメモ化を無効にできる（A/B・差分テスト用）。

### 3.7c セミ/アンチ結合（EXISTS の decorrelation）

ValueSet で表せない相関`EXISTS` / `NOT EXISTS`は、`Plan.Decorrelate.rewrite`が
`Logical.SemiJoin` / `Logical.AntiJoin`へ置き換える。踏んだ落とし穴：

- ハッシュ表のキーは`byte array`なので`HashIdentity.Structural`で作る。
  既定の配列比較は参照等価で、同じキーでも一致せず静かに0行になる。
- 剥がした射影（`SELECT nope ...`）の未知の列も検査する。
  置き換えると投影を評価しないので、検査しないと`NameError`が消える。
- 結合述語にサブクエリ（入れ子の相関）が残る形は置き換えない。
  内側の計画時に解決済みでなければ、`Run`が受け取る行の形が変わってしまう。
- 内側の木に外側参照が残る（後続 JOIN を参照する等）場合も置き換えない。
  従来どおり Apply が`NameError`を返す。

現行の落とし穴：

- キーの等値は`keyNormalize`で判定する。素の`KeyBuilder`は型タグを持つので、
  `INTEGER 1`と`DECIMAL 1.0`をそのまま積むと静かに0行になる。
- 索引引き（INL）は外側が32行以下のときだけ選ぶ。
  1行ずつの lookup は固定費が大きく、外側1,000行×内側10,000行では
  索引引き304ms / 204MBに対しハッシュ結合32ms / 35MBだった。
  内側が巨大なときの逆転は未計測なので、条件を緩めるときは必ず実測する。
- INL の別名・索引・統計は内側の文脈（`plan.Context`）で引く。
  外側の文脈には内側の別名が無く、`tableOf`が`None`になって INL が選ばれない。
- INL の右マスクには residual の参照列を足す（`d.id > o.v` の `d.id` など）。
  足さないと`Unloaded`と比較することになる。

回帰は`SqlReference: 相関 EXISTS / NOT EXISTS はセミ・アンチ結合へ書き換えられる` /
`SqlReference: 退避した右を持つセミ・アンチ結合も同じ結果を返す` /
`SqlReference: 型が違う相関 IN はセミ結合でハッシュになる` /
`SqlReference: 統計がある相関セミ結合は索引で引く`。

### 3.7d スカラー相関集約と正の IN の decorrelation

- `COUNT`は一致なしで`NULL`ではなく`0`。
  `LeftJoin` + `Aggregate`ではグループが無いと右側が`NULL`になるので、
  `COUNT`だけ`COALESCE(結果, 0)`で包む。
  `SUM`/`AVG`/`MIN`/`MAX`は`NULL`のままが正しい。
- 生成列は`__corr<n>_key` / `__corr<n>_val`と出現順で一意にする。
  表示名（`MAX(x.v)`）を使うと同じ文に同じ形のサブクエリが2つあるとき列名が衝突する。
- 内側に`GROUP BY` / `HAVING` / `LIMIT` / `OFFSET` / `DISTINCT` / 集合演算があると書き換えない
  （グループが複数になり得る・評価位置が変わる）。
- 集約結果の型は分かる範囲で埋める。
  型が無いと相関キーの等値がハッシュ結合のキーにならず、入れ子ループに落ちる（正しいが遅い）。
- 正の`IN`はセミ結合にする。
- `NOT IN`は内側にNULLがあると不一致が`FALSE`ではなく`UNKNOWN`になる。
  単純なアンチ結合では意味が変わるので、`ON`に
  `左辺 IS NULL OR 内側列 IS NULL OR 左辺 = 内側列`を足したNULL-awareアンチ結合にする。
  - 「左辺がNULLのときは、内側の集合が空なら`TRUE`（残す）」を忘れない。
    アンチ結合は「ONがTRUEになる内側行が無い」ときに行を残すので、
    左辺NULLをONへ入れると集合が空のときだけ残る。
  - 内側の相関がNULLのときは内側WHEREが`UNKNOWN`になって集合が空になる。
    ハッシュ結合がNULLキーを一致させない性質とそのまま揃う。
- 相関が等値でない`NOT IN`は入れ子ループのアンチ結合になる（正しいが O(N×M)）。

回帰は`SqlReference: スカラー相関集約は LeftJoin + Aggregate へ書き換えられる` /
`SqlReference: 正の相関 IN はセミ結合へ、NOT IN は NULL-aware アンチ結合へ書き換えられる` /
`SqlReference: 相関 NOT IN は NULL-aware アンチ結合へ書き換えられる`。

### 3.7e マーク結合（SELECT 句・OR 配下の相関）

`WHERE`をセミ/アンチ結合へ潰せない位置の相関`EXISTS` / `IN`は`Logical.MarkJoin`にする。
踏んだ落とし穴：

- ハッシュキーは内側`WHERE`（`whereOn`）からだけ取る。
  `IN`のキー等値まで混ぜると、相関が非等値のときにキーが作れず入れ子ループへ落ちる
  （1000×1000で464ms → 42ms）。
- 相関が非等値のときは`IN`のキー（`keyOn`）で内側を引く（`HashJoin(in)`）。
  キーの符号化は`SqlValue.keyNormalize`（`DISTINCT` / `ValueSet`と同じ）なので、
  `INTEGER 1`と`DECIMAL 1.0`は同じキーになる。
  `KeyBuilder`の素の符号化は型タグを持つため、そのまま使うと型違いが静かに0行になる。
  `IN`のNULLはキーがNULLの行を別に持ち、`whereOn`を通るかで判定する。
- `IN`のキー等値とNULL条件は残差として候補ごとに評価する。
  マーカーの値は「一致 = `TRUE`」「一致なし & NULL条件 = `NULL`」「それ以外 = `FALSE`」。
- 右が作業メモリを超えたら、セミ/アンチ結合と同じく左64行ブロック×右ストリームへ落とす。
  ハッシュ表は作れないので、ここで`InternalError`を返さないこと。
- NULL条件に「左辺が`NULL`」を忘れると、`IN`が`NULL`ではなく`FALSE`になる。
  内側が空でない限り`NULL`なので、`内側 IS NULL OR 左辺 IS NULL`を候補行ごとに見る。
- 内外のスキーマが同じ列名を持つと、無修飾の外側列が内側へ吸われる。
  ベンチやテストで相関を意図するときは別名を付ける（付け忘れると相関なしと判定される）。
- 集合演算や派生テーブルを枝に持つ内側は、外側参照をその枝の入力スキーマで判定する。
  ここを「解決可能」と誤判定すると、外側参照がマーク結合の書き換えへ漏れて
  `列 'x' が存在しません`になる。

`EXPLAIN`は`MarkJoin(HashJoin, as __mark0, where=..., in=..., null=...) [EXISTS/IN->MARK]`を出す。
`EXPLAIN ANALYZE`は各ノードの実測行数を`actual=`で出し、
書き換えで作ったノードには`[EXISTS->SEMI]` / `[IN->SEMI]` / `[NOT-IN->ANTI]` /
`[NOT-EXISTS->ANTI]` / `[SCALAR->LEFT]` / `[EXISTS/IN->MARK]`を付ける。

回帰は`SqlReference: SELECT 句と OR 配下の相関サブクエリはマーク結合になる` /
`SqlReference: 非等値相関の IN マーカーはキーで引く` /
`SqlReference: 型が違う IN マーカーもキーで引く` /
`SqlReference: 退避した右を持つマーク結合も同じ結果を返す` /
`OpsJoin: IN のキーで引くマーク結合は 3 値のマーカーを返す`。

### 3.7f DML の候補絞り込み（相関 EXISTS / IN）

`UPDATE` / `DELETE` の `WHERE` に相関 `EXISTS` / `IN` があると、
`dmlCandidateScan` の Op をセミ/アンチ結合で包んで候補を絞り、
その連言は行ごとの再評価から外す（セミ/アンチ結合と厳密に同じ判定になるため）。

- 自己参照も絞る。
  `UPDATE` / `DELETE` は候補を文の開始時点の状態で評価してから書き込むので、
  文内の先行行の更新は見えない
  （`SqlReference: DML は候補を集めてから適用するので文内の更新は見えない` で固定）。
  この評価順が変わると、絞り込みも再評価の打ち切りも意味を変える。
- 列マスクは元の `WHERE` から作る。
  絞った `WHERE` から作ると、相関キーの列がマスクから落ちて
  `SqlValue.Unloaded は符号化できません` になる
  （`deleteMaskFor` は `Expr.hasAnySubquery` も見るため）。
  `DmlOps.updateWith` / `deleteWith` は「元の `WHERE`（型検査と列マスク）」と
  「評価する `WHERE`」を別に受ける。
- `SET` 句の相関サブクエリは行ごとの評価のまま（絞り込みの対象外）。
- 内側の計画は `Optimizer.exec right.Context right.Tree right.Input` で Op にする。
  外側の文脈で `tableOf` を引くと別名が解決できない（セミ結合の INL と同じ罠）。
- 効果の実測（Release・CLI 起動込み、2000 行の `DELETE ... WHERE EXISTS`）:
  絞らない 3.56 秒 → 絞って再評価しない 1.90 秒（全行一致）。
  400 行一致では 3.34 秒 → 1.90 秒。

回帰は `SqlReference: DML の相関サブクエリは decorrelation の有無で結果が変わらない`
（同一データの 2 セッションで `Decorrelate` の有無を比較。自己参照・`SET` のスカラーも含む）/
`SqlReference: DML は候補を集めてから適用するので文内の更新は見えない`。

### 3.8 FROMなしのSELECT

`SELECT 1`は`Logical.Values [||]`、つまり1行0列を入力にする。
この1行へ`WHERE`や集約を適用する。

FROMなしの`*`、未知の`t.*`は成功させずエラーにする。

### 3.9 LIMITとOFFSET

負数、列参照、定数へ評価できない式、`Int32`上限を超える値はエラーにする。

- `LIMIT 0`は0行。
- LIMITなしは別の状態として保持する。

### 3.10 未知の名前を黙らせない

未知の修飾列、未知の`t.*`、重複する識別名は`NameError`または`SyntaxError`にする。
識別子比較は`SqlName.equal`を共通利用する。

未対応の`RIGHT`、`FULL`、`NATURAL`、`OUTER`、`LATERAL`を別名として読まない。
`CROSS`は`CROSS JOIN`として扱うため、これも裸の別名にはしない
（`AS`を付ければ別名にできる）。
集合演算の語（`UNION` / `INTERSECT` / `EXCEPT`）も裸の別名として読まない。

- 未対応構文は明示エラーにする。
- `CROSS JOIN`の`ON` / `USING`は受理しない
  （条件を付けるなら`INNER JOIN ... ON`へ案内する）。
- 集合演算は文の区切り規則へ通す
  （`INTERSECT ALL` / `EXCEPT ALL`は未対応の明示エラー）。
- `LATERAL`は`parseSourceC`と`JOIN LATERAL`の入口で拾う。
- カンマ結合は`parseJoinsLoop`で専用エラーにする。

### 3.11 結合アルゴリズム

結合アルゴリズムの選択と結合順の見積りは同じ条件にする。

- マージ結合は左右が結合キーで昇順かつ左が走査可能な場合だけ選ぶ。
- 結合キーの連言位置が左右で一致しない場合はマージ結合を選ばない。
- ハッシュ結合と索引結合は等値列の型が一致する場合だけ使う。
- 等値キーがない辺は直積とresidualを持つ入れ子ループとして見積る。
- INLは右部分木が走査可能な場合だけ選ぶ。
  派生テーブルはINLにしない。

型が異なる等値は結合キーではなくresidualとして評価する。

### 3.12 `SELECT *`のスキーマを保持する

結合順を並べ替えても行の論理スキーマはFROM順とする。
物理レイアウトと論理スキーマを混同しない。

`Ops.project`には展開用スキーマ`inSchema`と評価用スキーマ`outputOf`の両方を渡す。
両者を取り違えるとヘッダと値がずれ、特に`INSERT ... SELECT *`で誤った列へ書き込む。

### 3.13 ハッシュ結合の退避

INNER JOINは推定行数の小さい側をbuildする。
build側が退避した場合は右側buildへフォールバックする。
LEFT JOINは左行を保存するため常に右をbuildする。

容量判定にspoolを使わない。
`Op.toArrayLimited -1 budget.Work`で直接読み込み、容量超過を表す`CapacityError`で判断する。
既に退避済みなら`Spill.spoolBytes`で再分割前に判定する。

読み終えたパーティションのrunは逐次削除する。
早期終了で残ったrunは`ScanScope`が閉じて削除する。

### 3.14 結合グループの退避順序

マージ結合は左がメモリ、右が退避のとき右を外側に1回だけ流し、左を内側にする。
これで右行数ぶんの再読み込みを避ける。

退避入れ子ループは左をブロックへ溜め、右をブロックごとに1回だけ流す。
出力順は右行優先とする。
LEFT JOINはブロック内の一致フラグで未一致左行を後からNULL拡張する。

### 3.15 左側が小さくてもrunを作らない

右を退避しても左が小さい場合、左をメモリ上の16バケットへ溜め、収まれば`RowSpool.Memory`へ返す。
溢れた行は上限超過を起こした行も含めて渡す。

再分割では`Memory`分岐を含め同じsaltで16バケットへ分ける。
片側だけ分割すると`Array.map2`で長さ不一致になる。

### 3.16 UNIQUE検査の状態を文ごとに保持する

文開始時に`DmlOps.UniqueGuard`を作り、`BaseSlots`を1回だけ変換する。
文内で確定したキーは不変Mapへ積み、後続行から参照する。

主キーの重複は`UniqueGuard`ではなく累積`Transaction`で検査する。
`UniqueGuard`はUNIQUE索引だけを追跡する。

### 3.17 外部キー検査は行数で切り替える

親の削除行数が`ForeignKey.MaxParentLookups`以下なら、
子を索引または主キーで行ごとに`LIMIT 1`で検索する。

子に索引がない、または親が16行を超える場合は子を全走査する。
行ごとの全走査を繰り返さない。

### 3.18 数値リテラルの直後の識別子

数値リテラル直後の識別子を別名として扱うと、
`0x1F`が`0 AS x1F`、`1_000`が`1 AS _000`として通ることがある。
字句解析で`SyntaxError`にする。

### 3.19 `IF EXISTS`

文種ごとに綴りを固定する。

- CREATEは`IF NOT EXISTS`
- DROPは`IF EXISTS`

逆の綴りは構文エラーにする。

### 3.20 LEFT JOINを跨ぐINNERの繰り上げ

INNER JOINをLEFT JOINより前へ動かせるのは、INNERのONがそのLEFTより前の表だけで閉じる場合だけ。

`LEFT JOIN`の右側を参照するONは繰り上げない。
先頭区間を参照しない直積になるINNERも繰り上げない。

### 3.21 集約スロットのキー

集約スロットの対応付けに表示文字列を使わない。
識別子は大小文字を無視し、リテラルは型タグ付きの正規化キーにする。

表示文字列は衝突する。
例えば`1`と`1e0`は表示上同じになり得る。

### 3.22 0行でも計画時検査を行う

行評価だけで検査すると空の結果に対する列数不一致や不正なLIKE ESCAPEが成功する。

- INSERT SELECTの列数を計画時に検査する。
- LIKEの定数パターンとESCAPEを計画時に検査する。
- 名前解決、集約式、射影式は演算子構築時に検査する。

### 3.23 走査を打ち切ったら閉じる

`ScanScope`に任せられるのはscopeへ登録した走査だけ。
LIMIT終端や索引キーの復号エラーで打ち切る場合、元の走査をその場で閉じる。

`SstScan.dispose`は冪等にする。
ストレージのlimit終端とDMLの索引復号エラーで継続を閉じる。

## 4. LSM・WAL・MANIFEST

### 4.1 ポイント検索と範囲検索

ポイント検索に`rangeScan`を使わない。
memtableには`getVisible`、ストレージにはlookupを使う。

範囲走査ではファイル選択後も`startKey`より前のエントリをスキップする。
prefix走査では先頭がprefix外でもないか検証する。

### 4.2 ファイル番号とレベル

`NextFileNumber`はディスク上の最大番号より大きくする。
MANIFESTへ反映する前に出力ファイルを削除しない。

ポイント検索では全レベルを対象にする。
L0は範囲内のファイルを番号降順で並べ、L1以降は`Smallest`の二分探索で1ファイルへ絞る。

### 4.3 SSTableのレイアウト

Footerを追加・変更したら`FooterSize`、解析処理、チェックサム型を同時に更新する。

SSTable検証はキー昇順・同キーではSeqNo降順の規則で行う。
レコードの構造比較を使わない。

壊れたブロック、キー、メタデータ、範囲、チェックサム、エスケープ、DECIMAL、レベル番号は
例外ではなく`CorruptionError`にする。

### 4.4 WAL

Begin、Batch、Commitはフレームごとに追記し、最後に1回だけfsyncする。
commit済みの完全なprefixだけを再生し、不完全な末尾は捨てる。

追記位置は`FileMode.Append`ではなく`WalState.Size`から決める。
追記前に不完全な末尾を切り詰める。

WAL v2はファイルヘッダーとフレームヘッダーにCRCを持ち、長さ破損をtorn writeと誤認しない。

flush後のrotateでは新しいWALを作成し、旧WALは起動時GCまで保持する。
GCは最新3世代だけを残す。

### 4.5 複数keyspaceの原子性

テーブルと全索引の更新は1つの`Entry array`へまとめ、`StorageEngine.writeBatch`を1回だけ呼ぶ。
テーブルだけが先に見える状態や、索引だけが失敗する状態を作らない。

### 4.6 MANIFESTの破損

途中のMANIFESTレコードの破損は`CorruptionError`にする。
末尾の書きかけだけを許容する。

末尾の書きかけを検出したら復元済みのVersionを新しいMANIFESTへ移し、
`CURRENT.A`または`CURRENT.B`を切り替える。

- ローテーション判定を追記前に行う。
- 追記失敗時は追記前の長さへ切り詰める。
- CURRENTとMANIFESTがないのにSSTableが残る場合はエラーにする。
- 孤児は削除せず`.orphans/`へ退避し、ファイルが参照されないことを確認してから回収する。
- MANIFESTの片方が壊れていてももう片方で開ける。

### 4.7 MANIFESTとSSTableの整合性

MANIFESTが参照するSSTableが欠落したら`CorruptionError`にする。
欠落を黙ってVersionから除いて空DBとして扱わない。

編集履歴を遡り、参照SSTableがすべて存在する最後のVersionを選ぶ。
古いMANIFESTが参照するcompaction入力はロールバックのために残す。

孤児はmtimeを更新して退避し、保持期間を過ぎたものだけ起動時に削除する。

### 4.8 compaction出力の分割とinstall

件数やファイル数ではなく目標バイト数とキーグループの境界でSSTableへ分割する。

MANIFESTへ反映する前に削除対象が現在のVersionへ存在するか再検証し、古いsnapshotが必要な版を守る。
ファイル番号は同じCAS経路で進める。

`Manifest.logAndApplyWithOutcome`は`Applied`、`NotApplied`、`Unknown`を返す。

- `NotApplied`なら出力を削除する。
- `Unknown`ならすぐ削除せず、MANIFESTを読み直して反映を確認する。
- 読み直しに失敗した場合だけ孤児として残し、次回openで検疫する。

ローテーション後に続く処理が失敗しても、新しいMANIFEST番号と反映済みVersionをengineへ保持する。

### 4.9 flushとcompactionの失敗

maybeFlushはflush成功後のcompaction失敗でもflush済みengineを返す。
flush失敗時だけpre-flush engineへ戻す。

compactionを停止する場合も入力走査を閉じ、出力の削除とハンドル解放を両方行う。
停止確認は出力境界だけでなく、同一キーグループを畳む`gather`の各ステップで行う。

直近のcompaction失敗は`VersionCoordinator.LastCompactionError`へ保持する。
次のwriteでもworkerへ再試行を通知する。

### 4.10 MANIFEST番号の追随

Unknown installの判定でMANIFESTを読み直した場合、復元された`manifestNumber`を公開する。

読み直したMANIFESTがcompaction出力を参照しているなら削除しない。
これを行わないとflushやcompactionが旧CURRENTへ追記し、再オープン時に出力がVersionへ載らない。

### 4.11 細工されたSSTable

ブロック内のキーは直前キー以上にする。
同一キーの複数版は許す。

- ブロック先頭は前ブロックの`LastKey`以上。
- Footerの`MaxSeqNo`は非負。
- `EntryCount = 0`と索引が空は同時に成立する。
- Metaは空テーブル以外の解析失敗を`CorruptionError`にする。

### 4.12 走査資源の後始末

遅延走査は継続を捨てることが破棄経路になる。
最初の値だけをラップして`Dispose`すると後続の継続でleaseが残る。

`withResource`で継続を包み、自然終端、破棄、エラーのどこで止まっても1回だけ解放する。

## 5. MVCC・transaction

### 5.1 SeqNo

putとdeleteには異なるSeqNoを使う。
同一キー・同一SeqNoではtombstoneが負ける規則になるため、
書き込みごとに`NextSeqNo`から採番する。

再オープン時はディスク上の最大SeqNoから`NextSeqNo`と`LastCommitSeqNo`を復元する。
復元しないと既存行が未来の版に見える。

### 5.2 snapshotとGC

snapshotは`SeqNo <= snapshot`の版を見る。
activeな最古snapshotより古い版だけをGC対象にする。
tombstoneは古い版を残している間は消さない。

`ActiveSnapshot = 0`は履歴を残す状態とする。
参照されなくなったファイルだけを回収する。

### 5.3 transactionの正規化

同じキーへの複数の書き込みは最後の書き込みだけをslotへ残す。
主キー変更はdeleteとinsertとして扱い、主キーと全索引を更新する。

### 5.4 TransactionManager

同じengineでTransactionManagerを複数作らない。
`beginTxn`で返されたmanagerを次のbeginへ連鎖する。
公開APIは利用者にmanagerを持たせず`Session`が管理する。

### 5.5 commit後の競合情報

生きている最古snapshotより古い`LastCommitted`を捨てる。
active transactionがない場合は`LastCommitSeqNo + 1`を境界にする。
自身のSeqNoを反映した後で境界を計算する。

### 5.6 UNIQUEの論理予約

物理索引キーは主キーまで含むため、同じUNIQUE値を持つ別主キーの競合を検出できない。
transactionごとに`@unique:<index>:<encoded value>`を論理予約キーとして保持し、
commit時の競合検査へ含める。
予約キーはWALとSSTableへ書かない。

参照カウントで管理し、値が消えたら解放する。
`Dml.applyIndexChange`は旧値を解放してから新値を予約する。

予約を解放しないと、次のような誤競合が起きる。

- INSERT (1,'x') → UPDATE email='y'
- 別transactionがINSERT (2,'x')

最終状態に重複がないため競合しない。

### 5.7 明示transaction

接続ごとにBEGIN時点のCatalog、Active、Pending、leaseを保持する。
StoreとManagerは共有hostの最新commit状態を使い、
文ごとにtransactionを最新状態へrebaseする。

切断時はその接続のtransactionだけをrollbackする。

### 5.8 DDL

DDLと索引backfillは明示transactionへ含めない。
`BEGIN`中のDDLは拒否する。

CREATE INDEXは排他ロックを取り、backfill成功後にカタログへ登録する。
backfill中の他の書き込みを防ぐ。

後始末ジャーナル（`.drop-cleanup`）はspace単位で解除する。
DROPの成功時に全体を消すと、別の未完了DROPの対象まで失う。

CREATE INDEXもbackfillの前に索引keyspaceをジャーナルへ書き、
カタログ保存後に取り消す。
backfillで書いたエントリはカタログ保存前に落ちると孤児になる。
ジャーナルがあればopen時に「カタログに無いkeyspace」として回収される。
起動時はカタログに現れたspace（保存に成功したCREATE INDEX）を掃除せず外す。

`CREATE TABLE ... IF NOT EXISTS` / `DROP ... IF EXISTS`のno-opは排他を取る前に返す。
無関係なtransactionのDDL衝突で失敗させない。

索引backfillは索引列と主キーだけを復号し（`Dml.scanByPrimaryKeyMasked`）、
1チャンクは8192行または目安8MiBで切る。巨大なBLOB行でも8192行分を溜め込まない。

### 5.8d RENAMEは物理keyspaceを変えない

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

索引backfillは索引列と主キーだけを復号し（`Dml.scanByPrimaryKeyMasked`）、
1チャンクは8192行または目安8MiBで切る。巨大なBLOB行でも8192行分を溜め込まない。

### 5.8d RENAMEは物理keyspaceを変えない

`ALTER TABLE RENAME TO`で行を移すと大量行で上限に当たる。
カタログの`StorageName`に旧物理名を固定し、論理名だけを変える。

旧名を再作成すると派生物理名`t:<旧名>`が再び使われるため、
CREATE側で使われていない名前を割り当てる（`#2`以降）。
割り当てないと同じ物理keyspaceを2つのテーブルが共有し、行が混ざる。

暗黙UNIQUE索引の名前はテーブル名を含む。
テーブル改名で索引名を改名しないと、旧名の再作成時に暗黙索引名が衝突し、
新しいテーブルの索引が既存索引を上書きする。

### 5.8b 既定値のNULLと保存形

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

### 5.8c ALTERの上限は統計で事前に見る

ALTERのADD / DROP COLUMNは全行を1 transactionに溜めるため、256MiBを超えると途中で落ちる。
`ANALYZE`の`RowCount * RowBytes`が上限以上なら走査を始めずに`CapacityError`を返す。
統計が無い・古い場合だけ従来どおり書込みの途中で上限に当たる。
RENAME COLUMNは行を書き換えないので事前判定の対象外。

### 5.9 DDL後の採番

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

### 5.10 放棄されたtransaction

finalizerは任意のスレッドで走り、`writeGate`を待つと他のオブジェクトの回収を遅らせる。

finalizerから公開状態やmanagerを直接変更しない。

`RegistrationLease`のfinalizerは`TxnId`を`ConcurrentQueue`へ積むだけとする。
`DatabaseHost.serialized`が`writeGate`内で回収する。

回収は冪等な`abortId`にする。
二重通知やcommit済みのTxnIdでも壊さない。

### 5.11 COMMIT失敗時のtransaction

write-write競合や書き込みバッファの上限超過は再COMMITしても成功しない。
失敗したtransactionを開いたまま残すと、その接続は次の`Begin`でtransaction中と誤認する。

`ConflictError`または`CapacityError`のときは`Engine.executeRollback`でabortし、
`CommitOutcome.RolledBack`を返す。
競合以外のI/O失敗ではtransactionを残す。

transactionがない状態のROLLBACKは成功、COMMITだけがエラーになる。

### 5.12 SeqNo上限

`TransactionManager.commit`は採番前にバッチ件数と`UInt64.MaxValue - NextSeqNo`を比較する。
予約だけのcommitはバッチ件数1として扱う。

上限を超える場合と、`LastCommitSeqNo = UInt64.MaxValue`の場合は`CapacityError`にする。

### 5.13 fsync失敗のCOMMIT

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

### 6.1 索引選択

索引は先頭から連続する等値列で選ぶ。
次の列に範囲条件があれば`IndexRangeScan`を優先する。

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

### 6.4 CASTと暗黙変換

INSERTとUPDATEの暗黙変換は`SqlValue.coerce`、`CAST`は`SqlValue.cast`で行う。
暗黙変換の受理範囲を広げない。

### 6.5 比較規則

TEXTはUTF-8またはUnicodeコードポイント順で比較する。
REALの-0.0は+0.0へ正規化する。

ORDER BYはNULLを昇順先頭、降順末尾へ置く全順序を使う。
WHEREの比較は3値論理を維持する。

### 6.6 真偽の解釈

`WHERE`、`NOT`、`CASE WHEN`、`IS UNKNOWN`で非BOOLEANの扱いを揃える。

`Eval.truthOfValue`を唯一の解釈とする。

- BOOLEANはそのまま
- INTEGERは0をFALSE、非0をTRUE
- その他の型はUNKNOWN

### 6.7 等値キー

`DISTINCT`、`GROUP BY`、ハッシュ結合、退避の等値規則を揃える。

`KeyBuilder`を等値キーの基準にし、`SqlValue.keyNormalize`で型を正規化する。

正規化対象は整数、DECIMAL、厳密往復可能なREAL、UTCの当日0時に対応するTIMESTAMPなど。
REALの丸めが絡む値はREALのまま残す。
推移律を保つ必要があるため、個々の型間比較より細かい等価関係にする。

GROUP BYの出力値は重複グループの先頭出現値を使い、型とスケールを保つ。

### 6.8 集約

COUNT以外の集約に`*`を許さない。
`COUNT(t.*)`も`NameError`ではなく構文エラーにする。

REAL演算、SUM、AVGで有限入力からNaNや±Infinityを作ったら`ConstraintViolation`にする。
入力自体が非有限の場合は従来どおり伝播する。

集約スロットは正規化キーで対応付ける。
表示文字列に型タグや大小文字規則を載せない。

### 6.9 ORDER BYの比較不能

`compareValuesForSortV`が`TypeError`になる組合せを0として比較しない。
INTEGERと±Infinityなど、型クラスが異なる組合せを検出する。

比較可能性の型クラスは有限REAL、非有限REAL、DECIMAL、DATE、TIMESTAMPなどを分け、
新しいクラスが現れたら既存クラスとすべて比較する。
ORDER BY、値集合、マージ結合で共通の判定を使う。

### 6.10 COALESCE

引数をすべて評価しない。
`COALESCE(1, 1/0)`は0除算を起こさない。

`Eval`の`KCoalesce`継続で、NULLのときだけ次の引数へ進む。

### 6.11 マージ結合のキー対応

左右を列名で独立に並べ替えると、`ON a.id = b.k AND a.k = b.id`のようなクロス名等値が反転する。

並べ替えた左の順に右の列が連言位置で対応するか検証し、
対応しない場合はハッシュ結合へフォールバックする。

### 6.12 索引の等値prefix

TEXTとBLOBは埋め込みの`0x00`をエスケープするため、
短い値の符号化は続きのある値のbyte prefixになる。
`startsWithPrefix`だけで等値判定すると別の値を拾う。

等値prefixは`[prefix, prefix ++ 0xFF)`の範囲へ切る。
索引キーの後ろに主キーが続くため、主キーの型タグはすべて0xFF未満とする。

この規則をBLOBの等値、UNIQUE、外部キーの子行検索で共通利用する。

## 7. メモリ・退避・列読み込み

### 7.1 メモリ上限

memtable、Join、DISTINCT、GROUP BYの上限は管理メモリで計算する。
Treapノード、配列ヘッダ、UTF-16、参照型も含める。

SSTableのファイルサイズをメモリ上限へ流用しない。

### 7.2 作業上限の超過

右側保持JOIN、DISTINCT、GROUP BY、外部ソートは上限までメモリへ保持し
、超過分をrunへ退避する。

退避後も終了、エラー、close忘れを`ScanScope`で管理する。

### 7.3 退避run

退避runはone-shot。`reopen`で前の状態へ戻せない。
読みかけの行をpendingとして次の状態へ渡す。

外部ソートの最終k-way mergeは同時open数を上限以下にする。
上限を超えたら複数パスで中間runへまとめる。

k-way mergeはrunの配列と添字を使う。
選んだ添字の先頭行だけを差し替え、尽きたrunは`Head = None`へして閉じる。

### 7.4 配列の所有権

memtable、transaction、内部バッファへ渡すキー、行、BLOBは複製する。
呼び出し側の配列変更が内部状態へ伝播しないようにする。

`StatementResult.Rows`と`RowReader`は内部配列とは別の配列とBLOBを返す。
`SqlValue.copyRow`で行とBLOBを複製する。

### 7.5 列マスク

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

### 7.6 compactionとraw値

compactionは値を復号せず、ブロックバッファのスライスを保持して出力へコピーする。
スライスの間にバッファを再利用しない。削除判定は`SstEntry.IsDelete`で行う。

### 7.7 ホットパス

行単位のホットパスは`DbResult`と`OpStep`を使い、公開APIの境界で`Result`へ変換する。
参照型DUの`Ok`を行ごとに確保しない。

### 7.8 DISTINCT集約の退避

finalizeは`SeenRuns`だけでなく、
最後のスピル以降に`Seen`へ溜まった値もrunへ書き出してから集計する。

退避したDISTINCT集約では正規化キーではなく元の値を保持する。

- Mapは`正規化キー → 最初に現れた元の値`
- 重複判定は正規化キー
- runには元の値を書き込む
- finalizeは全runを同時にopenせず、1本ずつ読む

### 7.9 退避値集合のBloom

ValueSetのBloomはSQL等値の全表現をキーへ含める。
数値のInt、Decimal、厳密往復可能なReal、およびDATEと同日00:00UTCのTIMESTAMPをキーにする。

符号化バイトだけをキーにすると型やDECIMALスケールが異なる等値を取りこぼす。

### 7.10 集約の作業予算

`COUNT(DISTINCT) ... GROUP BY`は`Seen`をグループごとではなく全体予算へ計上する。

WorkMemが32B未満でも1値ごとにrunを作らない。
最低64値をまとめ、超過分は最大2KiBとする。

### 7.11 spillのcloseとflush

成功経路では`Spill.closeSinkResult`または`PartitionWriter.Close`のResultを確認する。
後始末専用の`Sink.Dispose`だけ失敗を握り潰してよい。

最終flushが失敗した場合はEOFではなく`IoError`へする。

### 7.12 外部GROUP BYとDISTINCT

`groupPartitions`は全パーティションの出力をリストへ積まない。
`foldPartitionOp`でパーティションを1本ずつ畳み、出力行を`Op`として順に返す。

### 7.13 sweepStale

`Spill.sweepStale`はクエリごとに呼ばない。
`Session.OpenWith`または`OpenWithSync`で1回だけ呼び、24時間を超えるrunだけ削除する。

### 7.14 runの行長

`Spill.readRow`は行長を読んだ時点で確保前に検査する。

- `Int32.MaxValue`を超える値
- seekableならファイル残量を超える値

は確保せず`CorruptionError`にする。

列マスク復号の読み飛ばしと固定長値の読み取りも境界を検査する。
スピル専用の`readValuesSparse`だけが`Unloaded`を許す。

### 7.15 compactionのGC

同一キーの全版をlistへ集めない。
`gcStep`でSstMerge走査中に残す版だけを`kept`へ積み、捨てる版は件数だけ数える。

`gcGroup`も同じ`gcStep`を使い、プロパティテストと実経路を一致させる。

### 7.16 列マスクとフィルタ

列マスクの判定は走査構築時に1回だけ行い、述語評価はモジュールレベルの末尾再帰`allPass`で行う。
行ごとのクロージャを作らない。

### 7.17 上限判定で開いたrun

上限判定で開いたrunは容量超過時に途中で捨てない。
`Spill.loadSpoolLimited`で同期読みし、超過しても`closeSource`する。

`Spill.spool`を`reopen`で読む経路では`forgetSpool`で元の登録を外す。

## 8. 並行実行・接続・通信

### 8.1 DatabaseHostが所有者

RowStoreを開くのはhostだけ。
SessionごとにRowStoreを開くと二重オープンやcommitの非可視が起きる。

通常のSessionとTCPセッションはhostを共有し、hostだけが閉じる。

### 8.2 二重オープン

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
`PublishedState.ActiveSnapshot`が捕捉したsnapshot + 1を超えていなければ採用する。
超えていればleaseを返して取り直す（`DatabaseHostHelpers.snapshotNeedsRetry`）。
文ごとのsnapshot登録は実行中だけではなく、バッチ全体の実行中をregistryへ固定する。

文の終端でsnapshot登録とVersion pinを解放する。

### 8.5 TCP切断

切断検知とrollbackは完了タイミングが異なるため、テストで完了を待つ。
サーバのSessionを接続間で共有しない。

切断時は接続ごとのtransactionだけrollbackする。

### 8.6 TCPレスポンス

列がある`OK n`はn行のSELECT、列がない`OK n`はDML/DDLのaffected件数として扱う。

STREAMは`END`または`ERR`まで読み切る。

### 8.7 background compaction

compaction workerは`TaskCreationOptions.LongRunning`で専用スレッドへ起動する。
スレッドプールの空きに依存しない。

workerの起動状態とIdle、Busy、Pendingは`WorkerState`の1セルで管理する。
busyとpendingを別セルで読むとIdle判定が完了前にtrueになる。

shutdownではpermitに関係なくsignalを発行する。

### 8.8 ScanScope

走査を作った直後に発生元で`ScanScope`へ登録する。
continuationを更新し、終端、エラー、Disposeで登録を外す。

文の終端で`ScanScope.DisposeAll()`を呼ぶ。
チャンク走査でも取得した各チャンクのcontinuationを`SstScan.dispose`する。

### 8.9 group commitとfsync

fsync失敗を待機者だけに返さず、失敗位置とエラーを共有する。
以後のcommitも同じfsyncエラーを返す。

`WalState`を`CommitDurability.Register`した後にgate外で`Await`する。
登録漏れを起こさない。

DDLのCatalog保存、backfill、DROP後始末はdeferred書き込みにする。
Catalog保存をhost経由で行うと同じWAL位置を2回fsyncする。

### 8.10 commit中のファイル

Session単位のread leaseでSSTableをpinする。
workerはretiredになりrefcountが0になった後にだけファイルを削除する。

closeはworker join後にWALとロックを解放する。

### 8.11 compactionの再試行

compaction失敗後は次のwriteでもworkerへsignalを送る。
flushが起きなくても再試行する。

明示的な再試行は`Signal`を使う。
失敗が続いてもMANIFESTの状態とファイル番号は巻き戻さない。

### 8.12 Session境界の例外

想定外の例外を`executeStatementsCore`で`InternalError`へ変換する。
`TryOpenReader`はleaseを`finally`で返す。

snapshot登録も`try/finally`で解除する。
解除漏れはGC境界を固定し、以後の版を捨てられなくする。

### 8.13 DDLと読み取り

SELECT / EXPLAIN / EXPLAIN ANALYZEとストリーミングSELECTは`RootRuntime`の共有ロックを取らない。
DDLの排他は書き込みとBEGINだけを待つ。

読み取りは捕捉済みのCatalogとsnapshot、Version pinで一貫性を保つ。
DDLが書く新しい版はsnapshotより後のSeqNoなので見えず、
DDLが不要にした版はSnapshotRegistryのGC境界が残す。
DDLの可否は`TransactionExists`（文を跨ぐ書き込み可能な明示transaction）だけで決める。
読み取り専用transactionは書き込まないので拒否しない。

### 8.14 transaction内の文

明示transaction内のSELECT / DMLは接続ローカルの`TxnState`だけを更新する。
ホストの`writeGate`を取らないので、他接続の書き込みを待たない。

BEGIN / COMMIT / ROLLBACKはホストの`writeGate`を通る。
文を跨ぐ書き込み可能なtransactionがある間は`TransactionExists`がDDLを拒否するため、
transaction内の文とDDLは同時に走らない。

### 8.15 ANALYZEの二相化

ANALYZEは読取りsnapshotで統計を収集し、適用だけを短い`writeGate`で行う。
収集中に書き込みとDDLを止めない。

収集と適用の間でカタログが変わり得る。
テーブルが消えた、または列名が変わった（ALTER）統計は適用しない。
`Changes`は収集開始時のカタログとの差分だけを残し、ANALYZE前の未反映行数は0に戻す。

### 8.16 読み取り専用transaction

`BEGIN READ ONLY`はsnapshot登録の種別を`ReadOnlyTransaction`にし、
`TransactionManager.Active`には入れない。

- 登録種別でDDLの可否を判定するので、`ReadOnlyTransaction`を`Transaction`と同じにすると
  長いレポートがDDLを`ConflictError`で止める。
- `Active`に入れるとcomit対象のtransactionとして扱われ、不要な採番と競合検査が走る。
- COMMIT / ROLLBACKはsnapshot登録を外すだけにする。
  `serialized`を通すと他の接続の書き込み待ちが入る（レポートの終了が書き込みに引きずられる）。

### 8.17 競合履歴の上限とsnapshot登録の再利用

`LastCommitted`はactive snapshotが古い間は伸び続ける。
長い書き込みtransactionが居ると、その間の全commitのキーが残る。

- `MaxLastCommittedKeys`を超えたcommitは今回のキーだけを残し、`ConflictFloor`を進める。
  floorより古いsnapshotの書き込みは`ConflictError`になる（読み取り専用は対象外）。
  floorを進めても、floor以降に始まったtransactionの競合判定は変わらない。
- `activeSnapshot`は`Active`全件を畳まず、`ActiveSnapshotCounts`の最小キーで求める。
  `beginTxn`・`commit`・`abortId`で必ず同時に更新する。

読み取りバッチはsnapshot登録を1つだけ持ち、文の実行はそれを再利用する。
`ExecState.Registration`があればEngineは登録を作らない。
バッチの登録を文ごとに作り直すと、登録・解除のコストが倍になる。
`SnapshotRegistry`はbucketを削除しないので、登録・解除にロックを取らない。

## 9. F#とビルド

### 9.1 主コンストラクタ

副作用は引数で初期化するか、型の中で確定してから公開する。
`use`や接続処理を主コンストラクタ本体へ単独で置かない。

### 9.2 名前衝突

共用体ケース名とレコードフィールド名を衝突させない。
`Result.Ok`を独自型のケース名として使わない。

レコード型を追加したら既存の同名フィールドを検索し、用途の明確な名前へする。

### 9.3 宣言の位置

namespace直下へ値を置かずmoduleへ入れる。
moduleスコープへDUを`let`束縛しない。
`type`宣言を使う。

`let private rec`ではなく`let rec private`を書く。

### 9.4 型注釈

配列を受けるラムダ、レコードを受ける関数、CPSグループ、オーバーロードを持つ文字列処理には型注釈を付ける。

型推論はレコード追加や関数名衝突で静かに変わる。

### 9.5 名前と数値

`default`、`value`、`old`、`type`、`base`、`key`、`begin`、`new`は識別子として使えない場合がある。

意味の異なる番号はunits of measureで区別する。
特に`ManifestNumber`、`FileNumber`、`TxnId`、`SeqNo`を混同しない。

### 9.6 名前付き引数

`f(x = y, msg)`は比較式ではなく名前付き引数になる。
比較式は二重括弧で囲む。

### 9.7 privateと`.fsi`

`private`でも同じアセンブリの別ファイルから参照できる場合がある。
隠すべきunion caseやレコードフィールドは`.fsi`へ移す。

### 9.8 TailCall属性

自己再帰がすべて末尾位置にある関数だけに`[<TailCall>]`を付ける。
`>>=`、引数位置、ラムダ内に再帰が残る場合は末尾再帰へ分解する。

ローカル`let rec`には属性を付けられないため、モジュールレベルへhoistする。

### 9.9 Tailcalls

`Directory.Build.props`の`<Tailcalls>true</Tailcalls>`を外さない。
式、サブクエリ、パーサーは深さ上限ではなくCPSでスタック安全性を保つ。

### 9.10 CPSグループ

相互再帰グループの各関数は汎用の継続型を保つ。
リスト走査や相関実行で型変数を固定するとグループ全体の型推論に失敗する。

### 9.11 struct DU

struct DUのケースにはフィールド名を付ける。
`Unchecked.defaultof`で構築せず、コレクション要素や参照型化の対象にしない。

参照DUの割当とサイズはベンチマークで確認する。

### 9.12 部分関数

公開境界から`Array.reduce`、`Array.take`、`.Value`、`List.last`、`List.head`、`Array.forall2`を避ける。

空入力と範囲外を先に検査し、型で表せない不変条件は`InternalError`または`CorruptionError`へ変換する。

### 9.13 buildとtest

`dotnet build`と`dotnet test`を並行実行しない。
MSBuildのincremental stateとファイルロックが競合する。

### 9.14 SDK更新

TailAuditはソリューション外のため、SDK更新後に個別へリビルドする。

```bash
dotnet build tools/TailAudit/TailAudit.fsproj -t:Rebuild
```

### 9.15 FSharp.Core

`DisableImplicitLibraryPacksFolder=true`でNuGetから復元する。
古いFSharp.Coreキャッシュを消し、lockファイルを再評価する。

```bash
dotnet restore --force-evaluate
```

### 9.16 演算子の優先順位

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

### 9.17 レコードフィールド名

レコードフィールド名はメンバー解決を横取りする。
`Membership.Contains`というフィールドがある状態で`Set<int>`へ`xs.Contains`を使うと、
F#が`xs`を`Membership`へ推論する。

集合と辞書ではモジュール関数、例えば`Set.contains p xs`を使う。

## 10. テストとデバッグ

### 10.1 xUnitのテスト関数

`[<Fact>]`は値束縛ではなく関数へ付ける。

```fsharp
let ``説明`` () =
    ...
```

### 10.2 テストディレクトリ

テストディレクトリは`withDir`だけでは作られない。
`Directory.CreateDirectory`で明示的に作り、`try/finally`で削除する。

### 10.3 Assertの型

`list.Length`は`int`なので、`int64`として比較しない。

### 10.4 SIGABRT

件数ではなくスタックを疑う。
末尾再帰、`>>=`、CPS、deep ASTの経路を確認する。

```bash
dotnet test --logger "console;verbosity=detailed"
```

### 10.5 ガード

禁止事項や`.fsi`の検査は、意図的な違反を組み込んで一度失敗させる。
常に緑になるガードは機能していない可能性がある。

### 10.6 GitHub Actionsのcache

lockファイルが複数プロジェクトへ分散する場合は
`cache-dependency-path: "**/packages.lock.json"`を指定する。

### 10.7 Windowsのファイルハンドル

SSTable走査は終端、エラー、Disposeで閉じる。
Linuxでもclose漏れを再現できるテストを用意する。

### 10.8 DLL参照

FSIで相対パス参照を確認し、コピーしたDLLではなくプロジェクトの参照先を揃える。

### 10.9 Fantomas後の再ビルド

整形後は必ず再ビルドする。
改行や括弧の変化がF#コンパイラのFS0020を表面化することがある。

### 10.10 spillの残留ファイル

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
- [ ] 退避runをone-shotとして扱っているか
- [ ] 要素数に比例する走査を末尾再帰またはCPSで実装しているか

### 11.2 計画・実行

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

### 11.4 索引・JOIN・SQL意味論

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

### 11.5 メモリ・並行・通信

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
