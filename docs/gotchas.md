# 開発で踏んだ落とし穴

この文書は、RykDbの実装で実際に発生したバグと再発防止策をまとめたもの。
1項目は1組の「踏んだ障害」と「その対策」で構成し、設計・仕様・実装の説明は
[`architecture.md`](architecture.md)へ置く。
詳細は[1. 記述ルール](#1-記述ルール)を参照する。

## 1. 記述ルール

ここには実際に踏んだ障害とその対策だけを書く。
設計・仕様・実装の説明は[`architecture.md`](architecture.md)、SQL仕様は[`sql-reference.md`](sql-reference.md)、
開発手順は[`development.md`](development.md)、コーディング規約は[`coding-conventions.md`](coding-conventions.md)、
不変条件は[`invariants.md`](invariants.md)へ置く。

- `###`の1項目は1組の「踏んだ障害」と「その対策」で構成する。独立した障害が複数あるときは項目を分ける。
- 本文は障害の説明の後に対策を書く。性能測定だけの結果や設計・実装の背景は書かない。
- 仕様の注意点や起きていない仮定の障害は書かない。設計・仕様・実装の説明は該当する文書へ移す。
- 実際に踏んだ障害でも、障害と対策の組にできないものは残さず削除する。
- 項目を追加・修正するときは、既存の文も含めてこのルールに合わせて不要な説明を削除する。
- 対策を裏付ける回帰テストがある場合は、対策の後に`回帰:`としてテスト名を書く。

## 2. Pull演算子と再帰

### 2.1 `Op.Step`は遅延ではない

`Op.Step(row, nextOp)`の第2引数へ再帰呼び出しを直接渡すと、全行分の連鎖を構築するか無限再帰になる。

既知の有限連鎖には`Op.emit`を使い、それ以外の継続は`Op.compute`で遅延生成する。

```fsharp
// 非推奨
let rec loop () =
    Op.emit row (loop ())

// 推奨
let rec loop () =
    Op.compute (fun () -> OpStep.OpRow(row, loop ()))
```

### 2.2継続を別ループへ付け替えない

filter、map、joinで述語を通した後に元の継続を捨てて別ループを作り直すと、行の重複や欠落が起きる。

現在のループを進める継続を使う。
JOINでは、結合済みの左行に対する次の右行を元の右走査ではなく現在の結合ループへ渡す。

### 2.3結合演算子に再帰を載せない

`next cur >>= fun ... -> go ...`の形や、再帰呼び出しの後に処理が残る形はフレームを要素数ぶん積む。

走査は次の状態を返して末尾再帰で進める。
`Result.map`、`>>=`、レシーバ内で自己再帰しない。

```fsharp
let rec go cur =
    match Op.next cur with
    | OpStep.OpError error -> err error
    | OpStep.OpDone -> ret ()
    | OpStep.OpRow(row, next) ->
        add row
        go next
```

### 2.4可変な走査状態は演算子ごとに作る

DISTINCT、集約、ハッシュ結合の`seen`、グループ表、右側ハッシュ表をモジュールスコープへ置くとクエリ間で共有される。

演算子を構築する関数の中で作り、その`Op`の中だけで保持する。

### 2.5エラーを空行へ変換しない

式評価やJOINのON評価の失敗を`Op.Empty`へ変換すると、一致なしに見えてエラーが消える。

`OpError`として呼び出し元まで伝播する。

### 2.6 `Op`はone-shot

`Op.next cur`を呼んだ後に元の`cur`を再利用すると、重複、欠落、無限ループのいずれかになる。

`Op.next cur`が返した`nxt`を使う。

## 3. 計画・実行・スキーマ

### 3.1子へ渡すスキーマを区別する

集約後のヘッダを子へ渡すと、集約引数やGROUP BY列を解決できない。

下へ渡すのは現在の入力スキーマ（子を実行する側）で、子を読む側のスキーマ（子の出力）と区別する。

### 3.2 WHERE pushdownで右部分木を捨てると述語が失われる

WHERE pushdownで右部分木の`Filter`を実行せずスキャンへ直接入れると、右テーブルだけの述語と横断述語が失われる。

INNER JOINだけを安全にpushdownする。
LEFT JOINの右側述語は結合後に置く。
`ScanMethodImplication.impliedByScan`が走査で保証済みの等値述語を`Filter`から除く。

### 3.3 INLで吸収済みの等値を戻さないと結果を誤る

INLでは右部分木を実行しないため、吸収済みの等値をresidualへ戻さず、再構成した列を右の列マスクにも含めないと、`Unloaded`と比較して結果を誤る。

`JoinStrategyInl.absorbedPredicates`で吸収済みの等値を`Expr`へ再構成してresidualへ戻し、再構成した列を右の列マスクへ含める。
再構成できない場合はINLを選ばない。

### 3.4 ORDER BYの修飾名フォールバックで別の列を指す

集約後の`ORDER BY`で修飾名のフォールバックを残すと、`ORDER BY u.v`（`u.v`無し）や`FROM t AS x ORDER BY t.v`が別の列を指して静かに並ばなかった。

修飾名が解決できないときはフォールバックせず`NameError`にする。

### 3.5 `ORDER BY`の序数が範囲外でも定数として通る

`ORDER BY 1`を式として評価すると、範囲外の序数が定数として通った。

序数は計画時にSELECT項目へ置き換え、1始まり・範囲外は`SyntaxError`にする。

### 3.6 集約後の集約式・別名・序数が列参照として評価され`NameError`になる

集約後の`COUNT(*)`・集約別名・序数・GROUP BY式を列参照として評価すると`NameError`になった。

`AggExpr.prepareAggExprs`でSELECT/HAVING/ORDER BY共通のスロット参照へ置換する。

### 3.7 ハッシュ表のキーを配列の既定比較で照合すると0行になる

ハッシュ表のキーを`byte array`の既定比較（参照等価）で作ると、同じキーでも一致せず静かに0行になる。

`HashIdentity.Structural`で作る。

回帰: `SqlReference: 相関EXISTS / NOT EXISTSはセミ・アンチ結合へ書き換えられる` /
`SqlReference: 退避した右を持つセミ・アンチ結合も同じ結果を返す`。

### 3.8 剥がした射影の未知列を検査しないと`NameError`が消える

書き換えで投影を評価しないため、剥がした射影の未知の列（`SELECT nope ...`）を検査しないと`NameError`が消える。

剥がした射影の未知の列も検査する。

### 3.9 結合述語にサブクエリが残る形に置き換えると行の形が変わる

結合述語にサブクエリ（入れ子の相関）が残る形を置き換えると、内側の計画時に解決済みでなければ`Run`が受け取る行の形が変わってしまう。

その形は置き換えない。

### 3.10 内側の木に外側参照が残る形に置き換えると`NameError`の返り方が変わる

内側の木に外側参照が残る（後続JOINを参照する等）形を置き換えると、従来のApplyの`NameError`ではなくなる。

その形も置き換えない。

### 3.11 セミ/アンチ結合のキー等値を型タグ付きのまま積むと0行になる

素の`KeyBuilder`は型タグを持つので、`INTEGER 1`と`DECIMAL 1.0`をそのまま積むと静かに0行になる。

キーの等値は`keyNormalize`で判定する。

回帰: `SqlReference: 型が違う相関INはセミ結合でハッシュになる`。

### 3.12 INLの別名・索引・統計を外側の文脈で引くとINLが選ばれない

INLの別名・索引・統計を外側の文脈で引くと、内側の別名が無く`tableOf`が`None`になってINLが選ばれない。

内側の文脈（`plan.Context`）で引く。

### 3.13 INLの右マスクにresidualの参照列を足さないと`Unloaded`と比較する

INLの右マスクにresidualの参照列（`d.id > o.v`の`d.id`など）を足さないと、`Unloaded`と比較することになる。

residualの参照列を右の列マスクへ足す。

回帰: `SqlReference: 統計がある相関セミ結合は索引で引く`。

### 3.14 一致するグループが無い`COUNT`が`NULL`になる

`LeftJoin` + `Aggregate`では、一致するグループが無いと右側が`NULL`になり、`COUNT`が`0`ではなく`NULL`になる。

`COUNT`だけ`COALESCE(結果, 0)`で包む。

回帰: `SqlReference: スカラー相関集約はLeftJoin + Aggregateへ書き換えられる`。

### 3.15 生成列の名前に表示名を使うと列名が衝突する

生成列の名前に表示名（`MAX(x.v)`）を使うと、同じ文に同じ形のサブクエリが2つあるとき列名が衝突する。

`__corr<n>_key` / `__corr<n>_val`と出現順で一意にする。

### 3.16 集約結果の型が無いとハッシュ結合のキーにならず入れ子ループに落ちる

集約結果の型を埋めないと、相関キーの等値がハッシュ結合のキーにならず入れ子ループに落ちる。

型は分かる範囲で埋める。

### 3.17 `NOT IN`を単純なアンチ結合にするとNULLで`FALSE`になる

`NOT IN`を単純なアンチ結合にすると、内側にNULLがあるときの不一致が`FALSE`ではなく`UNKNOWN`になる。

`ON`に`左辺IS NULL OR内側列IS NULL OR左辺 = 内側列`を足したNULL-awareアンチ結合にする。

回帰: `SqlReference: 正の相関INはセミ結合へ、NOT INはNULL-awareアンチ結合へ書き換えられる` /
`SqlReference: 相関NOT INはNULL-awareアンチ結合へ書き換えられる`。

### 3.18 マーク結合のハッシュキーに`IN`のキー等値まで混ぜると入れ子ループへ落ちる

ハッシュキーに`IN`のキー等値まで混ぜると、相関が非等値のときにキーが作れず入れ子ループへ落ちる（1000×1000で464ms → 42ms）。

ハッシュキーは内側`WHERE`（`whereOn`）からだけ取る。

回帰: `SqlReference: SELECT句とOR配下の相関サブクエリはマーク結合になる`。

### 3.19 非等値相関の`IN`マーカーをキーで引かないと入れ子ループへ落ちる

相関が非等値のときは`IN`のキーで内側を引かないと入れ子ループへ落ちる。

相関が非等値のときは`IN`のキー（`keyOn`）で内側を引く（`HashJoin(in)`）。

### 3.20 マーク結合の`IN`キーを型タグ付きのまま積むと0行になる

`KeyBuilder`の素の符号化は型タグを持つため、そのまま使うと`INTEGER 1`と`DECIMAL 1.0`が一致せず静かに0行になる。

キーの符号化は`SqlValueCompare.keyNormalize`で行う。

回帰: `SqlReference: 非等値相関のINマーカーはキーで引く` /
`SqlReference: 型が違うINマーカーもキーで引く` /
`結合: INのキーで引くマーク結合は3値のマーカーを返す`。

### 3.21 右が作業メモリを超えたときハッシュ表を作れず`InternalError`になる

右が作業メモリを超えたとき、ハッシュ表を作れず`InternalError`になる。

セミ/アンチ結合と同じく左64行ブロック×右ストリームへ落とす。

回帰: `SqlReference: 退避した右を持つマーク結合も同じ結果を返す`。

### 3.22 NULL条件に左辺がNULLの条件を忘れると`IN`が`FALSE`になる

NULL条件に「左辺が`NULL`」を忘れると、`IN`が`NULL`ではなく`FALSE`になる。

内側が空でない限り`NULL`なので、`内側IS NULL OR左辺IS NULL`を候補行ごとに見る。

### 3.23 内外のスキーマが同じ列名だと無修飾の外側列が内側へ吸われる

内外のスキーマが同じ列名を持つと、無修飾の外側列が内側へ吸われる。

ベンチやテストで相関を意図するときは別名を付ける（付け忘れると相関なしと判定される）。

### 3.24 集合演算・派生テーブルの内側の外側参照を誤判定すると`列 'x' が存在しません`

集合演算や派生テーブルを枝に持つ内側で、外側参照をその枝の入力スキーマで判定しないと、外側参照がマーク結合の書き換えへ漏れて`列 'x' が存在しません`になる。

枝の入力スキーマで判定する。

### 3.25 自己参照DMLの候補絞り込みで評価順を崩すと結果が変わる

`UPDATE` / `DELETE` は候補を文の開始時点の状態で評価してから書き込むので、文内の先行行の更新は見えない（`SqlReference: DMLは候補を集めてから適用するので文内の更新は見えない` で固定）。
自己参照でこの評価順を崩すと結果が変わる。

自己参照も同じ評価順で絞る。

### 3.26 列マスクを絞った`WHERE`から作ると`SqlValue.Unloadedは符号化できません`になる

列マスクを絞った `WHERE` から作ると、相関キーの列がマスクから落ちて`SqlValue.Unloadedは符号化できません`になる（`deleteMaskFor`は`Expr.hasAnySubquery`も見るため）。

列マスクは元の `WHERE` から作る。

### 3.27 内側の計画を外側の文脈で立てると別名が解決できない

内側の計画を外側の文脈で`tableOf`を引いて立てると、別名が解決できない。

内側の計画は `PlanExec.exec right.Context right.Tree right.Input` でOpにする。

回帰: `SqlReference: DMLの相関サブクエリはdecorrelationの有無で結果が変わらない`。

### 3.28 未対応のキーワードを裸の別名として読むと後続構文が別の文になる

未対応の`RIGHT`、`FULL`、`NATURAL`、`OUTER`、`LATERAL`を裸の別名として読むと、`CROSS`や集合演算の語が別名として吸収され、後続の構文が別の文として解釈される。

`UNION` / `INTERSECT` / `EXCEPT`も裸の別名にしない。
未対応構文は明示エラーにする。

### 3.29 結合アルゴリズム選択と見積りの条件が違うと見積りと実行が食い違う

結合アルゴリズムの選択と結合順の見積りに別の条件を使うと、DPが実行しないアルゴリズムのコストで順序が決まり、見積りと実行が食い違った。

両者は同じ条件にする。

### 3.30 マージ結合を左右がキー順でないときに選ぶと連言位置が反転して0行になる

マージ結合を左右が結合キー順でないときに選ぶと、キーの連言位置が反転して0行になった。

左右が昇順で左が走査可能なときだけ選ぶ。

### 3.31 型が違う等値を結合キーにすると0行になる

型が違う等値をハッシュまたは索引の結合キーにすると、キーが一致せず0行になった。

結合キーにせずresidualとして評価する。

### 3.32 INLを右が派生テーブルのときに選ぶと実行できない

INLを右が派生テーブルのときに選ぶと実行できなかった。

右部分木が走査可能なときだけ選ぶ。

### 3.33 等値キーが無い辺を等値ありとして見積もるとコストが過小になる

等値キーが無い辺を等値ありとして見積もると、コストが過小になった。

直積とresidualを持つ入れ子ループとして見積もる。

### 3.34 `OpsProject.project`で2つのスキーマを取り違えるとヘッダと値がずれる

`OpsProject.project`に展開用スキーマ`inSchema`と評価用スキーマ`outputOf`の両方を渡さず取り違えると、ヘッダと値がずれ、特に`INSERT ... SELECT *`で誤った列へ書き込む。

展開用スキーマ`inSchema`と評価用スキーマ`outputOf`の両方を渡す。

### 3.35 ハッシュ結合の収容判定にspoolを使うと余分な読み書きが発生する

右パーティションが作業メモリに収まるかを知るためにspoolすると、収まらない場合に作ったrunを捨てて再分割するため、右全体の読み書きが余分に発生する。

- `Op.toArrayLimited -1 budget.Work`で直接読み込み、容量超過を表す`CapacityError`で判断する。
- 既に退避済みなら`SpillSpool.spoolBytes`（書き出し時に記録した管理メモリ概算）で、読み切る前に再分割を決める。
- `SpillSpool.spool`の戻り値で判定しない（収まる場合も収まらない場合もrunを作る）。

### 3.36 結合グループの退避でメモリ側を外側にするとO(左行数 × 右行数)のI/Oになる

マージ結合で左行ごとに右グループのrunを先頭から読み直すと、左がメモリに収まっていてもO(左行数 × 右行数)のI/Oになる。
右が退避したときは特に大きい。

- 左がメモリ・右が退避なら、右を外側に1回だけ流し、左を内側にする（`mergeJoinRightOuter`）。
- 退避入れ子ループは左を64行のブロックに溜め、右をブロックごとに1回だけ流す（`spilledBlockLoad`）。
- `LEFT`は一致フラグを持ち、未一致の左行を最後にNULL拡張する。

回帰: `結合: マージ結合は左がメモリ・右が退避でも結果が同じ` /
`結合: 退避入れ子ループは右行優先でブロックを流す` /
`結合: 退避入れ子ループは複数ブロックでも全行を返す`。

### 3.37 右が退避すると左が数行でも16本のrunを書く

右が退避すると、左が数行でも`hashPartitionSide`で16本のrunを書いていた。

`hashPartitionLeft`がメモリ上の16バケットへ溜め、収まれば`RowSpool.Memory`で返す。

回帰: `結合: 左が小さく右が退避しても左はrunに書かない`。

### 3.38 溢れた行を`nxt`から渡すと1行失われる

溢れた行を書き出すとき、上限超過のきっかけになった行を`nxt`から始めると1行失われる。

上限超過のきっかけになった行も`Op.emit row nxt`で渡す。

### 3.39 再分割で片側だけ1本だと`Array.map2`が長さ不一致で落ちる

再分割で`hashRepartitionOne`のMemory分岐が片側だけ1本になると、`hashJoinStep`の`Array.map2`が長さ不一致で落ちる。

Memory分岐も同じsaltで16本へ分ける。

### 3.40 UNIQUE検査で行ごとにtxnスロットを並べ替えると一括INSERTがO(n² log n)になる

`RowIndex.scanByIndexPrefixWithTxnMask`が行ごとに`Transaction.slotsOf`を呼ぶと、`Map.toList`と`Bytes.compare`による再ソートが行数分走り、一括INSERTがO(n² log n)になる。

- 文の開始時に`DmlWriteGuards.UniqueGuard`を作り、`BaseSlots`を1回だけ変換する。
- 文内で確定したキーは不変Mapの`Added`へ積み、後続行はそこを先に見る。
- ストア走査は`RowIndex.scanByIndexPrefixWithSlots`に`BaseSlots`を渡す。
- UPDATEのUNIQUE検査も`DmlWriteGuards.baseSlotsOf`で文開始時のスロットを1回だけ作り、変更行ごとの`Transaction.slotsOf`を避ける。索引列を代入しないUPDATEでは作らない。
- 主キーの重複は`UniqueGuard`ではなく、同じ文の先行行を含む累積`Transaction`で検査する（`checkUnique`が`txn`を受け取る。ガードはUNIQUE索引だけを追跡する）。

回帰: `SqlReference: 明示transactionのINSERTは前の文のUNIQUE値も見る` /
`SqlReference: 同じINSERT文内の主キー重複はエラー` /
`SqlReference: INSERT ... SELECTの生成行が主キー重複ならエラー`。

### 3.41 親DELETEのFK検査を常に子の全走査にすると索引付きの子でも索引全体を読む

複数行の親DELETEを常に「親キーの集合 + 子の全走査1回」で検査すると、索引付きの子でも2行の削除で子の索引全体を読む。

- 子を索引（または主キー）で引けるなら、親が`ForeignKeyCheckParent.MaxParentLookups`（16）以下は行ごとのprefix lookup + `LIMIT 1`で検査する。
- 索引を持たない子と16行超は全走査1回にする（行ごとの全走査を繰り返さない）。

回帰: `ForeignKeyCheckParent.checkRestrictParentDeletes: 少行の親DELETEは子を全走査しない`
（子20行と2000行の確保量差で経路を検査）。

### 3.42 数値リテラル直後の識別子を別名として扱うと`0x1F`などが通る

数値リテラル直後の識別子を別名として扱うと、`0x1F`が`0 AS x1F`、`1_000`が`1 AS _000`として通ることがある。

字句解析で`SyntaxError`にする。

### 3.43 `IF NOT EXISTS`の`NOT`を省略可能にすると`DROP TABLE IF NOT EXISTS`が削除する

`IF [NOT] EXISTS`の`NOT`を省略可能にすると、`DROP TABLE IF NOT EXISTS`が`IF EXISTS`と同じ意味になり、テーブルを削除してしまう。

- CREATEは`IF NOT EXISTS`だけを受理する。
- DROPは`IF EXISTS`だけを受理する。
- 逆の綴りは`SyntaxError`にする。

回帰: `Parser: IF EXISTSとIF NOT EXISTSを取り違えない` /
`SqlReference: CREATE TABLE IF EXISTSは エラー（IF NOT EXISTSを使う）`。

### 3.44 LEFT JOINを跨ぐINNERの繰り上げでNULL拡張の前後が変わる

`LEFT JOIN`より後ろのINNERを前へ動かすと、`LEFT`の右を見るONではNULL拡張の前後で一致判定が変わる。
動かせるのは、ONの参照がその`LEFT JOIN`より前の表だけで閉じているときだけである。

- `JoinBuildStep.hoistAcrossLeft`は、先頭INNER区間を種にして参照が閉じたものだけを繰り上げ、残りは元の順に並べ直す。
- 直積になるINNER（先頭区間を1つも参照しないON）も繰り上げない。

回帰: `SqlReference: LEFT JOINを跨ぐINNERはLEFTより前に繰り上げる` /
`SqlReference: LEFTの右を参照するINNERは繰り上げない`。

### 3.45 集約スロットの対応付けに表示文字列を使うと衝突する

表示文字列は衝突する。
例えば`1`と`1e0`は表示上同じになり得る。

集約スロットの対応付けに表示文字列を使わず、識別子は大小文字を無視し、リテラルは型タグ付きの正規化キーにする。

### 3.46 0行で計画時検査を省くと列数不一致や不正なLIKE ESCAPEが成功する

行評価だけで検査すると、空の結果に対する列数不一致や不正なLIKE ESCAPEが成功する。

- INSERT SELECTの列数を計画時に検査する。
- LIKEの定数パターンとESCAPEを計画時に検査する。
- 名前解決、集約式、射影式は演算子構築時に検査する。

### 3.47 走査を打ち切っても閉じないとSSTableのFileStreamが最終化まで残る

`ScanScope`に任せられるのはscopeへ登録した走査だけなので、LIMIT終端や索引キーの復号エラーでその場で閉じないと、SSTableのFileStreamが最終化まで残る。

`SstScan.dispose`は冪等にする。
ストレージのlimit終端とDMLの索引復号エラーで継続を閉じる。

## 4. LSM・WAL・MANIFEST

### 4.1 ポイント検索に`rangeScan`を使うと桁違いに遅くなる

ポイント検索に`rangeScan`を使うと、10万行規模ではポイント検索より桁違いに遅くなる。

memtableには`getVisible`、ストレージにはlookupを使う。

### 4.2 範囲走査が`startKey`より前のエントリを返すとprefix検索に別の値が混ざる

範囲走査でファイル選択後に`startKey`より前のエントリを返すと、prefix検索に別の値が混ざった。

走査側で`startKey`より前をスキップし、prefix走査では先頭がprefix外でないか検証する。

### 4.3 ファイル番号がディスク上の最大番号以下だと既存ファイルと衝突する

再オープン後に`NextFileNumber`がディスク上の最大番号以下になると、既存ファイルと番号が衝突する。

`NextFileNumber`はディスク上の最大番号より大きくする。

### 4.4 MANIFESTへ反映する前に出力ファイルを削除すると再オープン時に参照先が消える

MANIFESTへ反映する前に出力ファイルを削除すると、再オープン時に参照先が消える。

MANIFESTへ反映してから出力ファイルを削除する。

### 4.5 テーブルと全索引の更新を別バッチへ分けると片側だけ見える

テーブルと全索引の更新を別々のバッチへ分けると、テーブルだけが先に見える状態や索引だけが失敗する状態ができる。

テーブルと全索引の更新を1つの`Entry array`へまとめ、`StorageEngineWrite.writeBatch`を1回だけ呼ぶ。

### 4.6 MANIFESTが参照するSSTableの欠落を黙って除くと空DBとして扱う

MANIFESTが参照するSSTableが欠落したときに黙ってVersionから除くと、空DBとして扱ってしまう。

- 欠落したら`CorruptionError`にする。
- 編集履歴を遡り、参照SSTableがすべて存在する最後のVersionを選ぶ。
- 古いMANIFESTが参照するcompaction入力はロールバックのために残す。

### 4.7 flush成功後のcompaction失敗でpre-flush engineへ戻すとflush済みデータが失われる

flush成功後にcompactionが失敗したときにpre-flush engineへ戻すと、flush済みのデータがVersionから消える。

テスト用の`StorageEngineWrite.maybeFlush`はflush成功後のcompaction失敗でもflush済みengineを返す。
flush失敗時だけpre-flush engineへ戻す。

### 4.8 compaction停止時に走査・削除・ハンドル解放を怠ると資源が残る

compactionを停止するとき、入力走査を閉じず、出力の削除とハンドル解放の片方だけを行うと、走査やハンドルが残る。

入力走査を閉じ、出力の削除とハンドル解放を両方行う。
停止確認は出力境界だけでなく、同一キーグループを畳む`gather`の各ステップで行う。

### 4.9 compaction失敗を保持せず再試行を通知しないと再試行されない

直近のcompaction失敗を保持せず、次のwriteでworkerへ再試行を通知しないと、失敗後にcompactionが再試行されない。

直近のcompaction失敗は`VersionCoordinator.LastCompactionError`へ保持する。
次のwriteでもworkerへ再試行を通知する。

### 4.10 Unknown installでMANIFESTを読み直してもmanifestNumberを公開しないと古い番号のままになる

Unknown installの判定でMANIFESTを読み直した後、復元された`manifestNumber`を公開しないと、MANIFEST番号が古いままになる。

復元された`manifestNumber`を公開する。

### 4.11 読み直したMANIFESTがcompaction出力を参照していても削除すると旧CURRENTへ追記される

読み直したMANIFESTがcompaction出力を参照しているのに削除すると、flushやcompactionが旧CURRENTへ追記し、再オープン時に出力がVersionへ載らない。

読み直したMANIFESTがcompaction出力を参照しているなら削除しない。

### 4.12 遅延走査の継続を捨てて`Dispose`すると後続の継続でleaseが残る

遅延走査では継続を捨てることが破棄経路になるため、最初の値だけをラップして`Dispose`すると後続の継続でleaseが残る。

`withResource`で継続を包み、自然終端、破棄、エラーのどこで止まっても1回だけ解放する。

### 4.13 background flushのactiveと凍結memtableを片方だけ見るとデータが消えたように見える

background flushでactive memtableを凍結したとき、読み取りがactiveと凍結memtableの片方だけを見ると、commit直後にデータが消えたように見えたり、rollback済みに見えたりする。

読み取りはactiveと凍結memtableを同じマージへ含め、ポイント検索も複数memtableから最新の可視版を選ぶ。

回帰: `Session: BackgroundFlushはcommitをSST同期で待たせず凍結memtableを読める`。

### 4.14 凍結memtableの書き出しで`installGate`を取ると全commitが止まる

凍結memtableのSSTableを`installGate`の内側で書くと、compactionのMANIFEST fsync中に全commitが止まる。

書き出しは`installGate`の外で行い、SSTable名と位置を確定してから`installGate`内でMANIFESTへ反映する。
commit側の`Frozen` / `ActiveSnapshot` / `LastCommitSeqNo`の公開は`installGate`を取らずCASで行う。

回帰: `DatabaseHost: compactionのMANIFEST適用中でもbackground flushのcommitは待たない`。

### 4.15 `publishSkippedInstall`が並行commitの下げたGC境界を戻す

`publishSkippedInstall`が並行commitの下げたGC境界を戻すと、GC境界が古いまま残る。

`min`で更新する。

### 4.16 `Frozen`除去とVersion更新を別の公開更新にすると重複かデータ喪失になる

`Frozen`からの除去とVersion更新を別の公開更新にすると、Versionだけ新しくして凍結分を残すと重複し、逆に先に凍結分を消すとデータを失う。

`Frozen`からの除去とVersion更新は同じ公開更新で行う。

### 4.17 `FlushNow`と`Close`で凍結分をflushし損ねると未flush分を失う

`FlushNow`と`Close`で凍結分をflushし損ねると、未flushの凍結分を失う。

凍結分を古い順にflushし、失敗時は未flush分を残す。

回帰: `RowStore: BackgroundFlushで凍結したmemtableをflushNowが書き出す`。

### 4.18 VACUUMの完了判定に予約済みを除いた候補を使うとworker実行中に即終わる

VACUUMの完了判定に予約済みを除いた候補（`chooseForceJob ... isReserved`）を使うと、
workerが入力を予約している間に「候補なし」と判定されてVACUUMが何もせず終わる。

完了判定は予約を見ない`CompactionPolicy.hasForceJob`で行い、
予約できなかった回は`Busy`として1ミリ秒おきに最大5秒再試行する。
`compactOnceOf`も単一workerで予約する（VACUUMと入力を共有しないため）。
L6の自己compactionでは、同じVACUUM実行で作った出力を選び直すと同じファイルを繰り返すため、
完了判定と選択の両方で最下位の出力だけを除く（`producedSkip`）。
installがスキップされた場合は並行workerとの競合として再試行し、MANIFEST適用に失敗した場合はVACUUMがエラーを返す。
VACUUMは公開状態の古いGC境界に引きずられないよう、登録済みの最古snapshotから境界を計算し直す（`vacuumActiveSnapshot`）。

回帰: `OpsSqlTests.VACUUMは全レベルを最下位へ寄せ、削除済みの版を回収する` /
`OpsSqlTests.VACUUMは最下位レベルの古い版とtombstoneも回収する` /
`VersionCoordinator: VACUUMはinstallできなければエラーを返す（ストレージ非依存）`。

## 5. MVCC・transaction

### 5.1 putとdeleteに同じSeqNoを使うとtombstoneが負けて削除が見えなくなる

putとdeleteに同じSeqNoを使うと、同一キー・同一SeqNoでtombstoneが負けて削除が見えなくなった。

書き込みごとに`NextSeqNo`から採番する。

### 5.2 再オープンでSeqNoを復元しないと既存行が未来の版に見える

再オープン時にディスク上の最大SeqNoから`NextSeqNo`と`LastCommitSeqNo`を復元しないと、既存行が未来の版に見える。

ディスク上の最大SeqNoから`NextSeqNo`と`LastCommitSeqNo`を復元する。

### 5.3 物理索引キーだけでは別主キーの同じUNIQUE値の競合を検出できない

物理索引キーは主キーまで含むため、同じUNIQUE値を持つ別主キーの競合を検出できない。

transactionごとに`@unique:`の予約キーをcommit時の競合検査へ含める。

### 5.4 UNIQUE予約の解放漏れがあると誤競合が起きる

UNIQUEの論理予約を解放し忘れると、次のような誤競合が起きる。

- INSERT (1,'x') → UPDATE email='y'
- 別transactionがINSERT (2,'x')

最終状態に重複がないため競合しない。

予約は参照カウントで管理し、値が消えたら解放する。
`RowDml.applyIndexChange`は旧値を解放してから新値を予約する。

### 5.5 DROP成功時に後始末ジャーナル全体を消すと別の未完了DROPの対象まで失う

DROPの成功時に後始末ジャーナル（`.drop-cleanup`）全体を消すと、別の未完了DROPの対象まで失う。

後始末ジャーナルはspace単位で解除する。

### 5.6 CREATE INDEXのbackfill前にジャーナルへ書かないと索引エントリが孤児になる

CREATE INDEXのbackfillで書いたエントリは、カタログ保存前に落ちると孤児になる。

backfillの前に索引keyspaceをジャーナルへ書き、カタログ保存後に取り消す。
ジャーナルがあればopen時に「カタログに無いkeyspace」として回収される。
起動時はカタログに現れたspace（保存に成功したCREATE INDEX）を掃除せず外す。

### 5.7 `NOT NULL`列の`DEFAULT`がNULLだと行を埋めた時点で`NOT NULL`違反になる

`NOT NULL`列の`DEFAULT`がNULLになると、行を埋めた時点で`NOT NULL`違反を作る。
ALTERの行の書き換えは`Transaction.put`を直接使うので、DMLの`TableSchema.validateRow`は通らない。

`CREATE TABLE`と`ALTER ... ADD COLUMN`の両方を`validateColumnDefault`で検査し、評価結果がNULLなら拒否する。

### 5.8 `DEFAULT`を`Expr.toDisplayString`で保存すると式の意味が変わる

`DEFAULT`の保存に`Expr.toDisplayString`を使うと、`DEFAULT 1.0 / 2`が`(1 / 2)`になり、再オープン後に整数除算の0へ変わる。
サブクエリは`(subquery)`と表示されて復元できない。

REALは小数点付きで保存する。
サブクエリはDEFAULTでは拒否する。

### 5.9 ALTERのADD / DROP COLUMNが上限を超えて途中で落ちる

ALTERのADD / DROP COLUMNは全行を1 transactionに溜めるため、256MiBを超えると途中で落ちる。

`ANALYZE`の`RowCount * RowBytes`が上限以上なら走査を始めずに`CapacityError`を返す。

### 5.10 `ALTER TABLE RENAME TO`で行を移すと大量行で上限に当たる

`ALTER TABLE RENAME TO`で行を移すと大量行で上限に当たる。

カタログの`StorageName`に旧物理名を固定し、論理名だけを変える。

### 5.11 旧名を再作成すると派生物理名が再利用されkeyspaceが共有される

旧名を再作成すると派生物理名`t:<旧名>`が再び使われるため、同じ物理keyspaceを2つのテーブルが共有し、行が混ざる。

CREATE側で使われていない名前を割り当てる（`#2`以降）。

### 5.12 テーブル改名で暗黙UNIQUE索引名が衝突し新しい索引を上書きする

暗黙UNIQUE索引の名前はテーブル名を含むため、テーブル改名で索引名を改名しないと、旧名の再作成時に暗黙索引名が衝突し、新しいテーブルの索引が既存索引を上書きする。

テーブル改名で索引名も改名する。

### 5.13 大文字小文字だけの改名で旧キーが消えず新キーが書かれない

大文字小文字だけの改名もカタログのキーが変わるため、保存差分が名前の完全一致も見ないと、旧キーを消したまま新キーを書かない。

保存差分は名前の完全一致も見る。

### 5.14 DDLの採番でmanagerを高水位へ合わせないとSeqNoを再利用する

カタログ保存と失敗したDDLの後始末はTransactionを介さずengineの`NextSeqNo`から採番するため、書き込み前に`TransactionManager.synchronize`でmanagerを高水位へ合わせないと、過去のSeqNoを再利用し、同じキーに同じSeqNoの版ができる。

書き込み前に`TransactionManager.synchronize`でmanagerを高水位へ合わせる。

### 5.15 失敗DDLのチャンクflush後にmanagerを同期しないとsnapshot再取得が前進しない

失敗したDDLのチャンクflushはディスクに書かれるが、ホストのManagerはtransactionの状態を保存されない。
このとき高水位を`TransactionManager.synchronize`しないと、読み取りsnapshotの再取得が「捕捉より後のcommit」を検出し続けて前進できず、次のcommitがflush済みの索引エントリやtombstoneを下回るSeqNoを振って古いエントリが勝つ。

エラー時に`HostRuntime.runUnderWriteGate`が高水位だけ`TransactionManager.synchronize`して公開する。

### 5.16 finalizerが`WriteGate`を待つと他のオブジェクトの回収が遅れる

finalizerは任意のスレッドで走り、`WriteGate`を待つと他のオブジェクトの回収を遅らせる。

`RegistrationLease`のfinalizerは`TxnId`を`ConcurrentQueue`へ積むだけとし、`HostRuntime.serialized`が`WriteGate`内で回収する（finalizerから公開状態やmanagerを直接変更しない）。

### 5.17 二重通知やcommit済みのTxnIdを回収すると壊れる

同じTxnIdの二重通知やcommit済みのTxnIdを回収すると、状態が壊れる。

回収は冪等な`abortId`にする。

### 5.18 失敗したCOMMITのtransactionを残すと次の`Begin`がtransaction中と誤認する

write-write競合や書き込みバッファの上限超過は再COMMITしても成功しない。
失敗したtransactionを開いたまま残すと、その接続は次の`Begin`でtransaction中と誤認する。

`ConflictError`または`CapacityError`のときは`Engine.executeRollback`でabortし、`CommitOutcome.RolledBack`を返す。
競合以外のI/O失敗ではtransactionを残す。

### 5.19 fsync失敗で適用済みを捨ててErrorだけ返すと接続ローカルがhostと分断する

fsyncが失敗してもcommitは適用済みなので、適用済みを捨ててErrorだけ返すと、接続ローカルが「transaction中」のままhostと分断する。

`Session`は接続ローカルをtransaction外へ進めてからエラーを返す。

## 6. 索引・結合・SQL意味論

### 6.1 索引選択でスキーマを同期させないと索引が見つからず失敗または空結果になる

索引選択で`TableSchema`と`IndexSchema`を同期させずCatalogへ載せないと、実行時に索引を見つけられず、失敗または空結果になる。

`TableSchema`と`IndexSchema`を同期させる。

### 6.2 CREATE INDEXのbackfill失敗で残骸が残ると再実行できない

CREATE INDEXのbackfillが失敗したときカタログへ載せると、再実行時に残骸が残ってやり直せない。

失敗時はカタログへ載せず、再実行時に残骸を消してやり直せるようにする。

### 6.3 DELETEで索引を更新しないと削除済み行が復活する

DELETEで主キーと全索引へtombstoneを書かないと、削除済み行が索引から復活する。

DELETEは主キーと全索引へtombstoneを書く。

### 6.4 `IN`でNULL比較をFALSEへ落とすと結果が誤る

`IN`で一致せずNULL比較があるときにFALSEへ落とすと、NULLを含む集合との比較が誤った。

TRUE / UNKNOWN / FALSEを区別し、エラーや不足をfalseへ変換しない。

### 6.5 LIKEのバックトラックで進行不能な遷移を作ると無限ループになる

LIKEのバックトラックでstar位置とtext位置が両方進まない遷移を作ると、進行不能になった。

進行不能なら失敗を返す。

### 6.6 定数LIKEパターンを毎行再コンパイルすると割当が増える

定数LIKEパターンを毎行再コンパイルすると割当が増えた。

演算子ごとにキャッシュする。

### 6.7 `compareValuesForSortV`の`TypeError`組を0として比較すると不正な順序で並ぶ

`compareValuesForSortV`が`TypeError`になる組合せ（INTEGERと±Infinityなど）を0として比較すると、ORDER BYが不正な順序で並んだ。

型クラスが異なる組合せを検出する。

### 6.8 比較可能性の判定を経路ごとに別実装すると結果が食い違う

比較可能性の判定を経路ごとに別実装すると結果が食い違った。

有限REAL、非有限REAL、DECIMAL、DATE、TIMESTAMPなどを分ける共通判定をORDER BY、値集合、マージ結合で使う。

### 6.9 マージ結合で左右を独立に並べ替えるとキー対応が反転する

左右を列名で独立に並べ替えると、`ON a.id = b.k AND a.k = b.id`のようなクロス名等値が反転する。

並べ替えた左の順に右の列が連言位置で対応するか検証し、対応しない場合はハッシュ結合へフォールバックする。

### 6.10 `startsWithPrefix`だけで等値判定すると別の値を拾う

TEXTとBLOBは埋め込みの`0x00`をエスケープするため短い値の符号化は続きのある値のbyte prefixになる。
`startsWithPrefix`だけで等値判定すると別の値を拾う。

等値prefixは`[prefix, prefix ++ 0xFF)`の範囲へ切る。
索引キーの後ろに主キーが続くため、主キーの型タグはすべて0xFF未満とし、この規則をBLOBの等値、UNIQUE、外部キーの子行検索で共通利用する。

## 7. メモリ・退避・列読み込み

### 7.1 配列の所有権を移さないと呼び出し側の変更が内部状態へ伝播する

キー、行、BLOBを複製せずにmemtable、transaction、内部バッファへ渡すと、呼び出し側の配列変更が内部状態へ伝播する。

memtable、transaction、内部バッファへ渡す値は複製する。
`StatementResult.Rows`と`RowReader`は内部配列とは別の配列とBLOBを返し、`Row.copyRow`で行とBLOBを複製する。

### 7.2 復号しなかった列をSQLのNULLとして扱うと誤答になる

列マスクで復号しなかった列をSQLのNULLとして扱うと、比較や符号化で誤答になった。

`SqlValue.Unloaded`で表し、比較・ソート・DISTINCT・符号化・型問い合わせへ渡さない。
最終結果境界でロード済み行へ変換する。

### 7.3 全列を復号すると割当が増える

全列を復号すると定数SELECTや`COUNT(*)`の割当が増えた。

必要な列だけを復号する。

### 7.4 conjunctをpreFilterへ移してWHEREから落とすと誤答になる

conjunctをpreFilterへ移したときに元のWHEREへ残さず落とすと誤答になる。

conjunctをpreFilterへ移しても元のWHEREへ残して再評価する。

### 7.5 範囲走査の上限を守らず再読み込みするとI/Oと割当が増える

範囲走査の上限を守らず、返した行を再読み込みして主キーを再符号化すると、I/Oと割当が増えた。

`opOfScan`で打ち切る。

### 7.6 DISTINCTのfinalizeが最後のスピル以降の`Seen`を書き出さないと値が欠ける

finalizeが`SeenRuns`だけで、最後のスピル以降に`Seen`へ溜まった値をrunへ書き出さないと、その値が結果に含まれない。

finalizeは`SeenRuns`と`Seen`の値をrunへ書き出してから集計する。

### 7.7 退避したDISTINCT集約で正規化キーだけをrunへ書くと型・スケールが失われる

退避したDISTINCT集約で正規化キーだけをrunへ書くと、元の値の型・スケールが失われて結果が変わる。

Mapは`正規化キー → 最初に現れた元の値`で持ち、runには元の値を書く。
重複判定は正規化キーで行う。

### 7.8 finalizeで全runを同時にopenするとファイルハンドルを食う

finalizeで全runを同時にopenするとファイルハンドルを食った。

1本ずつ読む。

### 7.9 Bloomを符号化バイトだけで判定すると型違いの等値を取りこぼす

符号化バイトだけをBloomのキーにすると、型やDECIMALスケールが異なる等値を取りこぼす。

SQL等値の全表現をキーにする。

### 7.10 書き出し失敗のResultを握り潰すと成功として扱われる

`SpillRun.closeSinkResult`や`PartitionWriter.Close`のResultを握り潰すと、書き出し失敗が成功として扱われた。

成功経路ではResultを確認する。
後始末専用の`Sink.Dispose`だけ失敗を握り潰してよい。

### 7.11 最終flushの失敗をEOFとして扱うと書き込みエラーが正常終端になる

最終flushの失敗をEOFとして扱うと、書き込みエラーが正常終端に化けた。

`IoError`へする。

### 7.12 `SpillRun.readRow`が行長を検査せずに確保すると範囲外アクセスになる

`SpillRun.readRow`が行長を確保前に検査しないと、壊れたrunで巨大な確保や範囲外アクセスが起きた。
列マスク復号の読み飛ばしと固定長値の読み取りも同様に境界を検査する。

`Int32.MaxValue`超、seekableならファイル残量超は確保せず`CorruptionError`にする。

### 7.13 上限判定で開いたrunを容量超過時に捨てると後で読む経路がハンドルを失う

上限判定で開いたrunを容量超過時に捨てると、後で読む経路がハンドルを失った。

`SpillSpool.loadSpoolLimited`で同期読みし、超過しても`closeSource`する。

### 7.14 `SpillSpool.spool`を`reopen`で読む経路で元の登録を残すとrunが二重に追跡される

`SpillSpool.spool`を`reopen`で読む経路で元の登録を残すと、runが二重に追跡された。

`forgetSpool`で外す。

### 7.15 空のパーティションのrunを作ると小さい再分割でファイル生成が支配的になる

`PartitionWriter`が16本すべての書き込み口を開くと、書き込みのないパーティションにも空のrunファイルを作る。
小さい作業メモリでは小さなパーティションの再分割が深さ・回数上限まで連鎖し、ファイル生成と削除が固定費の支配要因になる。

- `PartitionWriter`は最初の書き込みでrunを開き、空のパーティションのファイルを作らない。
- 読み側（`SpillGroup.foldEntries`、`SpillPartition.foldRunKeep`）は存在しないrunを空として扱う。
- 右パーティションが`SpillPartition.Partitions`（16）行以下なら再分割せずマージ結合へフォールバックする
  （`OpsJoinHashSpill.worthSplitting`。16分割で子がほぼ1行になるため、子runの生成・削除のほうが高くつく）。

回帰: `SpillPartition.openPartitions: 書き込みのないパーティションのrunファイルを作らない` /
`SpillGroup.groupPartitions: 書き込みのないパーティションのpathは空として扱う` /
`結合: 再分割は右パーティションが16行を超えるときだけ行う`。

## 8. 並行実行・接続・通信

### 8.1 SessionごとにRowStoreを開くと二重オープンやcommitの非可視が起きる

SessionごとにRowStoreを開くと、二重オープンやcommitの非可視が起きる。

RowStoreを開くのはhostだけにする。

### 8.2 二重オープンを防がないと破損する

同一DBを二重にオープンできると破損する。

プロセス間は`.rykdb.format`を`FileShare.None`でロックし、同一プロセスは正規化rootの台帳で二重オープンを拒否する。

### 8.3 オープン途中の失敗でロックと台帳の登録が残ると再オープンできない

オープン途中に失敗したままロックと台帳の登録を解放しないと、再オープンできない。

失敗時もロックと台帳の登録を解放する。

### 8.4 Session.Closeで実行中のreaderを待たずに閉じると走査が壊れる

Session.Closeでclosed状態を先に確定せず、実行中のreaderが0になるのを待たずにrollbackとcloseを行うと走査が壊れる。

closed状態を先に確定し、実行中のreaderが0になるまで待ってからrollbackとcloseを行う。
読取り側のtransactionはローカルtransactionへ書き戻さない。

### 8.5 接続ごとの`SessionRuntime.Readers`だけでは他接続の読み取りを守れない

接続ごとの`SessionRuntime.Readers`だけでは他接続の読み取りを守れず、`DatabaseHost.Close` / `SessionPool.Close`で走査中のSSTableが消え得る。

`DatabaseHost`も読み取りleaseを数え、全接続の読み取りが終わるまで待ってからストアを閉じる。

### 8.6 捕捉→Version pin→登録の順にすると捕捉より古い版が落ちる

捕捉→Version pin→登録の順にすると、pinと登録の間にcompactionが入り、登録時点では捕捉SeqNoより古い版が既に落ちている。

登録を捕捉と同時に`StateGate`内で確定し、その後にVersion pinを取る。

回帰: `DatabaseHost: 読み取りsnapshotはVersion pinより前にGC境界へ登録される`。

### 8.7 retry判定をengineの`PublishedState`だけで行うとホストのcommitを見落とす

retry判定を`store.Engine.PublishedState.LastCommitSeqNo`だけで行うと、engineのPublishedStateはホストの公開やrebaseで古いままになり得て、ホストのcommitを見落とす。

`host.Current`があればそちらを使う（同期engineのみengineのPublishedStateを使う）。

### 8.8 `ActiveSnapshot`だけで捕捉後のcommitを判定すると取り直さない

`PublishedState.ActiveSnapshot`だけを見て「捕捉後のcommit」を判定すると、`ActiveSnapshot`は新しい登録で下がるため、境界C+2のcompactionがCの版を落とした後、C+1の登録で境界がC+1に下がると、`C+1 > C+1`が偽になって取り直さない。
古いsnapshotで行が消える（実測: 一時テストで0行）。

公開済みcommitの単調増加値`LastCommitSeqNo`で判定する。
`ActiveSnapshot`の比較は防御として残す。

回帰: `DatabaseHost: 読み取りsnapshotはGC境界が下がっても捕捉後のcommitを取り直す`。

### 8.9 `WorkerState`のbusyとpendingを別セルで読むとIdle判定が早くtrueになる

`WorkerState`のbusyとpendingを別セルで読むと、Idle判定が完了前にtrueになる。

workerの起動状態とIdle、Busy、Pendingは1セルで管理する。

### 8.10 shutdownでpermit待ちのsignalを発行しないとworkerが停止しない

shutdownでpermit待ちのsignalを発行しないと、workerが停止しなかった。

permitに関係なくsignalを発行する。

### 8.11 fsync失敗を待機者だけに返すと以後のcommitに失敗が伝わらない

fsync失敗を待機者だけに返すと、以後のcommitに同じ失敗状態が伝わらない。

失敗位置とエラーを共有し、以後のcommitも同じfsyncエラーを返す。

### 8.12 `WalState`を登録せずにgate外で`Await`すると登録漏れになる

`WalState`を`CommitDurability.Register`せずに待つと登録漏れになる。

`WalState`を`CommitDurability.Register`した後にgate外で`Await`する。

### 8.13 `Wal.sync root`を直接呼ぶとエンジン差し替え後もディスクWALを同期する

`Wal.sync root`を直接呼ぶと、エンジンを差し替えてもディスクWALを同期してしまう。

`DatabaseHost`の既定durabilityは`IStorageEngine.SyncWal`から作る。

### 8.14 Catalog保存をhost経由で行うと同じWAL位置を2回fsyncする

DDLのCatalog保存をhost経由で行うと同じWAL位置を2回fsyncする。

DDLのCatalog保存、backfill、DROP後始末はdeferred書き込みにする。

### 8.15 commitごとに別々の`writeBatch`でWALへ書くとバッチ結合の利点が消える

commitごとに別々の`writeBatch`でWALへ書くと、待機したCOMMITを1回の物理バッチにまとめられない。

待機したCOMMITの物理バッチを結合し、1回のWALバッチ（Begin / Batch / Commit）と1回のpublishにする。

### 8.16 全requestを最初のManagerで検証してからまとめて採番すると後続の競合が崩れる

全requestを最初のManagerで検証してからまとめて採番すると、前のrequestのコミット結果が後続へ反映されず、同じキーを触る後続requestの競合やUNIQUE予約が崩れる。

前のrequestのコミット結果を反映したManagerで順に`prepareCommitToStore`する。

### 8.17 WAL書き込みの任意のエラーで成功予定requestをすべてrollbackすると接続と分断する

WAL書き込みの任意のエラーで成功予定requestをすべてrollbackすると、各接続の状態と分断する。

容量エラーは消費したrequestをすべてrollbackするが、それ以外のWALエラーは成功予定requestをactiveのまま返す（呼び出し側が再COMMITできる）。

### 8.18 leader選出でqueueが空と判断して`CommitLeader`を0に戻すだけにすると要求を失う

leader選出でqueueが空と判断して`CommitLeader`を0に戻すだけにすると、直前に積まれた要求を失う。

戻した後に再確認し、`CompareExchange`でleaderを再取得する。

### 8.19 診断カウンタを失敗や空batchでもcommit成功として数えると値がずれる

診断カウンタを失敗や空batchでもcommit成功として数えると、値がずれる。

`CommitBatches` / `MaxCommitBatchSize`は物理バッチを書いた成功分だけで更新する。

### 8.20 fsync失敗状態を`Recover`で解除できないと書き込みを再開できない

fsync失敗状態を解除できないと、以後の書き込みを再開できない。

`CommitDurability.Recover`（公開は`Session.RecoverDurability`）で失敗位置をfsyncし直して解除する。失敗位置が不明ならエラーにする。

回帰: `DatabaseHost: fsync失敗後でもRecoverDurabilityで書き込みを再開できる` /
`CommitDurability: Recoverは最後に失敗した位置を同期し直す`。

### 8.21 競合履歴がactive snapshotの古い間伸び続ける

`LastCommitted`と`RangeHistory`はactive snapshotが古い間は伸び続け、長い書き込みtransactionが居ると、その間の全commitのキーが残り、履歴が伸び続けた。

`MaxLastCommittedKeys`を超えたcommitは今回のキーだけを残し、`ConflictFloor`を進める。
floorより古いsnapshotの書き込みは`ConflictError`になる（読み取り専用は対象外）。

### 8.22 自動ANALYZEが接続ローカルを書き戻すと走査中のBEGINを上書きする

ANALYZE開始時に`currentLocal()`で捕捉した状態を終了後に`setLocalTxn`で書き戻すと、走査中に同じ接続で`BEGIN`したときに`Active = None`で上書きされ、transactionが静かに失われる。
`COMMIT`後に書き戻すとmanagerから消えたtransactionが復活し、`Close`後なら`LocalSession.Closed`を`Open`へ戻してしまう。

transaction外の`TxnState`は常に`None`（`StatsDeltas`は空）なので、自動ANALYZEは接続ローカルを書かず、統計はホストの確定状態にだけ載せる。

回帰: `Session: 自動ANALYZEは走査中のBEGINを上書きしない`
（テーブルkeyspaceの走査だけをゲートで止め、走査中の`Begin()`が終了後も`InTransaction`のままであることを検査する。修正を外すと落ちることを実測済み）。

### 8.23 放棄transactionの回収を書き込みだけで行うと読み取りで`Active`が残る

放棄transactionの回収を書き込み（`HostRuntime.serialized`）だけで行うと、書き込みが無い場合に`Active`が残り、GC境界が古いままになる。

読み取りのsnapshot取得（`HostSnapshot.enterRead`）でも回収する。

回帰: `DatabaseHost: 放棄されたtransactionは読み取りでもmanagerから回収される`。

### 8.24 `TxnId`が`UInt64.MaxValue`で回ると`Active`のキーが衝突する

`TxnId`は`UInt64.MaxValue`で回るため、上限で`Active`のキーが衝突する。

本番経路は`beginTxnChecked` / `beginReadOnlyChecked`を使い、上限なら`CapacityError`にする。

回帰: `TransactionManager.beginTxnChecked: TxnIdが上限ならCapacityError`。

### 8.25 サーバ停止時にキャンセルしないと`host.Close`のdrainが走査の終了まで待つ

停止時に接続が共有するキャンセルトークンをキャンセルせずに`SessionPool.Close`すると、`host.Close`の読み取りdrainが走査の終了まで待ち続ける。

停止時はまず接続が共有するキャンセルトークンをキャンセルし、長い走査を`Cancelled`で終わらせて読み取りleaseを解放してから`SessionPool.Close`する。

### 8.26 範囲走査をkeyspace全体の`ReadScope`で記録するとSERIALIZABLEの精度が落ちる

範囲走査をkeyspace全体の`ReadScope`で記録すると、無関係な並行書き込みと競合してSERIALIZABLEの精度が落ちる。

表・索引のprefixは`equalityPrefixUpper`を排他上限、範囲は下限包含・上限条件を保存し、降順走査は`descBoundsOf`で下限・上限を反転する。

### 8.27 外部キー親DELETEのlookup経路でもkeyspace全体を記録すると精度が落ちる

外部キー親DELETEで子をlookupできる経路でもkeyspace全体の読み取りを記録すると、SERIALIZABLEの精度が落ちる。

`canLookup`経路はNULLを除いた親行ごとの索引prefix範囲（または主キー点）を記録し、全走査経路と`CASCADE` / `SET NULL`は子テーブルまたは索引全体の範囲にする。

### 8.28 `LastCommitted`の文字列キーで範囲判定すると誤判定する

`LastCommitted`のキーは`keyspace + ":" + base64(key)`の文字列で、単純な文字列比較はエンコード済みキーのバイト順を保たないため、範囲の競合を誤判定する。

範囲の競合は`RangeHistory`（`KeyHistory`の永続Treap、キーは生バイト列）を`Bytes.compare`で境界付き走査する（`TransactionManager.findRangeConflicts` / `KeyHistory.rangeScan`）。`LastCommitted`の文字列から範囲判定する経路に戻さない。

回帰: `TransactionManager.commit: 範囲競合検査は対象keyspaceのキーだけを走査する` / `TransactionManager.commit: 範囲境界内のキーだけを走査する`。

### 8.29 範囲の競合を`ConflictFloor`の検査前に確定成功とすると古いsnapshotが`ConflictError`にならない

範囲の競合を`ConflictFloor`の検査前に確定成功とすると、履歴を捨てた古いsnapshotが`ConflictError`にならない。

`ConflictFloor`の検査後に`ConflictError`にする（INV-81）。

## 9. F#とビルド

### 9.1 型と同じ名前のモジュールを別ファイルへ置くとFS0250になる

型と同じ名前のモジュールを別ファイルへ置くと、FS0250（モジュールと型が同一アセンブリの別の部分で同名）になる。
`Ast.fs`の`Expr`型と`Expr.fs`の`Expr`モジュールがこの例である。

`[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]`を付ける。

### 9.2 namespace直下へ値を置くとFS0201でビルドできない

namespace直下へ値を置くとFS0201でビルドできなかった。

moduleへ入れる。

### 9.3 moduleスコープへDUを`let`束縛すると型として扱われない

moduleスコープへDUを`let`束縛すると型として扱えなかった。

`type`宣言を使う。

### 9.4 `let private rec`はFS0010になる

`let private rec`はFS0010になる。

`let rec private`を書く。

### 9.5 `f(x = y, msg)`は名前付き引数になる

`f(x = y, msg)`は比較式ではなく名前付き引数になる。

比較式は二重括弧で囲む。

### 9.6 `private`でも別ファイルから参照できる場合がある

`private`でも同じアセンブリの別ファイルから参照できる場合がある。

隠すべきunion caseやレコードフィールドは`.fsi`へ移す。

### 9.7 `result { ... return! f ... }`の再帰は`[<TailCall>]`を付けても`tail.`が生成されない

`result { ... return! f ... }`の再帰は`[<TailCall>]`を付けてもFS3569にならないが、計算式のクロージャ内で`ReturnFromFinal`を呼んだ後の`call`になり、`tail.`は生成されない（TailAuditは非末尾として検出する）。

`Delay`を持つ計算式（`result { }`）の中で再帰する関数は、`match`で書き直して自己再帰を`Result`を消費しない末尾位置に置く（`CatalogSchemaCodec.readTypeArgsLoop` / `readTableSuffixesLoop`）。

### 9.8 CPSの継続を別の関数へ渡すとportable tailcallでスタックフレームが残る

CPSの継続`k`を別の関数へ渡し、その関数の内側で`k`を呼ぶと、共有ジェネリックでは引数個数の違う`tail.`がportable tailcallヘルパー経由になり、1段ごとにスタックフレームが残る。
深いサブクエリの実行がWindowsの1MiBスタックで落ちた原因はこれで、インラインの継続を`k`引数付きのヘルパーへ切り出すと同じ退行になる。

値だけを返すヘルパーにして呼び出し側の継続から`k`を末尾呼び出しする（`PlanCorrelated.runScalarSubqueryFirstRow` / `runExistsSubqueryFirstRow`。`Plan.scalarSubqueryResult` / `inSubqueryResult` / `buildPlanFromResolved`は値だけを返す）。

回帰: `SqlReference: 深いサブクエリの入れ子も実行できる`
（Windowsと同じ1MiBスタックの専用スレッドで実行する）。

### 9.9 `dotnet build`と`dotnet test`を並行実行すると競合する

`dotnet build`と`dotnet test`を並行実行すると、MSBuildのincremental stateとファイルロックが競合する。

並行実行しない。

### 9.10 SDK更新後にTailAuditをリビルドしないと古いアセンブリで監査が走る

SDK更新後にTailAuditをリビルドしないと、古いアセンブリで監査が走った。

リビルドする（手順は[`development.md`](development.md)のtail call監査を参照）。

### 9.11 古いFSharp.Coreキャッシュが残ると復元内容とlockファイルが一致しない

古いFSharp.Coreキャッシュが残ると、復元内容とlockファイルが一致しなかった。

復元する（手順は[`development.md`](development.md)の復元を参照）。

### 9.12 `|>`は`>>=`より優先順位が低いためパイプの右側で合成すると別の結合になる

`|>`は`>>=`より優先順位が低いため、パイプの右側へ関数を合成すると別の結合になる。

```fsharp
// 非推奨
exprs |> List.map (substitute f) |> all >>= fun slotExprs -> ...

// 推奨
let substituted = all (List.map (substitute f) exprs)

match substituted with
| Error error -> err error
| Ok slotExprs -> ...
```

### 9.13 レコードフィールド名がメンバー解決を横取りする

レコードフィールド名はメンバー解決を横取りする。
`Membership.Contains`というフィールドがある状態で`Set<int>`へ`xs.Contains`を使うと、F#が`xs`を`Membership`へ推論する。

集合と辞書ではモジュール関数、例えば`Set.contains p xs`を使う。

## 10. テストとデバッグ

### 10.1 `withDir`だけではテストディレクトリは作られない

テストディレクトリは`withDir`だけでは作られない。

`Directory.CreateDirectory`で明示的に作り、`try/finally`で削除する。

### 10.2 SIGABRTやexit code 139はスタックを疑う

テストプロセスがSIGABRTや**exit code 139**（SIGSEGV）で落ちる場合は、件数ではなくスタックを疑う。
Windows CIでは **exit code -1073741819**（`0xC0000005`）として現れることもある。
Windowsのワーカースレッドは既定1MiBスタックなので、Linuxの8MiBでは通る退行がWindows CIだけで落ちることがある。

`Op.compute (fun () -> ... Op.next (loop ...) ...)`の形の自己再帰は、`Op.next`が`Compute`の本体を末尾呼び出しするときにスタックを積まない。
`Op.drive`がフレームの有無にかかわらず`applyFrames frames (f ())`の形で本体を呼ぶと、フレームが空でも`drive`のフレームが1段残り、1行ごとに積まれて落ちる。
フレームが空なら`f ()` / `step ...`を直接末尾呼び出しする（回帰: `OpTests` の `末尾再帰: Op.compute内のOp.next再帰を深く回してもスタックを食わない`）。

末尾再帰、`>>=`、CPS、deep ASTの経路を確認する。
1MiBの専用スレッドで回すテスト（`Op.pullとOp.cancellableを深く入れ子にしてもスタックを食わない` / `Op.compute内のOp.next再帰を深く回してもスタックを食わない` / `深いサブクエリの入れ子も実行できる`）で検出する。
詳細ログは`dotnet test --logger "console;verbosity=detailed"`で見る。

### 10.3 SSTable走査を閉じないとWindowsではファイルを削除できない

SSTable走査を終端、エラー、Disposeで閉じないと、Windowsでは開いたファイルを削除できない（Linuxでは再現しにくい）。

終端、エラー、Disposeで閉じ、Linuxでもclose漏れを再現できるテストを用意する。

### 10.4 Fantomas後に再ビルドしないとFS0020が現れる

Fantomasで整形した後に再ビルドしないと、改行や括弧の変化でF#コンパイラのFS0020が現れることがある。

整形後は必ず再ビルドする。

### 10.5 耐久性workerのクラッシュ注入は`Environment.Exit`か`Process.Kill`で行う

`protect`は例外を`DbError`に変換するため、`IStorageSync`や`RecoveryHook`のコールバックで例外を投げてもプロセスクラッシュにならずエラー処理に落ちる。
クラッシュを注入するworkerは`Environment.Exit`（再クラッシュ）か、親からの`Process.Kill(true)`（SIGKILL / TerminateProcess）を使う。

また`ModelSync`のディレクトリスナップショットは、DBが開いている間`.rykdb.format`を`FileShare.None`でロックしているため読めないファイルを飛ばす。
`.rykdb.format`は固定のバージョンマーカーなので、耐久画像からの再オープン時に再作成される。
