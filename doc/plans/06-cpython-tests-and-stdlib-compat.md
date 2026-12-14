# 06 CPython テスト拡張と標準ライブラリ互換（P139-P130）

[plans.md](../../plans.md) に戻る

## 現在のスコープ（P139: CPython テスト第3弾と CI 安定化）
- [x] P139 開始: allowlist 50 件と失敗集計の安定化方針を固定する
- [x] P139-1: allowlist を 50 件以上へ拡大する（52 件）
- [x] P139-2: 失敗カテゴリ別の集計を出す
- [x] P139-3: 不安定テストの除外ルールを明文化する
- [x] P139-4: 品質ゲートを通す

## 現在のスコープ（P140: 標準ライブラリ import 解決の統一）
- [x] P140-1: `isBuiltinImportModule` に `sys` / `time` / `random` を追加する
- [x] P140-2: from-import の標準モジュール判定を `isStdlibFromImportModule` へ統一する
- [x] P140-3: `sys` のマーカー属性を拡張し、探索パス経由でも利用可能にする
- [x] P140-4: `runSourceVmWithSearchPaths` 経由の import / from-import を回帰テストで固定する

## 現在のスコープ（P141: test.support / 標準 shim の拡張）
- [x] P141-1: `cpython_only` と `ALWAYS_EQ` を test.support に追加する
- [x] P141-2: `gc` / `array` / `itertools` / `builtins` の最小 shim を追加する
- [x] P141-3: shim 解決順と未対応メンバーのエラーをテストで固定する

## 現在のスコープ（P142: 字句・リテラル互換）
- [x] P142-1: raw string（`r"..."` / `r'...'`）を字句解析する
- [x] P142-2: 暗黙の文字列リテラル連結（`"a" "b"`）を解析する
- [x] P142-3: `;` による単純文の並置を解析する
- [x] P142-4: バックスラッシュによる行継続を解析する
- [x] P142-5: bytes リテラル `b"..."` を字句解析する（値型は P145）
- [x] P142-6: 括弧内の暗黙の行継続（複数行のリスト・辞書・呼び出し）を解析する

## 現在のスコープ（P143: 式・文のコア互換）
- [x] P143-1: 条件式 `a if cond else b` を実装する
- [x] P143-2: `for` / `while` の `else` 節を実装する
- [x] P143-3: starred display（`[*xs]` / `(*xs,)` / `{**d}`）を実装する
- [x] P143-4: `raise ... from ...` を実装する
- [x] P143-5: クラス本体の変数注釈とクラス属性参照を実装する
- [x] P143-6: `super()` の最小対応を実装する
- 備考: 条件式は `else` が続く場合のみ条件式として扱い、リスト内包表記の `if` 節と区別する。`super()` は 0 引数と `(class, object)` 形式に対応し、メソッド実行時の所属クラスとレシーバをローカルに束縛して解決する。

## 現在のスコープ（P144: set / frozenset）
- [x] P144-1: `SetValue` と集合リテラル・`set()` / `frozenset()` を追加する
- [x] P144-2: `len` / `in` / 反復 / repr / 等価比較を実装する
- [x] P144-3: `add` / `remove` / `discard` / `pop` / `clear` / `update` を実装する
- [x] P144-4: `union` / `intersection` / `difference` と集合演算子を実装する
- [x] P144-5: 集合内包表記を実装する
- 備考: 集合リテラルは `set([...])` へ脱糖する。集合メソッドは第一引数が集合のときだけ集合組み込みとして処理し、dict の `update` など既存メソッドを優先的に解決できるようにした。

## 現在のスコープ（P145: bytes / bytearray 最小）
- [x] P145-1: `BytesValue` と `bytes()` / `bytearray()` を追加する
- [x] P145-2: `len` / index / slice / concat / repeat / 反復を実装する
- [x] P145-3: `decode` / `encode` を実装する
- [x] P145-4: repr と `print` を実装する
- 備考: bytes リテラルは `bytes(<text>, "latin-1")` へ脱糖する。UTF-8 / latin-1 / ascii の encode・decode に対応し、非 ASCII の UTF-8 往復も扱う。

## 現在のスコープ（P146: allowlist 拡張と CI 安定化）
- [ ] P146-1: allowlist を 52 件から 100 件以上へ拡大する
- [ ] P146-2: 決定的なケースのみを採用し、除外ルールを維持する
- [ ] P146-3: `cabal run quality-gate` と `cabal run -v0 run-cpython-test` を 0 failed で固定する
- 進捗: allowlist は 52 件から 85 件へ拡張。反復 iteration limit（2000 回）を撤去し、16/8/2 進リテラル（`ScanRadixInteger`）に対応して `test_int_literal` 6 件を追加した。ドライバのメソッド抽出は前方一致から「メソ名直後の文字が `(`」の厳密一致に修正済み。`raise <exc> from <cause>` を実装し、cause が例外クラスの場合は CPython の `do_raise` に合わせて引数なしインスタンス化する `InstantiateTopIfClass` 命令を追加した。`IndexError` / `KeyError` / `ZeroDivisionError` / `SyntaxError` のコンストラクタとプレフィックスに対応した。
- 進捗（stdlib パースギャップ第1弾）: タプル return `return a, b`・タプル代入値 `x = a, b`・多段ドット代入ターゲット `a.b.c = value`・bare `*` 关键字専用マーカーと `*args` 後の关键字専用引数・リストターゲット分割代入 `[a, b] = value`・隣接 f-string の暗黙連結をパース/VM 対応した。关键字専用引数は `*args` 以降の引数を位置引数として束縛しないよう `BindCallArguments` を修正した。
- 進捗（stdlib パースギャップ第2弾）: チェーン代入 `a = b = value` を新 `AssignChainStmt` ノードでパース/VM 対応した。値は1回だけ評価し、各ターゲットへ順に代入する（`DupTop` で値を複製）。クラス本体・関数内ローカル・モジュール export 収集にも対応。ついでに再コンパイルで表面化した既存の未使用 import 警告2件を除去した。
- 進捗（stdlib パースギャップ第3弾）: 汎用属性アクセス `A().x` / `f().a.b` を新 `GetAttrExpr` ノードでパース/VM 対応した。`LoadAttr` 命令を追加し、`loadAttrPath` を `LoadAttrPath.hs` へ切り出してインスタンス/クラス/モジュールの属性・バインドメソッドを解決する。`ExecuteOneInstruction.hs` が 200 行上限に達したため `ExecuteLoadAttr` / `ExecuteStoreName` を別モジュールへ分離した。allowlist は 87 件・0 failed を維持。
- 進捗（任意精度整数の正確化と巨大シフト）: `-` / `*` / `//` / 順序比較が `IntValue` を Double 経由で丸めて 2^53 超で精度を失っていた問題を修正した。VM 経路（`EvalBinaryOp` / `EvalOrderComparison`）と tree-walking 経路（`EvalExprBinary`）の両方で、両オペランドが `IntValue` のとき `Integer` 直接演算に切り替える。比較ヘルパーは `EvalExprBinaryComparison` / `EvalExprBinaryComparisonConfig` へ分離（200 行制約対応）。巨大シフト数は `ShiftBigIntLeft` / `ShiftBigIntRight` で CPython 语义に対応: `0 << 巨大` → 0、`x >> 巨大` → 0（負なら -1）、非ゼロの `x << 巨大` → MemoryError。`fromIntegral` ラップによるクラッシュ（arithmetic overflow）を解消。回帰テスト `RunSourceVmBigIntSpec`（15例）を追加。allowlist は 87 件・0 failed を維持。
- 調査済みのギャップ（一部は対応済み）:
  - 対応済み: 16/8/2 進リテラル、反復 iteration limit 撤去、`raise ... from` 句、追加例外クラス
  - 対応済み: タプル return・タプル代入値・多段ドット代入ターゲット・bare `*` 关键字専用マーカー・`*args` 後关键字専用引数・リストターゲット分割代入・隣接 f-string 連結・チェーン代入 `a = b = value`・汎用属性アクセス `A().x`（`GetAttrExpr` / `LoadAttr` 命令）
  - 対応済み（shim）: `import types` を `cpython-shim/types.py` で解決（本体 `types.py` の async def パース失敗を回避）
  - 対応済み（shim）: `import errno` を `cpython-shim/errno.py`（Linux x86-64 の定数 + `errorcode` + `strerror`）で解決
  - 未対応: dict 内包表記、bool が int と同一表現（`assertIsNot(int(True), True)` 系が失敗）、スライス代入がエイリアスへ反映されない → 該当テストは当面除外
  - 未対応（stdlib モジュールのパースギャップ。インポート経由で many tests をブロック）:
    - `async def`（contextlib.py）
    - Starred 分割代入 `a, *b = item`（bytecode_helper.py）→ `UnpackToNames` 命令の変更が必要
- 全量探索: `third_party/cpython/Lib/test` 全体（406 ファイル・約 16,700 メソッド）をドライバで一括実行し、PASS かつ決定的なものののみを採用する方針。ヘルパー/クラス属性依存・`test.support` 依存・非決定的（時刻/乱数/OS/ネットワーク）なものは除外。

## 現在のスコープ（P126: f-string 完全化）
- [x] P126-1: `!r` / `!s` 変換フラグをサポートする
- [x] P126-2: 数値フォーマット（幅・揃え・ゼロ埋め・符号・桁区切り）を追加する
- [x] P126-3: ネストした f-string と引用符混在を解析する
- [x] P126-4: エラー規約をテストで固定し、品質ゲートを通す

## 現在のスコープ（P127: ユーザー定義反復プロトコル）
- [x] P127-1: `__iter__` / `__next__` を for・内包表記・list/tuple で動作させる
- [x] P127-2: `next(iterable)` / `next(iterable, default)` を追加する
- [x] P127-3: 未定義時の型エラー規約をテストで固定し、品質ゲートを通す

## 現在のスコープ（P128: nonlocal 文）
- [x] P128-1: `nonlocal` を lexer / parser / AST に追加する
- [x] P128-2: 入れ子関数から外側ローカルを再束縛できるようにする
- [x] P128-3: エラー規約をテストで固定し、品質ゲートを通す

## 現在のスコープ（P129: ファイル I/O MVP）
- [x] P129-1: `open` / `read` / `write` / `close` を VM 組み込みとして追加する
- [x] P129-2: `with open(...) as f:` を動作させる
- [x] P129-3: エラー規約をテストで固定し、品質ゲートを通す

## 現在のスコープ（P130: 追加標準ライブラリ）
- [x] P130-1: `sys` / `time` / `random` の最小モジュールを追加する
- [x] P130-2: import 解決とエラー規約をテストで固定し、品質ゲートを通す

## 現在のスコープ（P120: 組み込みメソッド構文の拡張）
- [x] P120 開始: parser の `receiver.method(args)` → `method(receiver, args)` 脱糖を確認
- [x] P120-1: 失敗テストを `RunSourceVmPart25Spec` に追加（文字列・リスト・辞書）
- [x] P120-2: 文字列組み込み（split/join/lower/upper/strip/replace/find/count/startswith）をメソッド構文で固定
- [x] P120-3: リスト組み込み（sort/reverse/append/extend/insert/remove/pop/clear/index/count/copy）をメソッド構文で固定
- [x] P120-4: 辞書組み込み（keys/values/items/get/update/setdefault/pop/clear/copy/popitem）をメソッド構文で固定
- [x] P120-5: メソッド構文と関数呼び出しの parity をテストで固定
- [x] P120-6: 全テスト PASS（1432 examples, 0 failures）
- [x] P120-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P119: 反射型組み込み関数）
- [x] P119 開始: `type` / `isinstance` / `hasattr` を VM 組み込みとして追加
- [x] P119-1: 失敗テストを `RunSourceVmPart24Spec` に追加（型名・クラス・モジュール・エラー系）
- [x] P119-2: `CallReflectionBuiltin` を新設し、`type` は型名文字列を返す
- [x] P119-3: `isinstance` は型名・直接のクラス名一致を 1/0 で返す
- [x] P119-4: `hasattr` はインスタンス属性・継承を含むクラスメソッド・モジュール属性を解決
- [x] P119-5: `CallBuiltinOrFail` の組み込みフォールバックに反射系を接続
- [x] P119-6: 非文字列 classinfo / 属性名は Type error、引数個数不一致も固定
- [x] P119-7: 全テスト PASS（1417 examples, 0 failures）
- [x] P119-8: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P118: クラス特殊メソッドの最小対応）
- [x] P118 開始: `__str__` / `__repr__` を `print` / `str()` の表示経路で解決
- [x] P118-1: 失敗テストを `RunSourceVmPart23Spec` に追加（優先順・継承・未定義・dataclass）
- [x] P118-2: `CallInstanceMethodString` / Config / Result を新設し、`__str__` → `__repr__` の順で探索
- [x] P118-3: `ExecutePrintTop` を新設し、`PrintTop` をインスタンス対応の表示に差し替え
- [x] P118-4: `CallStrConversion` を新設し、`str(instance)` を同じ解決経路に接続
- [x] P118-5: `ExecuteCallFunction` の組み込みフォールバックを `CallBuiltinOrFail` へ分離し 200 行制限を維持
- [x] P118-6: 特殊メソッド未定義時は `<ClassName instance>` を維持
- [x] P118-7: 全テスト PASS（1401 examples, 0 failures）
- [x] P118-8: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P117: 追加組み込み関数）
- [x] P117 開始: `pow` / `divmod` / `reversed` / `input` を VM 組み込みとして追加
- [x] P117-1: 失敗テストを `RunSourceVmPart22Spec` / `CLIPart7Spec` に追加
- [x] P117-2: `CallNumericExtraBuiltin` を新設し、`pow` と `divmod` を実装
- [x] P117-3: `reversed` を `CallIterableBuiltin` に追加（list/tuple/string/dict キー）
- [x] P117-4: `input` を `CallInputBuiltin` に追加し、標準入力の1行読み込みと EOF エラーを固定
- [x] P117-5: `input` の prompt 引数は受理するが現状は出力しない（README に明記）
- [x] P117-6: 全テスト PASS（1391 examples, 0 failures）
- [x] P117-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P116: for ループのタプルアンパック）
- [x] P116 開始: `for a, b in iterable:` の target タプルアンパックを VM で実現
- [x] P116-1: 失敗テストを `RunSourceVmPart21Spec` に追加（zip・list 要素・3変数・関数内・エラー系）
- [x] P116-2: parser の for-target をカンマ区切り名リストとして受理
- [x] P116-3: 複数 target は予約変数 + `AssignUnpackStmt` へ脱糖し、既存の `UnpackToNames` を再利用
- [x] P116-4: 単一 target は従来どおり `forStmtVar` に直接束縛
- [x] P116-5: 要素数不一致・非反復要素は `Value error: unpack mismatch` で固定
- [x] P116-6: 全テスト PASS（1365 examples, 0 failures）
- [x] P116-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P112: 文字列メソッドの引数拡張）
- [x] P112 開始: `startswith` / `endswith` / `find` / `rfind` / `index` / `rindex` / `count` の start/end 対応
- [x] P112-1: 失敗テストを `RunSourceVmPart20Spec` に追加（負数・範囲外・空文字列・型エラー）
- [x] P112-2: `CallStringSearchBuiltin` を新設し、検索系文字列組み込みを分離
- [x] P112-3: start/end の正規化を `rangeBounds` に共通化（負数加算・end の 0..len クランプ）
- [x] P112-4: `index` / `rindex` は未発見時に `Value error: substring not found` を返す
- [x] P112-5: `count` はリスト要素数カウントと文字列範囲カウントを両立
- [x] P112-6: 全テスト PASS（1356 examples, 0 failures）
- [x] P112-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P111: VM sort/sorted の文字列対応）
- [x] P111 開始: `sorted` / `sort` を文字列リストにも対応
- [x] P111-1: 失敗テストを `RunSourceVmPart15Spec` に追加（文字列ソート・混合型エラー）
- [x] P111-2: 共通の文字列リスト変換を `StringItems` に切り出し、`min` / `max` / `join` からも再利用
- [x] P111-3: `sorted` は list/tuple の全要素が文字列なら辞書順でソート
- [x] P111-4: `sort` は list の全要素が文字列なら辞書順でソート
- [x] P111-5: 数値と文字列が混在する場合は Type error
- [x] P111-6: 全テスト PASS（1241 examples, 0 failures）
- [x] P111-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P110: VM round/chr/ord 組み込み関数の追加）
- [x] P110 開始: `round` / `chr` / `ord` を VM 組み込みとして追加
- [x] P110-1: 失敗テストを `RunSourceVmPart14Spec` に追加（正常系・型エラー・値エラー・引数個数エラー）
- [x] P110-2: `round` を `CallNumericBuiltin` に追加
- [x] P110-3: `round(x)` は最近接整数へ丸め、同距離は偶数へ丸める
- [x] P110-4: `round(x, ndigits)` は ndigits 指定時 float を返し、負の ndigits にも対応
- [x] P110-5: `chr` / `ord` を `CallConversionBuiltin` に追加し、Unicode 範囲外は Value error
- [x] P110-6: 全テスト PASS（1234 examples, 0 failures）
- [x] P110-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P109: VM any/all 組み込み関数の追加）
- [x] P109 開始: `any` / `all` を VM 組み込みとして追加
- [x] P109-1: 失敗テストを `RunSourceVmPart13Spec` に追加（正常系・型エラー・引数個数エラー）
- [x] P109-2: 既存の `expectTruthy` を再利用して要素の truthiness を判定
- [x] P109-3: `CallIterableBuiltin` に追加（list/tuple/string/dict キーを受理）
- [x] P109-4: `any([])` は 0、`all([])` は 1 という空列の仕様を固定
- [x] P109-5: 全テスト PASS（1207 examples, 0 failures）
- [x] P109-6: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
