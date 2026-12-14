# 04 演算子・組み込み・中期計画（P89-P120）

[plans.md](../../plans.md) に戻る

## 現在のスコープ（P89: `in` / `not in` 演算子）
- [x] P89 開始: `in` / `not in` 演算子を VM でサポートする
- [x] P89-1: 失敗テストを `RunSourceVmSpec` / `ParseProgramSpec` に追加（リスト・辞書・タプル・文字列のメンバシップ判定）
- [x] P89-2: `BinaryOperator` に `InOperator` / `NotInOperator` を追加
- [x] P89-3: `ParseExpr` で `in` / `not in` を比較演算子レベルで解析
- [x] P89-4: `EvalBinaryOp` / `EvalExprBinary` で `in` / `not in` を評価（リスト・辞書・タプル・文字列）
- [x] P89-5: 200 行制限対応: `EvalBinaryOp` / `EvalExprBinary` / `EvalStatements` の関連処理を別ファイルに分離
- [x] P89-6: 全テスト PASS（961 examples, 0 failures）
- [x] P89-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P90: `is` / `is not` 演算子）
- [x] P90 開始: `is` / `is not` 演算子を VM / AST 各経路で実装する
- [x] P90-1: 失敗テストを `RunSourceVmPart6Spec` / `ParseProgramPart14Spec` に追加
- [x] P90-2: `BinaryOperator` に `IsOperator` / `IsNotOperator` を追加
- [x] P90-3: `TokenType` に `IsToken` を追加し、`KeywordOrIdentifier` で `is` をキーワードとして認識
- [x] P90-4: `ParseExpr` で `is` / `is not` を比較演算子レベルで解析
- [x] P90-5: VM 評価: `EvalBinaryOpIdentity` / `EvalBinaryOpIdentityConfig` を追加し `EvalBinaryOp` から呼び出し
- [x] P90-6: AST 評価: `EvalExprBinaryIdentity` / `EvalExprBinaryIdentityConfig` を追加し `EvalExprBinary` から呼び出し
- [x] P90-7: 200 行制限対応: `EvalBinaryOpEquality` / `EvalBinaryOpEqualityConfig` を分離し `EvalBinaryOp` の行数制限を維持
- [x] P90-8: 全テスト PASS（967 examples, 0 failures）
- [x] P90-9: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P91: テストファイルの 200 行制限適用）
- [x] P91 開始: `check-structure` でテストファイルも 200 行制限の対象にする
- [x] P91-1: `CheckStructureViolations` の `lineCountViolations` から `not isTestFile` 条件を削除
- [x] P91-2: `CheckStructureSpec` のテストを「テストファイルも制限対象」に更新
- [x] P91-3: 超過していたテストファイルを機械的に分割（`RunnerVmParity` / `RunnerCore` / `RunnerEdge` / `ScanTokensCore` / `ParserError` / `Eval` / `FunctionEval` / `CLI` / `RunSourceVm` / `RuntimeError` / `ParseProgram`）
- [x] P91-4: 分割したパートファイルを `python-hs.cabal` の test-suite `other-modules` に登録
- [x] P91-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P92: ビット演算子 `&`, `|`, `^`, `~`, `<<`, `>>`）
- [x] P92 開始: ビット演算子を VM / AST 各経路で実装する
- [x] P92-1: 失敗テストを `RunSourceVmPart6Spec` / `ParseProgramPart14Spec` に追加
- [x] P92-2: `BinaryOperator` に `BitwiseAndOperator` / `BitwiseOrOperator` / `BitwiseXorOperator` / `LeftShiftOperator` / `RightShiftOperator` を追加
- [x] P92-3: `Expr` に `BitwiseNotExpr` を追加
- [x] P92-4: `TokenType` に `AmpersandToken` / `CaretToken` / `TildeToken` / `LeftShiftToken` / `RightShiftToken` を追加し、スキャナで字句解析
- [x] P92-5: `ParseExpr` でビット演算子の優先度を追加（`|` > `^` > `&` > `<<`/`>>` > `+`/`-`）
- [x] P92-6: `ParsePrimary` で `~` 単項演算子を解析
- [x] P92-7: VM 評価: `EvalBinaryOpBitwise` / `EvalBinaryOpBitwiseConfig` を追加し `EvalBinaryOp` から呼び出し
- [x] P92-8: VM 評価: `ApplyBitwiseNot` 命令を追加し `~` を実行
- [x] P92-9: AST 評価: `EvalExprBinaryBitwise` / `EvalExprBinaryBitwiseConfig` を追加し `EvalExprBinary` から呼び出し
- [x] P92-10: AST 評価: `EvalExpr` で `BitwiseNotExpr` を評価
- [x] P92-11: その他の Expr 処理（`ExprPos` / `TransformImportAliases` / `RewriteClassAttrRefs` / `CompileExprAt`）を更新
- [x] P92-12: 全テスト PASS（977 examples, 0 failures）
- [x] P92-13: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P113: VM リスト・辞書メソッドの追加）
- [x] P113 開始: `index` / `count` / `copy` / `fromkeys` / `popitem` を VM 組み込みとして追加
- [x] P113-1: 失敗テストを `RunSourceVmPart16Spec` に追加（正常系・型エラー・値エラー・引数個数エラー）
- [x] P113-2: `CallCollectionMethodBuiltin` / `CallCollectionMethodBuiltinConfig` を新規追加し `CallBuiltin` からディスパッチ
- [x] P113-3: `index` は最初の出現位置を返し、未発見は Value error
- [x] P113-4: `count` はリスト要素の一致数を返し、既存の文字列 `count` と共存
- [x] P113-5: `copy` は list/dict の浅いコピー、`fromkeys` はキー列から辞書を作成
- [x] P113-6: `popitem` は最後に挿入された (key, value) を返し、空辞書は Value error
- [x] P113-7: メソッド構文（`xs.index(1)` / `d.copy()`）の動作をテストで固定
- [x] P113-8: 全テスト PASS（1272 examples, 0 failures）
- [x] P113-9: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 中期計画（P112〜P120: VM組み込みライブラリ・言語コアの完成度向上）

### 目的
- `AST はもう改善しなくていい` 方針のもと、VM 側の組み込み関数・メソッド・言語コアの互換性を段階的に高める。
- 各マイルストーンは「失敗テスト先行 → 実装 → `cabal run quality-gate` → コミット」で進める。
- 完了条件は、全テスト PASS、コンパイラ警告 0、品質ゲート全項目 PASS とする。

### P112: 文字列メソッドの引数拡張（完了）
- [x] `startswith(s, prefix, start, end)` / `endswith(s, suffix, start, end)` を追加
- [x] `find(s, sub, start, end)` / `rfind(s, sub, start, end)` を追加
- [x] `count(s, sub, start, end)` を追加
- [x] `index(s, sub)` / `rindex(s, sub)` を追加（見つからない場合は `Value error`）
- [x] start/end の範囲外・負数の扱いをテストで固定
- [x] `CallStringBuiltin` の範囲計算を共通化し、既存の文字列関数と整合させる

### P113: リスト・辞書メソッドの追加（完了）
- [x] リスト: `index(list, value)` / `count(list, value)` / `copy(list)` を追加
- [x] 辞書: `copy(dict)` / `fromkeys(seq, value)` / `popitem(dict)` を追加
- [x] メソッド構文（`xs.index(1)` / `d.copy()`）の動作をテストで固定
- [x] 空リスト・空辞書・キー不在時のエラー規約を固定

### P114: 高階関数 map/filter の実装（完了）
- [x] builtin 呼び出しに VM 実行文脈（関数呼び出し）を渡す方法を設計する
  - `callBuiltin` は pure なまま維持し、`ExecuteCallFunction` の引数評価後に `CallMapFilterBuiltin` を先に試す
  - `CallMapFilterBuiltinConfig` に `execute` / 環境 / 出力 / 呼び出し位置を渡し、`map`・`filter` だけが VM 実行文脈を使う
  - 各要素の呼び出しは `executeCallValueFunction` に `PushConst` の引数を合成して委譲する
  - 組み込みフォールバック時のみ処理するため、ユーザー定義関数・クラスメソッド・モジュールメンバーの `map`/`filter` が優先される
- [x] `map(fn, iterable)` / `filter(fn, iterable)` を失敗テスト先行で追加
  - `RunSourceVmPart19Spec`: map/filter の正常系・ネスト・クロージャ・truthiness・エラー・名前解決（23 tests）
- [x] list/tuple/string/dict キーへの対応範囲を固定
  - `iterableItems` を再利用し、list/tuple/string（1文字）/dict キーに対応
  - int やその他の非 iterable は `Type error: map/filter expects iterable` を返す
  - 戻り値は常に `ListValue`（空 iterable は空リスト）
- [x] 既存 `callBuiltin` の呼び出し契約への影響を最小化する
  - `CallBuiltinConfig` / `callBuiltin` の signature は変更しない
  - `map` / `filter` は `callBuiltin` に到達する前に VM 層で処理する
  - ユーザー定義関数で `map` / `filter` を shadow した場合は既存どおり関数が優先される
- [x] 全テスト PASS（1316 examples, 0 failures）、品質ゲート全項目 PASS

### P115: VM 例外処理の網羅強化（完了）
- [x] `RunnerVmParity` / `check-runner-case-coverage` の未カバー箇所を洗い出す
  - Part ファイル連結版で確認: `MISSING IN VM = 0`、`MISSING IN PARITY = 5`（関数アノテーション・`*args`/`**kwargs` 系で例外処理とは無関係）
- [x] `try/except/else/finally` / `raise` / bare `raise` の VM テストを追加
  - `RunSourceVmPart17Spec`: raise/finally、bare raise、組み込み例外クラス（11 tests）
  - `RunSourceVmPart18Spec`: return/break/continue と finally（13 tests）
- [x] finally の制御フロー不具合を修正
  - `return` / `break` / `continue` / `else` 内例外で finally を必ず実行する
  - finally 内の `raise` が元の例外・return を上書きする
  - ネストした finally は所有 IP が一致するものだけが保留制御を再開する
- [x] 例外ハンドラスタックにループ境界マーカー `-1` を導入
  - finally ハンドラは `negate (ip + 2)` でエンコードし、負値空間を finally 専用に予約
  - `break`/`continue` はループ境界を越えて外側の finally を実行しない
- [x] `raise ValueError`（呼び出しなしの組み込み例外クラス）に対応
- [x] bare `raise` のハンドラ外エラーを `Runtime error: No active exception to re-raise` に統一
- [x] AST と VM で意図的に差分がある箇所は plans / README に明記する
  - AST 評価器は `try` 文を未サポート（VM のみ）
  - 関数内 bare `raise` は VM の保留例外スコープに依存する
  - 全テスト PASS（1296 examples, 0 failures）、品質ゲート全項目 PASS

### P116: for ループのタプルアンパック（完了）
- [x] `for a, b in zip(xs, ys): ...` の parser/AST 対応状況を確認
- [x] parser が未対応なら共有構文拡張の要否を判断
- [x] VM 実行で target へのタプル分解束縛を実装し、テストで固定

### P117: 追加組み込み関数（pow / divmod / reversed / input）（完了）
- [x] `pow(base, exp[, mod])` を追加（整数累乗、mod 指定時は剰余累乗）
- [x] `divmod(a, b)` を追加（商と剰余のタプルを返す）
- [x] `reversed(iterable)` を追加（list/tuple/string に対応）
- [x] `input([prompt])` を追加（標準入力から1行読み込み、末尾改行を除く）
- [x] 引数個数・型エラー・空入力の扱いをテストで固定
- [x] 既存 `CallBuiltin` ディスパッチに組み込み追加し、可能な範囲で `CallNumericBuiltin` / `CallIterableBuiltin` を再利用

### P118: クラス特殊メソッドの最小対応（完了）
- [x] `__str__` / `__repr__` を定義したクラスインスタンスの `str()` / `print` 表現で呼び出されるようにする
  - `CallInstanceMethodString` を新設し、`__str__` 優先・`__repr__` フォールバックで呼び出す
  - `print` は `ExecutePrintTop`、`str()` は `CallStrConversion` から同じ解決経路を使う
- [x] dataclass 自動生成の `__repr__` との整合を確認
- [x] 特殊メソッドが未定義の場合は既存の表示規約（`<ClassName instance>`）を維持
- [x] `RunSourceVmPart23Spec` にユーザー定義 `__str__` / `__repr__` のケースを追加（10 tests）

### P119: 反射型組み込み関数（type / isinstance / hasattr）（完了）
- [x] `type(obj)` を追加（組み込み型は型名文字列、ユーザー定義クラスはクラス名文字列を返す）
- [x] `isinstance(obj, classinfo)` を追加（単一クラス名の文字列に対応）
- [x] `hasattr(obj, name)` を追加（属性参照の成否を 1/0 で返す）
- [x] 組み込み型・ユーザー定義クラス・モジュールオブジェクトの各ケースをテストで固定
- [x] `type` / `isinstance` の引数がクラス名文字列でない場合のエラー規約を固定

### P120: 組み込みメソッド構文の拡張（完了）
- [x] `s.split()` / `s.join(...)` 等、既存の文字列組み込みをメソッド構文でも呼び出せるようにする
- [x] `xs.sort()` / `xs.reverse()` / `xs.append(...)` 等、リスト組み込みメソッドの完全なメソッド構文対応
- [x] `d.keys()` / `d.values()` / `d.items()` 等、辞書組み込みメソッドの完全なメソッド構文対応
- [x] メソッド構文と関数呼び出しの結果が一致することを parity テストで固定

### 優先順位とリスク
- 優先順: P112 → P116 → P117 → P118 → P119 → P120
- P112 / P116 / P117 は既存パターンの延長で低リスク
- P118 はクラス属性解決・メソッド束縛との相互作用があり、中リスク
- P119 は `type` / `isinstance` が今後のクラスシステム拡張と密接なため、段階的な仕様固定とする
- P120 は既存メソッド構文の拡張だが、影響範囲が広いため回帰テストを充実させる
