# 07 VM 組み込み関数の拡充（P108-P100）

[plans.md](../../plans.md) に戻る

## 現在のスコープ（P108: VM 文字列検索・判定組み込み関数の追加）
- [x] P108 開始: `startswith` / `endswith` / `find` / `count` を VM 組み込みとして追加
- [x] P108-1: 失敗テストを `RunSourceVmPart12Spec` に追加（正常系・型エラー・引数個数エラー）
- [x] P108-2: `CallStringBuiltin` に4関数を追加（新規モジュール不要）
- [x] P108-3: `startswith` / `endswith` は判定結果を 1/0 の IntValue で返す
- [x] P108-4: `find` は最初の出現位置、見つからなければ -1、空文字列は 0
- [x] P108-5: `count` は重複しない出現回数、空文字列は length + 1
- [x] P108-6: 2引数文字列関数の型エラー処理を `evalStringPair` に共通化
- [x] P108-7: 全テスト PASS（1189 examples, 0 failures）
- [x] P108-8: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P107: VM 文字列組み込み関数の追加）
- [x] P107 開始: `split` / `join` / `lower` / `upper` / `strip` / `replace` を VM 組み込みとして追加
- [x] P107-1: 失敗テストを `RunSourceVmPart11Spec` に追加（正常系・型エラー・値エラー・引数個数エラー）
- [x] P107-2: `CallStringBuiltin` / `CallStringBuiltinConfig` を新規追加し、`CallBuiltin` からディスパッチ
- [x] P107-3: `split` は空白（引数なし）または指定区切りで分割し、空の区切りは Value error
- [x] P107-4: `join` は list/tuple の文字列要素を連結し、非文字列要素は Type error
- [x] P107-5: `lower` / `upper` は文字列の大文字小文字を変換
- [x] P107-6: `strip` は前後の空白または指定文字を除去
- [x] P107-7: `replace` は全出現を置換し、空の old は各文字の前後に new を挿入
- [x] P107-8: 全テスト PASS（1163 examples, 0 failures）
- [x] P107-9: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P106: VM iterable 組み込み関数の追加）
- [x] P106 開始: `enumerate` / `zip` を VM 組み込みとして追加
- [x] P106-1: 失敗テストを `RunSourceVmPart10Spec` に追加（正常系・型エラー・引数個数エラー）
- [x] P106-2: 共通の iterable 変換を `IterableItems` に切り出し、`CallConstructorBuiltin` からも再利用
- [x] P106-3: `CallIterableBuiltin` / `CallIterableBuiltinConfig` を新規追加
- [x] P106-4: `CallBuiltin` のディスパッチを `firstJust` で平坦化し、組み込み追加を容易にした
- [x] P106-5: `enumerate` は list/tuple/string/dict キーを受理し、任意の開始 index に対応
- [x] P106-6: `zip` は複数 iterable を最短長でまとめ、引数なしは空、単一引数は 1 要素タプル
- [x] P106-7: 全テスト PASS（1127 examples, 0 failures）
- [x] P106-8: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P105: VM コンストラクタ組み込み関数の追加）
- [x] P105 開始: `list` / `tuple` / `dict` を VM 組み込みとして追加
- [x] P105-1: 失敗テストを `RunSourceVmPart9Spec` に追加（正常系・型エラー・値エラー・引数個数エラー）
- [x] P105-2: `CallConstructorBuiltin` / `CallConstructorBuiltinConfig` を新規追加し、`CallBuiltin` からディスパッチ
- [x] P105-3: `list` / `tuple` は list/tuple/string/dict を受理し、引数なしで空の値を作成
- [x] P105-4: `dict` は dict のコピー、または list/tuple の 2 要素組から作成。重複キーは後勝ち
- [x] P105-5: 要素数が 2 でない組は Value error、組でない要素は Type error
- [x] P105-6: 全テスト PASS（1107 examples, 0 failures）
- [x] P105-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P104: VM 変換組み込み関数の追加）
- [x] P104 開始: `str` / `int` / `float` を VM 組み込みとして追加
- [x] P104-1: 失敗テストを `RunSourceVmPart8Spec` に追加（正常系・型エラー・値エラー・引数個数エラー）
- [x] P104-2: `CallConversionBuiltin` / `CallConversionBuiltinConfig` を新規追加し、`CallBuiltin` からディスパッチ
- [x] P104-3: `str` は既存 `valueToOutput` を再利用して出力表現へ変換
- [x] P104-4: `int` は int/float/文字列を受理し、float は 0 方向へ切り捨て。NaN/Infinity は値エラー
- [x] P104-5: `float` は int/float/文字列を受理し、指数表記も解析
- [x] P104-6: 全テスト PASS（1082 examples, 0 failures）
- [x] P104-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P103: VM 数値組み込み関数の追加）
- [x] P103 開始: `abs` / `min` / `max` / `sum` / `sorted` を VM 組み込みとして追加
- [x] P103-1: 失敗テストを `RunSourceVmPart7Spec` に追加（各関数の正常系・型エラー・引数個数エラー）
- [x] P103-2: `CallNumericBuiltin` / `CallNumericBuiltinConfig` を新規追加し、`CallBuiltin` からディスパッチ
- [x] P103-3: 数値リスト変換を `NumberPairs` に共通化し、`CallCollectionBuiltin` の `sort` からも再利用
- [x] P103-4: `min` / `max` は位置引数・list・tuple を受け付け、int/float/string を比較
- [x] P103-5: `sum` は list/tuple と開始値を受け付け、int+int は int、float 混在は float を返す
- [x] P103-6: `sorted` は list/tuple を数値順に並べ替えた新しい list を返す
- [x] P103-7: 全テスト PASS（1060 examples, 0 failures）
- [x] P103-8: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P102: VM リスト内包表記の網羅化）
- [x] P102 開始: リスト内包表記の VM 実行ケースを網羅的に固定
- [x] P102-1: 失敗テストを `RunSourceVmPart3Spec` に追加（dict 反復 / tuple 反復 / int=range / 文字列反復の型エラー / 関数本体内 / ネスト内包）
- [x] P102-2: `RunnerVmParityPart1Spec` にリスト内包表記の実行時 parity テストを追加
- [x] P102-3: 実装確認: VM の `ExecuteListComprehension` / `ToForIterable` が dict・tuple・int を反復可能として受理
- [x] P102-4: 全テスト PASS（1029 examples, 0 failures）
- [x] P102-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P101: VM walrus 演算子 `:=` 対応）
- [x] P101 開始: walrus 演算子 `x := expr` を VM 側で固定・網羅テスト化
- [x] P101-1: 失敗テストを `RunSourceVmPart6Spec` に追加（print / if 条件 / リスト内包 / while 条件 / 算術式 / スコープ漏れ防止）
- [x] P101-2: `RunnerVmParityPart1Spec` に walrus 実行時 parity テストを追加
- [x] P101-3: 実装確認: VM の `CompileExprAt` が既に `WalrusExpr` を `値評価 + DupTop + StoreName` としてコンパイル
- [x] P101-4: 全テスト PASS（1022 examples, 0 failures）
- [x] P101-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P100: VM 関数定義 `*args` / `**kwargs` 対応）
- [x] P100 開始: 関数定義での `*args` / `**kwargs` を VM 側で固定・網羅テスト化
- [x] P100-1: 失敗テストを `RunSourceVmPart6Spec` に追加（`print args` / `print kwargs` / エラーケース）
- [x] P100-2: `RunnerVmParityPart1Spec` に可変長引数関数の実行時 parity テストを追加
- [x] P100-3: 実装確認: VM の `BindCallArguments` が既に `*args` / `**kwargs` を正しく束縛
- [x] P100-4: keyword-only 引数（`def f(*args, b):`）は AST/VM 共通で parse error とし、未対応を固定
- [x] P100-5: 全テスト PASS
- [x] P100-6: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P99: AST 評価器での関数定義 `*args` / `**kwargs` 対応）
- [x] P99 開始: 関数定義での `*args` / `**kwargs` を AST 評価器でサポート
- [x] P99-1: 失敗テストを `RunnerEdgePart2Spec` / `RunnerCorePart3Spec` に追加・更新
- [x] P99-2: `EvalCallExpr` の引数束縛で可変長引数を処理
- [x] P99-3: `BindCallArgs` モジュールに切り出し、200行制約を遵守
- [x] P99-4: 全テスト PASS（1006 examples, 0 failures）
- [x] P99-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P98: AST 評価器での呼び出し引数展開 (`*args` / `**kwargs`) 対応）
- [x] P98 開始: 関数呼び出しでの `*iterable` / `**mapping` 展開を AST 評価器でサポート
- [x] P98-1: 失敗テストを `RunnerEdgePart2Spec` / `RunnerCorePart3Spec` に追加・更新
- [x] P98-2: `EvalCallExpr` の引数評価で `StarArgExpr` / `KwStarArgExpr` を処理
- [x] P98-3: 全テスト PASS（1003 examples, 0 failures）
- [x] P98-4: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P97: AST 評価器での walrus 演算子 (`:=`) 対応）
- [x] P97 開始: walrus 演算子 `x := expr` を AST 評価器でサポート
- [x] P97-1: 失敗テストを `RunnerCorePart3Spec` に追加
- [x] P97-2: `WalrusExpr` の AST 評価を `EvalExpr` に実装
- [x] P97-3: walrus の値と env への束縛を適切に返す
- [x] P97-4: 全テスト PASS（1000 examples, 0 failures）
- [x] P97-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P96: インデクシングとスライシングの AST 評価器対応）
- [x] P96 開始: `[]` インデクシングと `[::]` スライシングを AST 評価器でサポート
- [x] P96-1: 失敗テストを `RunnerCorePart3Spec` に追加
- [x] P96-2: `IndexExpr` の AST 評価を `EvalIndexExpr` に実装
- [x] P96-3: `SliceExpr` の AST 評価を `EvalSliceExpr` に実装
- [x] P96-4: 既存の `GetitemValue` / `SliceValue` を評価器から再利用
- [x] P96-5: `EvalExpr` / `EvalCallExpr` / `EvalForStmt` をレコード入力型に変更
- [x] P96-6: 増幅した `EvalExpr` / `EvalStatements` を複数モジュールに分割し 200 行制約を遵守
- [x] P96-7: 全テスト PASS（997 examples, 0 failures）
- [x] P96-8: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P95: リスト内包表記の AST 評価器対応）
- [x] P95 開始: リスト内包表記 `[x for x in xs]` を AST 評価器でサポート
- [x] P95-1: 失敗テストを `RunnerCorePart2Spec` に追加
- [x] P95-2: `ListComprehensionExpr` / `ListComprehensionClausesExpr` の AST 評価を `EvalListComprehension` に実装
- [x] P95-3: `EvalListComprehensionInput` レコード型を新規作成
- [x] P95-4: 全テスト PASS（988 examples, 0 failures）
- [x] P95-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P94: detect-positional-args 精度向上と EvalExpr ローカル関数レコード化）
- [x] P94 開始: `detect-positional-args` が GHC2024 拡張を正しく解釈できるよう整備
- [x] P94-1: `haskell-src-exts` の `ParseMode` に GHC2024 相当の拡張リストを追加
- [x] P94-2: 検出ルールを調整（3引数以上のトップレベル関数のみ検出、単純な再帰パターンは除外）
- [x] P94-3: `EvalExpr.hs` のローカル関数をレコード入力型に変更
  - [x] `EvalArgsInput` / `EvalArgsGoInput` / `EvalDictEntriesInput` / `EvalComparisonChainInput` / `EvalComparisonItemsInput` を新規作成
- [x] P94-4: `EvalExpr.hs` から重複していた `expectTruthy` を削除し、`ExpectTruthy` モジュールを再利用
- [x] P94-5: `EvalExpr.hs` の `exprPos` を `PythonHS.Parser.ExprPos` に移譲し 200 行制約を遵守
- [x] P94-6: `DetectPositionalArgsFromSource` の `ghc2024LikeExtensions` を `where` 節に移動し構造制約を遵守
- [x] P94-7: 全テスト PASS（984 examples, 0 failures）
- [x] P94-8: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P93: 比較演算子の連鎖 `1 < x < 10`）
- [x] P93 開始: 比較演算子の連鎖を VM / AST 各経路で実装する
- [x] P93-1: 失敗テストを `RunSourceVmPart6Spec` / `ParseProgramPart15Spec` に追加
- [x] P93-2: `Expr` に `ComparisonChainExpr` を追加
- [x] P93-3: `ParseExpr` で連鎖比較を解析し `ComparisonChainExpr` を生成
- [x] P93-4: AST 評価: `EvalExpr` で `ComparisonChainExpr` を短絡評価
- [x] P93-5: VM 評価: `CompileExprAt` で一時変数を用いて連鎖比較をバイトコード化
- [x] P93-6: その他の Expr 処理（`ExprPos` / `TransformImportAliases` / `RewriteClassAttrRefs`）を更新
- [x] P93-7: 全テスト PASS（983 examples, 0 failures）
- [x] P93-8: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## detect-positional-args プロジェクト全体分析結果（2026-07-03）

### 分析概要
`cabal run detect-positional-args -- src app` でプロジェクト全体を分析した結果:

| カテゴリ | 件数 | 備考 |
|---|---|---|
| `function_declaration` | 95件 | 宣言レベルの位置引数（2+引数関数） |
| `data_constructor` | 0件 | nullary/record/builtin 除外後は0 |
| `tuple` | 1079件 | 既存コードの内部DSL・戻り値タプルが大半 |
| **合計** | **~1,184件** | テストコード（test/）を除く |

### function_declaration の重点ファイル（上位）
- `ParseUnpackNames.hs` 4件
- `ParseWalrusExpr.hs` 2件
- `ParseLambdaExpr.hs` 2件
- その他 VM 系・Evaluator 系 1件ずつ（約90ファイル）

### tuple の内訳（代表例）
- VM コンパイラ戻り値 `(code, endIndex)` — 数十箇所
- VM 実行時の環境更新 `(newStack, newGlobals, newLocals)` — 数十箇所
- `CLI/*` の env/output タプル — 数箇所
