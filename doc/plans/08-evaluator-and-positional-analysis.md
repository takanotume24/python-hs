# 08 評価器拡張・位置引数分析・VM 初期機能（P99-P9）

[plans.md](../../plans.md) に戻る

## detect-positional-args プロジェクト全体分析結果（2026-11-21 最新）

### 分析概要
`cabal run detect-positional-args -- src` でプロジェクト全体を分析した結果:

| カテゴリ | 件数 | 備考 |
|---|---|---|
| `function_declaration` | **0件** | 3引数以上のトップレベル関数のみ検出対象とし、単純な再帰パターンを除外後 0件 |
| `positional_record_con` | **0件** | レコード構文化完了 ✅ |
| `tuple` | **0件** | 品質ゲート対象の `src` 内では 0件（`app` 内は未対象） |
| **合計** | **0件** | `src` ディレクトリ対象 |

### ルール調整の経緯
- 2026-11-21: `haskell-src-exts` の `ParseMode` に GHC2024 相当の拡張リストを追加し、`ImportQualifiedPost` 等を正しく解釈できるように修正
- 2026-11-21: 検出ルールを調整
  - 3引数以上のトップレベル関数のみを検出対象とする
  - 単純な再帰パターン（`go [] target = ...` / `go (x : xs) target = ...` 等）を除外
  - ローカル関数（`where`/`let` 内）は対象外
- 2026-11-21: `EvalExpr.hs` のローカル関数をレコード入力型に変更し、重複 `expectTruthy` / `exprPos` を整理

## 今後のリファクタリング計画（レコード構文統一）

- [x] P50: Parser 系 function_declaration のレコード構文化
  - [x] `ParseUnpackNames.hs` — `ParseUnpackNamesConfig` レコードを導入
  - [x] `ParseWalrusExpr.hs` — `ParseWalrusExprConfig` レコードを導入
  - [x] `ParseLambdaExpr.hs` — `ParseLambdaExprConfig` レコードを導入
- [x] P51: VM 系 function_declaration の検討
  - [x] 内部DSLとして正当なもの（`execute state instruction` 等）は除外
  - [x] 純粋なヘルパー関数（`SliceValue`, `GetitemValue`, `EvalBinaryOp` 等）は各引数が明確な独立した意味を持つため、レコード型化は冗長として現状維持
- [x] P52: VM コンパイラ系 tuple の段階的レコード化
  - [x] `CompileExprResult { compileExprResultCode :: [Instruction], compileExprResultEndIndex :: Int }` 型を導入
  - [x] `CompileExprAt` / `CompileExprItemsAt` / `CompileLogicalExpr` / `CompileDefaults` / `CompileComprehensionClauses` のシグネチャを `CompileExprResult` ベースに変更
  - [x] `CompileProgram` / `CompileClassStmt` / `CompileClassDefStmt` / `CompileDecoratedStmt` / `CompileDecoratorApplications` / `CompileCompoundAssign` / `CompileYieldCollectStmt` / `CompileWithStmt` / `CompileMatch` / `CompileFunctionDefStmt` / `CompileTryExcept` / `CompileImportStmt` のシグネチャと内部を `CompileExprResult` ベースに変更
  - [x] `CompileDictEntriesAt` / `CompileCallArgsAt` は多相型のためアダプタ経由で対応（シグネチャは維持）
- [x] P53-1: CLI 系 tuple のレコード構文化（ReplEvalLines）
  - [x] `ReplEvalState { replEnv :: Env, replFunctionEnv :: FuncEnv, replOutputs :: [String] }` 型を導入
  - [x] `VmReplState { vmLines :: [String], vmOutputs :: [String], vmAcc :: [String] }` 型を導入
- [x] P53-2: CLI 系残タスク
  - [x] `StartRepl.hs`（15件）— `ReplEnvState` 型の導入
  - [x] `ProcessSubmission.hs`（1件 function_declaration + 4件 tuple）— `SubmissionResult` 型の導入
  - [x] `ProcessVmSubmission.hs`（1件 function_declaration + 1件 tuple）— `VmSubmissionResult` 型の導入

## 現在のスコープ（P37: dotted import 束縛の CPython 互換化）
- [x] P37 開始: `import pkg.sub` 時のトップレベル束縛を CPython 互換（bare `sub` 非束縛）へ整合するスコープを開始
- [x] P37 失敗テスト先行: `CLISpec` / `RunSourceVmSpec` に `import pkg.sub` 後の `sub` 直接参照を `Name error` とするケースを追加
- [x] P37 実装: `CompileImportStmt` と `ResolveLocalImports` の import 束縛規則を更新し、dotted import の非 alias 時は root module のみ束縛するよう修正
- [x] P37 回帰更新: 深い submodule / package module のケースを `pkg.sub.deep` / `pkg.mod` 経由参照へ更新して互換規則を固定
- [x] P37 品質ゲート: `cabal test` / `cabal run check-structure` / warning 0 を再通過

## 現在のスコープ（P9: VM例外処理MVP）
- [x] P9 開始: 次機能を `try/except` + `raise <expr>` の VM 専用導入として計画確定
- [x] 失敗テスト先行: `try` / `except` / `raise` の lexer/parser ケースを追加
- [x] 失敗テスト先行: VM/CLI で `raise` 送出と `try/except` 捕捉ケースを追加
- [x] VM 実装: `raise` 命令と `try/except` ハンドラ制御を追加
- [x] P9追補: `raise` 以外の runtime error（例: `division by zero`）も `try/except` で捕捉するよう VM 実行器を更新
- [x] 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P10: VM finally 導入）
- [x] P10 開始: `try/except/finally` の `finally` を VM 専用で導入するスコープを開始
- [x] 失敗テスト先行: lexer/parser/VM/CLI に `finally` ケースを追加
- [x] VM 実装: `TryExceptStmt` を `finally` 保持対応に拡張し、VM命令へ `PushFinallyHandler` / `RaisePendingError` を追加
- [x] 構造制約対応: `CompileTryExcept` / `HandleRuntimeError` へ責務分離し、200行制約を維持
- [x] 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P11: VM except複数節対応）
- [x] P11 開始: `try` に複数 `except` 節を許可する VM 専用スコープを開始
- [x] 失敗テスト先行: parser/VM/CLI に複数 `except` 節ケースを追加
- [x] VM 実装: `TryExceptStmt` を複数 `except` 節対応へ拡張し、先頭 `except` 節のみ実行して残りをスキップする挙動を固定
- [x] 構造制約対応: `ParseExceptSuites` を分離して `ParseStatement` の 200 行制約を維持
- [x] 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P12: VM match/case 導入）
- [x] P12 開始: `match/case` を VM 専用で導入するスコープを開始
- [x] 失敗テスト先行: lexer/parser/VM/CLI に `match/case` ケースを追加
- [x] VM 実装: `MatchStmt` / `Pattern` を追加し、値/OR/シーケンス/マッピング/ガードの最小実行を導入
- [x] 構造制約対応: `ExecuteMatchPattern` を分離して `RunInstructions` の 200 行制約を維持
- [x] 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P13: VM class 導入）
- [x] P13 開始: VM 専用で `class` を導入するスコープを開始
- [x] 失敗テスト先行: lexer/parser/vm に `class` / 単一継承 / `__init__` / メソッド呼び出しケースを追加
- [x] VM 実装: class 定義、インスタンス生成、属性読書き、単一継承メソッド解決を導入
- [x] 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P14: VM dataclass 導入）
- [x] P14 開始: VM 専用で dataclass 導入スコープを開始
- [x] スコープ確定: 互換重視（型注釈フィールド前提）で `__init__` / `__repr__` / `__eq__` 自動生成を対象にする
- [x] スコープ確定: `frozen` / `order` / `field(default_factory=...)` の主要オプションを対象にする
- [x] 失敗テスト先行: VM 受け入れテストに dataclass コア/オプションケースを追加
- [x] AST/Parser 拡張: 型注釈フィールド構文を保持可能にした
- [x] VM 実装: dataclass デコレータ設定を class コンパイルへ反映し、`__init__` / `__repr__` / `__eq__` / `order` 生成と `frozen` 拒否を導入
- [x] 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P15: VM tuple 導入）
- [x] P15 開始: VM 優先で tuple 機能を導入するスコープを開始
- [x] スコープ確定: tuple literal/表示/比較/for反復/len/bool/indexing/slicing/unpacking/pattern-match を対象にする
- [x] 失敗テスト先行: tuple コア（literal/表示/len/bool/for）を追加
- [x] AST/Parser/Value 拡張: tuple 構文・値表現を追加
- [x] VM 実装: tuple 比較/index/slice/unpack/pattern まで段階導入
- [x] 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

### 運用メモ
- 受け入れテストは MVP 最小（`MvpScenarioSpec`）を維持し、詳細仕様は Runner/Eval の回帰テストで固定する。

---

## 短期TODO（次スプリント）
1. [x] 仕様明文化: `range` / `items` / `values` の順序保証（現状: 入力順, テストで固定済み）
2. [x] 仕様明文化: リスト・辞書組み込みのMVP境界（`pop` はMVP外, テストで固定済み）
3. [x] 仕様明文化: 呼び出し形式の方針（当初は関数形式のみ、後続で組み込みメソッド構文を導入）
4. [x] 回帰防止: 上記仕様を受け入れテスト（Runner）へ反映
5. [x] 実装計画: `with` 文（Context Manager）の最小実装（lex/parse/VM）

---

## 中期ロードマップ（P2）
- [x] 式の網羅性を拡張（`*` / `/` / `%`、単項演算子の型規則統一）
- [x] コレクション操作を整理（`append` 返り値方針、`get` のデフォルト値仕様）
- [x] 反復モデルを整理（`for in range` と `for in list/dict` の整合、辞書反復はキー反復で定義）
- [x] エラーメッセージ規約を統一（Type/Value/Name エラーの語彙と位置表記）

---
