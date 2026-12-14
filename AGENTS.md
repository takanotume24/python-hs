# AGENTS

## 目的
このリポジトリは、TDD（テスト駆動開発）を用いて Haskell で Python インタプリタを実装することを目的としています。

## 基本方針（可読性最優先）
- **可読性を最優先とする。** すべての設計判断・命名・構造化は、コードが人間にとって読みやすく理解しやすいかを第一の基準とする。
- 短期的な実装効率や行数削減よりも、長期的な保守性と意図の明確さを重視する。
- レコード構文による明示的なフィールド名、小さな責務の分離、自明な命名は、可読性向上のための手段である。
- コンパイラの型安全性や構造チェックは可読性を支える基盤であり、両者を対立させることなく両立させる。
- 可読性と衝突した場合（例: 過剰な抽象化で逆に読みにくくなる場合）、可読性を優先し、最小限の明示的な表現を選ぶ。

## 必須ワークフロー
1. まず失敗するテストを書き、または既存のテストを更新する。
2. テストが通るために必要最小限の実装を行う。
3. テストがグリーンのままリファクタリングを行う。
4. 小さなステップで繰り返す。
5. マイルストーンの開始、スコープ変更、または完了があったら必ず `plans.md` を更新する。
6. コミットする前に必ず `cabal run quality-gate` を実行し、すべての品質ゲートが通過していることを確認する。
7. ビルド／テストでコンパイラ警告（`warning`）が出た場合は必ず修正し、警告が 0 の状態でコミットする。

注意: このファイルには「方針・手順・指示」のみを記載し、実装計画は必ず `plans.md` に記載すること。

## コミット
- コミットは論理的な変更単位で行う。関連する変更を1つのコミットにまとめ、無関係な変更は別コミットに分ける。
- コミットメッセージは変更の「理由（Why）」と「内容（What）」を簡潔に含める。日本語での記述を基本とする。
- コミットメッセージの形式: 1行目に要約（50文字以内）、空行、3行目以降に詳細な説明を記述。箇条書きは `- ` で始める。
- `DO NOT run git commit, git push, git reset, git rebase and/or do any other git mutations unless explicitly asked to do so.`（明示的に求められた場合のみ実行し、それ以外は実行しない。）
- コミット前は必ず `cabal run quality-gate` を実行し、すべての必須品質ゲート（cabal test / check-structure / ormolu / hlint / detect-positional-args）が通過していることを確認する。
- コミット後は `git log --oneline -3` で直近のログを確認し、意図したコミットになっていることを検証する。

## ファイル粒度ルール
- `.hs` ファイルごとにトップレベル関数は1つにする。
- `.hs` ファイルごとに型定義（`data`、`newtype`、`typeclass`）は1つにする。
- モジュールは小さく、合成しやすく保つ。
- 行数上限違反（`check-structure`）を解消する際、空行削除での調整は禁止。責務ごとに別ファイルへ分離して解消すること。
- レコード型は1ファイルに1つだけ定義し、関連するロジックと一緒に管理する。
- `.md` などのドキュメント・設定ファイルも 200 行以内に保つ（`structure-lint.json` の `lineLimits` で検査する）。

## 命名規則
- 関数: `camelCase`
- 型およびコンストラクタ: `PascalCase`
- テストモジュール: `<FunctionName>Spec` または `<Feature>Spec`
- ファイル名は、そのファイルに定義される主要なトップレベル関数または型／クラス名と一致させる（ファイル名は PascalCase を使用）。例: 関数 `fooBar` → `FooBar.hs`; 型／クラス `MyType` → `MyType.hs`。（日本語: ファイル名はトップレベルの関数名／クラス名と一致させること。例: 関数 `fooBar` → `FooBar.hs`、型 `MyType` → `MyType.hs`。）

## テスト
- 実行可能な仕様には `hspec` を使用する。
- テストは決定論的で焦点を絞ったものにする。
- ランタイム機能を拡張する前に、言語の振る舞いに対する受け入れテストを追加する。
- TDD の例（2026-02-17）：評価器用の失敗するユニットテストを追加（`EvalSpec`）、その後 `PythonHS.Evaluator.evalProgram` を実装してテストを通した — リポジトリにコミット済み。

## ツール・ユーティリティの実装方針
- コードベースの分析・検査・変換などの機能が必要になった場合は、**独立した executable（CLI）として実装する**ことを原則とする。
- ライブラリ関数として閉じず、`python-hs.cabal` に `executable` を追加し、`cabal run <tool-name>` で実行可能にする。
- 入出力はテキストまたは JSON とし、CI や他ツールからのパイプ利用を想定する。
- **よく使うコマンドは必ず CLI 化する。** `/tmp` 以下のadhocのシェルスリプトは恒久的なワークフローにしない。
  繰り返し実行する操作は、既存 CLI のフラグ/サブ機能として追加し、そこから呼び出すこと。
  例: CPython テストのバルク実行 → `run-cpython-test --bulk`（`--all` / `--jobs` / `--out` 付き）。
- 構造チェックと位置引数検出は `vendor/haskell-structure-lint` の `check-structure` / `detect-positional-args` を利用する。
- 検査ルールはリポジトリ直下の `structure-lint.json` で管理する。
- 実装例: `check-runner-case-coverage`（テストケース網羅性チェック）。

## 品質ゲート
- `cabal run quality-gate` が成功すること。以下を個別に実行する必要はない。
  - `cabal test`
  - `cabal run check-structure`
  - `ormolu --mode check $(git ls-files '*.hs')`
  - `hlint src app`
- `cabal run detect-positional-args -- src` を実行し、`function_declaration` カテゴリが0件であることを確認すること：
  - `check-structure` / `detect-positional-args` は `vendor/haskell-structure-lint` が提供し、`structure-lint.json` を自動で読み込む
  - 検出対象: **4つ以上**の引数を持つトップレベル関数
  - `PythonHS/VM/` 以下の内部DSLとして正当な関数は `structure-lint.json` の `skipFunctionPaths` で対象外にする
  - 単純な再帰パターン（`go [] target` / `go (x : xs) target` 等）は除外
  - `positional_record_con` / `tuple` は現在 `detect-positional-args` の検出対象外（推奨事項としては引き続きレコード構文・専用型を検討する）
- コンパイルに警告がないこと（警告が出たら修正してからコミットすること）

## リファクタリング指針
- レコード構文を積極的に使用し、データ構造の明確化と保守性向上を図る
- フィールド名によるアクセスを活用し、コードの可読性を高める
- レコード更新構文を使用して、状態変更を明示的に表現する
- パターンマッチングにおいてもレコード構文を利用し、フィールドの明示的な指定を行う
- コンパイル時の堅牢性向上のため、レコードのフィールドは常に名前付きでアクセスする
- **レコード型の初期化（コンストラクタ呼び出し）時は、必ず `{ field = value }` 形式のレコード構文を用いる。positional constructor application（例: `Foo a b c`）は禁止する。**
- **4つ以上の引数を持つ関数は、引数をレコード型にまとめて単一引数にリファクタリングすること。**
- 2〜3引数の関数も、文脈を読み取りにくい場合はレコード型を検討すること。
- **2つ以上の要素を持つタプル `(a, b)` は、専用のレコード型に置き換えること。**
- `cabal run detect-positional-args -- src` で `function_declaration` カテゴリが0件であることを確認し、違反があればレコード構文化してからコミットする。
