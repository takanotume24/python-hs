# 14 メンテナンス記録（5/5）とレコード構文リファクタリング（P45-P47）

[plans.md](../../plans.md) に戻る

以下は前のファイルからの続きです。

  - [x] P3開始: `elif` を lexer/parser/runner に追加（`if` の else-if 連鎖をサポート）
  - [x] P3継続: 複合代入 `+=` を追加（既存 `+` 型規則と Name error 規約を適用）
  - [x] P3継続: 複合代入 `-=` を追加（int専用、Name error 規約を適用）
  - [x] P3継続: 複合代入 `*=` を追加（int専用、Name error 規約を適用）
  - [x] P3継続: 複合代入 `/=` を追加（int専用、ゼロ除算は Value error）
  - [x] P3継続: 複合代入 `%=` を追加（int専用、ゼロ剰余は Value error）
  - [x] P3継続: 複合代入 `//=` を追加（int専用、ゼロ除算は Value error）
  - [x] P3継続: `True` / `False` / `None` リテラルを追加（print/比較の最小互換）
  - [x] P3継続: `None` を falsy として評価（if/while/not/and/or で 0 と同等扱い）
  - [x] P3継続: `None` 利用時のエラー互換を固定（`None + 1` と `len(None)` の型エラー文言）
  - [x] P3継続: `bool(...)` 組み込みを追加（int/None の最小truthiness変換）
  - [x] P3継続: 関数からグローバル変数の読み取りを許可（引数はローカル優先）
  - [x] P3継続: `bool(...)` を空文字/空リスト/空辞書でも評価可能に拡張
  - [x] P3継続: `if/while/not/and/or` を空文字/空リスト/空辞書でも評価可能に拡張
  - [x] P3継続: 関数スコープ互換テストを追加（引数優先解決と Name error 位置）
  - [x] P3継続: `global` 文を追加（キーワード認識・構文解析・実行時 no-op）
  - [x] P3継続: `pass` 文を追加（トップレベル/関数本体で no-op）
  - [x] P3継続: `pass` の制御構文内ケースを受け入れテストで固定（if/while/for）
  - [x] P3継続: 反復回数ガードを追加（while/for 2000回超で Value error）
  - [x] P3継続: インデント字句化を追加（`INDENT` / `DEDENT` の発行）
  - [x] P3継続: parser の suite 境界処理を修正（DEDENT 後に次文を継続可能化）
  - [x] P3継続: `if/elif/else` 複文後の後続文継続を parser/runner テストで固定
  - [x] P3継続: `elif` ブランチ内の入れ子条件分岐と後続文継続を parser/runner テストで固定
  - [x] P3継続: `while/for` ブランチ内の入れ子条件分岐と後続文継続を parser/runner テストで固定
  - [x] P3継続: インデント不整合（dedent不一致）の lexer/runner エラーを固定
  - [x] P3継続: `if/def` ヘッダ直後にボディ欠落時の parse エラー位置を parser/runner テストで固定
  - [x] P3継続: `while/for` ヘッダ直後にボディ欠落時の parse エラー位置を parser/runner テストで固定
  - [x] P3継続: トップレベル不正 `elif/else` ヘッダの parse エラー位置を parser/runner テストで固定
  - [x] P3継続: 先頭インデント不正入力（`  print 1`）の parse エラー位置を parser/runner テストで固定
  - [x] P3継続: `if/while` ヘッダ後に空行のみでボディ欠落する parse エラー位置を parser/runner テストで固定
  - [x] P3継続: 先頭タブ入力（`\tprint 1`）を空白として受理する現行挙動を lexer/runner テストで固定
  - [x] P3継続: 行頭以外のタブ区切り（`x\t=\t1`, `print\tx`）を空白として受理する現行挙動を lexer/runner テストで固定
  - [x] P3継続: 多段 `DEDENT`（`while/for/if` ネスト終了）後のトップレベル文継続を Runner 統合テストで固定
  - [x] P3継続: `if/while/for/def` ヘッダのコロン欠落時 parse エラー位置を parser/runner テストで固定
  - [x] P3継続: `update(dict, key, value)` を追加（既存キー更新/新規キー追加を eval/runner で固定）
  - [x] P3継続: `pop(list)` を追加（末尾要素返却、空リスト/型/引数個数エラーを eval/runner で固定）
  - [x] P3継続: `clear(list|dict)` を追加（空コレクション返却、型/引数個数エラーを eval/runner で固定）
  - [x] P3継続: `setdefault(dict, key, default)` を追加（既存キーは不変、未存在キーは追加、型/引数個数エラーを eval/runner で固定）
  - [x] P3継続: `pop(dict, key[, default])` を追加（キー存在時は値返却、未存在時はdefault返却/エラーを eval/runner で固定）
  - [x] 最新品質ゲート: `cabal test`（264 examples） / `cabal run check-structure` 成功
  - [x] CI改善: GitHub Actions に Cabal キャッシュ（`~/.cabal/packages`, `~/.cabal/store`, `dist-newstyle`）を追加
  - [x] P14 開始: VM 専用で `lambda` 式とリスト内包表記（単一 `for`）を導入
  - [x] P14 実装: `lambda` キーワード、`LambdaExpr`/`ListComprehensionExpr`、VM の `CreateLambda` / `BuildListComprehension` を追加
  - [x] P14 完了: `cabal test -j1`（727 examples）と `cabal run check-structure` 成功
  - [x] P15 開始: lambda 完全化（default引数・即時呼び出し・closure）と内包表記拡張（if句・ネストfor）
  - [x] P15 実装: `CallValueExpr`、`LambdaDefaultsExpr`、`ListComprehensionClausesExpr` と VM 実行系拡張を追加
  - [x] P15 完了: `cabal test -j1`（727 examples）と `cabal run check-structure` 成功
  - [x] P16 開始: 内包表記 完全化（複数 `if` / walrus `:=` / アンパックtarget / 非リーク）を VM 専用で開始
  - [x] P16 実装: `WalrusExpr`、`ColonAssignToken`、拡張内包 clause（targets + ifs）と VM 実行系（`DupTop` 含む）を導入
  - [x] P16 完了: `cabal test -j1`（739 examples）と `cabal run check-structure` 成功
  - [x] P17 開始: bytecode 対応（call側 `*args/**kwargs`・def側 `*args/**kwargs`・関数アノテーション受理）を VM 中心で開始
  - [x] P17 実装: call 引数展開 AST/Parser/VM 束縛拡張、def 可変引数束縛、parameter/return annotation 構文受理を追加
  - [x] P17 完了: `cabal test -j1`（741 examples）と `cabal run check-structure` 成功
  - [x] P18 開始: デコレータ（関数/クラス/複数/引数付き）を VM 専用で導入するスコープを開始
  - [x] P18 実装: `@` トークン、decorated stmt AST/Parser、VM デコレータ適用コンパイル、関数参照解決を追加
  - [x] P18 完了: `cabal test -j1`（747 examples）と `cabal run check-structure` 成功
- [x] P38 完了: `VMState`/`EnvState`/`ExceptionState`/`LoopState` のレコード構文定義を導入し、品質ゲート再通過
- [x] P45 開始: VM 実行系を定義済みレコード構文で実際に使用する徹底的リファクタリングを開始

## 現在のスコープ（P45: VM 実行系のレコード構文化）
- [x] P45 開始: VM 実行系を `VMState`/`EnvState`/`ExceptionState`/`LoopState` のレコード構文で明確化する
- [x] P45-1: `RunInstructions` の `execute` コールバックを `VMState -> Either String VMState` に変更
- [x] P45-2: `ExecuteOneInstruction` を `VMState` ベースに書き換え（型シグネチャ・全命令処理）
- [x] P45-3: `HandleRuntimeError` / `HandleExceptionInstruction` を `VMState` ベースに変更
- [x] P45-4: `ExecuteCallFunction` / `ExecuteCallValueFunction` を `VMState` ベースに変更
- [x] P45-5: `ExecuteDefineClassInstruction` / `ExecuteListComprehension` / `ExecuteUnpackToNames` / `ExecuteMatchPattern` を `VMState` ベースに変更
- [x] P45-6: `ApplyExceptionInstruction` / `ExecutePendingExceptionInstruction` / `ExecuteForNext` を `VMState` ベースに変更
- [x] P45-7: `InitVMState` / 各 helper のレコード構文を活用した更新を徹底
- [x] P45-8: 構造制約対応: VMState コンストラクションをコンパクト化し 200 行制約を維持
- [x] P45-9: 品質ゲート: `cabal test` / `cabal run check-structure` / warning 0 を再通過

## 現在のスコープ（P46: Parser/Compiler レコードパターンマッチ統一）
- [x] P46-1: `CompileProgram` の `Stmt` パターンマッチを `{field}` 構文に統一
- [x] P46-2: `TransformImportAliases` の `Stmt`/`Expr` パターンマッチを `{field}` 構文に統一
- [x] P46-3: `CollectExports` の `Stmt` パターンマッチを `{field}` 構文に統一
- [x] P46-4: `ResolveStarExportNames` の `Stmt` パターンマッチを `{field}` 構文に統一
- [x] P46-5: 品質ゲート: `cabal test` / `cabal run check-structure` / warning 0 を再通過

## 現在のスコープ（P47: 細部の位置パターンマッチ掃討）
- [x] P47-1: `EvalBinaryOp` の `IntValue n` → `IntValue {intValue = n}` に統一
- [x] P47-2: `IsTruthy` の位置パターンマッチをレコード構文に統一
- [x] P47-3: `ToForIterable` の位置パターンマッチをレコード構文に統一
- [x] P47-4: `GetitemValue` の位置パターンマッチをレコード構文に統一
- [x] P47-5: `SliceValue` の位置パターンマッチをレコード構文に統一
- [x] P47-6: その他の残存位置パターンマッチをレコード構文に統一（`MatchPatternBindings`, `ExecutePendingExceptionInstruction` など）
- [x] P47-7: 品質ゲート: `cabal test` / `cabal run check-structure` / warning 0 を再通過
