# 02 import 基盤・リファクタリング・VM クラス（P32-P67）

[plans.md](../../plans.md) に戻る

## 現在のスコープ（P32/P33: module object import 互換）
- [x] P32 完了: `Value` に `ModuleValue` を導入し、`print pkg` / `print pkg.sub` を VM/CLI で固定
- [x] P32 完了: `IsTruthy` / 出力 / 属性参照（`LookupNameWithAttr`）を `ModuleValue` 対応
- [x] P32 完了: warning 0 を維持した状態で `cabal test` / `cabal run check-structure` を再通過
- [x] P33 着手: `import pkg.sub as s` の module object 呼び出し回帰を失敗テスト先行で追加
- [x] P33 実装: `m = s; m.inc(4)` のような alias 再束縛後の呼び出しを VM runtime で解決
- [x] P33 継続: `x = pkg; x.sub.inc(4)` / `import pkg.sub.deep as d; d.inc(4)` を追加し module object 経路を回帰固定
- [x] P33 継続: `ResolveLocalImports` の dotted alias 依存（`pkg.sub` キー追加）を縮小し、module object 解決へ寄せる

## 現在のスコープ（P34: from-import / star import 互換）
- [x] P34 着手: `from pkg import *` の `__all__` 優先挙動を失敗テスト先行で追加
- [x] P34 実装: `ResolveLocalImports` の star import 展開で `__all__` を解釈し、公開名を制御
- [x] P34 構造制約対応: `ResolveStarExportNames` helper を分離し、`ResolveLocalImports` の行数制約を維持
- [x] P34 継続: `from pkg import name` の attribute/submodule 優先順位を追加回帰で固定（attribute 優先を CLI/VM テスト化）

## 現在のスコープ（P35: loader/cache 互換）
- [x] P35 着手: 2ノード/3ノード循環 import の失敗テストを CLI/VM に追加
- [x] P35 実装: `ResolveLocalImports.loadModule` で cache 先行登録を導入し、循環時は部分初期化 module を返却
- [x] P35 実装: 循環検出を即時エラー固定から「cache 参照優先」へ変更し、循環 import の決定的動作を確保
- [x] P35 品質ゲート: `cabal test` / `cabal run check-structure` / warning 0 を再通過

## 現在のスコープ（P36: stdlib loader 実装）
- [x] P36 着手: `json/pathlib/os` の最小実関数ケースを失敗テスト先行で追加
- [x] P36 実装: `CallStdlibBuiltin` を追加し、`json.dumps/loads` / `pathlib.Path` / `os.getcwd` を VM builtin 呼び出しで解決
- [x] P36 実装: `CallBuiltin` から stdlib builtin dispatch を追加し、marker 依存を段階縮退
- [x] P36 品質ゲート: `cabal test` / `cabal run check-structure` / warning 0 を再通過

## 現在のスコープ（P38: レコード構文によるリファクタリング）
- [x] P38 開始: レコード構文を用いた徹底的なリファクタリングを開始
- [x] P38 実装: `VMState` をレコード構文で明確化し、各フィールドに名前付きアクセスを導入
- [x] P38 実装: `EnvState` をレコード構文で明確化し、各フィールドに名前付きアクセスを導入
- [x] P38 実装: `ExceptionState` をレコード構文で明確化し、各フィールドに名前付きアクセスを導入
- [x] P38 実装: `LoopState` をレコード構文で明確化し、各フィールドに名前付きアクセスを導入
- [x] P38 品質ゲート: `cabal test` / `cabal run check-structure` / warning 0 を再通過

## 今後のリファクタリング候補
- [x] P39: `LexerError` のレコード構文による明確化（P38 時点で完了済み）
- [x] P40: `WithExit` のレコード構文による明確化（P38 時点で完了済み）
- [x] P41: `WithEntry` のレコード構文による明確化（P38 時点で完了済み）
- [x] P42: `ContextManager` のレコード構文による明確化（P38 時点で完了済み）
- [x] P43: `Token` のレコード構文による明確化（P38 時点で完了済み）
- [x] P44: `Position` のレコード構文による明確化（P38 時点で完了済み）
- [x] P45: VM 実行系のレコード構文による明確化（`VMState`/`EnvState`/`ExceptionState`/`LoopState` を VM 実行系で実際に使用する）
- [x] P46: Parser/Compiler 側のレコードパターンマッチ統一（`Stmt`/`Expr` の位置パターンマッチを `{field}` 構文へ統一）
- [x] P47: 細部の位置パターンマッチ掃討（`VM/EvalBinaryOp`, `IsTruthy`, `GetitemValue`, `SliceValue` など）
- [x] P48: VM 実行系のレコード構文適用による構造制約（200行/ファイル1関数）再整備
- [x] P49: Haskell コードベース内の positional argument 検出 CLI (`detect-positional-args`) を導入
  - [x] 失敗テスト先行: `DetectPositionalArgsSpec` を追加し、各カテゴリの検出を固定
  - [x] `haskell-src-exts` を用いた AST ベース検出実装
  - [x] JSON 出力フォーマット (`FormatViolationsJson`)
  - [x] 新規 executable `detect-positional-args` の追加
  - [x] 品質ゲート (`cabal test` / `cabal run check-structure` / warning 0) を再通過
  - [x] 検出精度向上: nullary constructor と builtin constructor (`Just`/`Left`/`Right` 等) を除外
  - [x] コンストラクタ適用式（`ConAppCategory`）を検出対象から除外（定義箇所のみ対象）
  - [x] `CheckStructureWarnings.hs` の残存タプルを `ExemptFileInfo` レコード型へ置き換え
  - [x] 自己分析結果: 0件（完全クリア）
  - [x] プレーンテキスト出力をデフォルトにし、`--json` フラグで JSON に切り替え可能
  - [x] `--exclude PATTERN` オプションでディレクトリスキャン時に特定パスを除外可能

## detect-positional-args プロジェクト全体分析結果（2026-07-05 最新）

### 分析概要
`cabal run detect-positional-args -- src` でプロジェクト全体を分析した結果:

| カテゴリ | 件数 | 備考 |
|---|---|---|
| `positional_record_con` | **0件** | レコード構文化完了 ✅ |
| `function_declaration` | **57件** | 2+引数関数。Parser/VM/Evaluator/CLIに広く分散 |
| `tuple` | **541件** | 2要素タプルが大半。戻り値分解・一時パターンが中心 |
| **合計** | **598件** | テストコード（test/）を除く |

### positional_record_con の経緯
- 2026-07-04: Parser ディレクトリ一括対応（119件→0件）
- 2026-07-04: Evaluator ディレクトリ一括対応（0件確認）
- 2026-07-05: VM Compiler 小〜中規模ファイル一括対応（210件→81件）
- 2026-07-05: VM Compiler 主要ファイル対応（CompileExprAt/CompileProgram）
- 2026-07-05: 主要4ファイル（CallCollectionBuiltin/EvalBinaryOp/CallMathBuiltin/ParseStatement）
- 2026-07-05: 残存14ファイル一括対応。 **src全体で0件を達成** ✅

### function_declaration の内訳（57件）
- Parser 系: `parseStatement`, `parseClassStmt`, `parseIfTail`, `parseComprehensionTail` など（15ファイル）
- Evaluator 系: `exitContextManager`, `enterContextManager`, `evalBuiltinExpr`, `evalExprBinary` など（4ファイル）
- VM 系: `compileExprAt`, `compileProgram`, `compileWithStmt`, `compileMatch` など多数
- CLI 系: `runFile` など

### tuple の内訳（541件）
- VM コンパイラ戻り値分解 `(code, endIndex)` — 数十箇所（CompileExprResult を導入済みで削減済み）
- Parser の戻り値 `(Stmt, [Token])` — 数十箇所
- Evaluator の env/fenv ペア — 数箇所
- CLI の env/output タプル — 数箇所
- `forM` / `mapM` の結果分解 `(value, rest)` — 多数

## 現在のスコープ（P54: function_declaration 段階的削減）
- [x] P54 開始: function_declaration（57件）をレコード型にまとめるリファクタリングを開始
- [x] P54-1: Parser 系 function_declaration（15ファイル）— 各 Config 型を導入し2引数を1引数に
- [x] P54-2: Evaluator 系 function_declaration（4ファイル）— `EvalExprInput` / `EvalStmtInput` 型を検討
- [x] P54-3: VM 系 function_declaration — `CompileExprInput` / `CompileStmtInput` 型を検討
- [x] P54-4: CLI 系 function_declaration — `RunFileInput` 型を検討

## 現在のスコープ（P55: tuple 段階的削減）
- [x] P55 開始: tuple（541件）を専用レコード型に置き換えるリファクタリングを開始
- [x] P55-1: Parser の `(Expr, [Token])` 戻り値 — `ParseResult` レコード型を検討
- [x] P55-2: VM コンパイラの残存タプル — `CompileExprResult` で未対応の箇所を確認
- [x] P55-3: Evaluator の env/fenv ペア — `EvalContext` レコード型を検討
- [x] P55-4: `forM` / `mapM` の結果分解 — 個別対応が必要な箇所を特定

## 現在のスコープ（P56: VM class method binding 拡張）
- [x] P56 開始: `@staticmethod` / `@classmethod` によるメソッド束縛制御を VM に導入
- [x] P56-1: `@staticmethod` サポート — クラス・インスタンス経由で self を束縛せず呼び出し
- [x] P56-2: `@classmethod` サポート — クラス・インスタンス経由で cls を第1引数に束縛
- [x] P56-3: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P57: VM class attributes）
- [x] P57 開始: クラス本体におけるメソッド以外の文（クラス変数）を VM でサポート
- [x] P57-1: クラス本体の代入文を収集し、`ClassValue` に属性として保持
- [x] P57-2: クラス属性の参照（`A.x`）と更新（`A.x = ...`）を実装
- [x] P57-3: インスタンスからのクラス属性フォールバック参照（`a.x`）を実装
- [x] P57-4: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P58: VM class attribute inheritance）
- [x] P58 開始: クラス属性を単一継承で解決できるように VM を拡張
- [x] P58-1: `B.x` / `b.x`（`class B(A): pass`）で `A` のクラス属性を参照
- [x] P58-2: サブクラルでオーバーライドしたクラス属性を優先（`class B(A): x = 2`）
- [x] P58-3: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P59: VM class attribute access from methods）
- [x] P59 開始: メソッド本体からクラス属性を参照できるように回帰テストで固定
- [x] P59-1: `self.x` でインスタンスメソッドからクラス属性を参照
- [x] P59-2: `cls.x` でクラスメソッドからクラス属性を参照
- [x] P59-3: 継承・オーバーライドしたクラス属性をメソッド内から参照
- [x] P59-4: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P60: VM instance attribute shadowing）
- [x] P60 開始: インスタンス属性がクラス属性をシャドウイングする挙動を VM で固定
- [x] P60-1: `a.x = 2` でインスタンス属性を作成し、`a.x` は `2` を返す
- [x] P60-2: `A.x` はクラス属性のまま変化しないことを確認
- [x] P60-3: 他のインスタンスには影響しないことを確認
- [x] P60-4: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P61: VM class attribute reassignment visibility）
- [x] P61 開始: クラス属性の再束縛がインスタンスから見えることを回帰テストで固定
- [x] P61-1: `A.xs = append(A.xs, 1)` 後に `a.xs` / `b.xs` が更新後の値を返す
- [x] P61-2: `@classmethod` 内で `cls.xs = append(cls.xs, x)` した場合もインスタンスから反映される
- [x] P61-3: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P62: VM class attribute cross-reference and shadowing interactions）
- [x] P62 開始: クラス属性同士の参照・外部変数参照・シャドウイング相互作用を回帰テストで固定
- [x] P62-1: クラス属性 `y = x + 1` のように他のクラス属性を参照して定義
- [x] P62-2: クラス属性がグローバル変数を参照して定義
- [x] P62-3: インスタンス属性でシャドウイング後、クラス属性を変更してもインスタンス属性は上書きされない
- [x] P62-4: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P63: VM class attribute / method override precedence）
- [x] P63 開始: 継承時のクラス属性とメソッドの優先順位を回帰テストで固定
- [x] P63-1: サブクラスのメソッドが親クラスのクラス属性を上書き
- [x] P63-2: サブクラスのクラス属性が親クラスのメソッドを上書き
- [x] P63-3: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P64: VM augmented assignment on attributes）
- [x] P64 開始: 属性パスに対する複合代入（`A.x += 1` / `a.x += 1`）を VM でサポート
- [x] P64-1: パーサに `obj.attr += expr` の各演算子ケースを追加
- [x] P64-2: クラス属性 / インスタンス属性 / classmethod 内 `cls.x` に対する `+=` をテスト
- [x] P64-3: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P65: VM delete on attributes）
- [x] P65 開始: 属性パスに対する `del`（`del A.x` / `del a.x`）を VM でサポート
- [x] P65-1: 字句解析に `DelToken` を追加し、`del` をキーワードとして認識
- [x] P65-2: AST / パーサ / コンパイル / 実行に `DeleteStmt` / `DeleteName` を追加
- [x] P65-3: クラス属性 / インスタンス属性 / classmethod 内 `cls.x` の削除をテスト
- [x] P65-4: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P66: VM UnboundLocalError）
- [x] P66 開始: 関数内で代入がある名前はローカル変数とみなし、代入前の参照をエラーにする
- [x] P66-1: `UnboundLocalValue` センチネルを導入し、ローカル変数を未束縛状態で初期化
- [x] P66-2: `LoadName` 時にセンチネルを検出して `UnboundLocalError` を返す
- [x] P66-3: 関数コンパイル時にローカル宣言を収集し、センチネル初期化コードを挿入
- [x] P66-4: `global` 宣言を AST から収集し、ローカル判定から除外する `CollectFunctionGlobalStmtDecls` を追加
- [x] P66-5: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P67: VM local variable remains local after del）
- [x] P67 開始: 関数内で `del x` した後も `x` はローカル変数のままとし、再参照を `UnboundLocalError` にする
- [x] P67-1: `ExecuteDeleteName` で関数スコープのローカル名削除後に `UnboundLocalValue` センチネルを再挿入
- [x] P67-2: 削除後の再参照で `UnboundLocalError` になるケースを `RunSourceVmSpec` に追加
- [x] P67-3: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）
