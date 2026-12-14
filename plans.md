# 実装計画

## 現在の到達点
- [x] マイルストーン 0: プロジェクト初期設定
- [x] マイルストーン 1: レキサー
- [x] マイルストーン 2: AST + パーサ
- [x] マイルストーン 3: 評価器
- [x] マイルストーン 4: REPL + ランナー
- [x] マイルストーン 5: 受け入れ

## 方針転換（CPython互換優先）
- [x] 開発方針を「MVPスコープ維持」から「可能な限りCPython互換を目指す」へ切替
- [x] 優先対象を言語セマンティクス互換（名前解決/属性解決/実行順）に設定
- [x] C1: 名前解決セマンティクス互換（LEGB/NameError境界/既存回帰増強）
- [x] C2: 属性解決・呼び出しセマンティクス互換（attribute lookup/bound method/MRO）
- [x] C3: 実行順・評価順互換（引数評価順/短絡/副作用/例外優先順位）
- [x] C4: import/runtime セマンティクス補強（module初期化可視性/sys.modules 相当）
- [x] C5: ドキュメント非MVP化（README/plans を互換ギャップ駆動へ更新）

## 現在のスコープ（P4: 仕様整合と品質維持）
- [x] P3 までの機能実装と仕様固定を完了
- [x] 反復上限仕様を `2000` で統一（plans / README / テスト / 実装の整合確認）
- [x] 反復上限の境界テストを明確化（`2000` は成功、`2001` は `Value error`）
- [x] P4 開始記録をメンテナンス履歴へ反映
- [x] テスト可読性改善: `RuntimeErrorSpec` の関数呼び出し引数エラー巨大ケースを仕様単位へ分割
- [x] `float` 最小導入（literal: `1.23` / `1.` / `.5` / 指数表記、演算: `/` 実数除算・`//` 床除算、混在比較の暗黙昇格）
- [x] `float` 導入に伴う既存仕様差分の明文化（`/` 系期待値更新、表示規約、ゼロ除算エラー整合）

## 現在のスコープ（P20: 高優先機能バックログ整理）
- [x] P20 開始: 未対応機能を「実装優先度」で再整理するスコープを開始
- [x] 優先度方針を固定（ユーザー価値 / 実装リスク / 既存VM基盤との接続容易性）
- [x] P0-1 を `汎用 import 拡張` として確定（`math`/ローカル `.py` 以外への導線拡張）
- [x] P0-1 実装: 失敗テスト先行で import 解決対象・探索順・エラー規約を固定（`pkg/__init__.py` 解決を追加）
- [x] P0-2 を `高度な例外処理` として確定（型指定 `except` など）
- [x] P0-2 実装: 失敗テスト先行で `except <Type> as <name>` と複数節の選択規則を導入（`RuntimeError/TypeError/...` を型名にマップ）
- [x] P1-1 を `match/case 互換拡張` として確定（既存MVP差分の穴埋め）
- [x] P1-1 実装: `Pattern` / VM 実行の不足ケースを parity テストで固定（`as-pattern` を parser/VM 実装へ追加）
- [x] P1-2 を `一般メソッド解決拡張` として確定（組み込み糖衣以外）
- [x] P1-2 実装: インスタンス属性/メソッド探索規則を最小導入（`x.method` の bound method 参照と呼び出しを追加）
- [x] P2 を `RuntimeErrorSpec 分割` として確定（保守性改善）
- [x] P2 実装: 巨大ケースを仕様単位へ分割し、テスト名を責務ごとに再編

## 現在のスコープ（P21: match/case 互換追加）
- [x] P21 開始: `match/case` の mapping pattern 互換を段階拡張
- [x] P21 実装: parser/AST/VM に mapping pattern `**rest` capture を追加
- [x] P21 実装: `match {"k": v, **rest}` の値束縛と残余辞書束縛を VM テストで固定

## 現在のスコープ（P22: class 属性経由メソッド参照）
- [x] P22 開始: `A.f` / `B.f`（継承含む）のクラス属性経由メソッド参照を VM で拡張
- [x] P22 実装: `LookupNameWithAttr` に `ClassValue` 経路を追加し、関数参照を返却
- [x] P22 実装: `f = A.add; f(A(), 2)` / `g = B.f; g(B())` を VM テストで固定

## 現在のスコープ（P23: 汎用 import 拡張フェーズ2）
- [x] P23 開始: package 配下 submodule の import 互換を VM で拡張
- [x] P23 実装: `import pkg.sub` を CLI/VM テストで固定
- [x] P23 実装: `from pkg import sub`（submodule 値の参照）を解決可能化
- [x] P23 実装: `from pkg.sub import fn as f` を package module でも解決可能化
- [x] P23 実装: `ResolveLocalImports` の from-import 解決で、export 未定義名を `pkg.<name>` submodule として再解決する経路を追加
- [x] P23 構造制約対応: `FindModuleFile` を分離し、`ResolveLocalImports` の行数制約を維持
- [x] 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P24: 汎用 import 拡張フェーズ3）
- [x] P24 開始: 深い package submodule import の互換を確認・固定するスコープを開始
- [x] P24 実装: `import pkg.sub.deep` を CLI/VM テストで固定
- [x] P24 実装: `from pkg.sub import deep` を CLI/VM テストで固定
- [x] P24 実装: `from pkg.sub.deep import fn as f` を CLI/VM テストで固定
- [x] P24 実装: 深い submodule 代表ケースが既存 `ResolveLocalImports` 実装で通ることを回帰として固定
- [x] P24 ドキュメント整合: README の import 対応範囲を実装現状（math/dataclasses/local/package/submodule）へ更新

## 現在のスコープ（P25: from-import エラー互換）
- [x] P25 開始: `from ... import ...` 未解決時のエラー文言を互換寄りに整えるスコープを開始
- [x] P25 実装: `from pkg import missing` / `from pkg.sub import missing` の失敗テストを追加
- [x] P25 実装: `ResolveLocalImports` の from-import で、member が export でも submodule でもない場合は `Import error: name not found <name> in <module>` を返すよう更新
- [x] P25 実装: submodule が存在するケース（`from pkg.sub import deep` など）は従来どおり解決されることを回帰で確認

## 現在のスコープ（P26: import 構文完全化）
- [x] P26 開始: import 構文の未対応（relative / star / 括弧付き from-import / 末尾カンマ）を parser で受理するスコープを開始
- [x] P26 実装: `FromImportStmt` に relative level を追加（`FromImportStmt Int [String] ...`）
- [x] P26 実装: parser に `from . import x` / `from ..pkg import y` を追加
- [x] P26 実装: parser に `from pkg import *` を追加
- [x] P26 実装: parser に `from pkg import (a, b as c,)` を追加
- [x] P26 実装: VM 実行時の未実装機能（relative / star）を明示エラー化

## 現在のスコープ（P27: module 参照互換の段階導入）
- [x] P27 開始: `import pkg.sub` 後の `pkg.sub` 参照互換を先行導入
- [x] P27 実装: `import pkg.sub` 後に `pkg.sub.inc(...)` を呼べる CLI/VM テストを追加
- [x] P27 実装: `ResolveLocalImports` の module alias に dotted module key（`pkg.sub`）を追加し、receiver 解決を拡張
- [x] P27 補足: 現実装では `pkg.sub` 参照互換を先行し、`pkg` module object 自体の完全互換は後続フェーズへ分離

## 現在のスコープ（P28: relative import 解決）
- [x] P28 開始: relative import を resolver で段階導入
- [x] P28 実装: module 解決時に package path コンテキストを保持（`__init__.py` と module file を区別）
- [x] P28 実装: `from . import x` / `from ..pkg import y` の target module path 解決を導入
- [x] P28 実装: エントリスクリプト直下の relative import に対して `relative import with no known parent package` を返す

## 現在のスコープ（P29: star import）
- [x] P29 開始: `from pkg import *` の最小互換を導入
- [x] P29 実装: export map から先頭 `_` を除外して call/ident alias へ展開
- [x] P29 実装: star import の CLI/VM ケースを追加して回帰固定

## 現在のスコープ（P30: import ローダ一般化の最小段階）
- [x] P30 開始: builtin import モジュール判定を共通化
- [x] P30 実装: `math` / `dataclasses` / `os` / `json` / `pathlib` を builtin import module として統一管理
- [x] P30 実装: `import os` marker module 受理ケースを CLI/VM テストで固定
- [x] P30 構造制約対応: import helper 群を責務別モジュールへ分割（1ファイル1トップレベル関数制約を維持）

## 現在のスコープ（P5: VM基盤導入・並行運用）
- [x] P5 開始: AST評価器と並行して最小VM経路を追加する方針を開始
- [x] VM縦スライス1: `runSourceVm` を追加（lex/parse/compile/execute）
- [x] VM縦スライス1: 最小命令セット（定数push, load/store, add, print, halt）を導入
- [x] VM縦スライス1: 失敗テスト先行で `RunSourceVmSpec` を追加し、最小成功系/未対応文の失敗系を固定
- [x] VM縦スライス2: 制御構文（`if` / `while`）向けジャンプ命令とコンパイルを導入
- [x] VM縦スライス3: 関数呼び出し向け frame/call 命令を導入
- [x] VM縦スライス4: `float`・算術/比較・論理二項演算（`and`/`or`）をVM式評価へ導入
- [x] VM縦スライス5: `and` / `or` を厳密短絡評価へ更新（右辺副作用を抑止）
- [x] VM縦スライス6: 単項演算（`UnaryMinus` / `not`）をVM式評価へ導入
- [x] VM縦スライス7: `for` 文（`int/list/dict` 反復）をVM実行へ導入
- [x] VM縦スライス8: `break` / `continue` と反復上限ガード（2000）をVMへ導入
- [x] VM縦スライス9: `global` 文と複合代入（`+= -= *= /= %= //=`）をVMへ導入
- [x] VM縦スライス10: `len` / `bool` / `range` 組み込みをVM `CallFunction` 経路へ導入
- [x] VM縦スライス11: `append` / `sort` / `reverse` 組み込みをVM `CallFunction` 経路へ導入
- [x] VM縦スライス12: `remove` / `insert` / `pop` 組み込みをVM `CallFunction` 経路へ導入
- [x] VM縦スライス13: `clear` / `keys` / `get` / `update` / `setdefault` / `values` / `items` 組み込みをVM `CallFunction` 経路へ導入
- [x] VM縦スライス14: `runSource` と `runSourceVm` の parity テスト（MVPサブセット）を追加
- [x] VM縦スライス14: parity 対象を float / method-call style builtin / lexer-parse error まで拡張
- [x] VM縦スライス14: parity ケースを 20 件へ拡張（truthiness/global-pass/インデント複文/辞書順序/追加 runtime error）
- [x] VM縦スライス15: `runFile` に実行エンジンスイッチ（`PYTHON_HS_RUNNER_ENGINE=ast|vm`）を導入
- [x] VM縦スライス15: REPL経路は `vm` 指定時に未対応メッセージを返す保護動作を導入
- [x] VM縦スライス16: default 引数付き関数定義/呼び出しをVMで実行可能化
- [x] VM縦スライス17: keyword 引数付き関数呼び出し（ユーザー定義関数）をVMで実行可能化
- [x] VM縦スライス18: keyword 引数エラー系（duplicate/unexpected/multiple values/builtin keyword拒否）のVM回帰とparityを拡張
- [x] VM縦スライス19: keyword 引数の優先順位互換（builtin keyword拒否の先行判定、duplicate検出順）をVMで整合
- [x] VM縦スライス20: keyword 優先順位ケース（method-style builtin / unexpected vs multiple values / source-order）のparityを拡張
- [x] VM縦スライス21: default競合ケース（default内builtin keyword競合・count mismatch優先・default評価位置）のparityを拡張
- [x] VM縦スライス22: default参照/位置ケース（Name error位置・composite default・leftmost評価順）のparityを拡張
- [x] VM縦スライス23: `RunnerEdge` keyword残件（duplicate/unexpected/multiple values の優先順位・source-order）を parity/VM spec へ移植
- [x] VM縦スライス24: keyword 由来の parse 境界（mixed順序, `*`/`**` 展開, `*args`/`**kwargs`, keyword-only/positional-only separator）を parity/VM spec へ移植
- [x] VM縦スライス25: type annotation 由来の parse 境界（parameter annotation / return annotation）を parity/VM spec へ移植
- [x] VM縦スライス26: 非keyword parse 境界（header body欠落・standalone `elif/else`・先頭インデント・colon欠落）を parity/VM spec へ移植
- [x] VM縦スライス27: lexer 境界（unexpected character・dedent不整合・tab受理）を parity/VM spec へ移植
- [x] VM縦スライス28: `RunnerEdge` 関数/スコープ境界（暗黙return値・global関数全域適用・count mismatch補完）を parity/VM spec とVM実装へ反映
- [x] VM縦スライス29: `RunnerEdge` 統合成功系残件（if/elif/while代表スクリプト・`update({}, 1)`）を parity/VM spec へ移植
- [x] VM縦スライス30: `RunnerEdge` 前半エッジ残件（unary minus詳細・method-call位置エラー・builtin count mismatch位置・for range/list/dict）を parity/VM spec へ移植
- [x] VM縦スライス31: `RunnerEdge` との差分機械抽出で判明したVM欠落4件（default参照Name error 2件・keyword評価優先2件）を `RunSourceVmSpec` へ追補
- [x] VM縦スライス32: Haskell製 `check-runner-case-coverage` を追加（`RunnerEdge`/parity/VM 3ファイル比較、欠落ケースと件数を出力）
- [x] VM縦スライス33: `nix flake check` に `check-runner-case-coverage` を統合し、Nix経路で parity 欠落検査を自動実行
- [x] VM縦スライス34: interactive REPL executable テストの `python-hs` 解決を `Paths_python_hs.getBinDir` ベースへ変更し、`PYTHON_HS_SKIP_INTERACTIVE_REPL_TESTS` に依存しない実行へ移行

## 現在のスコープ（P6: REPL VMパリティ）
- [x] P6 開始: REPL の `vm` 未対応ガードを撤廃し、AST/VM 並行運用を REPL へ拡張する
- [x] 失敗テスト先行: `replEvalLines` の `PYTHON_HS_RUNNER_ENGINE=vm` で状態保持（代入→参照）を固定
- [x] REPL VM縦スライス1: `replEvalLines` に VM 実行経路を追加（逐次入力・ブロック確定・EOF flush）
- [x] REPL VM縦スライス1: `startRepl` に VM 実行経路を追加（対話入力・エラー継続）
- [x] REPL VM縦スライス1: 品質ゲート（`cabal test` / `cabal run check-structure`）を再実行
- [x] 品質ゲート強化: `check-runner-case-coverage` を欠落検出時に `exitFailure` する実質ゲートへ更新
- [x] REPL VM縦スライス2: VM REPL の単発式入力（例: `1 + 2`）を受理し、出力を返す
- [x] CLI縦スライス: `python-hs --engine ast|vm [file]` を追加し、REPL/ファイル実行でエンジン指定を受理
- [x] 品質ゲート強化: `check-runner-case-coverage` 実行バイナリの終了コード（欠落あり失敗 / 欠落なし成功）を統合テストで固定
- [x] ドキュメント整合: README に `cabal run python-hs -- --engine vm`（`--` 区切り必須）を追記
- [x] REPL VM縦スライス3: 単発式入力の表示を repr 互換化（string/list/dict を AST REPL と同形式で表示）

## 現在のスコープ（P7: VM数学機能MVP）
- [x] P7 開始: 今後の新機能は VM 実装のみを対象とし、AST 側への同等機能追加はスコープ外とする
- [x] 失敗テスト先行: `import math`（最小）と `math.sqrt/sin/cos/tan/log/exp/pi/e` の VM ケースを追加
- [x] 失敗テスト先行: 任意精度整数（巨大整数リテラル/演算）の VM ケースを追加
- [x] `import math` の最小構文を lexer/parser/AST に導入（専用MVP導線、汎用importは後続）
- [x] VM 実装: `IntValue` を `Integer` へ置換し、算術・比較・builtin の整合を取る
- [x] VM 実装: `math` 組み込みの最小セット（`sqrt/sin/cos/tan/log/exp/pi/e`）を追加
- [x] 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）
- [x] CI修正: `RunnerCaseCoverageReportSpec` 実行時に `check-runner-case-coverage` 実行ファイルを解決できるよう、test-suite の `build-tool-depends` に `python-hs:check-runner-case-coverage` を追加

## 現在のスコープ（P8: VM import 拡張）
- [x] P8 開始: import を VM 実行系で拡張する（AST 評価器は今回スコープ外）
- [x] 失敗テスト先行: `import x` / `import x as y` / `from x import y` / `from x import y as z` の lexer/parser ケースを追加
- [x] 失敗テスト先行: VM/CLI で `math` 組み込み + ローカル `.py` import ケースを追加
- [x] 構文拡張: `from` / `as` / dotted module path を parser/AST へ導入
- [x] VM 実装: import 解決器（探索パス配列、初回実行キャッシュ、循環 import エラー）を導入
- [x] 仕様固定: `math` は組み込み、その他はローカル `.py` を解決
- [x] 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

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

## 現在のスコープ（P68: VM exception alias scoping）
- [x] P68 開始: `except ... as e` で束縛した例外別名 `e` を except ブロック終了時に解除する
- [x] P68-1: `CompileTryExcept` で except 本体の後に `DeleteName e` を挿入
- [x] P68-2: モジュールレベル・関数内の両方で、ブロック後の `e` 参照が NameError / UnboundLocalError になるケースを追加
- [x] P68-3: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P69: VM exception catch-all）
- [x] P69 開始: `except Exception` / `except BaseException` を全例外の基底クラスとして扱う
- [x] P69-1: 例外型名のマッチングに `Exception` / `BaseException` の catch-all 経路を追加
- [x] P69-2: `UnboundLocalError` を例外型名としてマッピング
- [x] P69-3: catch-all を使う `RunSourceVmSpec` テストを追加
- [x] P69-4: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P70: VM top-level expression statements）
- [x] P70 開始: `f()` のようなトップレベル式文を受理する
- [x] P70-1: `ExprStmt` を AST / parser / compile / 実行に追加
- [x] P70-2: `PopTop` を VM 命令として追加し、式の値を捨てる
- [x] P70-3: `ExecuteStackInstruction` を分割し、例外ハンドラの行数制約超過を解消
- [x] P70-4: 実行結果の潤滑性を `RunSourceVmSpec` で固定
- [x] P70-5: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P71: VM top-level expression statements (attribute access)）
- [x] P71 開始: 属性アクセスのようなトップレベル式文も受理する
- [x] P71-1: `ParseCallStatement` で属性アクセス式文（`A.x`）を受理する
- [x] P71-2: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P72: VM attribute errors）
- [x] P72 開始: 属性解決の失敗を `Attribute error:` として報告し、`except AttributeError` で捕捉できるようにする
- [x] P72-1: `LookupNameWithAttr` を属性解決エラーを返すように更新
- [x] P72-2: `except AttributeError` を `Attribute error:` 系エラーに対応させる
- [x] P72-3: 既存の `del A.x` / `del cls.x` テストを新しいエラー文言に更新
- [x] P72-4: `AttributeError` の捕捉ケースを `RunSourceVmSpec` に追加
- [x] P72-5: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P73: VM nested function closure）
- [x] P73 開始: ネストした `def` が外側のローカル変数を読めるようにする（読み取り専用クロージャ）
- [x] P73-1: 外側スコープのローカル変数を closure として capture する `CreateLambda` 経路を VM コンパイルに追加
- [x] P73-2: ネスト関数を `CreateLambda` + `StoreName` で内側スコープへ登録する
- [x] P73-3: `RunSourceVmSpec` にクロージャ読み出しケースを追加
- [x] P73-4: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P74: VM top-level expression statements generalization）
- [x] P74 開始: トップレベル式文の受理条件を一般化する（パーサ等で式文が受理される範囲を広げる）
- [x] P74-1: `ParseCallStatement` を `ParseExprStatement` に改名し、受理範囲を明確化
- [x] P74-2: 呼び出し・属性アクセス式文の受理条件を統一
- [x] P74-3: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P75: VM assert statement）
- [x] P75 開始: `assert` 文をパーサ・コンパイル・実行に追加する
- [x] P75-1: `AssertStmt` を AST / parser / compile / 実行に追加
- [x] P75-2: `AssertTop` を VM 命令として追加し、失敗時に `AssertionError` を発生させる
- [x] P75-3: `except AssertionError` を `Assertion error:` 系エラーに対応
- [x] P75-4: 品質ゲート再実行（`cabal test` / `cabal run check-structure` / warning 0）

## 現在のスコープ（P76: VM multiple except types）
- [x] P76 開始: `except (TypeError, RuntimeError):` の複数例外型対応
- [x] P76-1: `ExceptSuite.exceptSuiteType` を `Maybe [String]` に変更
- [x] P76-2: パーサが単一型名・括弧付き型名リスト・`as` エイリアス（任意）をパース
- [x] P76-3: `MatchExceptionType` 命令を `Maybe [String]` に対応し、いずれかの型名一致で捕捉
- [x] P76-4: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P77: VM try/except/else と例外ディスパッチャの再設計）
- [x] P77 開始: `try/except/else` の `else` 節を VM でサポートする
- [x] P77-1: parser / AST に `TryExceptStmt` の `tryExceptStmtElseBody` フィールドを追加
- [x] P77-2: `CompileTryExcept` で `else` 節を命令列へコンパイル（`PopExceptionHandler` 後に `else` を実行）
- [x] P77-3: `RunInstructions` のループを「1 命令ずつ実行して次状態を再帰」する形へ再設計
- [x] P77-4: 例外ハンドラ変更命令（`PushExceptionHandler` / `PushFinallyHandler` / `PushWithHandler` / `PopExceptionHandler`）を、内部で `execute` を呼ばず `Right 次状態` を返す形に統一
- [x] P77-5: 制御命令・算術・スタック等の tail-call `execute` を `Right 次状態` に置き換え、古い handler スタックで誤再ディスパッチしないようにする
- [x] P77-6: `ReturnTop` / `Halt` をループ停止条件として扱い、サブ実行（引数評価・関数本体）が正しく終端するようにする
- [x] P77-7: `RunInstructionsTrace` を新ループに合わせ更新
- [x] P77-8: `RunSourceVmSpec` の `else` 節で発生したエラー位置を正しい行番号（`6:3`）に更新
- [x] P77-9: `RunInstructionsSpec` を追加し、pop 後の raise・typed except 複数節・tracer 一致を回帰固定
- [x] P77-10: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P78: VM 例外処理の回帰強化）
- [x] P78 開始: P77 のディスパッチャ再設計後に nested try / function call / except 節内再送出の網羅を強化
- [x] P78-1: `RunSourceVmSpec` に inner handler が一致しない nested try を outer handler が捕捉するケースを追加
- [x] P78-2: `RunSourceVmSpec` に inner handler が一致する nested try ケースを追加
- [x] P78-3: `RunSourceVmSpec` に関数呼び出し内で発生したエラーを呼び出し元の `try/except` が捕捉するケースを追加
- [x] P78-4: `RunSourceVmSpec` に `try/except` 内で `return` する関数ケースを追加
- [x] P78-5: `RunSourceVmSpec` に `except` 節内で再送出されたエラーが伝播するケースを追加
- [x] P78-6: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P79: VM 組み込み例外クラスの最小対応）
- [x] P79 開始: `raise ValueError("msg")` 形式の組み込み例外クラスを VM でサポートする
- [x] P79-1: `Value` に `ExceptionValue { exceptionValueClass, exceptionValueMessage }` を追加
- [x] P79-2: `ExceptionClassToPrefix` を追加し、クラス名からエラー接頭辞への対応を一元化
- [x] P79-3: `CallExceptionClassBuiltin` / `CallExceptionClassBuiltinConfig` を追加し、`ValueError(...)` 等の呼び出しを `ExceptionValue` として構築
- [x] P79-4: `RaiseTopError` / `RaiseTopErrorConfig` を追加し、`ExceptionValue` 発生時にクラス対応のエラー文字列を生成
- [x] P79-5: `ExecuteCallFunction` のフォールバック経路に組み込み例外クラス構築を組み込む
- [x] P79-6: `ValueToOutput` / `ValueToReplOutput` / `IsTruthy` に `ExceptionValue` のケースを追加
- [x] P79-7: `RunSourceVmSpec` に `raise ValueError(...)` の発生・捕捉・非一致伝播ケースを追加
- [x] P79-8: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P80: VM 組み込み例外クラスの網羅的対応）
- [x] P80 開始: P79 で作った `ExceptionValue` 機構を `ValueError` 以外の主要組み込み例外クラスに拡張
- [x] P80-1: `RunSourceVmSpec` に `TypeError` / `NameError` / `AttributeError` / `except Exception` / `except BaseException` のテストを追加
- [x] P80-2: 既存の `ExceptionClassToPrefix` / `CallExceptionClassBuiltin` / `RaiseTopError` が `ValueError` 以外の組み込み例外クラスにも自然に対応していることを確認
- [x] P80-3: 追加した全例外クラステストが個別に PASS
- [x] P80-4: 全テストが PASS（936 examples, 0 failures）
- [x] P80-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P81: VM 例外エイリアス束縛と bare raise）
- [x] P81 開始: `except ... as e` で例外オブジェクトを束縛し、bare `raise` で再発生できるようにする
- [x] P81-1: `RaiseStmt` の `raiseStmtExpr` を `Maybe Expr` に変更し、bare raise を AST レベルで表現
- [x] P81-2: `ParseRaiseStmt` / `ParseRaiseStmtConfig` を追加し、パーサーを 200 行以下に保ちながら bare raise を解析
- [x] P81-3: 既存の alias テストを「例外オブジェクト（発生時の値）が束縛される」 semantics に更新
- [x] P81-4: `RaiseTop` / `HandleRuntimeError` で `__python_hs_pending_except_value__` に生の例外値を保存
- [x] P81-5: `LoadPendingException` を生の例外値をロードするように変更
- [x] P81-6: bare raise を `RaisePendingException` 命令としてコンパイルし、元の例外を再発生
- [x] P81-7: `ValueToOutput` で `ExceptionValue` の出力をメッセージ部分にする（`print e` で `boom`）
- [x] P81-8: `RunSourceVmSpec` / `ParseProgramSpec` に `except ... as` と bare raise のテストを追加
- [x] P81-9: 全テスト PASS（939 examples, 0 failures）
- [x] P81-10: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P82: ユーザー定義例外クラスの raise）
- [x] P82 開始: ユーザー定義クラスのインスタンスを `raise` して `ClassName: message` 形式のエラーにできるようにする
- [x] P82-1: `RaiseTopError` に `InstanceValue` のケースを追加し、`message` 属性をメッセージとして使用
- [x] P82-2: `ExecutePendingExceptionInstruction` で未知のクラス名に対して `ClassName: ` プレフィックスマッチで `except` 一致を判定
- [x] P82-3: `RunSourceVmSpec` にユーザー定義例外クラスの発生・捕捉テストを追加
- [x] P82-4: 全テスト PASS（941 examples, 0 failures）
- [x] P82-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P83: ユーザー定義例外の print 表現と Exception/BaseException 捕捉）
- [x] P83 開始: `except Exception as e` / `except BaseException as e` でユーザー定義例外もメッセージ付きで出力できるようにする
- [x] P83-1: `ValueToOutput` で `InstanceValue` の `message` 属性がある場合はそれを出力するように変更
- [x] P83-2: `RunSourceVmSpec` にユーザー定義例外を `except Exception as` / `except BaseException as` で捕捉するテストを追加
- [x] P83-3: 全テスト PASS（943 examples, 0 failures）
- [x] P83-4: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P84: ユーザー定義例外クラスの継承対応）
- [x] P84 開始: `class MyError(ValueError): pass` のようなユーザー定義例外サブクラスを `except ValueError` 等で捕捉できるようにする
- [x] P84-1: `HandleExceptionInstruction` でローカル環境とグローバル環境を統合して例外マッチ時にクラス定義を参照可能にする
- [x] P84-2: `ExecutePendingExceptionInstruction` に `isSubclassOf` / `anyBaseIs` を追加し、エラー文字列のクラス名から基底クラスを辿って一致判定
- [x] P84-3: 組み込み例外クラス名に対してもサブクラスマッチを行うように変更
- [x] P84-4: `RunSourceVmSpec` にユーザー定義例外サブクラスの発生・捕捉・非一致伝播テストを追加
- [x] P84-5: 全テスト PASS（945 examples, 0 failures）
- [x] P84-6: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P85: `try/finally` 構文と finally 節での例外置き換え）
- [x] P85 開始: `except` 節なしの `try/finally` をサポートし、finally 節での例外発生時に元の例外を正しく置き換える
- [x] P85-1: `ParseCompoundStmt` で `try` 直後に `finally` がある場合にも空の except リストを許可
- [x] P85-2: `CompileTryExcept` で except 節が空の場合に finally 開始位置へ直接ジャンプするディスパッチを生成
- [x] P85-3: `TryExceptDispatchPlan` を追加してタプルを排除
- [x] P85-4: `RunSourceVmSpec` に `try/finally` の発生・置き換え・実行順序テストを追加
- [x] P85-5: 全テスト PASS（948 examples, 0 failures）
- [x] P85-6: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P86: コンテキストマネージャの例外情報引数）
- [x] P86 開始: `with` 本文で発生した例外情報を `__exit__(self, exc_type, exc_value, traceback)` に渡せるようにする
- [x] P86-1: 既存の `CompileWithStmt` が例外時に `LoadPendingException` を使って exc_type / exc_value に生の例外値を渡していることを確認
- [x] P86-2: `RunSourceVmSpec` に `__exit__` が例外情報を受け取って出力するケースを追加
- [x] P86-3: `RunSourceVmSpec` に `__exit__` 内で別の例外を raise して元の例外を置き換えるケースを追加
- [x] P86-4: 全テスト PASS（950 examples, 0 failures）
- [x] P86-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P87: コンテキストマネージャへの Python らしい例外情報渡し）
- [x] P87 開始: `__exit__(self, exc_type, exc_value, traceback)` にクラス名文字列とメッセージ文字列を渡す
- [x] P87-1: `Instruction` に `LoadPendingExceptionClass` / `LoadPendingExceptionMessage` を追加
- [x] P87-2: `ExecutePendingExceptionInstruction` で生の例外値からクラス名・メッセージを抽出
- [x] P87-3: `CompileWithStmt` の例外時 `__exit__` 呼び出しで新しい命令を使用
- [x] P87-4: `ExecuteOneInstruction` の例外命令分岐を `isExceptionInstruction` ガードに集約し、200 行制限を遵守
- [x] P87-5: `RunSourceVmSpec` の `__exit__` テストを `ValueError` / `boom` 出力に更新
- [x] P87-6: 全テスト PASS（950 examples, 0 failures）
- [x] P87-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

## 現在のスコープ（P88: `**` 累乗演算子）
- [x] P88 開始: `**` 累乗演算子を整数・浮動小数に対して右結合で実装する
- [x] P88-1: 失敗テストを `RunSourceVmSpec` に追加（整数累乗、右結合、負指数）
- [x] P88-2: `BinaryOperator` に `PowerOperator` を追加
- [x] P88-3: `TokenType` に `DoubleStarToken` を追加し、`ScanTokenStep` で `**` を字句解析
- [x] P88-4: `ParseExpr` で `**` を右結合に解析し、`*` `/` `%` `//` より高い優先度に配置
- [x] P88-5: `ParseParameters` / `ParseCallArgument` / `ParsePattern` で既存の `**kwargs` / `**` 展開 / `**rest` も `DoubleStarToken` で受理
- [x] P88-6: `EvalExprBinary` / `EvalBinaryOp` で `PowerOperator` を評価（整数指数は整数、負指数は浮動小数）
- [x] P88-7: 200 行制限対応: `EvalExprBinaryPower` / `EvalBinaryOpPower` / `EvalBinaryOpDivide` を別ファイルに分離
- [x] P88-8: 全テスト PASS（953 examples, 0 failures）
- [x] P88-9: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）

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

## 中期計画（P121〜P125: VM 言語コアの CPython 互換拡張）

### 目的
- P112〜P120 で整備した VM 組み込み・クラス・メソッド基盤の上に、構文と実行セマンティクスの互換性を広げる。
- 各マイルストーンは「失敗テスト先行 → 実装 → `cabal run quality-gate` → コミット」で進める。
- 完了条件は、全テスト PASS、コンパイラ警告 0、品質ゲート全項目 PASS とする。
- 新機能は VM 経路を主対象とし、AST 評価器の追従は必要最小限に留める。
- 達成状況: 2026-11-22 に P121〜P125 をすべて完了（1523 examples / quality-gate 全項目 PASS）。

### P121: 拡張代入文（augmented assignment）
- [x] `+=` / `-=` / `*=` / `/=` / `//=` / `%=` / `**=` を VM で評価する
- [x] 変数・属性・インデックスへの拡張代入をサポートする
- [x] 既存の二項演算評価を再利用し、評価結果を元のターゲットへ再代入する
- [x] 未定義変数・型エラー・ゼロ除算のエラー規約をテストで固定する
- [x] 通常の代入・二項演算との結果一致をテストで固定する
- 完了: `RunSourceVmPart26Spec`（15 examples）。`**=` 用トークン追加、名前・属性・添字の拡張代入、添字代入 `xs[i] = v`、辞書の添字参照を実装。

### P122: スライス代入・`del` 文
- [x] リストのスライス代入 `xs[a:b] = ys` を VM で評価する
- [x] `del xs[index]` / `del xs[a:b]` を VM で評価する
- [x] 辞書の `del d[key]` を VM で評価する
- [x] 範囲外・キー不在・型エラーの規約をテストで固定する
- [x] スライス参照と代入の境界（負数・省略・空スライス）をテストで固定する
- 完了: `RunSourceVmPart27Spec`（18 examples）。`sliceRange` で境界を共通化し、setitem/delitem/setslice/delslice を追加。

### P123: 可変長引数 `*args` / `**kwargs`
- [x] 関数定義の `*args` / `**kwargs` を VM で束縛する
- [x] 呼び出し側の展開 `fn(*xs)` / `fn(**d)` を評価する
- [x] 通常引数・デフォルト引数・キーワード引数との組み合わせ順を固定する
- [x] 重複キー・非 iterable・非 dict のエラー規約をテストで固定する
- [x] 既存の引数バインディング回帰テストを拡充する
- 完了: `RunSourceVmPart28Spec`（17 examples）。定義側は既存実装を回帰で固定し、呼び出し側 `*` を list/tuple/string/dict の iterable に拡張。`len(dict)` も追加。

### P124: f-string（フォーマット済み文字列リテラル）
- [x] `f"...{expr}..."` の字句解析・構文解析・評価を VM で実装する
- [x] `{{` / `}}` のエスケープと式の埋め込みをサポートする
- [x] フォーマット指定子はまず数値・文字列の基本形に限定する
- [x] 構文エラー・未定義名・型エラーの規約をテストで固定する
- [x] 既存の文字列連結・`str()` との結果一致をテストで固定する
- 完了: `RunSourceVmPart29Spec`（20 examples）。`FStringToken` を追加し、`{expr}` を `str(...)` / `__python_hs_format__(...)` 呼び出しへ展開。`s` / `d` / `f` / `.<n>f` と `{{` / `}}` をサポート。

### P125: 汎用 import 拡張
- [x] `math` / `dataclasses` 以外の標準モジュール相当の解決方針を整理する
- [x] ローカル `.py` モジュールの探索パスと再入防止を拡張する
- [x] `import pkg.sub` / `from pkg import name` の解決を回帰テストで固定する
- [x] 未解決モジュール・循環 import のエラー規約をテストで固定する
- [x] 既存の `math` / `dataclasses` / ローカル package テストが壊れないことを確認する
- 完了: `RunSourceVmPart30Spec`（21 examples）。同一名の `.py` と package が並ぶ場合は CPython と同じく package を優先するよう `findModuleFile` の探索順を修正。ローカルモジュール・package・循環 import・未解決エラーの規約を回帰で固定。あわせて `from os import getcwd, path` / `from json import dumps, loads` / `from pathlib import Path` を標準モジュールの from-import として解決。

### 優先順位とリスク
- 優先順: P121 → P122 → P123 → P124 → P125
- P121 / P122 は既存の演算・コレクション基盤の延長で比較的低リスク
- P123 は呼び出しバインディングに広く影響するため、回帰テストを厚めにする
- P124 は字句解析から評価まで縦断的な変更になるため、構文エラー規約を先に固定する
- P125 は探索パス・副作用・循環参照の影響範囲が広いため、最後に段階的に進める

## 中期計画（P126〜P130: VM 実行モデル・組み込みライブラリの CPython 互換拡張）

### 目的
- P121〜P125 で整備した VM 言語コアの上に、ユーザー定義型のプロトコル対応と組み込みライブラリの充実を進める。
- 各マイルストーンは「失敗テスト先行 → 実装 → `cabal run quality-gate` → コミット」で進める。
- 完了条件は、全テスト PASS、コンパイラ警告 0、品質ゲート全項目 PASS とする。
- 新機能は VM 経路を主対象とし、AST 評価器の追従は必要最小限に留める。

### P126: f-string 完全化
- [x] `!r` / `!s` 変換フラグをサポートする
- [x] 最小幅、配置揃え（`<` / `>` / `^`）、ゼロ埋め、符号、桁区切りを数値フォーマットに追加する
- [x] 文字列埋め込みのフォーマット指定（`<n>s`）をサポートする
- [x] ネストした f-string と単一/二重引用符の混在を解析する
- [x] 未対応フォーマット指定・変換フラグのエラー規約をテストで固定する
- [x] 既存 `str()` / 文字列連結との parity を回帰テストで維持する
- 予定テスト: `RunSourceVmPart31Spec`

### P127: ユーザー定義反復プロトコル（`__iter__` / `__next__`）
- [x] クラスの `__iter__` が反復可能オブジェクトを返すようにする
- [x] 反復可能オブジェクトの `__next__` が次の要素を返すようにする
- [x] 終端時に `StopIteration` 相当の制御を `for` / 内包表記 / `list()` / `tuple()` に伝達する
- [x] `next(iterable)` / `next(iterable, default)` を組み込みとして追加する
- [x] `__iter__` / `__next__` 未定義時の型エラー規約をテストで固定する
- 予定テスト: `RunSourceVmPart32Spec`

### P128: `nonlocal` 文
- [x] `nonlocal` キーワードを lexer / parser / AST に追加する
- [x] 入れ子関数から外側関数のローカル変数を参照・再束縛できるようにする
- [x] 同名引数が存在する場合のエラー規約をテストで固定する
- [x] `global` との混在や、存在しない名前の `nonlocal` のエラーを固定する
- 予定テスト: `RunSourceVmPart33Spec`

### P129: ファイル I/O MVP
- [x] `open(path[, mode])` を VM 組み込みとして追加する（テキストモード `r` / `w` / `a` のみ）
- [x] ファイルオブジェクトに対する `read()` / `write(text)` / `close()` を実装する
- [x] `with open(...) as f:` のパターンを動作させる
- [x] ファイル未オープン・モード不整合・読み書きエラーの規約をテストで固定する
- [x] 既存 `input()` 実装との重複を避け、テキスト入出力を一貫して扱う
- 予定テスト: `RunSourceVmPart34Spec`、必要に応じて `CLIPart*` にファイル実行ケース追加

### P130: 追加標準ライブラリ（sys / time / random 最小）
- [x] `sys`: `argv` / `path` / `version` / `platform` 相当のマーカー値を提供する
- [x] `time`: `time()` / `sleep(seconds)` を実装する
- [x] `random`: `randint(a, b)` / `choice(seq)` を実装する
- [x] `import` / `from ... import` の解決方針をこれらのモジュールにも適用する
- [x] 引数型・範囲外・空シーケンスのエラー規約をテストで固定する
- 予定テスト: `RunSourceVmPart35Spec`

### 優先順位とリスク
- 優先順: P126 → P127 → P128 → P129 → P130
- P126 は f-string の内部 DSL を拡張するため、フォーマット文字列のパースが増える。テストでエラー規約を先に固定する。
- P127 は VM の `for` ループ・内包表記・組み込み関数 `list` / `tuple` と反復モデル全体が関わる。回帰テストを厚めにする。
- P128 はスコープ管理に変更を加える。`global` 実装と整合させつつ、誤った `nonlocal` 宣言を検出する。
- P129 は実ファイルシステムに触れる。テストでは `withSystemTempDirectory` / `withSystemTempFile` を使用し、テストの独立性を保つ。
- P130 は標準ライブラリの追加である。P125 で整備した stdlib from-import 方針を流用する。

## 現在のスコープ（P131: CPython テスト実行基盤と Nix devcontainer）
- [x] P131-1: CPython を `third_party/cpython` に submodule として追加（`v3.12.16` に固定）
- [x] P131-2: devcontainer の Haskell 環境を ghcup から Nix（`flake.nix` の devShell）へ移行
- [x] P131-3: Nix devShell / devcontainer に `python3`・`gnumake`・`openssl` など CPython テスト用の依存を追加
- [x] P131-4: GHC を `9.10.3` に固定し、`cabal.project` の `with-compiler` と CI に一致させる
- [x] P131-5: Lexer で行コメント（`# ...`）を読み飛ばす（インライン・行全体の両方）
- [x] P131-6: 空行（論理行でない改行）を構文解析で読み飛ばす
- [x] P131-7: `run-cpython-test` executable を追加し、CPython テストを実行・判定できるようにする
- [x] P131-8: `unittest` / `test.support` の最小 shim を追加する
- [x] P131-9: allowlist 方式で CPython テストを段階的に実行対象へ追加する
- 補足: `run-cpython-test` は allowlist のメソッド単位で import・クラスヘッダ・対象メソッドのみを抽出して実行する。初期 allowlist は `test_augassign.py` の 3 件と `test_unary.py` の 2 件。
- [x] P131-10: 品質ゲート: `cabal run quality-gate` 全項目 PASS

## 現在のスコープ（P132: CPython テスト結果のトリアージ強化）
- [x] P132 開始: `run-cpython-test` の失敗をカテゴリ分類し、JSON / list 出力を追加する
- [x] P132-1: 失敗カテゴリ（parse / import / assertion / runtime / marker）を型で表現する
- [x] P132-2: `--json` で機械可読なレポートを出力する
- [x] P132-3: `--list` で allowlist のケース一覧を表示する
- [x] P132-4: トリアージ用のテストを追加し、品質ゲートを通す
- 補足: `CaseFailureCategory` / `ClassifyCaseFailure` / `ReportJson` を追加し、`run-cpython-test --json` と `--list` を実装した。JSON レポートと分類の単体テストを追加済み。

## 現在のスコープ（P133: CPython テスト allowlist 第2弾）
- [x] P133 開始: トリアージ結果をもとに追加可能な CPython テストを選定する
- [x] P133-1: allowlist を 15 件以上へ拡大する
- [x] P133-2: 追加ケースに必要な構文・組み込みだけを実装する
- [x] P133-3: 追加ケースの回帰テストを追加する
- [x] P133-4: 品質ゲートを通す
- 補足: list/tuple の `+`、文字列/list/tuple の `*` を追加し、`test_keyword.py` の 7 件、`test_bool.py` の 3 件、`test_contains` 相当を追加した。allowlist は合計 15 件で全件 PASS。回帰テストは `RunSourceVmSequenceOpSpec` に追加。

## 現在のスコープ（P134: unittest 互換層の拡張）
- [x] P134 開始: `assertRaises` と setUp/tearDown の不足をテストで固定する
- [x] P134-1: `assertRaises` のコンテキストマネージャ構文に対応する
- [x] P134-2: `setUp` / `tearDown` をテスト実行時に自動呼び出しする
- [x] P134-3: `assertAlmostEqual` など不足アサーションを追加する
- [x] P134-4: 品質ゲートを通す
- 補足: `with self.assertRaises(...)` 用のコンテキスト値と `__enter__` / `__exit__` を実装した。ドライバは `setUp` / `tearDown` を自動で呼び、抽出方式でも `setUp` / `tearDown` 定義をコピーする。`assertAlmostEqual` も追加。

## 現在のスコープ（P135: test.support shim の拡張）
- [x] P135 開始: allowlist ケースが必要とする `test.support` 関数を洗い出す
- [x] P135-1: `check_syntax_error` / `import_module` などの最小 shim を追加する
- [x] P135-2: shim 解決順を回帰テストで固定する
- [x] P135-3: 品質ゲートを通す
- 補足: `cpython-shim/test/support/os_helper.py`、`cpython-shim/keyword.py` を追加し、`test.support` に `requires_resource` / `check_syntax_error` / `import_module` を追加した。`cpython-shim` が CPython 本体より優先されることを `RunCpythonTestFileModeSpec` で固定。

## 現在のスコープ（P136: CPython テストのファイル全体実行モード）
- [x] P136 開始: メソッド抽出方式に加えてファイル全体ロード方式を設計する
- [x] P136-1: `--file` モードと main ガード無効化を実装する
- [x] P136-2: 対象ファイル全体のパースに必要な構文を追加する
- [x] P136-3: 抽出方式とファイル全体方式の結果一致をテストする
- [x] P136-4: 品質ゲートを通す
- 補足: `buildFileDriverSource` と `stripMainGuard` を追加し、`run-cpython-test --file` でファイル全体をロードしてから対象メソッドを実行できるようにした。`test_keyword.py` はファイル全体モードでも 7 件 PASS。抽出方式とファイル全体方式の結果一致は `RunCpythonTestFileModeSpec` で確認している。

## 現在のスコープ（P137: unittest / compile 互換の実用化）
- [x] P137 開始: assertRaises 呼び出し形式・compile・repr などをテストで固定する
- [x] P137-1: `assertRaises(TypeError, func, ...)` の呼び出し形式に対応する
- [x] P137-2: `compile(source, filename, mode)` と本物に近い `check_syntax_error` を追加する
- [x] P137-3: `repr` / `addCleanup` など不足組み込みを追加する
- [x] P137-4: 抽出時の setUp / tearDown を対象クラス内に限定する
- [x] P137-5: allowlist を 30 件以上へ拡大する（36 件）
- [x] P137-6: 品質ゲートを通す

## 現在のスコープ（P138: ファイル・クラス単位の実行モード）
- [x] P138 開始: allowlist をメソッド単位からクラス・ファイル単位へ広げる設計を固定する
- [x] P138-1: `path::Class` と `path` 形式の allowlist を解釈する
- [x] P138-2: クラス・ファイル内の test メソッドを一括実行する
- [x] P138-3: 失敗しても後続メソッドを実行し、集計と JSON を維持する
- [x] P138-4: 品質ゲートを通す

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

## 長期ロードマップ（P3+）
- Python3サブセット拡張（`elif`、複合代入、真偽値/None など）
- 関数機能拡張（ローカル/グローバル解決規則、引数仕様の拡張）
- データ構造拡張（辞書更新API、将来的なミュータブル操作の整備）
- 品質基盤強化（受け入れシナリオ増強、エラー互換テスト、性能回帰監視）

### P3 次アクション（完了）
- [x] 複合代入の第1段階（`+=`）を導入（lex/parse/eval/runner）
- [x] `+=` の型規則を既存 `+` 規則に整合（int+int, string+string のみ）
- [x] `+=` の未定義識別子エラーを `Name error` 規約に整合
- [x] 回帰防止テスト（Lexer/Parser/Runtime/Runner）を追加
- [x] 複合代入の第2段階（`-=`）を導入（lex/parse/eval/runner）
- [x] 複合代入の第3段階（`*=`）を導入（lex/parse/eval/runner）
- [x] 複合代入の第4段階（`/=`）を導入（lex/parse/eval/runner）
- [x] 複合代入の第5段階（`%=`）を導入（lex/parse/eval/runner）
- [x] 複合代入の第6段階（`//=`）を導入（lex/parse/eval/runner）
- [x] `True` / `False` / `None` リテラルの最小導入（lex/parse/eval/runner）
- [x] `None` の truthiness を制御構文へ反映（if/while/not）
- [x] `None` 利用時のエラー互換を固定（len/算術の型エラー文言）
- [x] `bool(...)` 組み込みを最小導入（int/None 対応、型/引数エラー整備）
- [x] 関数本体からグローバル識別子を参照可能にする（ローカル優先で解決）
- [x] `bool(...)` の truthiness 対応を拡張（string/list/dict の空判定）
- [x] 制御構文/論理演算の truthiness を拡張（if/while/not/and/or で string/list/dict を許可）
- [x] 関数スコープ互換をテストで固定（引数シャドーイングと未定義識別子位置）
- [x] `global` 文を最小導入（lexer/parser/eval no-op）
- [x] `pass` 文を導入（lexer/parser/eval no-op）
- [x] `pass` と制御構文の相互作用テストを追加（if/while/for）
- [x] 反復上限ガードを導入（while/for の暴走を停止）
- [x] 複文ブロック対応の第1段階: `INDENT` / `DEDENT` を lexer に導入
- [x] 複文ブロック対応の第2段階: parser の suite 境界処理を修正（DEDENT 後の文継続を安定化）
- [x] 複文ブロック対応の第3段階: `if/elif/else` 複文後の後続文継続をテストで固定
- [x] 複文ブロック対応の第4段階: `elif` 内の入れ子条件分岐と後続文継続をテストで固定
- [x] 複文ブロック対応の第5段階: `while/for` 内の入れ子条件分岐と後続文継続をテストで固定
- [x] 複文ブロック対応の第6段階: インデント不整合（dedent不一致）の負系をテストで固定
- [x] 複文ブロック対応の第7段階: ブロックヘッダ直後にボディ欠落時の parse エラーをテストで固定
- [x] 複文ブロック対応の第8段階: `while/for` ヘッダ直後にボディ欠落時の parse エラーをテストで固定
- [x] 複文ブロック対応の第9段階: トップレベル不正 `elif/else` ヘッダの parse エラーをテストで固定
- [x] 複文ブロック対応の第10段階: 先頭インデント不正入力の parse エラーをテストで固定
- [x] 複文ブロック対応の第11段階: ヘッダ後に空行のみでボディ欠落する parse エラーをテストで固定
- [x] 複文ブロック対応の第12段階: 先頭タブ入力を空白として受理する現行仕様をテストで固定
- [x] 複文ブロック対応の第13段階: 行頭以外のタブ区切りを空白として受理する現行仕様をテストで固定
- [x] 複文ブロック対応の第14段階: 多段 `DEDENT` 終了後のトップレベル文継続を統合テストで固定
- [x] 複文ブロック対応の第15段階: ブロックヘッダのコロン欠落時 parse エラー位置をテストで固定
- [x] データ構造拡張の第1段階: `update(dict, key, value)` を導入（eval/runner）
- [x] データ構造拡張の第2段階: `pop(list)` を導入（末尾要素返却、空リストは Value error）
- [x] データ構造拡張の第3段階: `clear(list|dict)` を導入（eval/runner）
- [x] データ構造拡張の第4段階: `setdefault(dict, key, default)` を導入（eval/runner）
- [x] データ構造拡張の第5段階: `pop(dict, key[, default])` を導入（eval/runner）
- [x] データ構造拡張の第6段階: `remove(list, value)` を導入（eval/runner）
- [x] データ構造拡張の第7段階: `update(dict, otherDict)` を導入（辞書マージ, eval/runner）
- [x] データ構造拡張の第8段階: `setdefault(dict, key)` を導入（default省略時は `None`, eval/runner）
- [x] 呼び出し構文拡張の第1段階: 組み込みメソッド呼び出し（`x.append(3)`）を導入（lex/parse/runner）
- [x] 関数機能拡張の第1段階: デフォルト引数（`def f(a, b=2)`）を導入（parse/eval/runner）
- [x] 関数機能拡張の第2段階: 引数順序規則を追加（デフォルト引数の後に必須引数を禁止）
- [x] 関数機能拡張の第3段階: 関数定義の重複引数名を禁止（`def f(a, a)` は parse error）

### ブロック構文 仕様メモ（2026-02-24 時点）
- lexer は行頭スペースで `INDENT` / `DEDENT` を生成し、EOF 時に必要な `DEDENT` を flush する。
- `if / while / for / def` の suite は「インライン1文」または「改行 + インデント複文」を受理する。
- 複文終了時（`DEDENT`）は外側の文解析へ継続できる（後続トップレベル文を正しく解析する）。
- 不正ケース（ボディ欠落、トップレベル `elif/else`、不整合 dedent、先頭インデント不正）は parse/lexer エラーとして固定済み。
- タブは現行実装で空白として扱う（先頭タブ、トークン間タブとも受理）ため、その挙動をテストで固定済み。


## 品質ゲート
- 必須: `cabal run quality-gate`（cabal test / check-structure / ormolu / hlint を一括実行）
- 必須: コンパイラ警告 0

---

## メンテナンス記録（要約）
- 注記: 以下は時系列ログ。古い日付の「未対応」項目は、その後のエントリで仕様更新済みの場合がある。
- 2026-11-21
  - [x] P120 完了: 組み込みメソッド構文の拡張
  - [x] P120 実装: parser の `receiver.method(args)` 脱糖で文字列・リスト・辞書の組み込みをメソッド構文で呼び出し可能
  - [x] P120 テスト: `RunSourceVmPart25Spec` に 15 ケースを追加し、関数呼び出しとの parity を固定
  - [x] P120 品質ゲート: `cabal run quality-gate` が全項目 PASS（1432 examples, 0 failures）
  - [x] P119 完了: 反射型組み込み関数（type / isinstance / hasattr）
  - [x] P119 実装: `CallReflectionBuiltin` を新設し、型名・クラス名・属性有無を返す
  - [x] P119 実装: `hasattr` は継承を含むクラスメソッドとモジュール属性を解決
  - [x] P119 テスト: `RunSourceVmPart24Spec` に 16 ケースを追加
  - [x] P119 品質ゲート: `cabal run quality-gate` が全項目 PASS（1417 examples, 0 failures）
  - [x] P118 完了: クラス特殊メソッドの最小対応（`__str__` / `__repr__`）
  - [x] P118 実装: `CallInstanceMethodString` で `__str__` 優先・`__repr__` フォールバック
  - [x] P118 実装: `ExecutePrintTop` で `print` のインスタンス表示を特殊メソッド解決
  - [x] P118 実装: `CallStrConversion` で `str(instance)` を同じ経路に接続
  - [x] P118 構造対応: `CallBuiltinOrFail` / `CallBuiltinOrFailConfig` を分離し 200 行制限を維持
  - [x] P118 テスト: `RunSourceVmPart23Spec` に 10 ケースを追加
  - [x] P118 品質ゲート: `cabal run quality-gate` が全項目 PASS（1401 examples, 0 failures）
  - [x] P117 完了: 追加組み込み関数（pow / divmod / reversed / input）
  - [x] P117 実装: `CallNumericExtraBuiltin` に `pow` / `divmod` を追加
  - [x] P117 実装: `CallIterableBuiltin` に `reversed` を追加
  - [x] P117 実装: `CallInputBuiltin` に `input` を追加（標準入力・EOF エラー）
  - [x] P117 テスト: `RunSourceVmPart22Spec`（21 tests）と `CLIPart7Spec`（5 tests）を追加
  - [x] P117 品質ゲート: `cabal run quality-gate` が全項目 PASS（1391 examples, 0 failures）
  - [x] P116 完了: for ループのタプルアンパック
  - [x] P116 実装: parser の for-target をカンマ区切り名リストとして受理
  - [x] P116 実装: 複数 target を予約変数 + `AssignUnpackStmt` へ脱糖
  - [x] P116 テスト: `RunSourceVmPart21Spec` に 9 ケースを追加
  - [x] P116 品質ゲート: `cabal run quality-gate` が全項目 PASS（1365 examples, 0 failures）
  - [x] P112 完了: 文字列メソッドの引数拡張
  - [x] P112 実装: `startswith` / `endswith` / `find` / `rfind` / `index` / `rindex` / `count` の start/end 対応
  - [x] P112 実装: `CallStringSearchBuiltin` を新設し、`CallStringBuiltin` は分割・変換系に整理
  - [x] P112 実装: start/end の正規化を `rangeBounds` に共通化
  - [x] P112 テスト: `RunSourceVmPart20Spec` に 37 ケースを追加
  - [x] P112 品質ゲート: `cabal run quality-gate` が全項目 PASS（1356 examples, 0 failures）
  - [x] P89 完了: `in` / `not in` 演算子
  - [x] P89 実装: `BinaryOperator` に `InOperator` / `NotInOperator` を追加
  - [x] P89 実装: `ParseExpr` で `in` / `not in` を比較演算子レベルで解析
  - [x] P89 実装: `EvalBinaryOp` / `EvalExprBinary` でリスト・辞書・タプル・文字列のメンバシップ判定を評価
  - [x] P89 構造対応: `EvalBinaryOpMembership` / `EvalExprBinaryMembership` / `ExpectNumber` / `ExpectTruthy` を分離し 200 行制限を遵守
  - [x] P89 テスト: `RunSourceVmSpec` / `ParseProgramSpec` に `in` / `not in` のケースを追加
  - [x] P89 品質ゲート: `cabal run quality-gate` が全項目 PASS（961 examples, 0 failures）
  - [x] P90 完了: `is` / `is not` 演算子
  - [x] P90 実装: `BinaryOperator` に `IsOperator` / `IsNotOperator` を追加
  - [x] P90 実装: `TokenType` に `IsToken` を追加し `KeywordOrIdentifier` で `is` をキーワードとして認識
  - [x] P90 実装: `ParseExpr` で `is` / `is not` を比較演算子レベルで解析
  - [x] P90 実装: VM / AST 各経路で `is` / `is not` を構造等価で評価
  - [x] P90 構造対応: `EvalBinaryOpIdentity` / `EvalBinaryOpIdentityConfig` / `EvalExprBinaryIdentity` / `EvalExprBinaryIdentityConfig` / `EvalBinaryOpEquality` / `EvalBinaryOpEqualityConfig` を分離し 200 行制限を遵守
  - [x] P90 テスト: `RunSourceVmPart6Spec` / `ParseProgramPart14Spec` に `is` / `is not` のケースを追加
  - [x] P90 品質ゲート: `cabal run quality-gate` が全項目 PASS（967 examples, 0 failures）
  - [x] P91 完了: テストファイルの 200 行制限適用
  - [x] P91 実装: `CheckStructureViolations` の `lineCountViolations` から `not isTestFile` 条件を削除
  - [x] P91 実装: 超過していた 11 テストファイルをパート単位に機械分割
  - [x] P91 品質ゲート: `cabal run quality-gate` が全項目 PASS
  - [x] P92 完了: ビット演算子 `&`, `|`, `^`, `~`, `<<`, `>>`
  - [x] P92 実装: `BinaryOperator` に 5 つのビット演算子を追加
  - [x] P92 実装: `Expr` に `BitwiseNotExpr` を追加
  - [x] P92 実装: `TokenType` / スキャナにビット演算子トークンを追加
  - [x] P92 実装: `ParseExpr` にビット演算子優先度を追加し、パターン文脈では `|` を OR パターン区切りとして扱う `parseExprNoBitwiseOr` を追加
  - [x] P92 実装: VM / AST 各経路でビット演算子を整数演算として評価
  - [x] P92 構造対応: `ParseExprWithConfig` / `ParseExprConfig` / `ParseBitwiseExpr` / `ParseBitwiseExprConfig` / `EvalBinaryOpBitwise` / `EvalBinaryOpBitwiseConfig` / `EvalExprBinaryBitwise` / `EvalExprBinaryBitwiseConfig` を分離し 200 行制限と positional-args を遵守
  - [x] P92 テスト: `RunSourceVmPart6Spec` / `ParseProgramPart14Spec` にビット演算子のケースを追加
  - [x] P92 品質ゲート: `cabal run quality-gate` が全項目 PASS（977 examples, 0 failures）
  - [x] P93 完了: 比較演算子の連鎖 `1 < x < 10`
  - [x] P93 実装: `Expr` に `ComparisonChainExpr` を追加
  - [x] P93 実装: `ParseExpr` で連鎖比較を解析し、単一比較は `BinaryExpr`、連鎖は `ComparisonChainExpr` を生成
  - [x] P93 実装: AST 評価で各オペランドを一度だけ評価し短絡評価
  - [x] P93 実装: VM 評価で一時変数を用いたバイトコード生成
  - [x] P93 構造対応: `ParseComparisonItem` / `CompileComparisonChain` / `CompileComparisonChainConfig` / `CompileComparisonChainBodyResult` を分離し 200 行制限と positional-args を遵守
  - [x] P93 テスト: `RunSourceVmPart6Spec` / `ParseProgramPart15Spec` に連鎖比較のケースを追加
  - [x] P93 品質ゲート: `cabal run quality-gate` が全項目 PASS（983 examples, 0 failures）
- 2026-11-03
  - [x] P88 完了: `**` 累乗演算子
  - [x] P88 実装: `BinaryOperator` に `PowerOperator` を追加し、字句・構文・評価・VM 各経路で対応
  - [x] P88 実装: `**` の字句解析を `DoubleStarToken` に統一し、既存の `**kwargs` / `**` 展開 / `**rest` も `DoubleStarToken` で受理
  - [x] P88 実装: `**` を右結合かつ `*` `/` より高い優先度で解析
  - [x] P88 実装: 整数指数は整数値、負指数は浮動小数値として評価
  - [x] P88 構造対応: `EvalExprBinaryPower` / `EvalBinaryOpPower` / `EvalBinaryOpDivide` を分離し 200 行制限を遵守
  - [x] P88 テスト: `RunSourceVmSpec` に整数累乗・右結合・負指数のケースを追加
  - [x] P88 品質ゲート: `cabal run quality-gate` が全項目 PASS（953 examples, 0 failures）
- 2026-11-03
  - [x] P87 完了: コンテキストマネージャへの Python らしい例外情報渡し
  - [x] P87 実装: `LoadPendingExceptionClass` / `LoadPendingExceptionMessage` 命令を追加
  - [x] P87 実装: `ExecutePendingExceptionInstruction` で生の例外値からクラス名・メッセージを抽出
  - [x] P87 実装: `CompileWithStmt` の例外時 `__exit__` 呼び出しでクラス名・メッセージを渡す
  - [x] P87 実装: `ExecuteOneInstruction` の例外命令分岐を `isExceptionInstruction` ガードに集約
  - [x] P87 テスト: `RunSourceVmSpec` の `__exit__` テストを `ValueError` / `boom` 出力に更新
  - [x] P87 品質ゲート: `cabal run quality-gate` が全項目 PASS（950 examples, 0 failures）
- 2026-11-03
  - [x] P86 完了: コンテキストマネージャの例外情報引数
  - [x] P86 実装: `CompileWithStmt` が `with` 本文の例外を `__exit__` の exc_type / exc_value へ渡すことを確認
  - [x] P86 テスト: `RunSourceVmSpec` に `__exit__` が例外情報を受け取って出力するケースを追加
  - [x] P86 テスト: `RunSourceVmSpec` に `__exit__` 内で別の例外を raise して元の例外を置き換えるケースを追加
  - [x] P86 品質ゲート: `cabal run quality-gate` が全項目 PASS（950 examples, 0 failures）
  - [x] P100 完了: VM 関数定義 `*args` / `**kwargs` 対応
  - [x] P100-1: 失敗テストを `RunSourceVmPart6Spec` に追加（`print args` / `print kwargs` / エラーケース）
  - [x] P100-2: `RunnerVmParityPart1Spec` に可変長引数関数の実行時 parity テストを追加
  - [x] P100-3: 実装確認: VM の `BindCallArguments` が既に `*args` / `**kwargs` を正しく束縛
  - [x] P100-4: keyword-only 引数（`def f(*args, b):`）は AST/VM 共通で parse error とし、未対応を固定
  - [x] P100-5: 全テスト PASS
  - [x] P100-6: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P101 完了: VM walrus 演算子 `:=` 対応
  - [x] P101-1: 失敗テストを `RunSourceVmPart6Spec` に追加（print / if 条件 / リスト内包 / while 条件 / 算術式 / スコープ漏れ防止）
  - [x] P101-2: `RunnerVmParityPart1Spec` に walrus 実行時 parity テストを追加
  - [x] P101-3: 実装確認: VM の `CompileExprAt` が既に `WalrusExpr` を `値評価 + DupTop + StoreName` としてコンパイル
  - [x] P101-4: 全テスト PASS（1022 examples, 0 failures）
  - [x] P101-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P102 完了: VM リスト内包表記の網羅化
  - [x] P102-1: 失敗テストを `RunSourceVmPart3Spec` に追加（dict 反復 / tuple 反復 / int=range / 文字列反復の型エラー / 関数本体内 / ネスト内包）
  - [x] P102-2: `RunnerVmParityPart1Spec` にリスト内包表記の実行時 parity テストを追加
  - [x] P102-3: 実装確認: VM の `ExecuteListComprehension` / `ToForIterable` が dict・tuple・int を反復可能として受理
  - [x] P102-4: 全テスト PASS（1029 examples, 0 failures）
  - [x] P102-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P103 完了: VM 数値組み込み関数の追加
  - [x] P103-1: 失敗テストを `RunSourceVmPart7Spec` に追加（各関数の正常系・型エラー・引数個数エラー）
  - [x] P103-2: `CallNumericBuiltin` / `CallNumericBuiltinConfig` を新規追加し、`CallBuiltin` からディスパッチ
  - [x] P103-3: 数値リスト変換を `NumberPairs` に共通化し、`CallCollectionBuiltin` の `sort` からも再利用
  - [x] P103-4: `abs` / `min` / `max` / `sum` / `sorted` を VM-only 組み込みとして実装
  - [x] P103-5: 全テスト PASS（1060 examples, 0 failures）
  - [x] P103-6: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P104 完了: VM 変換組み込み関数の追加
  - [x] P104-1: `RunSourceVmPart8Spec` に正常系・型エラー・値エラー・引数個数エラーのテストを追加
  - [x] P104-2: `CallConversionBuiltin` / `CallConversionBuiltinConfig` を新規追加し `CallBuiltin` からディスパッチ
  - [x] P104-3: `str` / `int` / `float` を VM-only 組み込みとして実装
  - [x] P104-4: 全テスト PASS
  - [x] P104-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P105 完了: VM コンストラクタ組み込み関数の追加
  - [x] P105-1: `RunSourceVmPart9Spec` に正常系・型エラー・値エラー・引数個数エラーのテストを追加
  - [x] P105-2: `CallConstructorBuiltin` / `CallConstructorBuiltinConfig` を新規追加し `CallBuiltin` からディスパッチ
  - [x] P105-3: `list` / `tuple` / `dict` を VM-only 組み込みとして実装
  - [x] P105-4: `dict` は重複キーを後勝ちで更新、不正な要素は Value/Type error
  - [x] P105-5: 全テスト PASS（1107 examples, 0 failures）
  - [x] P105-6: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P106 完了: VM iterable 組み込み関数の追加
  - [x] P106-1: `RunSourceVmPart10Spec` に enumerate / zip の正常系・エラー系テストを追加
  - [x] P106-2: `IterableItems` を共通化し `CallConstructorBuiltin` からも再利用
  - [x] P106-3: `CallIterableBuiltin` / `CallIterableBuiltinConfig` を新規追加
  - [x] P106-4: `CallBuiltin` のディスパッチを `firstJust` で平坦化
  - [x] P106-5: `enumerate` / `zip` を VM-only 組み込みとして実装
  - [x] P106-6: 全テスト PASS（1127 examples, 0 failures）
  - [x] P106-7: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P107 完了: VM 文字列組み込み関数の追加
  - [x] P107-1: `RunSourceVmPart11Spec` に split / join / lower / upper / strip / replace のテストを追加
  - [x] P107-2: `CallStringBuiltin` / `CallStringBuiltinConfig` を新規追加し `CallBuiltin` からディスパッチ
  - [x] P107-3: メソッド構文（`s.split(',')` / `sep.join(xs)`）も関数呼び出しへデシュガーされて動作
  - [x] P107-4: 全テスト PASS（1163 examples, 0 failures）
  - [x] P107-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P108 完了: VM 文字列検索・判定組み込み関数の追加
  - [x] P108-1: `RunSourceVmPart12Spec` に startswith / endswith / find / count のテストを追加
  - [x] P108-2: `CallStringBuiltin` に4関数を追加し、2引数文字列関数のエラー処理を共通化
  - [x] P108-3: 全テスト PASS（1189 examples, 0 failures）
  - [x] P108-4: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P109 完了: VM any/all 組み込み関数の追加
  - [x] P109-1: `RunSourceVmPart13Spec` に any / all の正常系・エラー系テストを追加
  - [x] P109-2: `CallIterableBuiltin` に any / all を追加し、`expectTruthy` を再利用
  - [x] P109-3: list/tuple/string/dict キーを受理し、空列の仕様を固定
  - [x] P109-4: 全テスト PASS（1207 examples, 0 failures）
  - [x] P109-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P110 完了: VM round/chr/ord 組み込み関数の追加
  - [x] P110-1: `RunSourceVmPart14Spec` に round / chr / ord の正常系・エラー系テストを追加
  - [x] P110-2: `round` は banker's rounding（偶数への丸め）と負の ndigits に対応
  - [x] P110-3: `chr` / `ord` は Unicode コードポイント変換として実装
  - [x] P110-4: 全テスト PASS（1234 examples, 0 failures）
  - [x] P110-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P111 完了: VM sort/sorted の文字列対応
  - [x] P111-1: `RunSourceVmPart15Spec` に文字列ソートと混合型エラーのテストを追加
  - [x] P111-2: `StringItems` を共通化し `min` / `max` / `join` からも再利用
  - [x] P111-3: `sorted` / `sort` は文字列リストを辞書順でソート
  - [x] P111-4: 全テスト PASS（1241 examples, 0 failures）
  - [x] P111-5: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
  - [x] P113 完了: VM リスト・辞書メソッドの追加
  - [x] P113-1: `RunSourceVmPart16Spec` に index / count / copy / fromkeys / popitem のテストを追加
  - [x] P113-2: `CallCollectionMethodBuiltin` を追加し、`CallBuiltin` からディスパッチ
  - [x] P113-3: `count` はリストと文字列の両方を受け付ける
  - [x] P113-4: メソッド構文（`xs.index(1)` / `d.copy()`）の動作を固定
  - [x] P113-5: 全テスト PASS（1272 examples, 0 failures）
  - [x] P113-6: 品質ゲート再実行（`cabal run quality-gate` 全項目 PASS）
- 2026-11-03
  - [x] P85 完了: `try/finally` 構文と finally 節での例外置き換え
  - [x] P85 実装: `ParseCompoundStmt` で `except` 節なしの `try/finally` を解析可能に
  - [x] P85 実装: `CompileTryExcept` で except 節が空の場合に finally 開始位置へ直接ジャンプするディスパッチを生成
  - [x] P85 実装: `TryExceptDispatchPlan` を追加してタプルを排除
  - [x] P85 テスト: `RunSourceVmSpec` に `try/finally` の発生・置き換え・実行順序ケースを追加
  - [x] P85 品質ゲート: `cabal run quality-gate` が全項目 PASS（948 examples, 0 failures）
- 2026-11-03
  - [x] P84 完了: ユーザー定義例外クラスの継承対応
  - [x] P84 実装: `HandleExceptionInstruction` でローカル環境とグローバル環境を統合してクラス定義を参照
  - [x] P84 実装: `ExecutePendingExceptionInstruction` でエラー文字列のクラス名から基底クラスを辿って一致判定
  - [x] P84 テスト: `RunSourceVmSpec` に `class MyError(ValueError): ...` の捕捉・非一致伝播ケースを追加
  - [x] P84 品質ゲート: `cabal run quality-gate` が全項目 PASS（945 examples, 0 failures）
- 2026-11-03
  - [x] P83 完了: ユーザー定義例外の print 表現と Exception/BaseException 捕捉
  - [x] P83 実装: `ValueToOutput` で `InstanceValue` の `message` 属性がある場合はそれを出力
  - [x] P83 テスト: `RunSourceVmSpec` にユーザー定義例外を `except Exception as` / `except BaseException as` で捕捉するケースを追加
  - [x] P83 品質ゲート: `cabal run quality-gate` が全項目 PASS（943 examples, 0 failures）
- 2026-11-03
  - [x] P82 完了: ユーザー定義例外クラスの raise
  - [x] P82 実装: `RaiseTopError` で `InstanceValue` を `ClassName: message` 形式に変換
  - [x] P82 実装: `ExecutePendingExceptionInstruction` で未知のクラス名に対して `ClassName: ` プレフィックスマッチを使用
  - [x] P82 テスト: `RunSourceVmSpec` にユーザー定義例外クラスの発生・捕捉ケースを追加
  - [x] P82 品質ゲート: `cabal run quality-gate` が全項目 PASS（941 examples, 0 failures）
- 2026-11-03
  - [x] P81 完了: VM 例外エイリアス束縛と bare raise
  - [x] P81 実装: `RaiseStmt` の `raiseStmtExpr` を `Maybe Expr` に変更し、bare raise をサポート
  - [x] P81 実装: `except ... as e` で生の例外値（`ExceptionValue` 等）を `e` に束縛
  - [x] P81 実装: bare `raise` を `RaisePendingException` 命令で元の例外を再発生
  - [x] P81 テスト: `RunSourceVmSpec` / `ParseProgramSpec` に `except ... as` と bare raise のケースを追加
  - [x] P81 品質ゲート: `cabal run quality-gate` が全項目 PASS（939 examples, 0 failures）
- 2026-11-03
  - [x] P80 完了: VM 組み込み例外クラスの網羅的対応
  - [x] P80 実装: P79 の `ExceptionValue` 機構を `ValueError` 以外の `TypeError` / `NameError` / `AttributeError` に拡張
  - [x] P80 テスト: `RunSourceVmSpec` に `raise TypeError(...)`, `raise NameError(...)`, `raise AttributeError(...)`, `except Exception`, `except BaseException` のケースを追加
  - [x] P80 品質ゲート: `cabal run quality-gate` が全項目 PASS（936 examples, 0 failures）
- 2026-11-03
  - [x] P79 完了: VM 組み込み例外クラスの最小対応
  - [x] P79 実装: `Value` に `ExceptionValue` を追加し、`ValueError("msg")` 形式の raise を `Value error: msg` として生成
  - [x] P79 実装: `CallExceptionClassBuiltin` で `ValueError` / `TypeError` 等の組み込み例外クラス呼び出しを `ExceptionValue` へ構築
  - [x] P79 実装: `RaiseTopError` で `ExceptionValue` からクラス対応のエラー文字列を生成
  - [x] P79 テスト: `RunSourceVmSpec` に `raise ValueError(...)` の発生・捕捉・非一致伝播ケースを追加
  - [x] P79 品質ゲート: `cabal run quality-gate` が全項目 PASS
- 2026-11-03
  - [x] P78 完了: VM 例外処理の回帰強化
  - [x] P78 テスト: `RunSourceVmSpec` に nested try・関数呼び出し内発生エラー・except 節内再送出・try/except 内 return のケースを追加
  - [x] P78 品質ゲート: `cabal run quality-gate` が全項目 PASS
- 2026-11-03
  - [x] P77 完了: VM try/except/else と例外ディスパッチャの再設計
  - [x] P77 実装: parser / AST / コンパイルに `try/except/else` の `else` 節を追加
  - [x] P77 実装: `RunInstructions` を1命令ずつ再帰するループに再設計し、pop 後の raise 等で誤再ディスパッチしないように修正
  - [x] P77 実装: `PushExceptionHandler` / `PushFinallyHandler` / `PushWithHandler` / `PopExceptionHandler` / `RaiseTop` / 各制御命令を `Right 次状態` 返却形に統一
  - [x] P77 実装: `ReturnTop` / `Halt` をループ停止条件として扱う
  - [x] P77 テスト: `RunInstructionsSpec` を追加し、例外ハンドラ pop 後の raise・typed except 複数節・tracer 一致を回帰固定
  - [x] P77 テスト: `RunSourceVmSpec` の else 節 raise 位置を `6:3` に修正
  - [x] P77 品質ゲート: `cabal run quality-gate` が全項目 PASS
- 2026-11-02
  - [x] P76 完了: VM multiple except types
  - [x] P76 実装: `except` の型指定を単一名または `(A, B)` の括弧リスト（`as` エイリアス任意）としてパース
  - [x] P76 実装: `MatchExceptionType` を型名リストに対応させ、リスト内のいずれかの型に一致したら捕捉
  - [x] P76 テスト: `RunSourceVmSpec` に括弧リスト捕捉／エイリアス束縛／非一致リスト再送出／順序対応ケースを追加
  - [x] P76 テスト: `ParseProgramSpec` に括弧リスト except の AST パースケースを追加
  - [x] P76 品質ゲート: `cabal run quality-gate` が全項目 PASS
- 2026-11-02
  - [x] P75 完了: VM assert statement
  - [x] P75 実装: `assert` 文をパーサ・コンパイル・実行に追加
  - [x] P75 実装: `AssertTop` 命令と `AssertionError` 検知を追加
  - [x] P75 テスト: `RunSourceVmSpec` に `assert` と `except AssertionError` のケースを追加
  - [x] P75 品質ゲート: `cabal run quality-gate` が全項目 PASS
- 2026-11-02
  - [x] P74 完了: VM top-level expression statements generalization
  - [x] P74 実装: `ParseCallStatement` を `ParseExprStatement` に改名し、受理範囲の意図を明確化
  - [x] P74 設計: 顶部レベル式文の受理を呼び出し・属性アクセスに絞る（REPL の式結果はそのまま）
  - [x] P74 品質ゲート: `cabal run quality-gate` が全項目 PASS
- 2026-11-02
  - [x] P73 完了: VM nested function closure
  - [x] P73 実装: 外側ローカル変数を closure として capture するための `CreateLambda` 経路を VM コンパイルに追加
  - [x] P73 実装: ネスト関数を `CreateLambda` + `StoreName` で内側スコープへ登録
  - [x] P73 テスト: `RunSourceVmSpec` にクロージャ読み出しケースを追加
  - [x] P73 品質ゲート: `cabal run quality-gate` が全項目 PASS
- 2026-11-02
  - [x] P72 完了: VM attribute errors
  - [x] P72 実装: 属性解決の失敗を `Attribute error:` として返すように `LookupNameWithAttr` を更新
  - [x] P72 実装: `except AttributeError` を `Attribute error:` 系エラーに対応
  - [x] P72 テスト: 既有の `del A.x` / `del cls.x` テストを新しい文言に更新し、`AttributeError` 捕捉ケースを追加
  - [x] P72 品質ゲート: `cabal run quality-gate` が全項目 PASS
- 2026-11-02
  - [x] P71 完了: VM top-level expression statements (attribute access)
  - [x] P71 実装: `ParseCallStatement` で属性アクセス式文（`A.x`）を受理する
  - [x] P71 設計: 式文として受理する式を呼び出し・属性アクセスに限定し、リテラルは REPL 経路に委譲
  - [x] P71 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-11-02
  - [x] P70 完了: VM top-level expression statements
  - [x] P70 実装: `ExprStmt` を AST / パーサ / コンパイル / 実行に追加
  - [x] P70 実装: `PopTop` を VM 命令として追加し、式の値を捨てる
  - [x] P70 構造: `executeStackInstruction` を分離し、`ExecuteOneInstruction` / `ParseStatement` の行数制約超過を解消
  - [x] P70 テスト: `RunSourceVmSpec` にトップレベルでの `f()` ケースを追加
  - [x] P70 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-11-02
  - [x] P69 完了: VM exception catch-all
  - [x] P69 実装: `except Exception` / `except BaseException` を全例外ベースの catch-all として扱う
  - [x] P69 実装: `UnboundLocalError` を例外型名としてマッピングし、同名のエラーにも対応
  - [x] P69 テスト: `RunSourceVmSpec` に catch-all の `Exception` / `BaseException` ケースを追加
  - [x] P69 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-11-02
  - [x] P68 完了: VM exception alias scoping
  - [x] P68 実装: `CompileTryExcept` で `except ... as e` の本体後に `DeleteName e` を挿入し、別名をブロック終了時に解除
  - [x] P68 実装: モジュールレベルでは `NameError`、関数内では `UnboundLocalError` となることを確認
  - [x] P68 テスト: `RunSourceVmSpec` にモジュールレベル・関数内の両方のケースを追加
  - [x] P68 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-31
  - [x] P67 完了: VM local variable remains local after del
  - [x] P67 実装: `ExecuteDeleteName` で関数スコープのローカル名を削除した後、`UnboundLocalValue` センチネルを再挿入
  - [x] P67 実装: 関数スコープで削除済みのローカル名を再参照した場合は `UnboundLocalError`、未束縛のグローバル名削除は `NameError` を維持
  - [x] P67 テスト: `RunSourceVmSpec` に「関数内で `del x` 後に `x` を参照すると `UnboundLocalError`」ケースを追加
  - [x] P67 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-31
  - [x] P66 完了: VM UnboundLocalError
  - [x] P66 実装: `Value` に `UnboundLocalValue` センチネルを追加し、出力・真偽値処理も更新
  - [x] P66 実装: `LoadName` で `UnboundLocalValue` を検出して `UnboundLocalError` を返す
  - [x] P66 実装: `CollectFunctionLocalDecls` で関数内のローカル宣言を収集し、関数先頭でセンチネル初期化
  - [x] P66 実装: `CollectFunctionGlobalStmtDecls` で `global` 宣言を AST から収集し、ローカル判定から除外
  - [x] P66 テスト: `RunSourceVmSpec` に「代入前に参照されたローカル変数で `UnboundLocalError`」ケースを追加
  - [x] P66 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-31
  - [x] P65 完了: VM delete on attributes
  - [x] P65 実装: `DelToken` を追加し、`del` をキーワードとして認識
  - [x] P65 実装: AST / パーサ / コンパイル / 実行に `DeleteStmt` / `DeleteName` を追加
  - [x] P65 実装: `ExecuteDeleteName` で単純名・属性パスの削除、ClassValue 更新時のグローバル同期を実装
  - [x] P65 テスト: `RunSourceVmSpec` に `del A.x` / `del a.x` / `@classmethod` 内 `del cls.x` ケースを追加
  - [x] P65 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-29
  - [x] P64 完了: VM augmented assignment on attributes
  - [x] P64 実装: `ParseStatement` に `obj.attr += expr` など6種類の複合代入パターンを追加
  - [x] P64 確認: 既存の `CompileCompoundAssign` が `LoadName`/`StoreName` で属性パスを扱えるため、VM 側は変更なし
  - [x] P64 テスト: `RunSourceVmSpec` に `A.x += 1` / `a.x += 1` / `@classmethod` 内 `cls.x += 1` ケースを追加
  - [x] P64 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-29
  - [x] P63 完了: VM class attribute / method override precedence
  - [x] P63 確認: `findClassAttrOrMethod` の MRO 順探索により、サブクラスのメソッド／クラス属性が正しく優先されることをテストで固定
  - [x] P63 テスト: `RunSourceVmSpec` に「サブクラスメソッドが親クラス属性を上書き」「サブクラス属性が親メソッドを上書き」ケースを追加
  - [x] P63 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-29
  - [x] P62 完了: VM class attribute cross-reference and shadowing interactions
  - [x] P62 実装: `RewriteClassAttrRefs` を追加し、クラス属性定義式内の同クラス属性参照を `A.x` 形式に書き換え
  - [x] P62 テスト: `RunSourceVmSpec` に `y = x + 1` / グローバル変数参照 / シャドウイング非上書きケースを追加
  - [x] P62 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-29
  - [x] P61 完了: VM class attribute reassignment visibility — クラス属性の再束縛がインスタンスに反映
  - [x] P61 実装: `StoreNameWithAttr` で属性パスのトップレベル時に `envLocals` と `envGlobals` を同期
  - [x] P61 実装: `ClassValue` 更新時に `classValueName` のグローバル束縛も更新し、`@classmethod` 内からの変更を反映
  - [x] P61 テスト: `RunSourceVmSpec` に `A.xs = ...` / `cls.xs = ...` / インスタンス生成後の反映ケースを追加
  - [x] P61 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-29
  - [x] P60 完了: VM instance attribute shadowing — インスタンス属性がクラス属性をシャドウイング
  - [x] P60 テスト: `RunSourceVmSpec` に `a.x = 2` でのシャドウイング・他インスタンス非影響・新規属性追加ケースを追加
  - [x] P60 確認: `StoreNameWithAttr` の `InstanceValue` 経由で既に実装済み
  - [x] P60 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-29
  - [x] P59 完了: VM class attribute access from methods — メソッド本体からクラス属性を参照
  - [x] P59 テスト: `RunSourceVmSpec` に `self.x` / `cls.x` / 継承・オーバーライドケースを追加
  - [x] P59 確認: P58 の `findClassAttrOrMethod` によりメソッド内からもクラス属性が解決済み
  - [x] P59 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-29
  - [x] P58 完了: VM class attribute inheritance — 単一継承でクラス属性を解決
  - [x] P58 実装: `LookupNameWithAttr` に `findClassAttrOrMethod` ヘルパーを追加し、クラスと基底クラスを MRO 順に走査
  - [x] P58 実装: `B.x` / `b.x` で `A` のクラス属性を参照可能にし、サブクラスでのオーバーライドも優先
  - [x] P58 テスト: `RunSourceVmSpec` に継承クラス属性の参照・オーバーライドケースを追加
  - [x] P58 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-29
  - [x] P57 完了: VM class attributes — クラス本体の代入文を `ClassValue` の属性として保持
  - [x] P57 実装: `ClassAttrItem` / `CollectClassAttrs` / `CompileClassAttrs` を追加し、`StoreClassAttr` 命令でクラス属性を格納
  - [x] P57 実装: `LookupNameWithAttr` でクラス属性参照（`A.x`）とインスタンスからのフォールバック（`a.x`）を追加
  - [x] P57 実装: `StoreNameWithAttr` でクラス属性更新（`A.x = ...`）を追加
  - [x] P57 修正: `ExecuteStoreClassAttr` がトップレベルで `envLocals` と `envGlobals` を同期するよう修正
  - [x] P57 テスト: `RunSourceVmSpec` にクラス属性の参照・更新・インスタンスフォールバックケースを追加
  - [x] P57 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-28
  - [x] P56 完了: VM class method binding 拡張 — `@staticmethod` / `@classmethod` を VM に導入
  - [x] P56-1 実装: `MethodKind` / `MethodNamePair` 型を追加し、`ClassValue` にメソッド種別を保持
  - [x] P56-1 実装: `CompileClassStmt` がクラス内の `DecoratedStmt` を収集し、`@staticmethod` / `@classmethod` を判別
  - [x] P56-1/2 実装: `LookupNameWithAttr` / `ExecuteCallFunction` で静的・クラスメソッドの束縛制御を追加
  - [x] P56 テスト: `RunSourceVmSpec` / `ParseProgramSpec` に `@staticmethod` / `@classmethod` ケースを追加
  - [x] P56 構造制約対応: `CollectClassMethods` を分離し、`CompileClassStmt` の 200 行制約を維持
  - [x] P56 品質ゲート: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-10-28
  - [x] 品質ゲート修復: `ormolu` が `src/PythonHS/VM/ExecuteCheckWithResult.hs` の import 順序で失敗していたため、`ExceptionState` と `ExecuteCheckWithResultConfig` の順序を修正
  - [x] 状態確認: `cabal run detect-positional-args -- src` がすべてのカテゴリで 0 件を報告し、P54/P55 のリファクタリング目標は達成済み
  - [x] 品質ゲート再実行: `cabal run quality-gate` が全項目 PASS することを確認
- 2026-03-02
  - [x] P19開始/完了: VM専用で `yield` / `yield from` を導入し、同日内にテスト・実装・品質ゲートまで完了
  - [x] P19継続: lexer/parser/AST に `yield` 構文を追加（`YieldToken`、`YieldStmt`、`YieldFromStmt`、`ParseYieldStmt`）
  - [x] P19継続: VM コンパイル/実行を拡張し、`yield` を収集型 generator（リスト返却）として `for` 反復へ統合、`yield from` は `extend` 導線で委譲を実装
  - [x] P19継続: 品質ゲート再実行（`cabal test -j1` 752 examples green / `cabal run check-structure` pass / warning 0）を確認
  - [x] P12開始/完了: VM専用で `match/case`（値/OR/シーケンス/マッピング/ガードの最小対応）を導入し、同日内にテスト・実装・品質ゲートまで完了
  - [x] P12継続: `Pattern` / `MatchStmt` を追加し、`ParsePattern` / `ParseMatchStmt` / `CompileMatch` / `MatchPatternBindings` を実装
  - [x] P12継続: 構造制約対応として `ExecuteMatchPattern` を分離し、`RunInstructions` の 200 行制約超過を解消
  - [x] P12継続: 品質ゲート再実行（`cabal test` 717 examples green / `cabal run check-structure` pass / warning 0）を確認
  - [x] P8完了: `import` 拡張（`import`/`import as`/`from import`/dotted path）を lexer/parser/AST/VM へ導入し、VM 実行で `math` 組み込み + ローカル `.py` import を有効化
  - [x] P8完了: `runFile` の VM 経路に探索パス注入（実行ファイルディレクトリ）を導入し、ローカルモジュール解決を実運用導線で固定
  - [x] P8完了: 品質ゲート再実行（`cabal test`: 695 examples green / `cabal run check-structure`: pass）を確認
  - [x] P4継続: GHC 9.14.1 で `RunnerCaseCoverageReportSpec` が `check-runner-case-coverage` 未検出となる差分を解消するため、test-suite の `build-tool-depends` に `python-hs:check-runner-case-coverage` を追加
  - [x] P4継続: ツールチェーン最新化のスコープを開始し、`ghcup` で `ghc 9.14.1` / `cabal-install 3.16.1.0` を導入
  - [x] P4継続: `ghcup set` でデフォルトを `ghc 9.14.1` / `cabal 3.16.1.0` へ切替し、`ghc --version` / `cabal --version` で反映を確認
  - [x] P4継続: 最新ツールチェーンで品質ゲート（`cabal test` / `cabal run check-structure`）を再実行して互換性を確認
  - [x] P4継続: 言語仕様最新化のスコープを開始し、`default-language` を `Haskell2010` から `GHC2021` へ更新する方針を確定
  - [x] P4継続: 互換性を事前検証（`cabal test --ghc-options='-XGHC2021'` 686 examples green / `cabal run check-structure --ghc-options='-XGHC2021'` pass）
  - [x] P4継続: `python-hs.cabal` の library/executable/test-suite の `default-language` を `GHC2021` に統一
  - [x] P4継続: 品質ゲート再実行（`cabal test` / `cabal run check-structure`）で更新後のグリーン維持を確認
  - [x] P7継続: `README` に import 範囲（`math` のみ受理、他モジュールは `Import error`）を追記してMVP境界を明確化
  - [x] P7継続: `CLISpec` に VM `runFile` 経路の負系（`math.sqrt("x")` 型エラー / `import os` 未対応モジュール）を追加し、MVP境界を固定
  - [x] P7継続: `CLISpec` に VM `runFile` 経路の `math.sin/cos/tan/log/exp/e` 受け入れケースを追加し、math最小セットを実行導線で固定
  - [x] P7継続: `CLISpec` に VM `runFile` 経路の `import math` 受け入れケースを追加し、実運用導線で仕様を固定
  - [x] P7開始: VM専用方針を `plans.md` に反映し、AST parity 拡張を今回スコープ外へ明確化
  - [x] P7継続: 失敗テスト先行で `ScanTokensCoreSpec` / `ParseProgramSpec` / `RunSourceVmSpec` に `import math` と巨大整数ケースを追加
  - [x] P7継続: `IntValue` を `Integer` へ置換し、巨大整数リテラル/演算を VM 経路で実行可能化
  - [x] P7継続: `import math` 最小導線（lexer/parser/AST/VM compile）と `math.sqrt/sin/cos/tan/log/exp/pi/e` を実装
  - [x] P7継続: 構造制約対応として `ParseIfTail` / `RangeValues` / `CallCollectionBuiltin` / `CallMathBuiltin` へ責務分離し、200行制約を回復
  - [x] P7継続: 品質ゲート再実行（`cabal test` 682 examples green / `cabal run check-structure` pass）を確認
  - [x] P6継続: `processVmSubmission` の単発式フォールバックを `print __python_hs_repl_repr__(expr)` へ変更し、VM REPL の表示を repr 互換化
  - [x] P6継続: VM内部組み込み `__python_hs_repl_repr__` を追加し、`valueToReplOutput` を利用して REPL 表示文字列を生成
  - [x] P6継続: `CLISpec` に VM REPL の repr 表示ケース（string/dict）を追加し、失敗テスト先行でグリーン化
  - [x] P6継続: 品質ゲート再実行（`cabal test` / `cabal run check-structure`）で 678 examples green を確認
  - [x] P6継続: `RunnerCaseCoverageReportSpec` に `check-runner-case-coverage` 実行テストを追加し、欠落ありで `ExitFailure 1`・欠落なしで `ExitSuccess` を固定
  - [x] P6継続: `README` の使い方へ VM 起動手順を追記（`cabal run ... -- --engine vm` と環境変数指定）
  - [x] P6継続: 品質ゲート再実行（`cabal test` / `cabal run check-structure`）で 677 examples green を確認
  - [x] P6継続: `python-hs --engine ast|vm [file]` を追加し、`--engine vm` でREPL起動できるよう修正（未知値は `ast` へフォールバック）
  - [x] P6継続: VM REPL の単発式入力を `processVmSubmission` で検出し、式行のみ `print <expr>` へフォールバックして評価可能化
  - [x] P6継続: `CLISpec` に `--engine vm` 起動ケースと VM REPL 単発式ケースを追加し、失敗テスト先行でグリーン化
  - [x] P6継続: 品質ゲート再実行（`cabal test` / `cabal run check-structure`）で 675 examples green を確認
  - [x] P6継続: `check-runner-case-coverage` に欠落判定（`COUNT PARITY`/`COUNT VM` > 0）を追加し、欠落時に `exitFailure` する品質ゲートへ更新
  - [x] P6継続: `RunnerCaseCoverageHasMissing` を追加し、件数0/非0判定のユニットテスト（3件）を失敗テスト先行で追加してグリーン化
  - [x] P6継続: 品質ゲート再実行（`cabal test` / `cabal run check-structure`）で 673 examples green を確認
  - [x] P6開始: REPL の `PYTHON_HS_RUNNER_ENGINE=vm` 未対応ガードを撤廃し、`replEvalLines` / `startRepl` の両経路で VM 実行（逐次入力・複文確定・EOF flush・エラー継続）を有効化
  - [x] P6開始: `PythonHS.CLI.ProcessVmSubmission` を追加し、受理済みソース再実行 + 出力差分抽出で REPL の VM 状態保持（代入→参照）を実装
  - [x] P6開始: `CLISpec` の VM REPL ケースを「未対応メッセージ」から「状態保持で評価成功」へ更新し、失敗テスト先行でグリーン化
  - [x] P6開始: 品質ゲート再実行（`cabal test` / `cabal run check-structure`）で全通過を確認
  - [x] P5継続: interactive REPL executable テストの `python-hs` 解決を `getBinDir` 起点の近傍探索へ拡張し、Nixサンドボックス下でも `posix_spawnp: python-hs` を再発させない実行経路へ修正
  - [x] P5継続: `PYTHON_HS_SKIP_INTERACTIVE_REPL_TESTS` への依存を撤廃した状態で品質ゲートを再実行（`cabal run check-structure` / `cabal test` / `nix flake check -L path:.`）し、スキップなしで全通過を確認
  - [x] P5継続: `CLISpec` の interactive REPL executable テストで `python-hs` 実行パスを `Paths_python_hs.getBinDir` から解決するよう更新し、コマンド探索の外部 `PATH` 依存を除去
  - [x] P5継続: `flake.nix` の `preCheck` で設定していた `PYTHON_HS_SKIP_INTERACTIVE_REPL_TESTS=1` を削除し、スキップなしで `nix flake check` を通す構成へ修正
  - [x] P5継続: `nix flake check` で `check-runner-case-coverage` が `python-hs` 実行ファイルを見つけられず失敗したため、`flake.nix` の当該checkを `pythonHsWithChecks` 依存へ修正して `preCheck` の `PYTHON_HS_SKIP_INTERACTIVE_REPL_TESTS=1` を有効化
  - [x] P5継続: `check-structure` も同様に `pythonHsWithChecks` 依存へ揃え、Nixサンドボックス下での REPL 実行テスト失敗（`posix_spawnp: python-hs`）を回避
  - [x] P5継続: `PythonHS.Runner.RunnerCaseCoverageReport` の `tail` 使用による `-Wx-partial` 警告を除去（パターンマッチへ置換）
  - [x] P5継続: VM縦スライス33として `flake.nix` の `checks` に `check-runner-case-coverage` を追加し、`RunnerEdgeSpec` / `RunnerVmParitySpec` / `RunSourceVmSpec` の3ファイルを固定入力として検証するよう統合
  - [x] P5継続: `README` の Flake check 説明を更新し、検証内容を「テスト + 構造チェック + runner case coverage」へ同期
  - [x] P5継続: `nix flake check` 実行でNix経路の品質ゲートを確認
- 2026-03-01
  - [x] P11開始/完了: VM専用で `try` の複数 `except` 節を導入し、同日内にテスト・実装・品質ゲートまで完了
  - [x] P11継続: `ParseExceptSuites` を新設して `except:` 節収集を分離し、`ParseStatement` の構造制約超過（206行）を解消
  - [x] P11継続: 失敗テスト先行で `ParseProgramSpec` / `RunSourceVmSpec` / `CLISpec` に複数 `except` 節ケースを追加し、品質ゲート（`cabal test` 711 examples green / `cabal run check-structure` pass / warning 0）を確認
  - [x] P10開始/完了: VM専用で `try/except/finally` の `finally` を導入し、同日内にテスト・実装・品質ゲートまで完了
  - [x] P10継続: `TryExceptStmt` を finally保持対応へ拡張し、`CompileProgram` / `RunInstructions` に finally制御（`PushFinallyHandler` / `RaisePendingError`）を追加
  - [x] P10継続: 失敗テスト先行で `ScanTokensCoreSpec` / `ParseProgramSpec` / `RunSourceVmSpec` / `CLISpec` に finally ケースを追加し、品質ゲート（`cabal test` 708 examples green / `cabal run check-structure` pass / warning 0）を確認
  - [x] P9追補: `try/except` が `raise` 以外の runtime error（`print 1 / 0`）も捕捉できるよう `RunInstructions` のエラー捕捉経路を拡張
  - [x] P9追補: 失敗テスト先行で `RunSourceVmSpec` / `CLISpec` に非`raise` runtime error捕捉ケースを追加してグリーン化
  - [x] P9追補: 品質ゲート再実行（`cabal test` 704 examples green / `cabal run check-structure` pass / warning 0）を確認
  - [x] P9開始/完了: VM専用で `try/except` + `raise <expr>` のMVPスコープを開始し、同日内に実装と品質ゲートまで完了
  - [x] P9継続: 失敗テスト先行で `ScanTokensCoreSpec` / `ParseProgramSpec` / `RunSourceVmSpec` / `CLISpec` に `try` / `except` / `raise` ケースを追加
  - [x] P9継続: lexer/parser/AST/VM（命令追加とハンドラ制御）を実装し、`raise` 送出と `try/except` 捕捉をVM経路で有効化
  - [x] P9継続: 構造制約対応として `KeywordOrIdentifier` / `ParseExponent` / `CompileLogicalExpr` / `LookupName` / `PopValues` / `BindDefaults` へ責務分離し、200行制約を維持
  - [x] P9継続: 品質ゲート再実行（`cabal test` 702 examples green / `cabal run check-structure` pass / warning 0）を確認
  - [x] P5継続: VM縦スライス32として Haskell製の差分抽出CLI（`check-runner-case-coverage`）を追加し、`PythonHS.Runner.RunnerCaseCoverageReport` に抽出・集合差分・レポート整形ロジックを実装
  - [x] P5継続: 失敗テスト先行で `Test.Runner.RunnerCaseCoverageReportSpec` を追加し、欠落ケース検出（parity:1, vm:2）の期待値を固定
  - [x] P5継続: `python-hs.cabal` を更新（library公開モジュール、新規 executable、test-suite module）
  - [x] P5継続: focused実行（`--match "runnerCaseCoverageReport"`）で追加テストのグリーンを確認
  - [x] P5継続: 品質ゲート再実行（`cabal run check-structure` / `cabal test`）で 670 examples green を確認
  - [x] P5継続: VM縦スライス31として `RunnerEdge` との差分機械抽出を再実行し、VM側のみ欠落していた4ケース（`def f(a, b = 2, c = d)` / `def f(a, b = c, c = 2)` / `print f(a=len(1), b=len(1))` / `print f(1, b=len(1))`）を `RunSourceVmSpec` へ追加
  - [x] P5継続: focused実行（`--match "mirrors RunnerEdge exact source variants"`）で追補4ケースを含む対象群のグリーンを確認
  - [x] P5継続: 品質ゲート再実行（`cabal run check-structure` / `cabal test`）で 669 examples green を確認
  - [x] P5継続: VM縦スライス30として `RunnerEdge` 前半エッジ残件（unary minus literal/expr/type error、method-call styleの型/位置、builtin count mismatch call-site位置、for range/list/dict代表）を `RunSourceVmSpec` / `RunnerVmParitySpec` へ移植
  - [x] P5継続: focused実行（`--match "RunnerEdge"`）で追加ケースを含む対象群のグリーンを確認
  - [x] P5継続: 品質ゲート再実行（`cabal run check-structure` / `cabal test`）で 667 examples green を確認
  - [x] P5継続: VM縦スライス29として `RunnerEdge` の統合成功系残件（if/else+function, if/elif/else, while skip/repeat）と `update({}, 1)` 型エラーケースを `RunSourceVmSpec` / `RunnerVmParitySpec` へ移植
  - [x] P5継続: focused実行（`--match "RunnerEdge"`）で追加ケースを含む対象群のグリーンを確認
  - [x] P5継続: 品質ゲート再実行（`cabal run check-structure` / `cabal test`）で 660 examples green を確認
  - [x] P5継続: VM縦スライス28として `RunnerEdge` の関数/スコープ境界ケース（function body print + call、default trailing comma、count mismatch 3種、global read/shadow/new-global/branch-global）を `RunSourceVmSpec` / `RunnerVmParitySpec` へ移植
  - [x] P5継続: VM実装をAST規約へ整合（暗黙returnを `0` に統一、関数内 `global` を分岐有無にかかわらず関数全域で有効化）
  - [x] P5継続: 構造制約対応として `collectFunctionGlobalDecls` を `PythonHS.VM.CollectFunctionGlobalDecls` へ責務分離し、`RunInstructions.hs` の200行制約を回復
  - [x] P5継続: focused実行（`--match "RunnerEdge"`）→品質ゲート（`cabal run check-structure` / `cabal test`）で 654 examples green を確認
  - [x] P5継続: VM縦スライス27として `RunnerEdge` の lexer 境界（`UnexpectedCharacter '@'`, dedent不整合, 先頭/区切りタブ受理）を `RunSourceVmSpec` / `RunnerVmParitySpec` へ移植
  - [x] P5継続: focused実行（`--match "lexer"`）で lexer 境界追加ケースのグリーンを確認
  - [x] P5継続: 品質ゲート再実行（`cabal run check-structure` / `cabal test`）で 644 examples green を確認
  - [x] P5継続: VM縦スライス26として `RunnerEdge` の非keyword parse 境界（`print/global` malformed、`if/def/while/for` body欠落、standalone `elif/else`、先頭インデント、header colon欠落）を `RunSourceVmSpec` / `RunnerVmParitySpec` へ移植
  - [x] P5継続: focused実行（`--match "parse"`）で parse 境界追加ケースのグリーンを確認
  - [x] P5継続: 品質ゲート再実行（`cabal run check-structure` / `cabal test`）で 639 examples green を確認
  - [x] P5継続: VM縦スライス25として type annotation 由来 parse 境界（`def f(a: int)` / `def f() -> int`）を `RunSourceVmSpec` / `RunnerVmParitySpec` へ移植
  - [x] P5継続: focused実行（`--match "unsupported"`）で追加ケースを含む parse 境界のグリーンを確認
  - [x] P5継続: 品質ゲート再実行（`cabal run check-structure` / `cabal test`）で 623 examples green を確認
  - [x] P5継続: VM縦スライス24として `RunnerEdge` の keyword 由来 parse 境界ケース（mixed keyword→positional、`*[...]` / `**{}`、`*args` / `**kwargs`、`def f(*, a)` / `def f(a, /)`）を `RunSourceVmSpec` / `RunnerVmParitySpec` へ移植
  - [x] P5継続: keyword 優先順位残件（duplicate vs second Name、duplicate vs unexpected、unexpected/multiple values vs count mismatch）を parity/VM spec へ追加して固定
  - [x] P5継続: focused実行（`--match "keyword"` / `--match "unsupported"`）で追加ケースのグリーンを確認
  - [x] P5継続: 品質ゲート再実行（`cabal run check-structure` / `cabal test`）で 621 examples green を確認
  - [x] P5継続: VM縦スライス23として `RunnerEdge` の keyword 残件（first duplicate source-order、first keyword eval/Name precedence、multiple values 優先順位、first unexpected source-order）を `RunSourceVmSpec` / `RunnerVmParitySpec` へ移植
  - [x] P5継続: 実装差分なしで追加ケースが既存VMで満たされることを focused実行（`--match "keyword"`）で確認
  - [x] P5継続: 品質ゲート再実行（`cabal run check-structure` / `cabal test`）で 608 examples green を確認
  - [x] P5継続: VM縦スライス22として `RunnerEdge` の default参照/位置ケースを parity/VM spec へ移植（missing識別子位置、composite default位置、leftmost評価順）
  - [x] P5継続: VM Name error 文言を `undefined identifier` へ統一し、AST/evaluator とエラーメッセージ規約を整合
  - [x] P5継続: focused実行（`--match "default"`）→全体ゲートで 599 examples green を確認
  - [x] P5継続: VM縦スライス21として default競合ケースを `RunSourceVmSpec` / `RunnerVmParitySpec` に拡張（`duplicate/unexpected` vs default builtin keyword rejection）
  - [x] P5継続: default評価位置ケース（`b = 1 / 0`）と count mismatch 優先ケース（`print f(1)`）を parity に追加してAST/VM一致を固定
  - [x] P5継続: 実装差分なしで既存VMが仕様を満たすことを focused実行（`--match "default"`）と全体ゲートで確認
  - [x] P5継続: VM縦スライス20として `RunnerEdge` の keyword 優先順位ケースを `RunSourceVmSpec` / `RunnerVmParitySpec` へ移植拡張
  - [x] P5継続: 追加ケース（`len(x=missing)`, `d.update(k=1)`, `d.update(k=len(1))`, `f(1, a=2, b=3)`, `f(1,2,b=3,a=4)`, `f(b=len(1))`）で AST/VM 一致を固定
  - [x] P5継続: 実装差分なしでグリーン維持を確認（仕様固定の回帰拡張）
  - [x] P5継続: VM縦スライス19として `CallExpr` の引数コードを `CallFunction` 命令へ遅延保持し、実行時に左から評価する方式へ更新
  - [x] P5継続: builtin 呼び出しで keyword 引数を検出した場合、引数式評価より先に rejection を返す優先順位へ整合
  - [x] P5継続: user-defined 呼び出しで duplicate keyword を値式評価前に検出する優先順位へ整合
  - [x] P5継続: `EvaluateBuiltinArgs` / `EvaluateUserArgs` に責務分離し、構造制約（1ファイル1トップレベル関数/200行）と警告ゼロを維持
  - [x] P5継続: `RunSourceVmSpec` / `RunnerVmParitySpec` に precedence ケース（`len(x=len(1))`, `f(a=1, a=len(1))`）を追加して失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス18として keyword 引数エラー系（duplicate/unexpected/multiple values/builtin keyword拒否）を `RunSourceVmSpec` に追加
  - [x] P5継続: `RunnerVmParitySpec` に keyword 引数エラー系ケースを追加し、AST/VM のエラー互換を固定
  - [x] P5継続: 重点実行（`--match "keyword argument"`, `--match "multiple values for parameter"`）で失敗テスト先行を確認し、そのままグリーンを維持
  - [x] P5継続: VM縦スライス17として `CallFunction` 命令に引数種別メタデータ（positional/keyword）を追加し、keyword 呼び出し束縛をVM実行器で実装
  - [x] P5継続: `PythonHS.VM.BindCallArguments` を追加し、duplicate/unexpected/multiple values/count mismatch の束縛エラー規約をVM経路へ導入
  - [x] P5継続: `PythonHS.VM.CompileCallArgsAt` / `PythonHS.VM.FirstKeywordArg` へ責務分離し、`check-structure` の200行制約を維持
  - [x] P5継続: `RunSourceVmSpec` / `RunnerVmParitySpec` に keyword 呼び出し成功ケースを追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス16として `FunctionDefDefaultsStmt` を命令化し、default引数の省略呼び出しをVMで実行可能化
  - [x] P5継続: `CallFunction` 実行で default 式評価（呼び出し時評価・前段引数参照・副作用出力伝播）を追加
  - [x] P5継続: `RunSourceVmSpec` / `RunnerVmParitySpec` / `CLISpec` に default 引数ケースを追加・更新し、失敗テスト先行でグリーン化
  - [x] P5継続: `ResolveRunnerEngine` を追加して engine 解決ロジックを共有化（`runFile` / REPL）
  - [x] P5継続: `replEvalLines` / `startRepl` は `PYTHON_HS_RUNNER_ENGINE=vm` で未対応メッセージを返すガードを追加（REPLの環境保持・repr互換維持のため）
  - [x] P5継続: `CLISpec` に REPL `vm` 指定時の未対応メッセージケースを追加
  - [x] P5継続: `RunnerEngine` / `runSourceWithEngine` を追加し、AST/VM 実行経路を関数レベルで切替可能化
  - [x] P5継続: `CLI.RunFile` が `PYTHON_HS_RUNNER_ENGINE` を参照して `ast`（既定）/`vm` を切替する最小スイッチを導入
  - [x] P5継続: `CLISpec` に runFile の `vm` 切替ケースと未知値時の `ast` フォールバックケースを追加
  - [x] P5継続: `RunnerVmParitySpec` を20ケースへ拡張し、`runSource` と `runSourceVm` の一致範囲を RunnerCore/Edge 対応済み領域へ拡大
  - [x] P5継続: `RunnerVmParitySpec` のケースを15件へ拡張（trailing comma, float, nested pass, method-call style builtin, range拡張, runtime/lexer/parse error）
  - [x] P5継続: VM縦スライス14として `Test.Runner.RunnerVmParitySpec` を追加し、`runSource` と `runSourceVm` の結果一致をMVPサブセットで固定
  - [x] P5継続: parity 対象を代入/制御構文/関数/for/break-continue/global/複合代入/list・dict builtin/代表エラーへ拡張
  - [x] P5継続: VM縦スライス13として dict 系 builtin（`clear` / `keys` / `get` / `update` / `setdefault` / `values` / `items`）を追加
  - [x] P5継続: `RunSourceVmSpec` に dict 系 builtin の成功系・代表エラー系を追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス12として `remove` / `insert` / `pop` の builtin dispatch を追加
  - [x] P5継続: `RunSourceVmSpec` に list/dict の `pop` と `remove`/`insert` 成功系・代表エラー系を追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス11として `append` / `sort` / `reverse` の builtin dispatch を追加
  - [x] P5継続: `RunSourceVmSpec` に list builtin 成功系と型/引数エラーの代表ケースを追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス10として `len` / `bool` / `range` の builtin dispatch を `CallFunction` に追加
  - [x] P5継続: `PythonHS.VM.CallBuiltin` を新設し、引数個数/型エラー文言と `range` step=0 エラーを既存規約へ整合
  - [x] P5継続: `RunSourceVmSpec` に builtin 成功系（`len`/`bool`/`range`）と代表エラー系を追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス9として `DeclareGlobal` を導入し、関数内 `global` 宣言の代入先をグローバル環境へ反映
  - [x] P5継続: 複合代入文を `LoadName + ApplyBinary + StoreName` へコンパイルし、VM実行器で評価可能化
  - [x] P5継続: `RunSourceVmSpec` に複合代入と関数内 `global` 更新ケースを追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス8として `break` / `continue` をループ文脈付きコンパイルで導入し、ループ外使用時のエラー文言を互換化
  - [x] P5継続: `LoopGuard` 命令を導入し、`while` / `for` の反復上限（`maxLoopIterations`）をVM実行器で強制
  - [x] P5継続: `RunSourceVmSpec` に `break/continue` 制御と反復上限境界（2000/2001）ケースを追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス7として `ForSetup` / `ForNext` 命令を導入し、`for in int/list/dict` をVMで実行可能化
  - [x] P5継続: `ListExpr` / `DictExpr` を `BuildList` / `BuildDict` 命令へコンパイルし、for反復対象の式互換を拡張
  - [x] P5継続: `RunSourceVmSpec` に for反復成功系と iterable型エラーケースを追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス6として `ApplyUnaryMinus` / `ApplyNot` 命令を導入し、単項演算をVMで実行可能化
  - [x] P5継続: `RunSourceVmSpec` に単項演算（`-x`, `not 0/1/None`）ケースを追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス5として `CompileProgram` の式コンパイルをインデックス追跡化し、`and`/`or` をジャンプ命令ベースの厳密短絡へ更新
  - [x] P5継続: `RunSourceVmSpec` に短絡時の右辺未評価（副作用なし）テストを追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス4として `ApplyBinary` 命令を導入し、算術/比較/論理二項演算を実行器で評価可能化
  - [x] P5継続: `FloatExpr` / `NoneExpr` を `CompileProgram` でVM定数へ変換し、VM式カバレッジを拡張
  - [x] P5継続: `RunSourceVmSpec` に float演算・比較・論理演算の失敗テストを先行追加してグリーン化
  - [x] P5継続: VM縦スライス3として `def`/`call`/`return` の命令（`DefineFunction` / `CallFunction` / `ReturnTop`）を導入
  - [x] P5継続: `PythonHS.VM.RunInstructions` に関数フレーム実行（ローカル引数束縛・戻り値スタック復帰）を追加
  - [x] P5継続: `RunSourceVmSpec` に関数定義・呼び出し成功系を追加し、失敗テスト先行でグリーン化
  - [x] P5継続: VM縦スライス2として `if` / `while` のジャンプ命令（`JumpIfFalse` / `Jump`）を導入
  - [x] P5継続: `PythonHS.VM.CompileProgram` を制御構文対応し、`RunSourceVmSpec` に `if/else`・`while` 成功系を追加して固定
  - [x] 警告修正: `PythonHS.VM.RunInstructions` の truthiness 判定を全 `Value` コンストラクタ網羅へ修正
  - [x] P5開始: VM基盤導入マイルストーンを開始（MVP互換・並行運用）
  - [x] P5初回実装: `PythonHS.RunSourceVm` / `PythonHS.VM.*` を追加し、代入・`print`・`+` の最小実行をVM経路で実装
  - [x] P5初回テスト: `Test.VM.RunSourceVmSpec` を追加して失敗テスト先行→実装でグリーン化
  - [x] Runner拡張: `PythonHS.Runner` から `runSourceVm` を公開
  - [x] 運用ルール更新: 行数上限違反の解消で空行削除を禁止し、責務分離による別ファイル化を `AGENTS.md` に明記
  - [x] ドキュメント整合: `README` の float 関連仕様（literal形式、数値演算、`bool`/`sort`）を実装現状へ更新
  - [x] 追補（float互換）: 実行系で `1.` / `.5` / `1e3` / `1.2e-3` を固定する Eval/Runner テストを追加
  - [x] 不具合修正（float literal）: parser の `read` 失敗を回避するため `FloatToken` を正規化（先頭/末尾ドット補正）し、`1.` 実行時クラッシュを解消
  - [x] 追補（float互換）: `sort` を数値リスト（int/float混在）対応へ拡張し、非数値要素時は `Type error: sort expects list of number` を返す仕様で Eval/Runner テストを固定
  - [x] 追補（float互換）: `bool(0.0)==0` / `bool(0.5)==1` を Eval/Runner テストで固定し、builtin `bool` を `FloatValue` 対応
  - [x] 品質ゲート再確認（追補後）: `cabal test`（514 examples）/ `cabal run check-structure` 成功
  - [x] P4完了: `float` 導入を完了（Lexer/Parser/AST/Evaluator/Runner）し、`cabal test`（514 examples）と `cabal run check-structure` を通過
  - [x] 仕様固定（float literal）: `1.23` / `1.` / `.5` / 指数表記（`1e3`, `1.2e-3`）を受理することを Lexer/Parser テストで固定
  - [x] 仕様固定（数値演算）: `/` は実数除算、`//` は床除算、`%` は float 含む数値同士で評価可能とし、ゼロ除算メッセージ規約を維持
  - [x] 仕様固定（混在比較）: `int` と `float` の `== != < > <= >=` は暗黙昇格で評価することを Eval テストで固定
  - [x] 回帰防止（字句境界）: `1.append(2)` を `1.` と誤字句化しないことを Lexer テストで固定
  - [x] 仕様差分反映（Runner）: `/` と `/=` の期待出力を `3.5` / `4.0` へ更新
  - [x] P4スコープ拡張: `float` 導入マイルストーンを開始（literal拡張・評価規則更新・テスト再固定）
  - [x] P4開始: 計画管理の主軸を「P3機能追加」から「仕様整合と品質維持」へ移行
  - [x] 仕様整合: 反復回数ガードの正式仕様を `2000` 上限に統一（`2000` 成功 / `2001` 失敗）
  - [x] （引数評価エラーの優先順位・位置）
  - [x] 仕様固定（エラー優先順位: multiple values と内側Name errorの衝突）: `f(1, a=len(missing))` は multiple values 検出より先に内側 `len` の `Name error` を返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: multiple values と内側builtin keyword拒否の衝突）: `f(1, a=len(x=[1]))` は multiple values 検出より先に内側 `len` の builtin keyword 未対応エラーを返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: unexpected keyword と Name error の衝突）: `f(b=missing)` は unexpected keyword 検出より先に keyword 引数式の `Name error` を返し、`f(b=2)`/`f(1, b=2)` は従来どおり unexpected keyword を返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: multiple values と Name error の衝突）: `f(1, a=missing)` は keyword 引数式の `Name error` を返し、`f(1, a=2)` は multiple values 検出を返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: duplicate keyword と Name error の衝突）: `f(a=missing, a=2)` は先頭 keyword の `Name error` を返し、`f(a=1, a=missing)` は2番目 keyword の duplicate 検出を優先することを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: builtin keyword拒否 と Name error の衝突）: `len(x=missing)` は keyword 値式の `Name error` よりも builtin keyword 未対応エラーを優先して返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: method-style builtin keyword拒否 と引数式評価の衝突）: `d.update(k=len(1))` は keyword 値式の型エラーよりも method-style builtin keyword 未対応エラーを優先して返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: builtin keyword拒否 と引数式評価の衝突）: `len(x=len(1))` は keyword 値式の型エラーよりも builtin keyword 未対応エラーを優先して返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: unexpected keyword と引数式評価の衝突）: `f(b=len(1))` は unexpected keyword 検出より先に keyword 引数式の評価エラーを返し、`f(b=2)`/`f(1, b=2)` は従来どおり unexpected keyword を返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: multiple values と引数式評価の衝突）: `f(1, a=len(1))` は keyword 引数式の評価エラーを返し、`f(1, a=2)` は multiple values 検出を返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: duplicate keyword と引数式評価の衝突）: `f(a=len(1), a=2)` は先頭 keyword 引数式の評価エラーを返し、`f(a=1, a=len(1))` は2番目 keyword の duplicate 検出を優先することを Runner/Evaluator で固定
  - [x] 仕様固定（mixed call 右側keywordエラー位置）: 混在呼び出しで positional 引数式が成功し後続 keyword 引数式のみ失敗する場合（例: `f(1, b=len(1))`）、後続 keyword 引数式の位置でエラーを報告することを Runner/Evaluator で固定
  - [x] 仕様固定（keyword-only 右側エラー位置）: keyword-only 呼び出しで左側 keyword 引数式が成功し右側のみ失敗する場合（例: `f(a=1, b=len(1))`）、右側引数式の位置でエラーを報告することを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: keyword-only の左から評価）: keyword-only 呼び出しで複数引数式がエラーになり得る場合、左端の keyword 引数式エラー（例: `f(a=len(1), b=len(1))` の `a` 側）を優先して返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: positional + keyword の左から評価）: 混在呼び出しで positional/keyword 両方の引数式がエラーになり得る場合、左端の引数式エラー（例: `f(len(1), b=len(1))` の先頭 `len(1)`）を優先して返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: positional引数評価 vs default評価）: 呼び出し時に positional 引数式の評価エラーと未指定default式の評価エラーが競合する場合、positional 引数式のエラーを先に返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: 引数評価 vs default評価）: 呼び出し時に明示引数式の評価エラーと未指定default式の評価エラーが競合する場合、明示引数式のエラーを先に返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: 引数評価 vs default内builtin keyword拒否）: `def f(a, b=len(x=[1]))` で呼び出し時に明示/positional 引数式の評価エラーがある場合、未指定default側の builtin keyword 未対応エラーより先に引数式エラーを返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: duplicate/unexpected/multiple values vs default内builtin keyword拒否）: `def f(a,b,c=len(x=[1]))` の呼び出しで `duplicate keyword` / `unexpected keyword` / `multiple values` が起こる場合、未指定default側の builtin keyword 未対応エラーより先に各引数束縛エラーを返すことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: count mismatch vs default内builtin keyword拒否）: `def f(a,b,c=len(x=[1]))` の呼び出しで必須引数不足がある場合、未指定default側の builtin keyword 未対応エラーより先に `Argument count mismatch` を返すことを Runner/Evaluator で固定
  - [x] 仕様固定（count mismatch の位置規約）: ユーザー定義関数で `count mismatch` が発生する場合（引数過多・必須不足・keyword後positional の AST 直指定ケースを含む）、常に call-site 位置（`CallExpr` 位置）を報告することを Runner/Evaluator で固定
  - [x] 仕様固定（エラー優先順位: unexpected keyword vs multiple values）: 同一呼び出しで未知キーワードと多重束縛が同時に起こり得る場合（`f(1, a=2, b=3)`）、`multiple values` より先に `unexpected keyword` を返すことを Runner/Evaluator で固定
  - [x] 仕様固定（unexpected keyword の位置優先）: `f(1, z=2, b=3)` のように `unexpected keyword` と `count mismatch` が競合し得る場合でも、`count mismatch` の呼び出し位置ではなく最初の未知キーワード位置（`z`）を報告することを Runner/Evaluator で固定
  - [x] 仕様固定（unexpected keyword の報告順）: 未知キーワードが複数ある呼び出し（`f(z=1, b=2)`）では、辞書順ではなくソース順で最初に出現した未知キーワード（`z`）を報告することを Runner/Evaluator で固定
  - [x] 仕様固定（duplicate keyword の報告順）: 同一呼び出しで複数の duplicate 候補がある場合（`f(a=1, b=2, a=3, b=4)`）、ソース順で最初に検出される duplicate（`a`）を報告することを Runner/Evaluator で固定
  - [x] 仕様固定（multiple values の報告順）: 同一呼び出しで複数の multiple values 候補がある場合（`f(1,2,b=3,a=4)`）、パラメータ順ではなくソース順で最初に衝突した keyword 側（`b`）を報告することを Runner/Evaluator で固定
  - [x] 仕様固定（builtin count mismatch の位置規約）: 組み込み関数/メソッド呼び出し（`len` / `update` / `setdefault`）で引数個数不一致が発生する場合、常に call-site 位置を報告することを Runner/Evaluator で固定
  - [x] 回帰重複固定（RunnerCore）: 上記 builtin count mismatch の call-site 位置規約を `RunnerCoreSpec`（`len()` / `{}.update()`）にも重複追加し、統合回帰の耐性を強化
  - [x] テスト可読性改善: `RuntimeErrorSpec` の巨大ブロック（function call argument errors）から default衝突3ケースを独立 `it` へ分割し、仕様不変のまま保守性を向上
  - [x] テスト可読性改善: `RuntimeErrorSpec` の `reports dictionary builtin errors` を「型/値エラー」と「引数個数不一致」に分割し、仕様不変のまま見通しを改善
  - [x] テスト可読性改善: `RuntimeErrorSpec` の `reports pop builtin errors` を「型/値エラー」と「引数個数不一致」に分割し、仕様不変のまま見通しを改善
  - [x] テスト可読性改善: `RuntimeErrorSpec` の `clear` / `insert` / `remove` builtin エラーブロックを「型/値エラー」と「引数個数不一致」に分割し、`setdefault` は型エラー専用名へ整理して仕様不変のまま可読性を改善

  - [x] （default参照・評価順）
  - [x] 仕様固定（評価順: positional + keyword + default）: 混在呼び出し（例: `add(probe(1), c=probe(3))`）では positional/keyword 引数式を先に左から評価し、未指定 default式（例: `b=probe(a)`）を後続評価する順序を Runner/Evaluator で固定
  - [x] 仕様固定（keyword評価順×default参照）: keyword引数式（例: `a=probe(1)`）を先に評価し、その結果を参照する default式（例: `b=probe(a)`）が後続で評価される順序を Runner/Evaluator で固定
  - [x] 仕様固定（default参照 + keyword束縛）: keyword引数で束縛されたパラメータ（例: `add(a=3)`）を default引数式（`b=a`）が参照できることを Runner/Evaluator で固定
  - [x] 関数機能拡張（default参照）: default引数式は、呼び出し時に先行して束縛済みの引数/先行defaultを参照できるようにし、`def f(a, b=2, c=b)` を Runner/Evaluator で成功系固定
  - [x] 仕様更新履歴（default参照境界）: 旧挙動では `c = b` を `Name error` として固定していたが、同日更新で先行束縛参照を許可する仕様へ移行
  - [x] 仕様固定（default参照境界）: default引数式から明示引数パラメータ（例: `c=a`）を参照できることを Runner/Evaluator で固定
  - [x] 仕様固定（default参照境界）: default引数式から後続パラメータ（例: `b=c`）を参照した場合は未束縛として `Name error`（式内位置）になることを Runner/Evaluator で固定
  - [x] 仕様固定（default参照負系）: default引数式中の未知識別子参照（例: `c=d`）は引き続き `Name error`（式内位置）として Runner/Evaluator で固定
  - [x] 仕様固定（default評価順）: 明示指定と未指定が混在する場合でも、未指定default式はパラメータ順（左から）で評価されることを Runner/Evaluator で固定
  - [x] 仕様固定（default評価順）: 未指定defaultが複数ある場合、default式はパラメータ順（左から）で評価されることを Runner/Evaluator で固定
  - [x] 仕様固定（default副作用）: default式内の副作用付き呼び出しは、引数が未指定のときだけ実行され、明示指定時は実行されないことを Runner/Evaluator で固定

  - [x] （default式内の複合式・builtin・エラー位置）
  - [x] 仕様固定（default + builtin副作用）: default引数式に組み込み呼び出しを含む副作用付き式（例: `c=probe(len([a,b]))`）を置いた場合、引数未指定時のみ評価されることを Runner/Evaluator で固定
  - [x] 仕様固定（default + builtin副作用 上書き）: 上記 default が明示引数で上書きされた場合は default 式が評価されないことを Runner/Evaluator で固定
  - [x] 仕様固定（default + builtin）: default引数式で組み込み呼び出し（例: `c=len([a,b])`）を使い、先行束縛済み引数/defaultを参照して評価できることを Runner/Evaluator で固定
  - [x] 仕様固定（default複合式）: default引数式の複合参照（例: `c=b+a`）で、先行束縛済み引数/defaultを利用して評価できることを Runner/Evaluator で固定
  - [x] 仕様固定（default + builtin エラー位置）: default引数式で束縛済み値を介して組み込み型エラーが発生した場合（例: `b=len(a)` かつ `a` が int）、組み込み呼び出し位置を報告することを Runner/Evaluator で固定
  - [x] 仕様固定（default + builtin内識別子位置）: default引数式内の `len([a, missing])` のような式で未定義識別子が出た場合、識別子位置を `Name error` として報告することを Runner/Evaluator で固定
  - [x] 仕様固定（default複合式エラー位置）: default引数の複合式内で未知識別子を参照した場合、未定義識別子の位置（例: `d`）を `Name error` として報告することを Runner/Evaluator で固定
  - [x] 仕様固定（default評価順）: 明示指定と未指定が混在する場合でも、未指定default式はパラメータ順（左から）で評価されることを Runner/Evaluator で固定
  - [x] 仕様固定（default評価順）: 未指定defaultが複数ある場合、default式はパラメータ順（左から）で評価されることを Runner/Evaluator で固定
  - [x] 仕様固定（default副作用）: default式内の副作用付き呼び出しは、引数が未指定のときだけ実行され、明示指定時は実行されないことを Runner/Evaluator で固定
  - [x] 仕様固定（エラー位置）: default引数式内の組み込み型エラー（例: `len(1)`）も式内の呼び出し位置を報告することを Runner/Evaluator で固定
  - [x] 仕様固定（エラー位置）: default引数式の `Name error` 位置も式内識別子位置を報告することを Runner/Evaluator で固定
  - [x] 仕様固定（エラー位置）: default引数式の評価中に発生するランタイムエラーは、関数定義ヘッダ位置ではなく default 式内の演算位置を報告することを Runner/Evaluator で固定
  - [x] 仕様固定（default評価）: default引数式で参照する global 値は関数定義時ではなく呼び出し時点の環境を使うことを Runner/Evaluator の両層テストで固定
  - [x] 仕様固定（評価順）: default引数式と明示引数式が混在する場合、明示引数を先に評価し、未指定defaultのみ後続評価する順序を Runner/Evaluator の両層テストで固定
  - [x] 仕様固定（評価順）: 混在呼び出し（`positional + keyword`）でも引数式が左から順に評価されることを Runner/Evaluator の両層テストで固定
  - [x] 仕様固定（評価順）: keyword-only 呼び出し引数は左から順に評価されることを Runner/Evaluator の両層テストで固定
  - [x] 仕様明文化: メソッド呼び出し形式でも keyword 引数構文は parser で受理し、組み込み評価時に専用エラーで拒否する方針を固定
  - [x] 回帰追加（Parser/Runner/Evaluator）: `d.update(k=1)` 系ケースを追加し、AST生成と実行時拒否文言/位置を固定
  - [x] 回帰強化（Parser層）: 呼び出し引数境界を追加（`positional -> keyword(keyword...)` の受理、keyword群の末尾カンマ受理）
  - [x] 回帰強化（Parser層）: keyword引数列の後に positional が現れた場合の parse error 位置を追加固定
  - [x] 回帰強化（Evaluator層）: 関数呼び出しエラー優先順位（`duplicate` / `unexpected` / `multiple values`）を AST 直指定テストで固定
  - [x] 回帰強化（Evaluator層）: 組み込み関数の keyword 引数拒否を AST 直指定テストで固定
  - [x] 仕様明文化: ユーザー定義関数呼び出しのエラー優先順位を固定（`duplicate keyword` > `unexpected keyword` > `multiple values` > `count mismatch`）
  - [x] 回帰追加: `RunnerEdgeSpec` に優先順位を確認する3ケースを追加
  - [x] 組み込み関数ポリシー明文化: keyword 引数は未対応として専用エラーを返す（`Argument error: keyword arguments are not supported for builtin <name> at <pos>`）
  - [x] 回帰追加: `RunnerEdgeSpec` に `len(x=[1])` ケースを追加し、拒否文言と位置を固定
  - [x] 関数呼び出しエラー改善: 未知キーワード引数を専用エラーで報告（`Argument error: unexpected keyword argument <name> at <pos>`）
  - [x] 回帰追加: `RunnerEdgeSpec` に `f(b=2)` ケースを追加し、エラー文言と位置を固定
  - [x] 関数呼び出しエラー改善: 重複キーワード引数を専用エラーで報告（`Argument error: duplicate keyword argument <name> at <pos>`）
  - [x] 関数呼び出しエラー改善: 位置引数とキーワード引数の多重束縛を専用エラーで報告（`Argument error: multiple values for parameter <name> at <pos>`）
  - [x] 回帰追加: `RunnerEdgeSpec` に上記2ケースを追加してエラー文言と位置を固定
  - [x] 関数呼び出し拡張（最小）: 位置引数→キーワード引数の混在（`f(1, b=2)`）を導入
  - [x] 仕様整理: `keyword -> positional`（`f(a=1, 2)`）は引き続き parse error として固定
  - [x] 回帰更新: `mixed positional then keyword` の Parser/Runner 負系を成功系へ置換
  - [x] 関数呼び出し拡張（最小）: 呼び出し側キーワード引数 `f(a=1)` を導入（AST/parse/eval/runner）
  - [x] 仕様整理: キーワード引数はユーザー定義関数呼び出しで有効、位置引数との混在は引き続き parse error として固定
  - [x] 回帰更新: `ParserErrorSpec` の `f(a=1)` 未対応固定を撤回し、`ParseProgramSpec` と `RunnerEdgeSpec` の成功系へ置換
- 2026-02-28
  - [x] 回帰防止（Parser/Runner）: 関数定義の戻り値型注釈（`def f() -> int`）は未対応として parse error を固定
  - [x] 回帰防止（Parser/Runner）: 関数定義の型注釈記法（`def f(a: int)`）は未対応として parse error を固定
  - [x] 回帰防止（Parser/Runner）: 呼び出し側の位置/キーワード混在（`f(1, a=2)`, `f(a=1, 2)`）は未対応として parse error を固定
  - [x] 回帰防止（Parser/Runner）: 定義側位置専用区切り（`def f(a, /)`）は未対応として parse error を固定
  - [x] 回帰防止（Parser/Runner）: 定義側キーワード専用区切り（`def f(*, a)`）は未対応として parse error を固定
  - [x] 回帰防止（Parser/Runner）: 呼び出し側の辞書展開（`f(**{})`）は未対応として parse error を固定
  - [x] 回帰防止（Parser/Runner）: 呼び出し側の引数展開（`f(*[1,2])`）は未対応として parse error を固定
  - [x] 回帰防止（Parser/Runner）: 可変引数構文（`def f(*args)`, `def f(**kwargs)`）は未対応として parse error を固定
  - [x] 回帰防止（Parser/Runner）: 呼び出し側キーワード引数（`f(a=1)`）は未対応として parse error を固定
  - [x] 回帰防止（Parser/Runner）: 重複引数名 + デフォルト引数（`def f(a=1, a=2)`）の parse error をテストで固定
  - [x] 関数機能拡張: 重複引数名を禁止（`def f(a, a)` を parse error 化）
  - [x] 回帰防止（Parser/Runner）: 重複引数名の負系テストを追加し、エラー位置を固定
  - [x] 回帰防止（Parser/Runner）: デフォルト引数付き関数定義の末尾カンマ（`def f(a, b=2,)`）をテストで固定
  - [x] 回帰防止（Parser単体）: デフォルト引数付き関数定義の AST 生成を `ParseProgramSpec` で固定
  - [x] 回帰防止（Parser単体）: デフォルト引数後の必須引数を禁止する parse error 位置を `ParserErrorSpec` で固定
  - [x] 関数機能拡張: 引数順序規則を追加（`def f(a=1, b)` は parse error）
  - [x] 回帰防止: `RunnerEdgeSpec` にデフォルト引数後の必須引数を禁止する負系テストを追加
  - [x] 関数機能拡張: デフォルト引数付き関数定義を追加（`def add(a, b = 2): ...`）
  - [x] 関数呼び出し拡張: 省略された末尾引数をデフォルト式で補完する評価を追加
  - [x] 回帰防止: `RunnerEdgeSpec` にデフォルト引数の成功系/引数不足エラー系テストを追加
  - [x] REPL互換改善: 辞書の文字列キー表示（`{'k': 1}` 形式）を単体/対話REPLテストで固定
  - [x] REPL互換改善: 文字列式結果のエスケープ表示（`\t` / `\\` / `\'`）をテストで固定
  - [x] REPL受け入れ強化: 対話REPL実行テストに文字列エスケープ表示ケースを追加
  - [x] REPL互換改善: 式結果表示を `print` 出力と分離し、REPL専用フォーマット（repr風）を導入
  - [x] REPL互換改善: 文字列の式結果をクオート付き（`'...'`）で表示するよう変更
  - [x] 回帰防止: `CLISpec` に REPL文字列表示のクオートと list 内要素表示の repr 互換テストを追加
  - [x] REPL受け入れ強化: 対話REPL実行テストに式結果表示（変数利用・複合式）を追加
  - [x] REPL受け入れ強化: 対話REPL実行テストに `None` 式結果の非表示ケースを追加
  - [x] REPL改善: 単独式入力（例: `1 + 2`）を文パース失敗時に式として評価し、結果を表示するフォールバックを追加
  - [x] REPL改善: 式評価結果が `None` の場合は表示しない挙動を追加（CPython互換の最小挙動）
  - [x] 回帰防止: `CLISpec` に REPL式表示（通常/環境利用/None抑制）テストを追加
  - [x] REPL改善: `exit()` 入力で対話REPLを終了できるよう `startRepl` を更新（通常評価せず終了）
  - [x] REPL改善: `replEvalLines` でも `exit()` で入力列評価を打ち切る挙動を追加
  - [x] 回帰防止: `CLISpec` に `exit()` 終了テスト（`replEvalLines` / 対話実行）を追加
  - [x] 品質ゲート再確認: `cabal test`（339 examples）/ `cabal run check-structure` 成功
- 2026-02-26
  - [x] P3継続: `setdefault(dict, key)` を追加（default省略時に `None` を補完、関数/メソッド形式を eval/runner で固定）
  - [x] P3継続: `update(dict, otherDict)` を追加（既存キー上書き+新規キー追加の辞書マージを eval/runner で固定）
  - [x] CI調整: GitHub Actions に `libncurses-dev` インストール手順を追加し、`haskeline` の `-ltinfo` リンク依存を満たすよう修正
  - [x] 非Nix再確認: `cabal test`（332 examples）/ `cabal run check-structure` 成功（`libncurses-dev` 導入後）
  - [x] REPL拡張: 入力処理を `haskeline` に移行し、矢印キーでの編集・履歴操作を有効化
  - [x] 依存調整: `python-hs.cabal` の library 依存に `haskeline` を追加
  - [x] 環境調整: `cabal.project` に `constraints: haskeline -terminfo` を追加（非Nix環境でのリンク回避を試行）
  - [x] Nix調整: `flake.nix` の dev shell に `ncurses` を追加し、REPL依存ライブラリを提供
  - [x] 品質ゲート（Nix）: `nix develop -c cabal test`（332 examples）/ `nix develop -c cabal run check-structure` 成功
  - [x] REPL調査: 初回/エラー後にプロンプトが出ない問題を修正（`isEOF` 先行判定を廃止し、入力待ちを `getLine` のEOF処理へ変更）
  - [x] REPL調査: 対話実行でのプロンプト回帰テストを追加（先頭 `>>>` 表示とエラー後の再表示を固定）
  - [x] REPL調査: EOF時に未送信バッファを評価して終了するよう `startRepl` を修正（ブロック入力終端の取りこぼしを解消）
  - [x] REPL調査: `CLISpec` を拡張（空行扱い、EOF送信、実行時エラー後継続、失敗後の環境維持、対話実行のEOFフラッシュ）
  - [x] 品質ゲート再確認: `cabal test`（331 examples）/ `cabal run check-structure` 成功
  - [x] P3継続: 辞書メソッド構文の回帰面を補完（`values/items/get(default)/pop(default)` と代表負系を固定）
  - [x] P3継続: 組み込みメソッド呼び出しを拡張（`remove` / `insert` / `sort` / `reverse` を受け入れテストで固定）
  - [x] P3継続: メソッド呼び出し時の型エラー位置互換を固定（`print 1.append(2)` で `at 1:9`）
  - [x] P3継続: 組み込みメソッド呼び出しを拡張（`update` / `pop` / `clear` の list/dict ケースを受け入れテストで固定）
  - [x] P3継続: 組み込みメソッド呼び出しの適用範囲を拡張（連鎖呼び出し・辞書組み込みの受け入れテストを追加）
  - [x] P3継続: 組み込みメソッド呼び出しの最小導入（`x.append(3)` を `append(x, 3)` と等価に評価）
  - [x] P3継続: `remove(list, value)` を追加（先頭一致要素のみ削除、未発見は Value error を eval/runner で固定）
  - [x] 開発環境の再現性向上のため `flake.nix` を追加（`nix develop` で GHC/Cabal/HLS/整形・Lint ツールを提供）
  - [x] `flake.nix` に `checks` を追加し、`nix flake check` でテストと `check-structure` を実行可能化
  - [x] `checks.cabal-test` を `runCommand` ラッパー化し、`nix flake check -L` 時にテスト実行済みログを明示
  - [x] `README` に `nix flake check -L path:.`（ログ表示あり）手順を追記
- 2026-02-24
  - [x] READMEを新規作成し、実装済みPythonサブセット機能とMVP境界（未対応範囲）を明文化
- 2026-02-19
  - [x] `PythonHS.CLI` を機能別モジュールへ分割
  - [x] 構造チェックを Haskell 実装へ移行
  - [x] 命名規約・ファイル粒度ルールへの準拠を完了
- 2026-02-20
  - [x] パーサ: `if/else` 改行ケース対応
  - [x] 評価器: `if` / `while` / 関数ランタイムのテスト強化
  - [x] エラー報告: `ParserErrorSpec` / `RuntimeErrorSpec` 追加
  - [x] 統合: `RunnerSpec` / `CLISpec` / `MvpScenarioSpec` 拡充
  - [x] P1開始: 文字列のレキサー・パーサ対応
  - [x] P1継続: 文字列の `print` と文字列変数の `print` 対応
  - [x] P1継続: 文字列連結 `"a" + "b"` 対応（混在型は型エラー維持）
  - [x] P1継続: 組み込み `len` を追加（成功/型エラー/引数個数エラーをテスト化）
  - [x] P1継続: 文字列比較 `==` / `!=` の評価器・統合テストを追加
  - [x] P1継続: `for` / `break` / `continue` と `range`（1引数）を追加
    - ループ内 `break` / `continue` の制御伝播
    - ループ外 `break` / `continue` の位置付きエラー
  - [x] P1継続: リストの最小導入（`[1, 2]` の lex/parse/eval/runner）
  - [x] P1継続: `for ... in <list>` を追加（`range(n)` と併存）
  - [x] P1継続: 組み込み `len` を `list` に拡張（`len("abc")` と `len([1,2])` の併存）
  - [x] P1継続: 組み込み `append(list, value)` を追加（新規リストを返す）
  - [x] P1継続: 型規則エラーメッセージを整理（`+` 混在型、`for` iterable エラー）
  - [x] P1継続: 辞書の最小導入（`{k: v}` の lex/parse/eval/runner）
  - [x] P1継続: 辞書組み込み `keys(dict)` / `get(dict, key)` を追加
  - [x] P1継続: 組み込み `values(dict)` / `items(dict)` を追加
  - [x] P1継続: `range(start, stop[, step])` を追加（step=0 は runtime error）
  - [x] P1継続: 単項マイナスを拡張（`-2`, `-x`, `-(1+2)`）
  - [x] P1継続: 単項マイナスの型エラー文言を明確化（`-"a"` で専用メッセージ）
  - [x] P1継続: `keys` / `values` / `items` の入力順維持をテストで固定
  - [x] P1継続: MVP境界を固定（`pop` は未対応）
  - [x] P1継続: 組み込み呼び出しを関数形式に固定（メソッド構文は未対応）
  - [x] P2開始: 乗除剰余（`*` / `/` / `%`）を lexer/parser/evaluator に追加
  - [x] P2継続: `get(dict, key, default)` を追加（未発見時 default を返す）
  - [x] P2継続: `for ... in {k:v}` を追加（辞書はキー反復、挿入順を維持）
  - [x] P2継続: 未定義識別子/関数エラーを `Name error` 語彙に統一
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

## 現在のスコープ（P147: linter の別リポジトリ分離）
- [x] P147-1: `haskell-structure-lint` のローカル雛形を作成し、履歴を保持したまま `PythonHS.Structure.*` を `HsLint.*` へ改名する
- [x] P147-2: 走査対象・行数上限・除外パス・`skipFunctionPaths` を JSON 設定へ移す
- [x] P147-3: 統合 CLI `structure-lint` と互換 CLI `check-structure` / `detect-positional-args` を用意する
- [x] P147-4: 新リポジトリで `cabal test`（31 examples）と警告 0 / hlint 0 hints を確認する
- [x] P147-6: python-hs に `vendor/haskell-structure-lint` として取り込み、`cabal.project` と `structure-lint.json` を追加する
- [x] P147-7: 旧 `PythonHS.Structure.*` / `app/check-structure` / `app/detect-positional-args` / `Test.Structure.*` を削除し、品質ゲートを再検証する
- [x] P147-8: `cabal test` / `check-structure` / `ormolu` / `hlint` / `detect-positional-args` と `run-cpython-test`（71 cases, 0 failed）を再通過する
- [ ] P147-5: 新リポジトリを remote へ push する（リモート作成と origin 設定は完了。push はユーザーが実施）
- [x] P147-9: `vendor/haskell-structure-lint` を git submodule に置き換える（`.gitmodules` は GitHub URL を参照）
- メモ: ローカル雛形は `/tmp/opencode/haskell-structure-lint`（コミット `5418b73`、origin は `git@github.com:takanotume24/haskell-structure-lint.git`）。python-hs の submodule は同コミットを指す。

## 現在のスコープ（P148: CPython バルクテスト CLI とハング監視機構）
- [x] P148-1: `run-cpython-test` にバルク実行モードを追加（`--bulk` / `--all` / `--jobs N` / `--out FILE`）
- [x] P148-2: 並行実行を `forkIO` + `MVar` で実装（base のみ使用、`-threaded` + `rts` 依存追加）
- [x] P148-3: ハング原因の修正 — 非スレッド RTS では forkIO リンク先スレッドの例外が親の `takeMVar` に伝播しないため、チャンクごとに例外を捕捉して再送出する方式に変更
- [x] P148-4: バルク用ライブラリモジュールを追加（`ChunkList` / `RunChunksConcurrently` / `RunCaseIds` / `ListCpythonTestFiles` / `LoadAllCaseIds` / `BulkRunConfig` / `WritePassCaseLines` / `RunCpythonTestBulk`）
- [x] P148-5: バルク用 spec を追加（`ChunkListSpec` / `RunChunksConcurrentlySpec` / `LoadAllCaseIdsSpec` / `WritePassCaseLinesSpec` / `RunCpythonTestBulkSpec` / `RunCpythonTestCliSpec`）
- [x] P148-6: ハング監視 CLI `watch-process` を追加（`--poll` / `--heartbeat` / `--stall-warn` / `--stall-kill` フラグ、SIGTERM によるストールキル、スポーン失敗の報告）
- [x] P148-7: `watch-process` のライブラリモジュール 9 個と `WatchProcessSpec`（6 examples）を追加
- [x] P148-8: テストごとのタイムアウト機構 `PythonHS.TestSupport.WithExampleTimeout` を追加（デフォルト 30 秒、`PYTHON_HS_TEST_TIMEOUT` で上書き、ハングしたテストはバックグラウンドで残り他テストを塞がない）
- [x] P148-9: バルク/VM実行/watch-process 系 spec の `it` ブロックすべてにタイムアウトを適用
- [x] P148-10: `createProcess` の戻り値タプル順序（stdin, stdout, stderr）の誤束縛を修正し `watch-process` のパイプ生成失敗を解消
- [x] P148-11: ドキュメント追加（`doc/cpython-test-status.md`、README の CPython 互換状況セクション、AGENTS.md の CLI 化ルール）
- [x] P148-12: 全テスト PASS（1850 + 31 examples, 0 failures）

## 現在のスコープ（P149: 品質ゲートへの監視・自動停止の組込み）
- [x] P149-1: `quality-gate` の各ステップを `runWatchedProcess` 経由で実行するよう変更（出力のライブストリーム表示）
- [x] P149-2: `PythonHS.QualityGate.GateWatchdogConfigFrom` を追加（環境変数 `QUALITY_GATE_*` から監視閾値を構築、無効値はデフォルトに fallback）
- [x] P149-3: 監視のデフォルト値を確定（poll=1秒 / heartbeat=0 / stall警告=120秒 / 自動キル=900秒、`QUALITY_GATE_STALL_KILL_SECONDS=0` で自動キル無効）
- [x] P149-4: `GateWatchdogConfigFromSpec` を追加（デフォルト/上書き/0による無効化/無効値 fallback の 4 examples）
- [x] P149-5: `ExampleTimeoutError` をレコード構文の専用モジュールへ分離し、check-structure / detect-positional-args の違反を解消
- [x] P149-6: example ごとのタイムアウト（`PYTHON_HS_TEST_TIMEOUT`、デフォルト 30 秒）をリスクの高い spec に適用した状態を維持
- [x] P149-7: README に品質ゲートの監視・自動停止の挙動と環境変数を追記
- [x] P149-8: 全テスト PASS（1854 + 31 examples, 0 failures）と `cabal run quality-gate` 全項目 PASS を確認

## 現在のスコープ（P150: allowlist 採用 Wave（bulk スナップショット由来））
- [x] P150-1: バルク実行スナップショット（93 PASS 行）を決定論フィルタに通し、92 件を決定論 PASS として確定
- [x] P150-2: allowlist（87 件）との差分から新規採用候補 7 件を特定（test_long.py の任意精度整数系 6 件 + test_keywordonlyarg.py::test_mangling）
- [x] P150-3: bulk スナップショット時点では PASS いなかった 2 件（test_try_finally_no_exception / test_all_keywords_fail_to_be_used_as_names）が、現在のコードでは PASS することを allowlist 全体実行で確認（リグレッションなし）
- [x] P150-4: allowlist を 94 件に更新し、`cabal run run-cpython-test` で 94 cases, 0 failed を確認

## 現在のスコープ（P151: パーサ欠落の修正 Wave 1 — バルク実行の parse エラー上位カテゴリ）
- [x] P151-1: カンマ終端アンパック（`warn, = warns`）— `parseUnpackNames` がカンマ後に `AssignToken` を見て名前リストを終了（`ParseProgramTrailingCommaUnpackSpec`）
- [x] P151-2: 裸の `yield`（値なし）— `YieldToken : NewlineToken` を `NoneExpr` 付きの `YieldStmt` として受理（`ParseProgramBareYieldSpec`）
- [x] P151-3: `except` のドット付き例外名（`except a.b.C:`）— `collectDottedName` でセグメントを連結（`ParseProgramDottedExceptSpec`）
- [x] P151-4: ドット以降のキーワード属性名（`re.match` / `.case` / `self.case = ...`）— 新ヘルパ `TokenAsIdentifier.tokenAsIdentifier` を追加し `ParsePrimary` のドット後置句と `ParseStatement.goDotted` でキーワードトークンを識別子として受理（`ParseProgramKeywordAttributeSpec`）
- [x] P151-5: `third_party/cpython/Lib/test/support/warnings_helper.py` がパース可能になることを確認
- [x] P151-6: 全テスト PASS（1867 examples, 0 failures）と `cabal run quality-gate` 全項目 PASS を確認
- [ ] P151-7: バルク実行を再実行し、parse エラー 15,190 件の内訳を新カテゴリ（async/await 等）で分析して次の修正 Wave を決める

## 現在のスコープ（P152: パーサ欠落の修正 Wave 2 — contextlib.py フルパース達成）
- [x] P152-1: `async def` / `async for` / `async with` をソフトキーワードとして受理（`async` をスキップし通常文としてパース、`ParseProgramAsyncSpec` 7 examples）
- [x] P152-2: `await expr` を `parsePrimary` でスキップし `expr` と等価なセマンティクスで受理（同期 VM では関数が直接値を返すため等価）
- [x] P152-3: ドット付きアンパック代入（`self.func, self.args, self.kwds = ...`）— `ParseUnpackNames` を dot 継続・カンマスキップ・ドット名分岐に拡張、ディスパッチを `ContainsTopLevelCommaBeforeAssign` でゲート（`ParseProgramDottedUnpackAssignSpec` 5 examples）
- [x] P152-4: 複数ベースクラス（`class T(A, B):`、括弧複数行ベースリスト、トレイリングカンマ、空ベースリスト）— 最初のベースを採用してパース受理（VM の複数継承は別スコープ、`ParseProgramDottedClassBaseSpec` 4 examples）
- [x] P152-5: `del a, b, c`（複数ターゲット、ドット付きターゲット）— 新 AST ノード `DeleteManyStmt` を追加しパーサ/コンパイル/位置情報/ローカル収集/エイリアス変換/Evaluator を更新（`ParseProgramDelManySpec` 4 examples）
- [x] P152-6: `match` ソフトキーワード — 後続が `=` / `,` / `.` の場合は通常識別子として扱う（`ParseProgramMatchAsIdentifierSpec` 4 examples）
- [x] P152-7: 位置引数専用マーカー `/`（`def f(a, /, *args, **kwds)`）— `ParseParameters` でマーカーを受理しパラメータ名に影響させない（`ParseProgramPosOnlyParamSpec` 4 examples、既存の `/` 未対応を期待する 3 spec を更新）
- [x] P152-8: 添字付きオブジェクトの属性代入（`exc_details[1].__context__ = fixed_ctx`）— 新 AST ノード `SubscriptAttrAssignStmt` と新命令 `StoreAttrOnSubscript`（getitem → 属性更新 → setitem → ルート名再バインド、frozen dataclass チェック付き）を追加（`ParseProgramSubscriptAttrAssignSpec` 4 examples）
- [x] P152-9: `third_party/cpython/Lib/contextlib.py` のパース成功を確認（Wave 2 の開始点だった line 126 の複数行クラスベースから全constructがパース可能に）
- [x] P152-10: 既存のコンパイラ警告を修正（`EvalSliceExpr` の冗長 import、`EvalStatements` の name shadowing、`CLIPart2Spec` の未使用 binding、`RunSourceVmPart30Spec` の冗長 import と shadowing）
- [x] P152-11: `cabal.project` に並列ビルド設定（`parallel: True` / `jobs: $ncpus`）を追加
- [x] P152-12: 全テスト PASS（1898 examples, 0 failures）と `cabal run quality-gate` 全項目 PASS を確認
- [ ] P152-13: バルク実行を再実行し、parse エラー内訳を新カテゴリで分析して次の修正 Wave を決める

## 現在のスコープ（P153: 決定論フィルタ CLI 化 + bulk 失敗診断機能）
- [x] P153-1: バルク実行 3 目（`/tmp/opencode/bulk_wave3.txt`、93 PASS 行）を分析 — parse=14,779（Wave 1 比 -411）、import=1,461、runtime=200、assertion=25。allowlist 92 件と一致し新規 PASS なし
- [x] P153-2: 決定論フィルタを CLI として実装（TDD）— 純粋ライブラリ `FilterDeterministicPasses.filterDeterministicPasses`（kept/excluded 分割・dedup）+ `PythonMethodBody`（クラス/メソッド本体抽出）+ `HasSuspiciousSourceText`（境界文字考慮のトークン/呼出検出）+ executable `filter-deterministic-passes`（stdin/ファイル入力、`--repo-root` フラグ）
- [x] P153-3: Haskell CLI と Python 参照スクリプト（`/tmp/opencode/filter_deterministic.py`）の出力が完全一致（kept=92, excluded=1）を確認。除外 1 件は `test_all_keywords_fail_to_be_used_as_names`（キーワードモジュール参照）
- [x] P153-4: `run-cpython-test --bulk` に `--failures-out <path>` を追加（TDD）— 失敗ケースを `caseId<TAB>category<TAB>message` 形式で追記書き込み、メッセージ内の改行/タブはスペースにサニタイズ（`WriteFailureCaseLines`、bulk spec/CLI spec 更新）
- [x] P153-5: 全テスト PASS（1919 examples, 0 failures）と `cabal run quality-gate` 全項目 PASS を確認
- [ ] P153-6: バルク実行を `--failures-out` 付きで再実行し、flaky 候補（`test_try_finally_no_exception`）の失敗メッセージと parse/import エラー内訳を分析して次の修正 Wave を決める

## 現在のスコープ（P154: bulk 失敗集計 CLI と並列実行の修正）
- [x] P154-1: 失敗ファイル（`caseId<TAB>category<TAB>message`）の集計 CLI `summarize-case-failures` を TDD 実装（`ParseFailureLine` / `FailureKind` / `SummarizeCaseFailures`、カテゴリ・種別・代表ケースを TSV 出力）
- [x] P154-2: 全テスト + `cabal run quality-gate` 全項目 PASS を確認
- [x] P154-3: `--jobs 6` が実際に並列実行されるよう RTS に `-N` を設定（`-with-rtsopts=-N`）し、CPU 使用率（約 394%）で検証
- [x] P154-4: bulk 4 回目を `--failures-out` 付きで実行し、失敗種別の内訳から次の修正 Wave を決定（parse `ExpectedExpression` 9,859 が最多）

## 現在のスコープ（P155: stdlib パース互換 Wave 1 とエラーへのソース行付与）
- [x] P155-1: 代表ケース `test___all__.py::AllTest::test_all` を再現し、`abc.py` の print kwargs を起点に stdlib のパース互換ギャップを順に解消
- [x] P155-2: print 文の kwargs 対応（式パースを優先し、文末まで消費できない場合のみ呼出形式へフォールバック。位置引数のみ保持、`*args` は `desugarStarredTuple` で展開）
- [x] P155-3: タプル代入（`(a, b) = ...` / `[a, b] = ...` / 末尾カンマ）、クラス定義のキーワード基底（`metaclass=`）、`...`（Ellipsis）、式内 `yield`、f-string 内の添字/スライス、ジェネレータ式（call 引数・括弧内）を TDD で追加
- [x] P155-4: インポート先の字句/パースエラーにソース行（`at: <line>`）とモジュール名を付与（`RenderParseErrorWithSource`）し、失敗メッセージだけで原因箇所を特定できるようにする
- [x] P155-5: 全テスト PASS（1969 examples, 0 failures）と `cabal run quality-gate` 全項目 PASS を確認
- [x] P155-6: `_collections_abc.py` の `self[i], self[n-i-1] = ...`（添字ターゲットのタプル代入）を解消。`ParseExprUnpackAssign` で添字を含むターゲット列を `SubscriptAssignStmt` の `TupleExpr` として解析し、`CompileAssignTargets` が RHS を一度だけ評価して左から順に格納する。`_collections_abc.py` はパースを通過し、次は `abc` の実行時 import がブロッカー
- [ ] P155-7: 代表ケース `test___all__.py::AllTest::test_all` の実行時ブロッカー（`__file__` が `./test___all__.py` になり `open` に失敗する）を解消し、stdlib 全体の import チェーンを前進させる
- [ ] P155-8: パース失敗の診断を体系的に強化する（失敗トークン・キャレット・モジュール連鎖を出力する CLI を追加し、stdlib 全体の未対応構文を集計して Wave を決定）

## 現在のスコープ（P157: stdlib 構文互換 Wave 2）
- [x] P157-1: 三重引用符 f-string（`f'''...'''` / `f"""..."""`）と `rf` / `fr` 接頭辞を字句解析で扱い、複数行の f-string でも行番号を維持する（`ScanTripleQuotedFString`、`ScanTokensTripleQuoteSpec` / `ScanTokensLiteralPrefixSpec`）
- [x] P157-2: 数値リテラルのアンダースコア区切り（`10_000`、`1_000.5`、`0xFFFF_FFFF`、指数部）を字句解析で受理し、トークン値から区切りを除去する
- [x] P157-3: `for` のターゲットで括弧・角括弧付きタプルと `match` / `case` ソフトキーワードを受理し、裸のタプル iterable（`for n in 1, 2, 30:`）を解析する（`ParseForTargets`）
- [x] P157-4: `with a as x, b as y:` を入れ子の with に展開し、`with cm as (a, b):` を一時名へのタプル展開で受理する
- [x] P157-5: 辞書内包表記、タプル添字（`C[int, str]`）、式位置の `match`、`yield a, b` を解析できるようにする
- [x] P157-6: 追加テスト（`ParseProgramForTargetsSpec` / `ParseProgramStdlibSyntaxSpec`）と既存テストを含む全 1999 examples が PASS
- [ ] P157-7: スライスのステップ（`s[::-1]`）、キーワード専用引数（`def f(*, k)`）、複雑なクラス基底（`class C(namedtuple(...))`）、`with ... as self.attr` など残りの構文ギャップを解消する
- [ ] P157-8: パース失敗の診断 CLI を追加し、stdlib 全体の未対応構文を継続的に集計する（旧 P155-8）

## 現在のスコープ（P156: GitHub Actions の Nix 化と品質ゲート高速化）
- [x] P156-1: GitHub Actions を Nix dev shell（`nix develop`）経由に変更し、`cabal run quality-gate` を実行
- [x] P156-2: `.gitmodules` の vendor URL を相対 URL 化し、手元の SSH と CI の HTTPS の両方で submodule を取得できるようにする
- [x] P156-3: Cabal 3.16 の実キャッシュパス（`~/.cache/cabal/packages` / `~/.local/state/cabal/store`）に CI キャッシュを修正し、`dist-newstyle` は別キーでキャッシュ
- [x] P156-4: `quality-gate` の 5 ステップを並列実行し、`hlint -j` を有効化（従来約 73 秒 → 並列実測 19 秒台、再ビルド込み 38 秒）
- [x] P156-5: Nix dev shell 経由の `cabal run quality-gate` が全項目 PASS することを確認

