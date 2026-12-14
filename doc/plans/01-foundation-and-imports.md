# 01 初期基盤と import 拡張（P4, P20-P26）

[plans.md](../../plans.md) に戻る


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
