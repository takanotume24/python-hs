# 05 CPython テスト基盤と実行モデル計画（P121-P138）

[plans.md](../../plans.md) に戻る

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
