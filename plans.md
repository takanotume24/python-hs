# 実装計画

このファイルには直近のスコープだけを残し、それ以前の履歴は [doc/plans/](doc/plans/) に分割して保存しています。

## アーカイブ

- [01 初期基盤と import 拡張（P4, P20-P26）](doc/plans/01-foundation-and-imports.md)
- [02 import 基盤・リファクタリング・VM クラス（P32-P67）](doc/plans/02-imports-refactoring-and-vm-classes.md)
- [03 VM 実行時・例外処理の拡張（P68-P88）](doc/plans/03-vm-runtime-and-exceptions.md)
- [04 演算子・組み込み・中期計画（P89-P120）](doc/plans/04-operators-builtins-and-midterm-plan.md)
- [05 CPython テスト基盤と実行モデル計画（P121-P138）](doc/plans/05-cpython-tests-and-runtime-plan.md)
- [06 CPython テスト拡張と標準ライブラリ互換（P139-P130）](doc/plans/06-cpython-tests-and-stdlib-compat.md)
- [07 VM 組み込み関数の拡充（P108-P100）](doc/plans/07-vm-builtins.md)
- [08 評価器拡張・位置引数分析・VM 初期機能（P99-P9）](doc/plans/08-evaluator-and-positional-analysis.md)
- [09 ロードマップと品質ゲート（P3+）](doc/plans/09-roadmap-and-quality-gate.md)
- [10 メンテナンス記録（1/5）](doc/plans/10-maintenance-log-01.md)
- [11 メンテナンス記録（2/5）](doc/plans/11-maintenance-log-02.md)
- [12 メンテナンス記録（3/5）](doc/plans/12-maintenance-log-03.md)
- [13 メンテナンス記録（4/5）](doc/plans/13-maintenance-log-04.md)
- [14 メンテナンス記録（5/5）とレコード構文リファクタリング（P45-P47）](doc/plans/14-maintenance-and-refactoring.md)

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

## 現在のスコープ（P158: Markdown 行数制限と任意ファイル検査）
- [x] P158-1: linter に `lineLimits` 設定を追加し、パス（ファイル/ディレクトリ）と拡張子で任意ファイルを絞り込めるようにする
- [x] P158-2: `check-structure --path FILE_OR_DIR --extension EXT` で設定なしでも任意ファイルを検査できるようにする
- [x] P158-3: `.md` を 200 行制限の対象にし、`plans.md` を `doc/plans/` へ、`README.md` の機能一覧を `doc/features/` へ分割する
- [x] P158-4: 品質ゲートを `cabal test all` に更新し、linter 自体のテストも実行する
- [x] P158-5: CI は既存の Nix dev shell 経由の quality-gate を継続し、新しい Markdown 検査も自動で実行する

## 現在のスコープ（P159: linter の CI を Nix 化）
- [x] P159-1: `vendor/haskell-structure-lint` に `flake.nix` / `flake.lock` を追加し、python-hs と同じ dev shell と check を用意する
- [x] P159-2: linter の GitHub Actions を `haskell-actions/setup` から `cachix/install-nix-action` + `nix develop` 経由に変更する
- [x] P159-3: `nix develop` 内で `cabal build all` / `cabal test` / `ormolu` / `hlint` を実行する
- [x] P159-4: `nix flake check` で linter のテストが通ることを確認する
- [x] P159-5: 品質ゲートの並列フェーズから cabal の package DB 競合を排除し、`cabal run quality-gate` を 3 回連続で PASS（約 23 秒）させる
- [x] P159-6: vendor の既定 dev shell から HLS を外して `.#hls` に分離し、CI の Nix ビルドを軽くする
