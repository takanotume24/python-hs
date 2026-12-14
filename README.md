# python-hs

Haskellで実装した、Python 3 インタプリタです。  
TDD（`hspec`）で機能を拡張し、**可能な限り CPython 互換**を目標に `Lexer -> Parser -> Evaluator -> VM/Runner/CLI` を継続的に改善しています。

**基本方針: 可読性最優先。** すべての設計判断・命名・構造化は、コードが人間にとって読みやすく理解しやすいかを第一の基準とします。

このプログラムは、GitHub Copilotによって生成されたコード、及びtakanotume24が手動で修正したコードを含みます。

## ライセンス

MIT License — 詳細は [LICENSE](LICENSE) を参照してください。

## 現在の実装状況

字句解析・構文解析・評価器・VM・組み込み関数の対応状況は [doc/features/implementation-status.md](doc/features/implementation-status.md) を参照してください。

## CPython テスト互換状況

CPython 3.12.16 標準テストスイート（`third_party/cpython/Lib/test`、
16,704 メソッド）に対して、`cpython-tests.allowlist` に **87 メソッド**を
採用済み・**0 failed**（回帰ゲートとして `cabal run run-cpython-test`
で常に検証）。詳細は [doc/cpython-test-status.md](doc/cpython-test-status.md)。

全探索は CLI のバルクモードで行います（並列実行、PASS 行のみ収集）:

```bash
cabal run run-cpython-test -- --all --bulk --out /tmp/cpython_pass.txt
```

## 開発環境（Nix Flakes）

Nix が使える環境では、以下で開発シェルに入れます。

```bash
nix develop
```

初回は依存のインデックス更新後にテストを実行してください。

```bash
cabal update
cabal test
cabal run check-structure
```

Flake check でも同等の検証（テスト + 構造チェック + runner case coverage）を実行できます。

```bash
nix flake check path:.
```

テストや構造チェックのログを表示したい場合は `-L` を付けてください。

```bash
nix flake check -L path:.
```

## 使い方

### 1. テスト
```bash
cabal test
```

### 2. 構造チェック
```bash
cabal run check-structure
```

### 3. 品質ゲート（一括実行）
```bash
cabal run quality-gate
```

これは以下を並列に実行します:
- `cabal test all`
- `cabal run check-structure`
- `ormolu --mode check`（コードフォーマットチェック）
- `hlint src app`（静的解析）
- `cabal run detect-positional-args -- src`（レコード構文コンプライアンス）

各ステップはウォッチドッグ経由で実行されるため、ハングが自動的に検出・停止されます:
- ステップの出力はライブでストリーム表示される
- 一定時間出力がない場合、警告を出力（デフォルト 120 秒）
- 無出力が続いた場合、プロセスを自動キルしてそのステップを FAIL として扱う（デフォルト 900 秒）
- テスト内の個々の example にもタイムアウトがあり、1 つのハングしたテストがスイート全体を停止しない（デフォルト 30 秒）

GitHub Actions も `nix develop` 経由で同じ `cabal run quality-gate` を実行します。

閾値は環境変数で変更できます: `QUALITY_GATE_POLL_SECONDS`（デフォルト 1）、
`QUALITY_GATE_HEARTBEAT_SECONDS`（デフォルト 0 = 無効）、
`QUALITY_GATE_STALL_WARN_SECONDS`（デフォルト 120）、
`QUALITY_GATE_STALL_KILL_SECONDS`（デフォルト 900、0 で自動キル無効）、
`PYTHON_HS_TEST_TIMEOUT`（example ごとのタイムアウト、デフォルト 30）。

### 4. 位置引数検出（レコード構文コンプライアンス）
```bash
# ディレクトリ全体をスキャン
cabal run detect-positional-args -- src

# 単一ファイルをスキャン
cabal run detect-positional-args -- src/PythonHS/Structure/FooBar.hs
```

検出対象:
- `positional_record_con` — `data`/`newtype` の非レコードコンストラクタ（レコード構文必須）
- `function_declaration` — 2+引数の関数定義（引数をレコード型にまとめる）
- `tuple` — 2+要素のタプル（専用レコード型に置き換える）

デフォルトはプレーンテキスト、`--json` で JSON 出力に切り替え可能です。

```bash
# プレーンテキスト（デフォルト）
cabal run detect-positional-args -- src

# JSON
cabal run detect-positional-args -- --json src

# 特定パスの除外（複数指定可）
cabal run detect-positional-args -- --exclude test/ --exclude app/ src
```

### 5. ファイル実行
```bash
cabal run python-hs -- examples/sample.pyhs
```

### 6. REPL起動
```bash
cabal run python-hs
```

### 7. VMエンジンで起動
`cabal run` から実行ファイルへ引数を渡すときは `--` 区切りが必要です。

```bash
# VMでREPL起動
cabal run python-hs -- --engine vm

# VMでファイル実行
cabal run python-hs -- --engine vm examples/sample.pyhs
```

環境変数でも同じ指定ができます。

```bash
PYTHON_HS_RUNNER_ENGINE=vm cabal run python-hs
PYTHON_HS_RUNNER_ENGINE=vm cabal run python-hs -- examples/sample.pyhs
```

## サンプル

```python
x = 1
if x:
  print 10
else:
  print 20

while x < 3:
  x += 1

def id(v):
  return v

print id(x)
```

期待出力:

```text
10
3
```

## 品質基盤
- `cabal test all` が成功（python-hs と linter のテスト）
- `cabal run check-structure` が成功（Haskell は 1ファイル1関数・1型・200行制限）
- `cabal run check-structure` は `.md` など任意ファイルの 200 行制限も検査（`structure-lint.json` の `lineLimits`）
- `ormolu --mode check` が成功（自動フォーマット）
- `hlint src app` が成功（静的解析）
- `cabal run detect-positional-args -- src` で `positional_record_con` / `function_declaration` / `tuple` を監視
- コンパイラ警告 0
- 可読性最優先の設計判断
