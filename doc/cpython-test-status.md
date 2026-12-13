# CPython テスト互換状況

このドキュメントは、`python-hs` が CPython の標準テストスイート
（`third_party/cpython/Lib/test`、CPython 3.12.16）のうちどれだけのテストを
パスできているかをまとめたものです。

## 概要

| 項目 | 数値 |
|------|------|
| 対象 CPython バージョン | 3.12.16（`third_party/cpython`） |
| 探索対象のテストファイル数 | 406 ファイル |
| 探索対象のテストメソッド数 | 16,704 メソッド |
| allowlist に採用済み（＝パス確認済み） | **87 メソッド** |
| allowlist の失敗数 | **0**（CI ゲート） |

`cpython-tests.allowlist` に掲載されたテストは、`cabal run run-cpython-test`
で常に 0 failed になることを保証します。これらは回帰テストとして機能し、
言語機能の修正が既存の互換性を壊さないことを監視します。

全量探索（16,704 メソッドの一括実行）は継続しており、PASS かつ決定的な
ものを追加採用することで allowlist を拡大しています。

## 実行方法

```bash
# allowlist 全体を実行（0 failed でなければ終了コード 1）
cabal run run-cpython-test

# JSON レポート
cabal run run-cpython-test -- --json

# 採用済みケースの一覧表示
cabal run run-cpython-test -- --list

# 単一ファイルモード（ファイル全体をロードしてから対象メソッドを実行）
cabal run run-cpython-test -- --file
```

### バルク実行（全探索・並列）

allowlist に採録する前の「全テストメソッドの一括実行」は CLI の
バルクモードで行います（`/tmp` 以下のシェルスク립トは廃止）。

```bash
# Lib/test 以下の全 test_*.py を列挙して ID を出力
cabal run run-cpython-test -- --all --list

# 全ケースを並列実行し、PASS 行のみファイルへ追記
# （デフォルトのジョブ数はコア数。失敗があっても終了コード 0）
cabal run run-cpython-test -- --all --bulk --out /tmp/cpython_pass.txt

# ジョブ数の指定と allowlist ファイルからのバルク実行も可能
cabal run run-cpython-test -- --bulk --jobs 4 --allowlist cases.txt
```

| フラグ | 説明 |
|--------|------|
| `--all` | `third_party/cpython/Lib/test/test_*.py` の全テストメソッドを対象にする（指定なしの場合は allowlist ファイル） |
| `--bulk` | ケースを `--jobs` 個のチャンクに分割して並列実行する。PASS 行を `--out` へ追記し、stdout には `bulk summary:` と失敗カテゴリ集計を出す。失敗があっても終了コード 0（探索モード） |
| `--jobs N` | 並列ジョブ数（デフォルト: コア数） |
| `--out FILE` | PASS したケースの ID（allowlist 形式）を FILE へ**追記**。重複は採録時に除去 |

並列実行は `-threaded` RTS 上の `forkIO` による。チャンク単位で結果を
順序取りするため、出力は決定論的。

## 採用方針（安定性ルール）

allowlist に追加してよいのは以下を**すべて**満たすケースのみです:

- ネットワークアクセスをしない
- 壁時計（時刻）に依存しない
- 乱数に依存しない
- リポジトリ外へ書き込まない
- 決定論的に PASS する（再実行しても必ず PASS する）

このルールに反するケース（時刻・乱数・OS 依存など）は、実行時にスキップ
するのではなく allowlist に載せないことで除外します。

## 実行の仕組み

### ドライバ抽出（メソッドモード）

`run-cpython-test` は CPython のテストファイル全体をそのまま実行しません。
各テストケースについて以下を抽出して最小ドライバを生成します:

1. インポート文（複数行 import も継続収集）
2. クラスヘッダ
3. `setUp` / 対象メソッド / `tearDown`

モジュールレベルのヘルパー関数やクラス属性はメソッドモードでは利用できな
いため、これらに依存するテストは対象外です。`--file` モジュールではファイル
全体をロードしてから実行するため、この制約はありません。

### Shim（`cpython-shim/`）

CPython 本体の `Lib/test` は多くの標準モジュールに依存します。そのうち
`python-hs` がパース・実行できないモジュールは `cpython-shim/` で
最小実装を提供し、本体より優先して解決されます:

| Shim | 役割 |
|------|------|
| `sys.py` | `maxsize` などの定数 |
| `types.py` | 関数・クラス型（本体の `async def` パース失敗を回避） |
| `errno.py` | Linux x86-64 の errno 定数・`errorcode` / `strerror` |
| `keyword.py` | `iskeyword` など |
| `test/support.py`, `test/support/os_helper.py` | `requires_resource` 等のテスト支援ヘルパー |
| `array.py` / `itertools.py` / `gc.py` / `builtins.py` | 各テストが必要とする最小 API |

## 現在の内訳（87 メソッド）

| テストモジュール | メソッド数 | 主なカバー内容 |
|------------------|-----------|----------------|
| `test_exception_variations.py` | 31 | try/except/else/finally の網羅的な制御フロー |
| `test_named_expressions.py` | 12 | walrus 演算子 `:=` |
| `test_bool.py` | 9 | `bool()` の型変換・truthiness |
| `test_keyword.py` | 8 | `keyword.iskeyword` ほか |
| `test_int_literal.py` | 6 | 10/16/8/2 進リテラル |
| `test_long.py` | 5 | 任意精度整数・シフト演算 |
| `test_raise.py` | 4 | `raise` / `raise ... from` / 例外 chaining |
| `test_augassign.py` | 4 | 複合代入 `+=` など（list/dict/タプルアンパック込み） |
| `test_unary.py` | 2 | 単項演算子 `not` / `-` / `~` / `**` 優先順位 |
| `test_pow.py` | 2 | 累乗 `**` |
| `test_opcache.py` | 2 | 演算子のキャッシュ意味論 |
| `test_utf8source.py` | 1 | UTF-8 ソースの字句解析 |
| `test_generator_stop.py` | 1 | `StopIteration` の PEP 479 ラップ |

## 直近で閉じた主なギャップ

- **任意精度整数の正確な算術**: `-` / `*` / `//` / 順序比較が Double 経由
  で丸め、2^53 を超えると誤結果を返していた問題を修正（VM 経路と
  tree-walking 経路の両方）。`IntValue` は `Integer` を保持するため、両
  オペランドが整数のときは直接演算する。
- **巨大シフト数**: `0 << 巨大` → 0、`x >> 巨大` → 0（負なら -1）、
  非ゼロの `x << 巨大` → MemoryError という CPython のセマンティクスに
  対応。シフト数を `Int` に丸めようとしてクラッシュしていたバグも解消。
- **汎用属性アクセス**: `A().x` / `f().a.b` などの `GetAttrExpr` に対応。
- **チェーン代入**: `a = b = value` に対応。
- **关键字専用引数**: `*args` 以降の引数を位置引数として束縛しない。
- **例外まわり**: `raise ... from`、追加例外クラス
  （`IndexError` / `KeyError` / `ZeroDivisionError` / `SyntaxError`）。
- **リテラル・構文**: 16/8/2 進リテラル、タプル return、多段ドット代入、
  リストターゲット分割代入、隣接 f-string 連結など。

詳細な未実装機能一覧は
[missing-features-cpython.md](missing-features-cpython.md)（P87 時点の
スナップショット。一部は実装済み）を参照してください。

## 既知の残りのギャップ（テスト除外の理由）

以下は言語機能として未対応のため、該当テストは当面除外しています:

- dict 内包表記
- `bool` と `int` の同一表現（`assertIsNot(int(True), True)` 系）
- スライス代入がエイリアスへ反映されない
- `e.args` 属性
- Starred 分割代入 `a, *b = item`
- `async def` / `await`（contextlib.py 等のインポートをブロック）
