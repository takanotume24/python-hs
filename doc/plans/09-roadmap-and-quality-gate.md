# 09 ロードマップと品質ゲート（P3+）

[plans.md](../../plans.md) に戻る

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
