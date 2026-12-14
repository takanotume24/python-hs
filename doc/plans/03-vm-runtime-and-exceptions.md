# 03 VM 実行時・例外処理の拡張（P68-P88）

[plans.md](../../plans.md) に戻る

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
