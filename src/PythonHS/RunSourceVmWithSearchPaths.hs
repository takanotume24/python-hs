module PythonHS.RunSourceVmWithSearchPaths (runSourceVmWithSearchPaths) where

import PythonHS.AST.Program (Program)
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import PythonHS.Parser.RenderParseErrorWithSource (renderParseErrorWithSource)
import PythonHS.RunSourceVmWithSearchPathsConfig (RunSourceVmWithSearchPathsConfig (..))
import PythonHS.VM.CompileProgram (compileProgram)
import PythonHS.VM.ResolveLocalImports (resolveLocalImports)
import PythonHS.VM.RunInstructions (runInstructions)

runSourceVmWithSearchPaths :: RunSourceVmWithSearchPathsConfig -> IO (Either String [String])
runSourceVmWithSearchPaths config =
  let searchPaths = runSourceVmWithSearchPathsSearchPaths config
      src = runSourceVmWithSearchPathsSource config
   in case parseOnly src of
        Left err -> pure (Left err)
        Right program -> do
          resolved <- resolveLocalImports searchPaths program
          case resolved of
            Left err -> pure (Left err)
            Right resolvedProgram ->
              case compileProgram resolvedProgram of
                Left compileErr -> pure (Left compileErr)
                Right instructions -> pure (runInstructions instructions)
  where
    parseOnly source = do
      tokens <- either (Left . show) Right (scanTokens source)
      parsed <- either (Left . renderParseErrorWithSource source) Right (parseProgram tokens)
      Right (parsed :: Program)
