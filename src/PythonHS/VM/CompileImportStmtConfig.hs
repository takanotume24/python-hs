module PythonHS.VM.CompileImportStmtConfig (CompileImportStmtConfig (..)) where

import PythonHS.AST.Stmt (Stmt)

data CompileImportStmtConfig = CompileImportStmtConfig
  { compileImportStmtBaseIndex :: Int,
    compileImportStmtStmt :: Stmt
  }
