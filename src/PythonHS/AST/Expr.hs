module PythonHS.AST.Expr (Expr (..)) where

import PythonHS.AST.BinaryOperator (BinaryOperator)
import PythonHS.AST.DictEntry (DictEntry)
import PythonHS.AST.FunctionDefault (FunctionDefault)
import PythonHS.AST.ListComprehensionClause (ListComprehensionClause)
import PythonHS.Lexer.Position (Position)

-- Expressions in the language with source position attached to each node
data Expr
  = IntegerExpr
      { integerExprValue :: Integer,
        integerExprPos :: Position
      }
  | FloatExpr
      { floatExprValue :: Double,
        floatExprPos :: Position
      }
  | StringExpr
      { stringExprValue :: String,
        stringExprPos :: Position
      }
  | NoneExpr {noneExprPos :: Position}
  | ListExpr
      { listExprItems :: [Expr],
        listExprPos :: Position
      }
  | TupleExpr
      { tupleExprItems :: [Expr],
        tupleExprPos :: Position
      }
  | ListComprehensionExpr
      { listComprehensionExprValue :: Expr,
        listComprehensionExprLoopName :: String,
        listComprehensionExprIter :: Expr,
        listComprehensionExprPos :: Position
      }
  | ListComprehensionClausesExpr
      { listComprehensionClausesExprValue :: Expr,
        listComprehensionClausesExprClauses :: [ListComprehensionClause Expr],
        listComprehensionClausesExprPos :: Position
      }
  | DictExpr
      { dictExprEntries :: [DictEntry Expr],
        dictExprPos :: Position
      }
  | IdentifierExpr
      { identifierExprName :: String,
        identifierExprPos :: Position
      }
  | KeywordArgExpr
      { keywordArgExprName :: String,
        keywordArgExprValue :: Expr,
        keywordArgExprPos :: Position
      }
  | StarArgExpr
      { starArgExprValue :: Expr,
        starArgExprPos :: Position
      }
  | KwStarArgExpr
      { kwStarArgExprValue :: Expr,
        kwStarArgExprPos :: Position
      }
  | WalrusExpr
      { walrusExprName :: String,
        walrusExprValue :: Expr,
        walrusExprPos :: Position
      }
  | LambdaExpr
      { lambdaExprParams :: [String],
        lambdaExprValue :: Expr,
        lambdaExprPos :: Position
      }
  | LambdaDefaultsExpr
      { lambdaDefaultsExprParams :: [String],
        lambdaDefaultsExprDefaults :: [FunctionDefault Expr],
        lambdaDefaultsExprValue :: Expr,
        lambdaDefaultsExprPos :: Position
      }
  | UnaryMinusExpr
      { unaryMinusExprValue :: Expr,
        unaryMinusExprPos :: Position
      }
  | NotExpr
      { notExprValue :: Expr,
        notExprPos :: Position
      }
  | BitwiseNotExpr
      { bitwiseNotExprValue :: Expr,
        bitwiseNotExprPos :: Position
      }
  | ConditionalExpr
      { conditionalExprThen :: Expr,
        conditionalExprCondition :: Expr,
        conditionalExprElse :: Expr,
        conditionalExprPos :: Position
      }
  | ComparisonChainExpr
      { comparisonChainLeft :: Expr,
        comparisonChainOps :: [BinaryOperator],
        comparisonChainRights :: [Expr],
        comparisonChainPos :: Position
      }
  | BinaryExpr
      { binaryExprOp :: BinaryOperator,
        binaryExprLeft :: Expr,
        binaryExprRight :: Expr,
        binaryExprPos :: Position
      }
  | CallExpr
      { callExprName :: String,
        callExprArgs :: [Expr],
        callExprPos :: Position
      }
  | CallValueExpr
      { callValueExprCallee :: Expr,
        callValueExprArgs :: [Expr],
        callValueExprPos :: Position
      }
  | IndexExpr
      { indexExprBase :: Expr,
        indexExprIndex :: Expr,
        indexExprPos :: Position
      }
  | SliceExpr
      { sliceExprBase :: Expr,
        sliceExprStart :: Maybe Expr,
        sliceExprEnd :: Maybe Expr,
        sliceExprPos :: Position
      }
  | GetAttrExpr
      { getAttrExprObj :: Expr,
        getAttrExprAttr :: String,
        getAttrExprPos :: Position
      }
  deriving (Eq, Show)
