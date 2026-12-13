module PythonHS.CPython.PythonMethodBody (pythonMethodBody) where

import Data.Char (isAlphaNum, isSpace)
import Data.List (isPrefixOf)
import PythonHS.CPython.MethodBodyScanState (MethodBodyScanState (..))

-- | Extract the body of @def methodName@ inside @class className@ from Python
-- source text. Body lines are returned in order, each followed by a newline;
-- trailing blank lines are removed. Returns an empty string when the class or
-- the method is not found. The body ends at the next @def@ or any line
-- dedented to the @def@ indent or below. A different class declaration leaves
-- the current class without stopping the scan, so the target class may still
-- appear later in the file.
pythonMethodBody :: String -> String -> String -> String
pythonMethodBody source className methodName =
  unlines (reverse (dropTrailingBlankLines (methodBodyScanStateBody finalState)))
  where
    initialState =
      MethodBodyScanState
        { methodBodyScanStateInClass = False,
          methodBodyScanStateClassIndent = Nothing,
          methodBodyScanStateInMethod = False,
          methodBodyScanStateMethodIndent = Nothing,
          methodBodyScanStateBody = []
        }
    finalState = foldl' scanLine initialState (lines source)

    scanLine state rawLine
      | Just declaredClass <- classDeclName stripped =
          if declaredClass == className
            then enterClass lineIndent state
            else leaveClass state
      | leftClassBoundary = leaveClass state
      | methodBodyScanStateInClass state,
        Just declaredMethod <- methodDeclName stripped =
          if declaredMethod == methodName
            then enterMethod lineIndent state
            else leaveMethod state
      | methodBodyScanStateInMethod state = collectBodyLine state rawLine lineIndent stripped
      | otherwise = state
      where
        stripped = trimLine rawLine
        lineIndent = length rawLine - length (dropWhile isSpace rawLine)
        leftClassBoundary =
          methodBodyScanStateInClass state
            && maybe False (\indent -> lineIndent <= indent) (methodBodyScanStateClassIndent state)
            && not (null stripped)
            && not (isDecoratorOrCloseParen stripped)

    enterClass lineIndent state =
      state
        { methodBodyScanStateInClass = True,
          methodBodyScanStateClassIndent = Just lineIndent,
          methodBodyScanStateInMethod = False,
          methodBodyScanStateMethodIndent = Nothing,
          methodBodyScanStateBody = []
        }

    leaveClass state =
      state
        { methodBodyScanStateInClass = False,
          methodBodyScanStateInMethod = False
        }

    enterMethod lineIndent state =
      state
        { methodBodyScanStateInMethod = True,
          methodBodyScanStateMethodIndent = Just lineIndent,
          methodBodyScanStateBody = []
        }

    leaveMethod state = state {methodBodyScanStateInMethod = False}

    collectBodyLine state rawLine lineIndent stripped
      | not (null stripped),
        maybe False (\indent -> lineIndent <= indent) (methodBodyScanStateMethodIndent state) =
          leaveMethod state
      | otherwise =
          state {methodBodyScanStateBody = rawLine : methodBodyScanStateBody state}

    dropTrailingBlankLines = dropWhile (all isSpace)

    isDecoratorOrCloseParen stripped =
      "@" `isPrefixOf` stripped || ")" `isPrefixOf` stripped

    trimLine text = dropWhile isSpace (dropTrailingSpace text)
    dropTrailingSpace = reverse . dropWhile isSpace . reverse

    classDeclName stripped = fmap fst (keywordWord "class" stripped)
    methodDeclName stripped =
      case keywordWord "def" stripped of
        Just (word, rest)
          | "(" `isPrefixOf` dropWhile isSpace rest -> Just word
        _ -> Nothing

    keywordWord keyword stripped
      | keyword `isPrefixOf` stripped =
          case afterKeyword of
            (firstChar : _)
              | isSpace firstChar ->
                  let afterSpace = dropWhile isSpace afterKeyword
                      (word, rest) = span isWordChar afterSpace
                   in if null word then Nothing else Just (word, rest)
            _ -> Nothing
      | otherwise = Nothing
      where
        afterKeyword = drop (length keyword) stripped

    isWordChar character = character == '_' || isAlphaNum character
