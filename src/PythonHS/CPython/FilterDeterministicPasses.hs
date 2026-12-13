module PythonHS.CPython.FilterDeterministicPasses (filterDeterministicPasses) where

import Data.List (nub)
import Data.Maybe (mapMaybe)
import PythonHS.CPython.CaseId (CaseId (..))
import PythonHS.CPython.FormatCaseId (formatCaseId)
import PythonHS.CPython.HasSuspiciousSourceText (hasSuspiciousSourceText)
import PythonHS.CPython.ParseCaseId (parseCaseId)
import PythonHS.CPython.PythonMethodBody (pythonMethodBody)

-- | Split bulk-run PASS lines into deterministic and nondeterministic cases.
-- Each line is a case identifier in allowlist form
-- (@path/to/test.py::Class::method@). A case is nondeterministic when its
-- test method body references wall-clock time, randomness, OS or network
-- access, subprocesses, or other side-effect prone facilities. Cases whose
-- source file cannot be read are treated as nondeterministic so that the
-- allowlist only contains verifiable entries. Lines that are not valid case
-- identifiers are skipped. @lookupFile@ maps a repository-relative path to
-- the file content.
filterDeterministicPasses :: (String -> Maybe String) -> [String] -> ([String], [String])
filterDeterministicPasses lookupFile rawLines =
  (map formatCaseId keptCases, map formatCaseId excludedCases)
  where
    uniqueCases = nub (mapMaybe parseCaseLine rawLines)

    parseCaseLine line =
      case parseCaseId line of
        Right caseId -> Just caseId
        Left _ -> Nothing
    (keptCases, excludedCases) = foldr classify ([], []) uniqueCases

    classify caseId (keptAcc, excludedAcc)
      | caseIsDeterministic lookupFile caseId = (caseId : keptAcc, excludedAcc)
      | otherwise = (keptAcc, caseId : excludedAcc)

    caseIsDeterministic fileLookup caseId =
      case fileLookup (caseIdFile caseId) of
        Nothing -> False
        Just source -> isClean (methodBodyText source)
      where
        methodBodyText source =
          pythonMethodBody source (caseIdClassName caseId) (caseIdMethodName caseId)
        isClean body = not (hasSuspiciousSourceText body)
