module PythonHS.CPython.HasSuspiciousSourceText (hasSuspiciousSourceText) where

import Data.Char (isAlphaNum, isSpace)
import Data.List (isPrefixOf)

-- | Detect references associated with wall-clock time, randomness, OS or
-- environment access, networking, subprocesses, or filesystem writes in
-- Python source text. A module name only counts when it appears as a
-- standalone token: the character before it must not be a word character,
-- dot, underscore, or quote, and the character after it must not be a word
-- character. A call name only counts when it is directly followed by @(@
-- (after optional spaces).
hasSuspiciousSourceText :: String -> Bool
hasSuspiciousSourceText source =
  any (\name -> tokenAtPosition source name) suspiciousModules
    || any (\name -> callAtPosition source name) suspiciousCalls
  where
    suspiciousModules =
      [ "random",
        "time",
        "datetime",
        "uuid",
        "socket",
        "subprocess",
        "tempfile",
        "shutil",
        "threading",
        "multiprocessing",
        "gc",
        "signal",
        "ctypes",
        "mmap",
        "select",
        "fcntl",
        "resource",
        "pwd",
        "grp",
        "platform",
        "locale",
        "urllib",
        "http",
        "ftplib",
        "smtplib",
        "poplib",
        "imaplib",
        "telnetlib",
        "webbrowser",
        "asyncio",
        "concurrent",
        "unittest.mock",
        "mock",
        "os",
        "sys",
        "io",
        "pathlib",
        "pickle",
        "shelve",
        "dbm",
        "curses",
        "termios",
        "tty",
        "pty",
        "setuid",
        "getpwnam",
        "getgrnam"
      ]

    suspiciousCalls =
      [ "open",
        "input",
        "raw_input",
        "eval_input",
        "compile",
        "exec",
        "__import__",
        "reload",
        "breakpoint",
        "help",
        "exit",
        "quit"
      ]

    tokenAtPosition text name =
      any check (suffixesWithPrecedingChar text)
      where
        check (suffix, precedingChar) =
          name `isPrefixOf` suffix
            && isBoundaryBefore precedingChar
            && isBoundaryAfter (drop (length name) suffix)

    callAtPosition text name =
      any check (suffixesWithPrecedingChar text)
      where
        check (suffix, precedingChar) =
          name `isPrefixOf` suffix
            && isBoundaryBefore precedingChar
            && isCallParen (drop (length name) suffix)

    isCallParen remaining = "(" `isPrefixOf` dropWhile isSpace remaining

    -- Pair every position in the text with the character preceding it, so
    -- boundary checks can look at both sides of a candidate match.
    suffixesWithPrecedingChar text = go '\n' text
      where
        go precedingChar remaining =
          case remaining of
            [] -> []
            (character : rest) -> (remaining, precedingChar) : go character rest

    isBoundaryBefore character =
      not (isAlphaNum character || character `elem` "._'\"")

    isBoundaryAfter remaining =
      case remaining of
        [] -> True
        (character : _) -> not (isAlphaNum character)
