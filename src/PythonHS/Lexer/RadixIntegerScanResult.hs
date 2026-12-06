module PythonHS.Lexer.RadixIntegerScanResult (RadixIntegerScanResult (..)) where

-- | Result of scanning a radix-prefixed integer literal (0x / 0o / 0b).
--
-- 'radixIntegerScanResultRaw' is the original source text (used for column
-- tracking), 'radixIntegerScanResultValue' is the decimal representation
-- (used as the token lexeme), and 'radixIntegerScanResultRemaining' is the
-- input after the literal.
data RadixIntegerScanResult = RadixIntegerScanResult
  { radixIntegerScanResultRaw :: String,
    radixIntegerScanResultValue :: String,
    radixIntegerScanResultRemaining :: String
  }
