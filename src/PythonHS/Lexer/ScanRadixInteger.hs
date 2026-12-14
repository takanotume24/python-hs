module PythonHS.Lexer.ScanRadixInteger (scanRadixInteger) where

import Data.Char (digitToInt, isDigit, isHexDigit, isOctDigit)
import PythonHS.Lexer.RadixIntegerScanResult (RadixIntegerScanResult (..))

-- | Scan a 0x / 0o / 0b prefixed integer literal.
--
-- Returns 'Nothing' when the input does not start with a zero followed by a
-- radix prefix, or when the prefix is not followed by any valid digit.
scanRadixInteger :: String -> Maybe RadixIntegerScanResult
scanRadixInteger input =
  case input of
    ('0' : prefix : afterPrefix)
      | prefix == 'x' || prefix == 'X' -> scanRadixDigits prefix 16 isHexDigit afterPrefix
      | prefix == 'o' || prefix == 'O' -> scanRadixDigits prefix 8 isOctDigit afterPrefix
      | prefix == 'b' || prefix == 'B' -> scanRadixDigits prefix 2 isBinaryDigit afterPrefix
    _ -> Nothing
  where
    isBinaryDigit c = isDigit c && c <= '1'

    scanRadixDigits :: Char -> Integer -> (Char -> Bool) -> String -> Maybe RadixIntegerScanResult
    scanRadixDigits prefix base isRadixDigit rest =
      let (rawDigits, remaining) = span (\character -> isRadixDigit character || character == '_') rest
          digits = filter (/= '_') rawDigits
       in if null digits
            then Nothing
            else
              let value = foldl (\accumulator digit -> accumulator * base + fromIntegral (digitToInt digit)) 0 digits
                  raw = '0' : prefix : rawDigits
               in Just
                    RadixIntegerScanResult
                      { radixIntegerScanResultRaw = raw,
                        radixIntegerScanResultValue = show value,
                        radixIntegerScanResultRemaining = remaining
                      }
