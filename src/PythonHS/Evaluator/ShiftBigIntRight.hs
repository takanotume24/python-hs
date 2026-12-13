module PythonHS.Evaluator.ShiftBigIntRight (shiftBigIntRight) where

import Data.Bits (shiftR)
import PythonHS.Evaluator.ShowPos (showPos)
import PythonHS.Lexer.Position (Position)

-- | Shift right with CPython semantics for huge shift counts.
--
-- A negative count is a value error. A count above the maximum 'Int'
-- exceeds the bit length of every integer that can live in memory, so the
-- result is zero for non-negative values and minus one for negative ones.
shiftBigIntRight :: Position -> Integer -> Integer -> Either String Integer
shiftBigIntRight pos leftInt countInt
  | countInt < 0 = Left ("Value error: negative shift count at " ++ showPos pos)
  | countInt > maxIntegralCount = Right (if leftInt >= 0 then 0 else -1)
  | otherwise = Right (leftInt `shiftR` fromIntegral countInt)
  where
    maxIntegralCount = fromIntegral (maxBound :: Int)
