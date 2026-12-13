module PythonHS.Evaluator.ShiftBigIntLeft (shiftBigIntLeft) where

import Data.Bits (shiftL)
import PythonHS.Evaluator.ShowPos (showPos)
import PythonHS.Lexer.Position (Position)

-- | Shift left with CPython semantics for huge shift counts.
--
-- A negative count is a value error. Shifting zero never allocates, so
-- @0 << n@ is zero even for enormous counts. A nonzero value shifted by
-- more than 'maxSafeShiftCount' bits would need more memory than CPython
-- allocates for such a result, so it raises a memory error instead.
shiftBigIntLeft :: Position -> Integer -> Integer -> Either String Integer
shiftBigIntLeft pos leftInt countInt
  | countInt < 0 = Left ("Value error: negative shift count at " ++ showPos pos)
  | leftInt == 0 = Right 0
  | countInt > maxSafeShiftCount = Left ("Memory error: shift count too large at " ++ showPos pos)
  | otherwise = Right (leftInt `shiftL` fromIntegral countInt)
  where
    maxSafeShiftCount = 2 ^ (30 :: Integer)
