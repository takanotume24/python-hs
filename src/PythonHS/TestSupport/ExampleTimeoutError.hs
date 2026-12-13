module PythonHS.TestSupport.ExampleTimeoutError (ExampleTimeoutError (..)) where

import Control.Exception (Exception)

-- | Failure raised when an example exceeds its timeout.
data ExampleTimeoutError = ExampleTimeoutError
  { exampleTimeoutErrorSeconds :: Int
  }

instance Show ExampleTimeoutError where
  showsPrec _ (ExampleTimeoutError {exampleTimeoutErrorSeconds = seconds}) =
    showString
      ( "example timed out after "
          ++ show seconds
          ++ " seconds (override with PYTHON_HS_TEST_TIMEOUT)"
      )

instance Exception ExampleTimeoutError
