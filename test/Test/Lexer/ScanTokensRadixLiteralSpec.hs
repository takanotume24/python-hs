module Test.Lexer.ScanTokensRadixLiteralSpec (spec) where

import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Lexer.Token (Token (Token))
import PythonHS.Lexer.TokenType
  ( TokenType
      ( EOFToken,
        FloatToken,
        IntegerToken,
        NewlineToken
      ),
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "scanTokens radix literals" $ do
  it "tokenizes hexadecimal literals as decimal integers" $ do
    scanTokens "0x1F\n"
      `shouldBe` Right
        [ Token IntegerToken "31" (Position 1 1),
          Token NewlineToken "\\n" (Position 1 5),
          Token EOFToken "" (Position 2 1)
        ]

  it "accepts an uppercase X prefix" $ do
    scanTokens "0X10"
      `shouldBe` Right
        [ Token IntegerToken "16" (Position 1 1),
          Token EOFToken "" (Position 1 5)
        ]

  it "tokenizes octal literals as decimal integers" $ do
    scanTokens "0o17"
      `shouldBe` Right
        [ Token IntegerToken "15" (Position 1 1),
          Token EOFToken "" (Position 1 5)
        ]

  it "tokenizes binary literals as decimal integers" $ do
    scanTokens "0b101"
      `shouldBe` Right
        [ Token IntegerToken "5" (Position 1 1),
          Token EOFToken "" (Position 1 6)
        ]

  it "supports integers beyond the 64-bit range" $ do
    scanTokens "0o777777777777777777777\n"
      `shouldBe` Right
        [ Token IntegerToken "9223372036854775807" (Position 1 1),
          Token NewlineToken "\\n" (Position 1 24),
          Token EOFToken "" (Position 2 1)
        ]

  it "keeps plain decimal and float literals unchanged" $ do
    scanTokens "0"
      `shouldBe` Right
        [ Token IntegerToken "0" (Position 1 1),
          Token EOFToken "" (Position 1 2)
        ]
    scanTokens "0.5"
      `shouldBe` Right
        [ Token FloatToken "0.5" (Position 1 1),
          Token EOFToken "" (Position 1 4)
        ]
