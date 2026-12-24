{-# LANGUAGE OverloadedStrings #-}

module PythonSpec (spec) where

import Data.Bifunctor (bimap)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec
import Text.Megaparsec (errorBundlePretty)

import Python (parseProgram, render)

spec :: Spec
spec = do
  describe "statements" $ do
    it "accepts an empty program" $ do
      [] `parsesTo` ""
      ["# nothing here", ""] `parsesTo` ""
    it "parses statements aligned at the first column" $
      ["x = 1", "y = x + 2", "print(y)"]
        `parsesTo` "x = 1; y = (x + 2); print(y)"
    it "parses an indented suite" $
      ["def f(x):", "    y = x", "    return y"]
        `parsesTo` "def f(x) { y = x; return y }"
    it "parses a suite on the same line as its header" $
      ["while x: x = x - 1", "pass"]
        `parsesTo` "while x { x = (x - 1) }; pass"
    it "closes several blocks at one dedent" $
      [ "def f(x):",
        "    while x:",
        "        if x:",
        "            x = x - 1",
        "y = f(3)"
      ]
        `parsesTo` "def f(x) { while x { if x { x = (x - 1) } } }; y = f(3)"
    it "skips blank lines and comments inside a block" $
      ["def f():", "    x = 1", "", "  # comment", "    return x"]
        `parsesTo` "def f() { x = 1; return x }"
    it "parses return without a value" $
      ["def f():", "    return"] `parsesTo` "def f() { return }"
  describe "elif and else" $ do
    it "attaches clauses to the if at their column" $
      [ "if a:",
        "    if b:",
        "        x = 1",
        "    else:",
        "        x = 2",
        "else:",
        "    x = 3"
      ]
        `parsesTo` "if a { if b { x = 1 } else { x = 2 } } else { x = 3 }"
    it "parses a chain of clauses with same-line suites" $
      ["if a: x = 1", "elif b: x = 2", "elif c: x = 3", "else: pass"]
        `parsesTo` "if a { x = 1 } elif b { x = 2 } elif c { x = 3 } \
                   \else { pass }"
    it "lets a clause end the suite of the previous one" $
      ["if a:", "    x = 1", "elif b: x = 2", "y = 3"]
        `parsesTo` "if a { x = 1 } elif b { x = 2 }; y = 3"
  describe "expressions" $ do
    it "respects precedence and associativity" $
      ["x = -a * b + c - d == e and not f or g"]
        `parsesTo` "x = (((((((-a) * b) + c) - d) == e) and (not f)) or g)"
    it "parses calls, lists, strings, and booleans" $
      ["print(f(x)(y), [1, 2,], \"hi\", True)"]
        `parsesTo` "print(f(x)(y), [1, 2], \"hi\", True)"
    it "lifts the offside rule between brackets" $
      ["xs = [1,", "2]", "y = (1 +", "  2)"]
        `parsesTo` "xs = [1, 2]; y = (1 + 2)"
  describe "errors" $ do
    it "reports a dedent to a column that matches no block" $
      ["def f(x):", "    if x:", "        y = 1", "      z = 2"]
        `failsWith` [ "4:7:",
                      "  |",
                      "4 |       z = 2",
                      "  |       ^",
                      "unexpected 'z'",
                      "expecting \"elif\", \"else\", end of input, or \
                      \indentation equal to 1, 5, or at least 9"
                    ]
    it "reports a missing indented block" $
      ["def f(x):", "return x"]
        `failsWith` [ "2:1:",
                      "  |",
                      "2 | return x",
                      "  | ^",
                      "unexpected 'r'",
                      "expecting indentation greater than 1"
                    ]
    it "reports an unexpected indent" $
      ["x = 1", "    y = 2"]
        `failsWith` [ "2:5:",
                      "  |",
                      "2 |     y = 2",
                      "  |     ^",
                      "unexpected 'y'",
                      "expecting \"!=\", \"//\", \"<=\", \"==\", \">=\", \
                      \\"and\", \"or\", '%', '(', '*', '+', '-', '/', \
                      \'<', '>', end of input, or indentation equal to 1"
                    ]
    it "reports an unexpected indent on the first line" $
      ["  x = 1"]
        `failsWith` [ "1:3:",
                      "  |",
                      "1 |   x = 1",
                      "  |   ^",
                      "unexpected indent"
                    ]
    it "reports else without if" $
      ["x = 1", "else:", "    y = 2"]
        `failsWith` [ "2:1:",
                      "  |",
                      "2 | else:",
                      "  | ^",
                      "unexpected 'e'",
                      "expecting \"def\", \"if\", \"pass\", \"return\", \
                      \\"while\", end of input, expression, or \
                      \indentation greater than 1"
                    ]
    it "reports elif after while" $
      ["while x:", "    pass", "elif y:", "    pass"]
        `failsWith` [ "3:1:",
                      "  |",
                      "3 | elif y:",
                      "  | ^",
                      "unexpected 'e'",
                      "expecting \"def\", \"if\", \"pass\", \"return\", \
                      \\"while\", end of input, expression, or \
                      \indentation equal to 5"
                    ]
    it "reports an indented line after a same-line suite" $
      ["if x: y = 1", "      z = 2"]
        `failsWith` [ "2:7:",
                      "  |",
                      "2 |       z = 2",
                      "  |       ^",
                      "unexpected 'z'",
                      "expecting \"!=\", \"//\", \"<=\", \"==\", \">=\", \
                      \\"and\", \"elif\", \"else\", \"or\", '%', '(', \
                      \'*', '+', '-', '/', '<', '>', end of input, or \
                      \indentation equal to 1"
                    ]
    it "reports an unclosed parenthesis" $
      ["x = (1 +", "2", "y = 3"]
        `failsWith` [ "3:1:",
                      "  |",
                      "3 | y = 3",
                      "  | ^",
                      "unexpected 'y'",
                      "expecting \"!=\", \"//\", \"<=\", \"==\", \">=\", \
                      \\"and\", \"or\", '%', '(', ')', '*', '+', '-', \
                      \'/', '<', or '>'"
                    ]
    it "reports an incomplete expression at the end of input" $
      ["def f(x):", "    return x +"]
        `failsWith` [ "3:1:",
                      "  |",
                      "3 | <empty line>",
                      "  | ^",
                      "unexpected end of input",
                      "expecting \"False\", \"True\", '(', '-', '[', \
                      \identifier, integer, or string"
                    ]

-- | Parse lines, rendering the program or the error.
run :: [Text] -> Either String Text
run = bimap errorBundlePretty render . parseProgram "" . T.unlines

parsesTo :: [Text] -> Text -> Expectation
parsesTo input r = run input `shouldBe` Right r

failsWith :: [Text] -> [String] -> Expectation
failsWith input e = run input `shouldBe` Left (unlines e)
