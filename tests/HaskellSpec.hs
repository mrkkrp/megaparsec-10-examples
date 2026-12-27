{-# LANGUAGE OverloadedStrings #-}

module HaskellSpec (spec) where

import Data.Bifunctor (bimap)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec
import Text.Megaparsec (errorBundlePretty)

import Haskell qualified
import HaskellTokens qualified

spec :: Spec
spec = do
  describe "characters" $ do
    valid characters
    describe "errors" $ do
      it "reports a do statement less indented than the block" $
        characters lessIndented
          `shouldFailWith` [ "3:3:",
                             "  |",
                             "3 |   print 2",
                             "  |   ^",
                             "unexpected 'p'",
                             "expecting \"where\", end of input, \
                             \indentation equal to 1 or at least 5, or \
                             \operator"
                           ]
      it "reports a missing in" $
        characters missingIn
          `shouldFailWith` [ "2:5:",
                             "  |",
                             "2 |     x + 1",
                             "  |     ^^",
                             "unexpected \"x \"",
                             "expecting \"in\" or indentation at least 9"
                           ]
      it "reports where at the first column" $
        characters whereAtFirstColumn
          `shouldFailWith` [ "2:1:",
                             "  |",
                             "2 | where g = 1",
                             "  | ^",
                             "unexpected 'w'",
                             "expecting end of input or indentation \
                             \greater than 1"
                           ]
      it "reports an empty do block" $
        characters emptyDo
          `shouldFailWith` [ "2:1:",
                             "  |",
                             "2 | f = 1",
                             "  | ^",
                             "unexpected 'f'",
                             "expecting indentation greater than 1"
                           ]
      it "reports an unclosed bracket" $
        characters unclosedBracket
          `shouldFailWith` [ "2:4:",
                             "  |",
                             "2 | ys = 3",
                             "  |    ^",
                             "unexpected '='",
                             "expecting '(', ',', '[', ']', constructor, \
                             \integer, operator, string, or variable"
                           ]
      it "reports a guard at the first column" $
        characters guardAtFirstColumn
          `shouldFailWith` [ "2:1:",
                             "  |",
                             "2 | | n < 0 = negate n",
                             "  | ^",
                             "unexpected '|'",
                             "expecting indentation greater than 1"
                           ]
      it "reports a missing arrow in a case alternative" $
        characters missingArrow
          `shouldFailWith` [ "3:3:",
                             "  |",
                             "3 |   Nothing -> 0",
                             "  |   ^",
                             "unexpected 'N'",
                             "expecting indentation greater than 3"
                           ]
      it "reports a character that starts no token" $
        characters ["half x = x `div` 2"]
          `shouldFailWith` [ "1:12:",
                             "  |",
                             "1 | half x = x `div` 2",
                             "  |            ^",
                             "unexpected '`'",
                             "expecting \"where\", '(', '[', \
                             \constructor, end of input, integer, \
                             \operator, string, or variable"
                           ]
  describe "Alex tokens" $ do
    valid tokens
    describe "errors" $ do
      it "reports a do statement less indented than the block" $
        tokens lessIndented
          `shouldFailWith` [ "3:3:",
                             "  |",
                             "3 |   print 2",
                             "  |   ^^^^^",
                             "unexpected variable print",
                             "expecting \"where\", end of input, \
                             \indentation equal to 1 or at least 5, or \
                             \operator"
                           ]
      it "reports a missing in" $
        tokens missingIn
          `shouldFailWith` [ "2:5:",
                             "  |",
                             "2 |     x + 1",
                             "  |     ^",
                             "unexpected variable x",
                             "expecting \"in\" or indentation at least 9"
                           ]
      it "reports where at the first column" $
        tokens whereAtFirstColumn
          `shouldFailWith` [ "2:1:",
                             "  |",
                             "2 | where g = 1",
                             "  | ^^^^^",
                             "unexpected \"where\"",
                             "expecting end of input, indentation \
                             \greater than 1, or variable"
                           ]
      it "reports an empty do block" $
        tokens emptyDo
          `shouldFailWith` [ "2:1:",
                             "  |",
                             "2 | f = 1",
                             "  | ^",
                             "unexpected variable f",
                             "expecting indentation greater than 1"
                           ]
      it "reports an unclosed bracket" $
        tokens unclosedBracket
          `shouldFailWith` [ "2:4:",
                             "  |",
                             "2 | ys = 3",
                             "  |    ^",
                             "unexpected \"=\"",
                             "expecting '(', ',', '[', ']', constructor, \
                             \integer, operator, string, or variable"
                           ]
      it "reports a guard at the first column" $
        tokens guardAtFirstColumn
          `shouldFailWith` [ "2:1:",
                             "  |",
                             "2 | | n < 0 = negate n",
                             "  | ^",
                             "unexpected \"|\"",
                             "expecting indentation greater than 1"
                           ]
      it "reports a missing arrow in a case alternative" $
        tokens missingArrow
          `shouldFailWith` [ "3:3:",
                             "  |",
                             "3 |   Nothing -> 0",
                             "  |   ^^^^^^^",
                             "unexpected constructor Nothing",
                             "expecting indentation greater than 3"
                           ]
      it "underlines a string with a tab up to its closing quote" $
        tokens ["f :: \"ab\tc\""]
          `shouldFailWith` [ "1:6:",
                             "  |",
                             "1 | f :: \"ab        c\"",
                             "  |      ^^^^^^^^^^^^^",
                             "unexpected string \"ab\\tc\"",
                             "expecting type"
                           ]
      it "reports a character that starts no token" $
        tokens ["half x = x `div` 2"]
          `shouldFailWith` ["1:12:", "lexical error at `"]
      it "reports an unterminated comment" $
        tokens ["f = 1 {- a {- b -}", "g = 2"]
          `shouldFailWith` ["1:7:", "unterminated comment"]

-- | Cases that both parsers must accept, producing the same module.
valid :: ([Text] -> Either String Text) -> Spec
valid p = do
  it "accepts an empty module" $
    p ["-- nothing here", ""] `shouldBe` Right "{  }"
  it "parses signatures and bindings" $
    ["f :: Int -> [a] -> Maybe a", "f n xs = g n xs", "g = h"]
      `parsesTo` "{ f :: (Int -> ([a] -> (Maybe a))); \
                 \f n xs = ((g n) xs); g = h }"
  it "continues a declaration on indented lines" $
    ["f x =", "  g x", "    y", "h = 1"]
      `parsesTo` "{ f x = ((g x) y); h = 1 }"
  it "parses a where block on the following line" $
    ["f = g + h", "  where", "    g = 1", "    h = 2"]
      `parsesTo` "{ f = (g + h) where { g = 1; h = 2 } }"
  it "parses a where block on the same line" $
    ["f = g + h", "  where g = 1", "        h = 2"]
      `parsesTo` "{ f = (g + h) where { g = 1; h = 2 } }"
  it "closes a let block at in" $ do
    ["f = let x = 1 in x"] `parsesTo` "{ f = (let { x = 1 } in x) }"
    ["f = let x = 1", "        y = 2", "    in x + y"]
      `parsesTo` "{ f = (let { x = 1; y = 2 } in (x + y)) }"
  it "parses case alternatives" $
    ["f x = case x of", "  Just y -> y", "  Nothing -> 0"]
      `parsesTo` "{ f x = (case x of { (Just y) -> y; Nothing -> 0 }) }"
  it "parses do statements" $
    [ "main = do",
      "  r <- getLine",
      "  let n = 1",
      "      m = 2",
      "  print (n, m)"
    ]
      `parsesTo` "{ main = (do { r <- getLine; let { n = 1; m = 2 }; \
                 \(print (n, m)) }) }"
  it "closes several blocks at one dedent" $
    ["main = do", "  forever $ do", "    a", "    b", "  c", "d = 1"]
      `parsesTo` "{ main = (do { (forever $ (do { a; b })); c }); d = 1 }"
  it "accepts then and else aligned with if in a do block" $
    ["main = do", "  if c", "  then a", "  else b", "  d"]
      `parsesTo` "{ main = (do { (if c then a else b); d }) }"
  it "lifts the offside rule between brackets" $
    ["xs = [1,", "2]", "ys = (1,", " 2)"]
      `parsesTo` "{ xs = [1, 2]; ys = (1, 2) }"
  it "parses guards" $
    ["sign n", "  | n < 0 = negate n", "  | True = n"]
      `parsesTo` "{ sign n | (n < 0) = (negate n) | True = n }"
  it "parses patterns" $
    ["f (Just (x, _)) [a, 0] = x"]
      `parsesTo` "{ f (Just (x, _)) [a, 0] = x }"
  it "respects precedence and associativity" $ do
    ["x = a + b * c == d && e || f"]
      `parsesTo` "{ x = ((((a + (b * c)) == d) && e) || f) }"
    ["ys = 1 : 2 : xs ++ zs"]
      `parsesTo` "{ ys = (1 : (2 : (xs ++ zs))) }"
  it "parses lambdas and strings" $
    ["compose f g = \\x -> f $ g \"x\""]
      `parsesTo` "{ compose f g = (\\x -> (f $ (g \"x\"))) }"
  it "skips line comments and nested block comments" $
    [ "-- leading",
      "f = 1 {- a {- nested -} comment -}",
      "{- between",
      "   lines -}",
      "g = 2 -- trailing"
    ]
      `parsesTo` "{ f = 1; g = 2 }"
  where
    input `parsesTo` r = p input `shouldBe` Right r

-- | Parse lines from characters, rendering the module or the error.
characters :: [Text] -> Either String Text
characters =
  bimap errorBundlePretty Haskell.render
    . Haskell.parseModule ""
    . T.unlines

-- | Lex lines with Alex and parse the tokens, rendering the module or the
-- error.
tokens :: [Text] -> Either String Text
tokens = fmap Haskell.render . HaskellTokens.parseModule "" . T.unlines

shouldFailWith :: Either String Text -> [String] -> Expectation
shouldFailWith r e = r `shouldBe` Left (unlines e)

lessIndented, missingIn, whereAtFirstColumn, emptyDo :: [Text]
lessIndented = ["main = do", "    print 1", "  print 2"]
missingIn = ["f = let x = 1", "    x + 1"]
whereAtFirstColumn = ["f = g", "where g = 1"]
emptyDo = ["main = do", "f = 1"]

unclosedBracket, guardAtFirstColumn, missingArrow :: [Text]
unclosedBracket = ["xs = [1, 2,", "ys = 3"]
guardAtFirstColumn = ["abs' n", "| n < 0 = negate n", "  | True = n"]
missingArrow = ["f x = case x of", "  Just y y", "  Nothing -> 0"]
