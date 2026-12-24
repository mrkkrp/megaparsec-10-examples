{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Bifunctor (bimap)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Text.Megaparsec (errorBundlePretty)

import Haskell qualified
import HaskellTokens qualified
import Python qualified

-- | Parse every sample, printing either the program with explicit braces
-- or the error.
main :: IO ()
main = do
  mapM_ (run "python" python) pythonSamples
  mapM_ (run "haskell" haskell) haskellSamples
  mapM_ (run "haskell, alex tokens" haskellTokens) haskellSamples
  where
    python = pretty Python.render . Python.parseProgram "input.py"
    haskell = pretty Haskell.render . Haskell.parseModule "input.hs"
    haskellTokens =
      fmap Haskell.render . HaskellTokens.parseModule "input.hs"
    pretty f = bimap errorBundlePretty f
    run lang p (name, input) = do
      T.putStrLn ("=== " <> lang <> ": " <> name)
      T.putStr (numbered input)
      T.putStrLn "---"
      case p input of
        Left e -> putStr e
        Right r -> T.putStrLn r
      T.putStrLn ""
    numbered input =
      T.unlines
        [ T.justifyRight 3 ' ' (T.pack (show n)) <> " | " <> l
        | (n, l) <- zip [1 :: Int ..] (T.lines input)
        ]

src :: [Text] -> Text
src = T.unlines

pythonSamples :: [(Text, Text)]
pythonSamples =
  [ ( "valid program",
      src
        [ "# factorial and friends",
          "def fact(n):",
          "    if n <= 1:",
          "        return 1",
          "    else:",
          "        return n * fact(n - 1)",
          "",
          "def fib(n):",
          "    a = 0",
          "    b = 1",
          "    while n > 0:",
          "        t = a + b",
          "        a = b",
          "        b = t",
          "        n = n - 1",
          "    return a",
          "",
          "xs = [1, 2,",
          "  3, 4]",
          "if fact(5) == 120: print(\"ok\")",
          "elif fib(10) == 55:",
          "    print(\"fib\")",
          "else:",
          "    pass",
          "total = (fact(3) +",
          "fib(4))"
        ]
    ),
    ( "dedent to a column that matches no block",
      src
        [ "def f(x):",
          "    if x:",
          "        y = 1",
          "      z = 2"
        ]
    ),
    ( "missing indented block",
      src
        [ "def f(x):",
          "return x"
        ]
    ),
    ( "unexpected indent",
      src
        [ "x = 1",
          "    y = 2"
        ]
    ),
    ( "unexpected indent on the first line",
      src
        [ "  x = 1"
        ]
    ),
    ( "missing colon",
      src
        [ "if x",
          "    y = 1"
        ]
    ),
    ( "else without if",
      src
        [ "x = 1",
          "else:",
          "    y = 2"
        ]
    ),
    ( "elif after while",
      src
        [ "while x:",
          "    pass",
          "elif y:",
          "    pass"
        ]
    ),
    ( "unclosed parenthesis",
      src
        [ "x = (1 +",
          "2",
          "y = 3"
        ]
    ),
    ( "same-line suite followed by an indented line",
      src
        [ "if x: y = 1",
          "      z = 2"
        ]
    ),
    ( "keyword as a variable",
      src
        [ "if = 3"
        ]
    ),
    ( "two statements on one line",
      src
        [ "x = 1 y = 2"
        ]
    ),
    ( "incomplete expression at the end of input",
      src
        [ "def f(x):",
          "    return x +"
        ]
    )
  ]

haskellSamples :: [(Text, Text)]
haskellSamples =
  [ ( "valid module",
      src
        [ "-- A small program",
          "fact :: Int -> Int",
          "fact n = if n <= 1 then 1 else n * fact (n - 1)",
          "",
          "sumTo n = go 0 n",
          "  where",
          "    go acc 0 = acc",
          "    go acc k = go (acc + k) (k - 1)",
          "",
          "classify n",
          "  | n < 0 = \"negative\"",
          "  | n == 0 = \"zero\"",
          "  | True = \"positive\"",
          "",
          "main = do",
          "  let x = 5",
          "      y = fact x",
          "  print y",
          "  r <- readNumber",
          "  case r of",
          "    Just n -> print (n + y)",
          "    Nothing -> putStrLn \"no number\"",
          "  mapM_ print [1, 2,",
          "    3]",
          "  if y > 100",
          "    then putStrLn \"big\"",
          "    else putStrLn \"small\"",
          "",
          "pairs = let p = (1, 2)",
          "            q = (3, 4) in [p, q]",
          "",
          "compose f g = \\x -> f $ g x {- a {- nested -} comment -}"
        ]
    ),
    ( "do statement less indented than the block",
      src
        [ "main = do",
          "    print 1",
          "  print 2"
        ]
    ),
    ( "let binding indented further than the first one",
      src
        [ "f = let x = 1",
          "         y = 2",
          "    in x + y"
        ]
    ),
    ( "case alternative indented further than the first one",
      src
        [ "f x = case x of",
          "  0 -> \"zero\"",
          "   1 -> \"one\""
        ]
    ),
    ( "missing in",
      src
        [ "f = let x = 1",
          "    x + 1"
        ]
    ),
    ( "where at the first column",
      src
        [ "f = g",
          "where g = 1"
        ]
    ),
    ( "empty do block",
      src
        [ "main = do",
          "f = 1"
        ]
    ),
    ( "unclosed bracket",
      src
        [ "xs = [1, 2,",
          "ys = 3"
        ]
    ),
    ( "then and else aligned with if in a do block",
      src
        [ "main = do",
          "  if True",
          "  then print 1",
          "  else print 2"
        ]
    ),
    ( "guard at the first column",
      src
        [ "abs' n",
          "| n < 0 = negate n",
          "  | True = n"
        ]
    ),
    ( "missing arrow in a case alternative",
      src
        [ "f x = case x of",
          "  Just y y",
          "  Nothing -> 0"
        ]
    ),
    ( "character that starts no token",
      src
        [ "half x = x `div` 2"
        ]
    )
  ]
