{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A Python-like language: statements are grouped by indentation, a
-- suite either follows its header on the same line or is an indented
-- block, and brackets lift the offside rule.
module Python
  ( Stmt (..),
    Expr (..),
    parseProgram,
    render,
  )
where

import Control.Monad (when)
import Control.Monad.Combinators.Expr
import Data.Foldable (toList)
import Data.Functor (($>))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L
import Text.Megaparsec.Layout qualified as Layout

type Parser = Parsec Void Text

data Stmt
  = Assign Text Expr
  | ExprStmt Expr
  | Return (Maybe Expr)
  | Pass
  | If [(Expr, [Stmt])] (Maybe [Stmt])
  | While Expr [Stmt]
  | Def Text [Text] [Stmt]
  deriving (Show)

data Expr
  = Var Text
  | Int Integer
  | Str Text
  | Bool Bool
  | List [Expr]
  | Call Expr [Expr]
  | Unary Text Expr
  | Binary Text Expr Expr
  deriving (Show)

parseProgram ::
  FilePath -> Text -> Either (ParseErrorBundle Text Void) [Stmt]
parseProgram = parse (sc *> program <* eof)

----------------------------------------------------------------------------
-- Statements

-- | The top level: statements aligned at the first column.
program :: Parser [Stmt]
program = do
  c <- unPos . sourceColumn <$> getSourcePos
  atEnd' <- atEnd
  when (c /= 1 && not atEnd') $ fail "unexpected indent"
  fromMaybe [] <$> optional statements

-- | One or more aligned statements.
statements :: Parser [Stmt]
statements = toList <$> Layout.block statement

statement :: Parser Stmt
statement =
  choice
    [ If
        <$> ((:) <$> branch "if" <*> many (Layout.clause (branch "elif")))
        <*> optional (Layout.clause (keyword "else" *> colon *> suite)),
      While <$> (keyword "while" *> expr <* colon) <*> suite,
      Def
        <$> (keyword "def" *> identifier)
        <*> parens (identifier `sepBy` comma)
        <* colon
        <*> suite,
      simpleStatement
    ]
  where
    branch k = (,) <$> (keyword k *> expr <* colon) <*> suite

-- | The body of a compound statement: an indented block on the following
-- lines, or a simple statement on the same line.
suite :: Parser [Stmt]
suite = do
  newLine <- Layout.atLineStart
  if newLine then statements else pure <$> simpleStatement

simpleStatement :: Parser Stmt
simpleStatement =
  choice
    [ Pass <$ keyword "pass",
      Return <$> (keyword "return" *> optional expr),
      assignOrExpr
    ]
  where
    assignOrExpr = do
      e <- expr
      case e of
        Var v -> Assign v <$> (symbol "=" *> expr) <|> pure (ExprStmt e)
        _ -> pure (ExprStmt e)

----------------------------------------------------------------------------
-- Expressions

expr :: Parser Expr
expr = makeExprParser term table <?> "expression"
  where
    table =
      [ [Prefix (Unary "-" <$ operator "-")],
        [binary "*", binary "//", binary "/", binary "%"],
        [binary "+", binary "-"],
        binary <$> ["==", "!=", "<=", ">=", "<", ">"],
        [Prefix (Unary "not" <$ keyword "not")],
        [InfixL (Binary "and" <$ keyword "and")],
        [InfixL (Binary "or" <$ keyword "or")]
      ]
    binary name = InfixL (Binary name <$ operator name)

term :: Parser Expr
term = atom >>= calls
  where
    calls f = (parens (expr `sepEndBy` comma) >>= calls . Call f) <|> pure f

atom :: Parser Expr
atom =
  choice
    [ Int <$> lexeme L.decimal,
      Str <$> stringLiteral,
      Bool True <$ keyword "True",
      Bool False <$ keyword "False",
      Var <$> identifier,
      List <$> brackets (expr `sepEndBy` comma),
      parens expr
    ]

----------------------------------------------------------------------------
-- Lexer

sc :: Parser ()
sc = L.space space1 (L.skipLineComment "#") empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc . Layout.onside

symbol :: Text -> Parser Text
symbol = lexeme . string

operator :: Text -> Parser Text
operator name =
  (lexeme . try)
    (string name <* notFollowedBy (satisfy (`elem` ("=<>/*" :: String))))

keyword :: Text -> Parser ()
keyword k = (lexeme . try) (string k *> notFollowedBy identChar) $> ()

identChar :: Parser Char
identChar = alphaNumChar <|> char '_'

identifier :: Parser Text
identifier = lexeme (try (word >>= check) <?> "identifier")
  where
    word =
      T.pack
        <$> ( (:)
                <$> (letterChar <|> char '_')
                <*> many identChar
            )
    check w
      | w `elem` reserved =
          fail ("keyword '" ++ T.unpack w ++ "' cannot be an identifier")
      | otherwise = pure w
    reserved =
      [ "if",
        "elif",
        "else",
        "while",
        "def",
        "return",
        "pass",
        "and",
        "or",
        "not",
        "True",
        "False"
      ]

stringLiteral :: Parser Text
stringLiteral =
  lexeme (literal <?> "string")
  where
    literal = char '"' *> (T.pack <$> manyTill L.charLiteral (char '"'))

colon, comma :: Parser Text
colon = symbol ":"
comma = symbol ","

parens, brackets :: Parser a -> Parser a
parens p = symbol "(" *> Layout.exempt (p <* symbol ")")
brackets p = symbol "[" *> Layout.exempt (p <* symbol "]")

----------------------------------------------------------------------------
-- Rendering with explicit braces

render :: [Stmt] -> Text
render = T.intercalate "; " . map stmt
  where
    stmt = \case
      Assign v e -> v <> " = " <> ex e
      ExprStmt e -> ex e
      Return e -> "return" <> maybe "" ((" " <>) . ex) e
      Pass -> "pass"
      If cs e ->
        T.intercalate " elif " [ex c <> " " <> body b | (c, b) <- cs]
          & ("if " <>)
          & (<> maybe "" ((" else " <>) . body) e)
      While c b -> "while " <> ex c <> " " <> body b
      Def f as b ->
        "def " <> f <> "(" <> T.intercalate ", " as <> ") " <> body b
    body b = "{ " <> render b <> " }"
    ex = \case
      Var v -> v
      Int n -> T.pack (show n)
      Str s -> T.pack (show s)
      Bool b -> T.pack (show b)
      List es -> "[" <> T.intercalate ", " (map ex es) <> "]"
      Call f as -> ex f <> "(" <> T.intercalate ", " (map ex as) <> ")"
      Unary "not" e -> "(not " <> ex e <> ")"
      Unary o e -> "(" <> o <> ex e <> ")"
      Binary o a b -> "(" <> ex a <> " " <> o <> " " <> ex b <> ")"
    x & f = f x
