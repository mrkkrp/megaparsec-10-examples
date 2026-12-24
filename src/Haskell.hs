{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A Haskell-like language: @where@, @let@, @of@, and @do@ open blocks
-- that may start on the same line, continuation lines are indented, and
-- brackets lift the offside rule.
module Haskell
  ( Decl (..),
    Rhs (..),
    Type (..),
    Expr (..),
    Alt (..),
    Stmt (..),
    Pat (..),
    parseModule,
    render,
  )
where

import Control.Monad.Combinators.Expr
import Data.Foldable (toList)
import Data.Functor (($>))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L
import Text.Megaparsec.Layout qualified as Layout

type Parser = Parsec Void Text

data Decl
  = Sig Text Type
  | Bind Text [Pat] Rhs [Decl]
  deriving (Show)

data Rhs = Plain Expr | Guarded [(Expr, Expr)]
  deriving (Show)

data Type
  = TCon Text
  | TVar Text
  | TApp Type Type
  | TFun Type Type
  | TList Type
  deriving (Show)

data Expr
  = Var Text
  | Con Text
  | Int Integer
  | Str Text
  | App Expr Expr
  | Op Text Expr Expr
  | Lam [Pat] Expr
  | Let [Decl] Expr
  | If Expr Expr Expr
  | Case Expr [Alt]
  | Do [Stmt]
  | Tuple [Expr]
  | List [Expr]
  deriving (Show)

data Alt = Alt Pat Expr
  deriving (Show)

data Stmt = BindS Pat Expr | LetS [Decl] | ExprS Expr
  deriving (Show)

data Pat
  = PVar Text
  | PWild
  | PInt Integer
  | PCon Text [Pat]
  | PTuple [Pat]
  | PList [Pat]
  deriving (Show)

parseModule ::
  FilePath -> Text -> Either (ParseErrorBundle Text Void) [Decl]
parseModule =
  parse (sc *> (maybe [] toList <$> optional (Layout.block decl)) <* eof)

----------------------------------------------------------------------------
-- Declarations

decl :: Parser Decl
decl = do
  name <- varName
  (Sig name <$> (reservedOp "::" *> typeP))
    <|> (Bind name <$> many apat <*> rhs <*> whereClause)
  where
    rhs = Plain <$> (reservedOp "=" *> expr) <|> Guarded <$> some guard
    guard = (,) <$> (reservedOp "|" *> expr) <*> (reservedOp "=" *> expr)
    whereClause = option [] (keyword "where" *> block decl)

-- | A layout block that may start on the same line as its keyword.
block :: Parser a -> Parser [a]
block p = toList <$> Layout.block p

typeP :: Parser Type
typeP = makeExprParser btype [[InfixR (TFun <$ reservedOp "->")]] <?> "type"
  where
    btype = foldl1 TApp <$> some atype
    atype =
      choice
        [ TCon <$> conName,
          TVar <$> varName,
          parens typeP,
          TList <$> brackets typeP
        ]

----------------------------------------------------------------------------
-- Expressions

expr :: Parser Expr
expr = makeExprParser term table <?> "expression"
  where
    table =
      [ [InfixL (op "*")],
        [InfixL (op "+"), InfixL (op "-")],
        [InfixR (op "++"), InfixR (op ":")],
        [InfixN (op name) | name <- ["==", "/=", "<=", ">=", "<", ">"]],
        [InfixR (op "&&")],
        [InfixR (op "||")],
        [InfixR (op "$")]
      ]
    op name = Op name <$ operator name

term :: Parser Expr
term =
  choice
    [ Lam <$> (reservedOp "\\" *> some apat) <*> (reservedOp "->" *> expr),
      Let <$> (keyword "let" *> block decl) <*> (keyword "in" *> expr),
      If
        <$> (keyword "if" *> expr)
        <*> Layout.clause (keyword "then" *> expr)
        <*> Layout.clause (keyword "else" *> expr),
      Case <$> (keyword "case" *> expr) <*> (keyword "of" *> block alt),
      Do <$> (keyword "do" *> block stmt),
      foldl1 App <$> some aexp
    ]

aexp :: Parser Expr
aexp =
  choice
    [ Var <$> varName,
      Con <$> conName,
      Int <$> lexeme L.decimal,
      Str <$> stringLiteral,
      tuple <$> parens (expr `sepBy1` comma),
      List <$> brackets (expr `sepBy` comma)
    ]
  where
    tuple [e] = e
    tuple es = Tuple es

alt :: Parser Alt
alt = Alt <$> pat <*> (reservedOp "->" *> expr)

stmt :: Parser Stmt
stmt =
  choice
    [ try (pat <* reservedOp "<-") >>= \p -> BindS p <$> expr,
      letStmt,
      ExprS <$> expr
    ]
  where
    letStmt = do
      ds <- keyword "let" *> block decl
      (ExprS . Let ds <$> (keyword "in" *> expr)) <|> pure (LetS ds)

----------------------------------------------------------------------------
-- Patterns

pat :: Parser Pat
pat = (PCon <$> conName <*> many apat) <|> apat <?> "pattern"

apat :: Parser Pat
apat =
  choice
    [ PWild <$ symbol "_",
      PVar <$> varName,
      PInt <$> lexeme L.decimal,
      (`PCon` []) <$> conName,
      tuple <$> parens (pat `sepBy1` comma),
      PList <$> brackets (pat `sepBy` comma)
    ]
  where
    tuple [p] = p
    tuple ps = PTuple ps

----------------------------------------------------------------------------
-- Lexer

sc :: Parser ()
sc = L.space space1 lineComment blockComment
  where
    lineComment = L.skipLineComment "--"
    blockComment = L.skipBlockCommentNested "{-" "-}"

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc . Layout.onside

symbol :: Text -> Parser Text
symbol = lexeme . string

opChar :: Parser Char
opChar = satisfy (`elem` ("!#$%&*+./<=>?@\\^|-~:" :: String))

-- | An operator that is not the prefix of a longer one.
operator :: Text -> Parser Text
operator name =
  lexeme (try (string name <* notFollowedBy opChar) <?> "operator")

reservedOp :: Text -> Parser ()
reservedOp name = (lexeme . try) (string name *> notFollowedBy opChar) $> ()

keyword :: Text -> Parser ()
keyword k = (lexeme . try) (string k *> notFollowedBy identChar) $> ()

identChar :: Parser Char
identChar = alphaNumChar <|> char '_' <|> char '\''

varName :: Parser Text
varName = lexeme (try (name >>= check) <?> "variable")
  where
    name = T.pack <$> ((:) <$> (lowerChar <|> char '_') <*> many identChar)
    check w
      | w == "_" = fail "'_' is a wildcard, not a variable"
      | w `elem` reserved =
          fail ("keyword '" ++ T.unpack w ++ "' cannot be a variable")
      | otherwise = pure w
    reserved =
      ["let", "in", "where", "case", "of", "do", "if", "then", "else"]

conName :: Parser Text
conName = lexeme (name <?> "constructor")
  where
    name = T.pack <$> ((:) <$> upperChar <*> many identChar)

stringLiteral :: Parser Text
stringLiteral =
  lexeme (literal <?> "string")
  where
    literal = char '"' *> (T.pack <$> manyTill L.charLiteral (char '"'))

comma :: Parser Text
comma = symbol ","

parens, brackets :: Parser a -> Parser a
parens p = symbol "(" *> Layout.exempt (p <* symbol ")")
brackets p = symbol "[" *> Layout.exempt (p <* symbol "]")

----------------------------------------------------------------------------
-- Rendering with explicit braces and semicolons

render :: [Decl] -> Text
render ds = "{ " <> T.intercalate "; " (map decl' ds) <> " }"

decl' :: Decl -> Text
decl' = \case
  Sig n t -> n <> " :: " <> ty t
  Bind n ps r ws ->
    T.unwords (n : map pt ps)
      <> rhs' r
      <> (if null ws then "" else " where " <> render ws)
  where
    rhs' = \case
      Plain e -> " = " <> ex e
      Guarded gs -> T.concat [" | " <> ex g <> " = " <> ex e | (g, e) <- gs]

ty :: Type -> Text
ty = \case
  TCon c -> c
  TVar v -> v
  TApp a b -> "(" <> ty a <> " " <> ty b <> ")"
  TFun a b -> "(" <> ty a <> " -> " <> ty b <> ")"
  TList t -> "[" <> ty t <> "]"

ex :: Expr -> Text
ex = \case
  Var v -> v
  Con c -> c
  Int n -> T.pack (show n)
  Str s -> T.pack (show s)
  App f x -> "(" <> ex f <> " " <> ex x <> ")"
  Op o a b -> "(" <> ex a <> " " <> o <> " " <> ex b <> ")"
  Lam ps e -> "(\\" <> T.unwords (map pt ps) <> " -> " <> ex e <> ")"
  Let ds e -> "(let " <> render ds <> " in " <> ex e <> ")"
  If c t e -> "(if " <> ex c <> " then " <> ex t <> " else " <> ex e <> ")"
  Case e as ->
    "(case "
      <> ex e
      <> " of { "
      <> T.intercalate "; " [pt p <> " -> " <> ex b | Alt p b <- as]
      <> " })"
  Do ss -> "(do { " <> T.intercalate "; " (map st ss) <> " })"
  Tuple es -> "(" <> T.intercalate ", " (map ex es) <> ")"
  List es -> "[" <> T.intercalate ", " (map ex es) <> "]"
  where
    st = \case
      BindS p e -> pt p <> " <- " <> ex e
      LetS ds -> "let " <> render ds
      ExprS e -> ex e

pt :: Pat -> Text
pt = \case
  PVar v -> v
  PWild -> "_"
  PInt n -> T.pack (show n)
  PCon c [] -> c
  PCon c ps -> "(" <> T.unwords (c : map pt ps) <> ")"
  PTuple ps -> "(" <> T.intercalate ", " (map pt ps) <> ")"
  PList ps -> "[" <> T.intercalate ", " (map pt ps) <> "]"
