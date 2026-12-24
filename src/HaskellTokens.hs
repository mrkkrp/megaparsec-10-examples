{-# LANGUAGE OverloadedStrings #-}

-- | The language of "Haskell" parsed from the tokens of the Alex lexer in
-- "HaskellLexer" rather than from characters: the grammar is the same,
-- each lexeme is a single token, and "Text.Megaparsec.Layout" takes the
-- positions of tokens from the stream.
module HaskellTokens (parseModule) where

import Control.Monad.Combinators.Expr
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Functor (void)
import Data.Text (Text)
import Data.Void (Void)
import Text.Megaparsec hiding (Token)
import Text.Megaparsec.Layout qualified as Layout
import Text.Megaparsec.TokenStream (TokenStream)

import Haskell
  ( Alt (..),
    Decl (..),
    Expr (..),
    Pat (..),
    Rhs (..),
    Stmt (..),
    Type (..),
  )
import HaskellLexer (Token (..), lexHaskell)

type Parser = Parsec Void (TokenStream Token)

-- | Lex and parse a module, rendering the first error.
parseModule :: FilePath -> Text -> Either String [Decl]
parseModule file source = do
  ts <- lexHaskell file source
  first errorBundlePretty (parse moduleP file ts)
  where
    moduleP = maybe [] toList <$> optional (Layout.block decl) <* eof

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
      Int <$> integer,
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
    [ PWild <$ tok TWildcard,
      PVar <$> varName,
      PInt <$> integer,
      (`PCon` []) <$> conName,
      tuple <$> parens (pat `sepBy1` comma),
      PList <$> brackets (pat `sepBy` comma)
    ]
  where
    tuple [p] = p
    tuple ps = PTuple ps

----------------------------------------------------------------------------
-- Tokens

-- | Match a token, checking the offside rule before it.
tok :: Token -> Parser ()
tok = void . Layout.onside . single

keyword :: Text -> Parser ()
keyword = tok . TKeyword

reservedOp :: Text -> Parser ()
reservedOp = tok . TReservedOp

operator :: Text -> Parser Text
operator name =
  name <$ Layout.onside (single (TOperator name) <?> "operator")

comma :: Parser ()
comma = tok (TSpecial ',')

parens, brackets :: Parser a -> Parser a
parens p = tok (TSpecial '(') *> Layout.exempt (p <* tok (TSpecial ')'))
brackets p = tok (TSpecial '[') *> Layout.exempt (p <* tok (TSpecial ']'))

-- | Match a token that carries a value, with a label for error messages.
valued :: String -> (Token -> Maybe a) -> Parser a
valued l f = Layout.onside (token f mempty <?> l)

varName :: Parser Text
varName = valued "variable" $ \t -> case t of
  TVarId x -> Just x
  _ -> Nothing

conName :: Parser Text
conName = valued "constructor" $ \t -> case t of
  TConId x -> Just x
  _ -> Nothing

integer :: Parser Integer
integer = valued "integer" $ \t -> case t of
  TInt n -> Just n
  _ -> Nothing

stringLiteral :: Parser Text
stringLiteral = valued "string" $ \t -> case t of
  TString s -> Just s
  _ -> Nothing
