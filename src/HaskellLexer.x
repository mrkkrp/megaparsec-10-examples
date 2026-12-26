{
-- | An Alex lexer for the language of "Haskell": it drops white space and
-- comments and gives each token the positions where it starts and ends,
-- which is what "Text.Megaparsec.TokenStream" needs.
module HaskellLexer
  ( Token (..),
    lexHaskell,
  )
where

import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as T
import Text.Megaparsec
  ( SourcePos (..),
    VisualStream (..),
    mkPos,
    sourcePosPretty,
  )
import Text.Megaparsec.TokenStream (TokenStream, tokenStream)
}

%wrapper "posn"

$digit = 0-9
$lower = [a-z]
$upper = [A-Z]
$ident = [a-zA-Z0-9\_\']
$symbol = [\!\#\$\%\&\*\+\.\/\<\=\>\?\@\\\^\|\-\~\:]

@string = \" ([^\"\\\n] | \\ .)* \"

tokens :-

  $white+                 ;
  "--" .*                 ;
  "{-"                    { \_ _ -> CommentStart }
  \_                      { just TWildcard }
  ($lower | \_) $ident*   { lexeme identifier }
  $upper $ident*          { lexeme (TConId . T.pack) }
  $digit+                 { lexeme (TInt . read) }
  @string                 { lexeme (TString . T.pack . read) }
  \(                      { just (TSpecial '(') }
  \)                      { just (TSpecial ')') }
  \[                      { just (TSpecial '[') }
  \]                      { just (TSpecial ']') }
  \,                      { just (TSpecial ',') }
  $symbol+                { lexeme symbol }

{
-- | A token of the language.
data Token
  = TVarId Text
  | TConId Text
  | TInt Integer
  | TString Text
  | TKeyword Text
  | TReservedOp Text
  | TOperator Text
  | TSpecial Char
  | TWildcard
  deriving (Eq, Ord, Show)

-- | How error messages show tokens.
instance VisualStream (TokenStream Token) where
  showTokens = unwords . fmap showToken . NE.toList

-- | How error messages show a token.
showToken :: Token -> String
showToken (TVarId x) = "variable " ++ T.unpack x
showToken (TConId x) = "constructor " ++ T.unpack x
showToken (TInt n) = "integer " ++ show n
showToken (TString s) = "string " ++ show s
showToken (TKeyword k) = show k
showToken (TReservedOp o) = show o
showToken (TOperator o) = show o
showToken (TSpecial c) = show c
showToken TWildcard = show '_'

-- | What an action of the lexer produces.
data Lexeme = Lexeme Token | CommentStart

-- | Make a token of the matched text.
lexeme :: (String -> Token) -> AlexPosn -> String -> Lexeme
lexeme f _ = Lexeme . f

-- | Make the given token.
just :: Token -> AlexPosn -> String -> Lexeme
just t _ _ = Lexeme t

-- | Classify a word that starts with a lower-case letter.
identifier :: String -> Token
identifier s
  | s `elem` keywords = TKeyword t
  | otherwise = TVarId t
  where
    t = T.pack s
    keywords =
      ["let", "in", "where", "case", "of", "do", "if", "then", "else"]

-- | Classify a run of symbol characters.
symbol :: String -> Token
symbol s
  | s `elem` ["=", "::", "->", "<-", "\\", "|"] = TReservedOp t
  | otherwise = TOperator t
  where
    t = T.pack s

-- | Split source text into tokens and make a 'TokenStream' of them, or
-- report where the first character that starts no token is.
lexHaskell :: FilePath -> Text -> Either String (TokenStream Token)
lexHaskell file source =
  tokenStream source <$> go (alexStartPos, '\n', [], T.unpack source)
  where
    go inp@(p, _, _, s) =
      case alexScan inp 0 of
        AlexEOF -> Right []
        AlexError _ -> Left (located p ("lexical error at " ++ take 1 s))
        AlexSkip inp' _ -> go inp'
        AlexToken inp' len act ->
          case act p (take len s) of
            CommentStart ->
              maybe (Left (located p "unterminated comment")) go $
                nested (1 :: Int) inp'
            Lexeme t -> (spanned p (take len s) t :) <$> go inp'
    nested 0 inp = Just inp
    nested n inp@(_, _, _, s) =
      case s of
        '-' : '}' : _ -> nested (n - 1) (step (step inp))
        '{' : '-' : _ -> nested (n + 1) (step (step inp))
        _ : _ -> nested n (step inp)
        [] -> Nothing
    step (p, _, _, c : s) = (alexMove p c, c, [], s)
    step inp = inp
    spanned (AlexPn _ l c) str t = (pos l c, t, pos l (c + length str))
    pos l c = SourcePos file (mkPos l) (mkPos c)
    located (AlexPn _ l c) msg =
      sourcePosPretty (pos l c) ++ ":\n" ++ msg ++ "\n"
}
