{-# LANGUAGE OverloadedStrings #-}
module Language.Parser
  ( parseExprFile
  , parseExprText
  ) where

import Control.Applicative (many, some, (<|>))
import Control.Monad (void)
import Data.Functor (($>))
import Data.Text (Text)
import Data.Void (Void)
import Language.AST
import Text.Megaparsec
  ( MonadParsec (notFollowedBy, try), Parsec, ParseErrorBundle, ShowErrorComponent
  , between, choice, eof, errorBundlePretty, getSourcePos, parse
  )
import Text.Megaparsec.Char (alphaNumChar, char, letterChar, space1, string)
import qualified Text.Megaparsec.Char.Lexer as L
import Control.Monad.Combinators.Expr (Operator (InfixL, InfixR), makeExprParser)
import Text.Megaparsec.Pos (SourcePos)

type Parser = Parsec Void Text

parseExprFile :: FilePath -> Text -> Either String Expr
parseExprFile file input =
  case parse (spaceConsumer *> expr <* eof) file input of
    Left bundle -> Left (errorBundlePrettyText bundle)
    Right ast -> Right ast

parseExprText :: Text -> Either String Expr
parseExprText = parseExprFile "<input>"

errorBundlePrettyText :: ShowErrorComponent e => ParseErrorBundle Text e -> String
errorBundlePrettyText = errorBundlePretty

spaceConsumer :: Parser ()
spaceConsumer = L.space space1 lineComment blockComment
  where
    lineComment = L.skipLineComment "--"
    blockComment = L.skipBlockComment "/*" "*/"

lexeme :: Parser a -> Parser a
lexeme = L.lexeme spaceConsumer

symbol :: Text -> Parser Text
symbol = L.symbol spaceConsumer

reservedWords :: [String]
reservedWords = ["let", "in", "if", "then", "else", "true", "false", "Int", "Bool", "lambda"]

reserved :: Text -> Parser ()
reserved word = lexeme . try $ do
  void (string word)
  notFollowedBy alphaNumChar

identifier :: Parser Name
identifier = lexeme . try $ do
  first <- letterChar <|> char '_'
  rest <- many (alphaNumChar <|> char '_' <|> char '\'')
  let name = first : rest
  if name `elem` reservedWords
    then fail ("reserved word " ++ show name ++ " cannot be an identifier")
    else pure name

integer :: Parser Expr
integer = do
  p <- getSourcePos
  n <- lexeme L.decimal
  pure (EInt p n)

bool :: Parser Expr
bool = do
  p <- getSourcePos
  choice
    [ reserved "true" $> EBool p True
    , reserved "false" $> EBool p False
    ]

variable :: Parser Expr
variable = do
  p <- getSourcePos
  EVar p <$> identifier

parens :: Parser a -> Parser a
parens = between (symbol "(") (symbol ")")

ifExpr :: Parser Expr
ifExpr = do
  p <- getSourcePos
  reserved "if"
  c <- expr
  reserved "then"
  t <- expr
  reserved "else"
  f <- expr
  pure (EIf p c t f)

letExpr :: Parser Expr
letExpr = do
  p <- getSourcePos
  reserved "let"
  name <- identifier
  void (symbol "=")
  value <- expr
  reserved "in"
  body <- expr
  pure (ELet p name value body)

lambdaExpr :: Parser Expr
lambdaExpr = do
  p <- getSourcePos
  void (symbol "\\") <|> reserved "lambda"
  name <- identifier
  void (symbol ":")
  ty <- typeParser
  void (symbol "=>")
  body <- expr
  pure (ELam p name ty body)

typeParser :: Parser Type
typeParser = makeExprParser typeAtom table
  where
    table = [[InfixR (TFun <$ symbol "->")]]
    typeAtom = choice
      [ TInt <$ reserved "Int"
      , TBool <$ reserved "Bool"
      , parens typeParser
      ]

atom :: Parser Expr
atom = choice
  [ parens expr
  , ifExpr
  , letExpr
  , lambdaExpr
  , bool
  , integer
  , variable
  ]

appExpr :: Parser Expr
appExpr = do
  atoms <- some atom
  pure (foldl1 makeApp atoms)
  where
    makeApp f a = EApp (posOf f) f a

binary :: Text -> (SourcePos -> Expr -> Expr -> Expr) -> Operator Parser Expr
binary op constructor = InfixL $ do
  p <- getSourcePos
  void (symbol op)
  pure (constructor p)

expr :: Parser Expr
expr = makeExprParser appExpr table
  where
    table =
      [ [ binary "+" EAdd
        , binary "-" ESub
        ]
      , [ binary "<" ELt
        , binary "==" EEq
        ]
      ]
