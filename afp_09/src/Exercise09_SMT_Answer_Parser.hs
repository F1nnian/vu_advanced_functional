module Exercise09_SMT_Answer_Parser
  ( parseAnswer,
    parseBIAnswer,
  )
where

import Data.Bifunctor (first)
import Data.Char (isAlphaNum)
import Text.ParserCombinators.Parsec

-- Task 1 (3 points):

-- testParser should result in
--   Right [("x",Right (-5)),("y",Left True),("z",Right 178),("u",Left False)]

testInput = "((x ( - 5 ) )\n ( y true ) (z 178) (u false))" ++ error "do not read this"

testParser = parse smtBIAnswerParser "" testInput

smtAnswerParser :: Parser [(String, Integer)]
smtAnswerParser = (\xs -> [(x, v) | (x, Right v) <- xs]) <$> smtBIAnswerParser

-- a parser for answers with Boolean or Integer values
smtBIAnswerParser :: Parser [(String, Either Bool Integer)]
smtBIAnswerParser =
  spaces
    *> (char '(' <?> "opening parenthesis")
    *> many binding
    <* spaces
    <* (char ')' <?> "closing parenthesis")

binding :: Parser (String, Either Bool Integer)
binding =
  (,)
    <$> (try (spaces *> char '(') *> spaces *> identifier)
    <*> (many1 space *> value)
    <* spaces
    <* (char ')' <?> "closing parenthesis of binding")

value :: Parser (Either Bool Integer)
value = (Left <$> boolVal) <|> (Right <$> intVal)

boolVal :: Parser Bool
boolVal =
  (True <$ try (string "true" <* notFollowedBy (satisfy isAlphaNum)))
    <|> (False <$ try (string "false" <* notFollowedBy (satisfy isAlphaNum)))
    <?> "boolean"

intVal :: Parser Integer
intVal = posInt <|> negInt

posInt :: Parser Integer
posInt = read <$> many1 digit <?> "integer"

negInt :: Parser Integer
negInt =
  negate
    <$> ( char '('
            *> spaces
            *> char '-'
            *> spaces
            *> posInt
            <* spaces
            <* (char ')' <?> "closing parenthesis of negative integer")
        )

identifier :: Parser String
identifier = many1 (satisfy isAlphaNum) <?> "identifier"

parseAnswer :: String -> Either String [(String, Integer)]
parseAnswer inp = first show $ parse smtAnswerParser "" inp

parseBIAnswer :: String -> Either String [(String, Either Bool Integer)]
parseBIAnswer inp = first show $ parse smtBIAnswerParser "" inp
