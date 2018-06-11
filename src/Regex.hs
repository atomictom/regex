module Regex where

import Parser
import Control.Applicative
import Control.Exception
import Control.Monad
import Data.Maybe
import System.IO.Unsafe
import Text.Printf
import Data.Foldable (asum)
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Set as Set

tests = [ "" -- Empty
        -- Single Chars
        , "a"
        , "\\|"
        , "\\*"
        , "\\("
        , "\\)"
        , "\\\\"
        -- Concatenation
        , "ab"
        , "a\\|"
        , "a\\*"
        , "a\\("
        , "a\\)"
        , "a\\\\"
        , "abc"
        -- Kleene
        , "a*"
        , "ab*"
        , "abc*"
        -- Alternation
        , "a|b"
        , "a|b|c"
        , "ax|by|cz"
        , "ax*|b*y|cz*"
        -- Parenthesis
        , "(a)"
        , "(ax)*||cz*"
        , "(ax)*|cz|"
        ]

runTest :: String -> IO ()
runTest s = print (parseResult s regex)

main :: IO ()
main = mapM_ runTest tests

data Regex = Alternative Regex Regex
           | Concat Regex Regex
           | Kleene Regex
           | MatchChar Char
           | MatchEmpty
           deriving Show

regex :: Parser Regex
regex = alternative

alternative :: Parser Regex
alternative = chainl1 concatenation (Alternative <$ char '|')

concatenation :: Parser Regex
concatenation = chainl1 kleene (Concat <$ lookahead anyChar)

kleene :: Parser Regex
kleene = do
    r <- atom
    k <- optional (char '*')
    case k  of
      Nothing -> return r
      Just _ -> return (Kleene r)

atom :: Parser Regex
atom = asum [ between (char '(') regex (char ')')
            , escapedChar
            , normalChar
            ]

specialChars :: [Char]
specialChars = "|*()\\"

escapedChar :: Parser Regex
escapedChar = MatchChar <$> escaped
  where
    escaped :: Parser Char
    escaped = char '\\' *> asum (map char specialChars)


normalChar :: Parser Regex
normalChar = MatchChar <$> anyBut specialChars

emptyRegex :: Parser Regex
emptyRegex = MatchEmpty <$ pure ()
