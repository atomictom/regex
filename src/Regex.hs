module Regex where

import Parser
import Control.Applicative
import Control.Exception
import Control.Monad
import Control.Monad.Identity
import Control.Monad.State.Strict
import Data.Maybe
import System.IO.Unsafe
import Text.Printf
import Data.Foldable (asum)
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Set as Set

data Regex = Alternative [Regex] Regex
           | Optional Regex Regex
           | Kleene Regex Regex
           | Kleene1 Regex Regex
           | MatchChar Char Regex
           | MatchAny Regex
           | MatchStart Regex
           | MatchEnd Regex
           | Stop
           deriving (Show, Eq)

data RState = RState
            { remaining :: String
            , matched :: String
            , consumed :: Int
            } deriving (Show)

data Match = Match RState
           | MatchFail
           deriving (Show)

match :: Regex -> String -> Match
match r s = match' r (RState s [] 0)

match' :: Regex -> RState -> Match
match' (Alternative [] _) _ = MatchFail
match' (Alternative (r:rs) cont) s =
    case matchBoth r cont s of
      m@(Match _) -> m
      MatchFail -> match' (Alternative rs cont) s
match' (Optional r cont) s = match' (Alternative [r, Stop] cont) s
match' k@(Kleene r cont) s =
    case match' r s of
      Match s' -> if consumed s' == consumed s
                    then match' cont s'
                    else case match' k s' of
                           m@(Match _) -> m
                           MatchFail -> match' cont s
      MatchFail -> match' cont s
match' (Kleene1 r cont) s =
    case match' r s of
      Match s' -> match' (Kleene r cont) s'
      MatchFail -> MatchFail
match' (MatchChar _ _) (RState [] _ _) = MatchFail
match' (MatchChar c cont) (RState (x:xs) m i) =
    if c == x
      then match' cont (RState xs (m ++ [x]) (i+1))
      else MatchFail
match' (MatchAny _) s@(RState [] _ _) = MatchFail
match' (MatchAny cont) s@(RState (x:xs) m i) = match' cont (RState xs (m ++ [x]) (i+1))
match' (MatchStart cont) s@(RState _ _ 0) = match' cont s
match' (MatchStart _) _ = MatchFail
match' (MatchEnd cont) s@(RState [] _ _) = match' cont s
match' (MatchEnd _) _ = MatchFail
match' Stop s = Match s

matchBoth :: Regex -> Regex -> (RState -> Match)
matchBoth r1 r2 = \s -> case match' r1 s of
                    Match s' -> match' r2 s'
                    MatchFail -> MatchFail


parseRegex :: String -> Either String Regex
parseRegex s = parseResult s (regex <* eof)

regex :: Parser Regex
regex = do
    a <- alternative
    return (a Stop)

alternative :: Parser (Regex -> Regex)
alternative = do
    as <- sepBy1 (char '|') atom
    case as of
      -- Hack to remove Alternative in case there's only one option. In
      -- this case, the next Regex will always be "Stop" so we can ignore
      -- it.
      [r] -> return (const r)
      otherwise -> return $ Alternative as

atom :: Parser Regex
atom = do
  a <- optional $ asum [ paren
                       , escapedChar
                       , specialChar
                       , normalChar
                       ]
  case a of
    Just a' -> do
      k <- optional $ asum [ Kleene <$ char '*'
                           , Kleene1 <$ char '+'
                           , Optional <$ char '?'
                           ]
      c <- atom
      case k of
        Nothing -> return $ a' c
        Just r -> return $ r (a' Stop) c
    Nothing -> return Stop

paren :: Parser (Regex -> Regex)
paren = do
  b <- between (char '(') alternative (char ')')
  return $ b

specialChar :: Parser (Regex -> Regex)
specialChar = asum [ MatchStart <$ char '^'
                   , MatchEnd <$ char '$'
                   , MatchAny <$ char '.'
                   ]

reservedChars :: [Char]
reservedChars = ".^$|*+?()\\"

escapedChar :: Parser (Regex -> Regex)
escapedChar = MatchChar <$> (char '\\' *> asum (map char reservedChars))

normalChar :: Parser (Regex -> Regex)
normalChar = MatchChar <$> anyBut reservedChars
