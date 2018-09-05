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

data Regex = Alternative Regex Regex Regex
           | Kleene Regex Regex
           | MatchChar Char Regex
           | MatchEmpty Regex
           | End
           deriving (Show, Eq)

data Match = Match String
           | MatchFail
           deriving (Show)

match :: Regex -> String -> Match
match (Alternative r1 r2 cont) s =
    case matchBoth r1 cont s of
      Match s' -> Match s'
      MatchFail -> matchBoth r2 cont s
match (Kleene _ cont) [] = match cont []
match k@(Kleene r cont) s =
    case match r s of
      Match s' -> case match k s' of
                    m@(Match _) -> m
                    MatchFail -> match cont s
      MatchFail -> match cont s
match (MatchChar _ _) [] = MatchFail
match (MatchChar c cont) (x:xs) =
    if c == x
      then match cont xs
      else MatchFail
match (MatchEmpty cont) s = match cont s
match End s = Match s

matchBoth :: Regex -> Regex -> (String -> Match)
matchBoth r1 r2 = \s -> case match r1 s of
                    Match s' -> match r2 s'
                    MatchFail -> MatchFail


-- match2 :: Regex -> String -> (Bool, String)
-- -- Kleene
-- match2 (Kleene r) [] = (True, [])
-- match2 k@(Kleene r) s =
--     let l = length s
--         (b', s') = match2 r s
--         l' = length s' in
--       if b' && l /= l'
--         then match2 k s'
--         else (True, s)
-- -- Alternative
-- match2 (Alternative r1 r2) s =
--     let m@(b', _) = match2 r1 s in
--       if b'
--         then m
--         else match2 r2 s
-- -- Concat
-- match2 c@(Concat k@(Kleene r1) r2) s =
--     let l = length s
--         (b', s') = match2 r1 s
--         l' = length s' in
--       if b' && l /= l'
--         then match2 c s'
--         else let m@(b'', s'') = match2 r2 s' in
--           if b''
--             then m
--             else
--
-- match2 (Concat r1 r2) s =
--     let m@(b', s') = match2 r1 s in
--       if b'
--         then match2 r2 s'
--         else m
-- -- MatchChar
-- match2 (MatchChar s) [] = (False, [])
-- match2 (MatchChar c) (x:xs) = (c == x, xs)
-- -- MatchEmpty
-- match2 MatchEmpty s = (True, s)
--
-- match :: Regex -> String -> Bool
-- match r s = runIdentity (evalStateT (match' r) s)
-- -- match r s = let (b', _) = match2 r s in b'
--
-- match' :: Regex -> StateT String Identity Bool
-- match' k@(Kleene r) = do
--   before <- length <$> get
--   continue <- match' r
--   after <- length <$> get
--   if continue && before /= after
--     then match' k
--     else return True
-- match' (Alternative r1 r2) = do
--     s <- get
--     b1 <- match' r1
--     if b1
--       then return True
--       else put s >> match' r2
-- match' (Concat r1 r2) = do
--     b1 <- match' r1
--     b2 <- match' r2
--     return (b1 && b2)
-- match' (MatchChar c) = do
--     s <- get
--     if null s || c /= head s
--       then return False
--       else put (tail s) >> return True
-- match' MatchEmpty = return True

-- parseRegex :: String -> Either String Regex
-- parseRegex s = parseResult s (regex <* eof)
--
-- regex :: Parser Regex
-- regex = alternative
--
-- alternative :: Parser Regex
-- alternative = chainl1 concatenation (Alternative <$ char '|')
--
-- concatenation :: Parser Regex
-- concatenation = chainl1 kleene (Concat <$ lookahead anyChar) <|> emptyRegex
--
-- kleene :: Parser Regex
-- kleene = do
--     r <- atom
--     k <- optional (char '*')
--     case k  of
--       Nothing -> return r
--       Just _ -> return (Kleene r)
--
-- atom :: Parser Regex
-- atom = asum [ between (char '(') regex (char ')')
--             , escapedChar
--             , normalChar
--             ]
--
-- specialChars :: [Char]
-- specialChars = "|*()\\"
--
-- escapedChar :: Parser Regex
-- escapedChar = MatchChar <$> escaped
--   where
--     escaped :: Parser Char
--     escaped = char '\\' *> asum (map char specialChars)
--
--
-- normalChar :: Parser Regex
-- normalChar = MatchChar <$> anyBut specialChars
--
-- emptyRegex :: Parser Regex
-- emptyRegex = MatchEmpty <$ pure ()
