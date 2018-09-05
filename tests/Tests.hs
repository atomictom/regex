{-# LANGUAGE TemplateHaskell #-}
module Main where

import Control.Applicative
import Control.Monad
import Data.Char
import Parser
import Regex
import Test.QuickCheck.Arbitrary
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.TH
import Test.Tasty.QuickCheck (testProperty, (==>))
import Text.Regex.TDFA ((=~))
import Text.Printf

main :: IO ()
main = $(defaultMainGenerator)

test_regexParse =
    [ testCase "empty string" $ parseRegex "" @?= Right MatchEmpty

    , testGroup "Single Chars"
      [ testCase "Normal char" $ parseRegex "a" @?= Right (MatchChar 'a')

      , testCase "Pipe char" $ parseRegex "\\|" @?= Right (MatchChar '|')

      , testCase "Asterisk char" $ parseRegex "\\*" @?= Right (MatchChar '*')

      , testCase "Open parenthesis char" $
          parseRegex "\\(" @?= Right (MatchChar '(')

      , testCase "Close parenthesis char" $
          parseRegex "\\)" @?= Right (MatchChar ')')

      , testCase "Backslash char" $ parseRegex "\\\\" @?= Right (MatchChar '\\')
      ]

    , testGroup "Concatenation"
      [ testCase "Two chars" $
          parseRegex "ab" @?= Right (Concat (MatchChar 'a') (MatchChar 'b'))

      , testCase "Three chars" $
          parseRegex "cat" @?= Right (
              Concat (Concat (MatchChar 'c') (MatchChar 'a')) (MatchChar 't'))
      ]

    , testGroup "Kleene"
      [ testCase "One char" $
          parseRegex "a*" @?= Right (Kleene (MatchChar 'a'))

      , testCase "Two chars" $
          parseRegex "ab*" @?= Right (
              Concat (MatchChar 'a') (Kleene (MatchChar 'b')))

      , testCase "Parenthesis" $
          parseRegex "(ab)*" @?= Right (
              Kleene (Concat (MatchChar 'a') (MatchChar 'b')))
      ]

    , testGroup "Alternative"
      [ testCase "Optional char" $
          parseRegex "a|" @?= Right (Alternative (MatchChar 'a') MatchEmpty)

      , testCase "Two chars" $
          parseRegex "a|b" @?= Right (
              Alternative (MatchChar 'a') (MatchChar 'b'))

      , testCase "Many chars" $
          parseRegex "ab|cd" @?= Right (
              Alternative (Concat (MatchChar 'a') (MatchChar 'b'))
                          (Concat (MatchChar 'c') (MatchChar 'd')))

      , testCase "Three ways" $
          parseRegex "ab|cd|ef" @?= Right
              (Alternative
              (Alternative
              (Concat (MatchChar 'a') (MatchChar 'b'))
              (Concat (MatchChar 'c') (MatchChar 'd')))
              (Concat (MatchChar 'e') (MatchChar 'f')))

      , testCase "Three ways with Kleene" $
          parseRegex "ab*|c*d|(ef)*" @?= Right
              (Alternative
              (Alternative
                  (Concat (MatchChar 'a') (Kleene (MatchChar 'b')))
                  (Concat (Kleene (MatchChar 'c')) (MatchChar 'd')))
                  (Kleene (Concat (MatchChar 'e') (MatchChar 'f'))))
      ]
    ]


test_match =
    [ testGroup "MatchEmpty"
      [ testCase "Nothing" $ match MatchEmpty "" @?= True
      , testCase "One Char" $ match MatchEmpty "a" @?= True
      ]

    , testGroup "MatchChar"
      [ testCase "Nothing" $ match (MatchChar 'c') "" @?= False
      , testCase "Correct char" $ match (MatchChar 'c') "c" @?= True
      , testCase "Incorrect char" $ match (MatchChar 'z') "c" @?= False
      ]

    , testGroup "Concat"
      [ testCase "All empty" $ match (Concat MatchEmpty MatchEmpty) "" @?= True
      , testCase "One empty, correct char" $
          match (Concat (MatchChar 'c') MatchEmpty) "c" @?= True
      , testCase "One empty, incorrect char" $
          match (Concat (MatchChar 'z') MatchEmpty) "c" @?= False
      , testCase "Two chars, correct" $
          match (Concat (MatchChar 'c') (MatchChar 'a')) "ca" @?= True
      , testCase "Two chars, correct prefix" $
          match (Concat (MatchChar 'c') (MatchChar 'a')) "cat" @?= True
      , testCase "Two chars, first incorrect" $
          match (Concat (MatchChar 'z') (MatchChar 'a')) "ca" @?= False
      , testCase "Two chars, second incorrect" $
          match (Concat (MatchChar 'c') (MatchChar 'z')) "ca" @?= False
      , testCase "Three chars, correct" $
          match (Concat (Concat (MatchChar 'c') (MatchChar 'a')) (MatchChar 't')) "cat" @?= True
      ]

    , testGroup "Alternative"
      [ testCase "All empty" $
          match (Alternative MatchEmpty MatchEmpty) "" @?= True
      , testCase "One empty, correct char" $
          match (Alternative (MatchChar 'c') MatchEmpty) "c" @?= True
      , testCase "One empty, correct char" $
          match (Alternative MatchEmpty (MatchChar 'c')) "c" @?= True
      , testCase "One empty, incorrect char" $
          match (Alternative (MatchChar 'z') MatchEmpty) "c" @?= True
      , testCase "Two chars, first correct" $
          match (Alternative (MatchChar 'c') (MatchChar 'a')) "c" @?= True
      , testCase "Two chars, second correct" $
          match (Alternative (MatchChar 'c') (MatchChar 'a')) "a" @?= True
      , testCase "Two chars, correct prefix" $
          match (Alternative (MatchChar 'c') (MatchChar 'a')) "cat" @?= True
      , testCase "Two chars, both incorrect" $
          match (Alternative (MatchChar 'z') (MatchChar 'a')) "ca" @?= False
      , testCase "Three chars, correct" $
          match (Alternative (Alternative (MatchChar 'c') (MatchChar 'a')) (MatchChar 't')) "t" @?= True
      ]

    , testGroup "Kleene"
      [ testCase "All empty" $
          match (Kleene MatchEmpty) "" @?= True
      , testCase "Empty match, non-empty string" $
          match (Kleene MatchEmpty) "c" @?= True
      , testCase "One char" $
          match (Kleene (MatchChar 'c')) "c" @?= True
      , testCase "Three Chars" $
          match (Kleene (MatchChar 'c')) "ccc" @?= True
      , testCase "Group with concats" $
          match (Kleene (Concat (MatchChar 'c') (MatchChar 'a'))) "caca" @?= True
      , testCase "Group with alternative" $ match
          (Kleene (Alternative (MatchChar 'c') (MatchChar 'a'))) "acac" @?= True
      , testCase "Group with concats and alternative" $ match
          (Kleene (Alternative (Concat (MatchChar '0') (MatchChar '1')) (Concat (MatchChar 'x') (MatchChar 'y')))) "0101xy01xy" @?= True
      , testCase "Backtrack" $
          match (Concat (Kleene (MatchChar 'a')) (MatchChar 'a')) "aaa" @?= True
      ]
    ]

test_parseMatch = let
  assertErr r = case parseRegex r of
      Right r' -> assertBool (printf "Expected parse failure, got %s" (show r')) False
      Left e' -> assertBool "" True
  assertMatch r s = case parseRegex r of
      Right r' -> assertBool "" $ match r' s
      Left e' -> assertBool (printf "Expected parse success, got %s" (show e')) False
  in
    [ testCase "Single char" $ assertMatch "a" "a"
    , testCase "Multiple chars" $ assertMatch "cat" "cat"
    , testCase "Kleene with empty string" $ assertMatch "a*" ""
    , testCase "Kleene with one char" $ assertMatch "a*" "a"
    , testCase "Kleene with three chars" $ assertMatch "a*" "aaa"
    , testCase "Kleene with wrongs chars" $ assertMatch "a*" "bb"
    , testCase "Alternation with empty alternative" $ assertMatch "a|" ""
    , testCase "Alternation with empty alternative 2" $ assertMatch "a|" "a"
    , testCase "Alternation with empty alternative 3" $ assertMatch "a|" "b"
    , testCase "Unmatched parenthesis" $ assertErr "("
    , testCase "Unmatched parenthesis 2" $ assertErr "(a|b"
    ]

--             , ("a*", "a", True)
--             , ("a*", "aa", True)
--             , ("a*", "aaa", True)
--             , ("a*", "b", True)
--             , ("a*", "ab", True)
--             , ("a|", "ab", True)
--             , ("a|", "b", True)
--             ]
--
-- matchTests :: (Regex, String, Bool) -> IO ()
-- matchTests (r, s, t) = print (match r s == t)
--
-- main :: IO ()
-- main = do
--     parseTests
--     putStrLn "----------------------"
--     mapM_ matchTests match_tests
--     putStrLn "----------------------"
--     parseMatchTests
