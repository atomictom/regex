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

-- test_regexParse =
--     [ testCase "empty string" $ parseRegex "" @?= Right MatchEmpty
--
--     , testGroup "Single Chars"
--       [ testCase "Normal char" $ parseRegex "a" @?= Right (MatchChar 'a')
--
--       , testCase "Pipe char" $ parseRegex "\\|" @?= Right (MatchChar '|')
--
--       , testCase "Asterisk char" $ parseRegex "\\*" @?= Right (MatchChar '*')
--
--       , testCase "Open parenthesis char" $
--           parseRegex "\\(" @?= Right (MatchChar '(')
--
--       , testCase "Close parenthesis char" $
--           parseRegex "\\)" @?= Right (MatchChar ')')
--
--       , testCase "Backslash char" $ parseRegex "\\\\" @?= Right (MatchChar '\\')
--       ]
--
--     , testGroup "Concatenation"
--       [ testCase "Two chars" $
--           parseRegex "ab" @?= Right (Concat (MatchChar 'a') (MatchChar 'b'))
--
--       , testCase "Three chars" $
--           parseRegex "cat" @?= Right (
--               Concat (Concat (MatchChar 'c') (MatchChar 'a')) (MatchChar 't'))
--       ]
--
--     , testGroup "Kleene"
--       [ testCase "One char" $
--           parseRegex "a*" @?= Right (Kleene (MatchChar 'a'))
--
--       , testCase "Two chars" $
--           parseRegex "ab*" @?= Right (
--               Concat (MatchChar 'a') (Kleene (MatchChar 'b')))
--
--       , testCase "Parenthesis" $
--           parseRegex "(ab)*" @?= Right (
--               Kleene (Concat (MatchChar 'a') (MatchChar 'b')))
--       ]
--
--     , testGroup "Alternative"
--       [ testCase "Optional char" $
--           parseRegex "a|" @?= Right (Alternative (MatchChar 'a') MatchEmpty)
--
--       , testCase "Two chars" $
--           parseRegex "a|b" @?= Right (
--               Alternative (MatchChar 'a') (MatchChar 'b'))
--
--       , testCase "Many chars" $
--           parseRegex "ab|cd" @?= Right (
--               Alternative (Concat (MatchChar 'a') (MatchChar 'b'))
--                           (Concat (MatchChar 'c') (MatchChar 'd')))
--
--       , testCase "Three ways" $
--           parseRegex "ab|cd|ef" @?= Right
--               (Alternative
--               (Alternative
--               (Concat (MatchChar 'a') (MatchChar 'b'))
--               (Concat (MatchChar 'c') (MatchChar 'd')))
--               (Concat (MatchChar 'e') (MatchChar 'f')))
--
--       , testCase "Three ways with Kleene" $
--           parseRegex "ab*|c*d|(ef)*" @?= Right
--               (Alternative
--               (Alternative
--                   (Concat (MatchChar 'a') (Kleene (MatchChar 'b')))
--                   (Concat (Kleene (MatchChar 'c')) (MatchChar 'd')))
--                   (Kleene (Concat (MatchChar 'e') (MatchChar 'f'))))
--       ]
--     ]
--
--
-- test_match =
--     [ testGroup "MatchEmpty"
--       [ testCase "Nothing" $ match MatchEmpty "" @?= True
--       , testCase "One Char" $ match MatchEmpty "a" @?= True
--       ]
--
--     , testGroup "MatchChar"
--       [ testCase "Nothing" $ match (MatchChar 'c') "" @?= False
--       , testCase "Correct char" $ match (MatchChar 'c') "c" @?= True
--       , testCase "Incorrect char" $ match (MatchChar 'z') "c" @?= False
--       ]
--
--     , testGroup "Concat"
--       [ testCase "All empty" $ match (Concat MatchEmpty MatchEmpty) "" @?= True
--       , testCase "One empty, correct char" $
--           match (Concat (MatchChar 'c') MatchEmpty) "c" @?= True
--       , testCase "One empty, incorrect char" $
--           match (Concat (MatchChar 'z') MatchEmpty) "c" @?= False
--       , testCase "Two chars, correct" $
--           match (Concat (MatchChar 'c') (MatchChar 'a')) "ca" @?= True
--       , testCase "Two chars, correct prefix" $
--           match (Concat (MatchChar 'c') (MatchChar 'a')) "cat" @?= True
--       , testCase "Two chars, first incorrect" $
--           match (Concat (MatchChar 'z') (MatchChar 'a')) "ca" @?= False
--       , testCase "Two chars, second incorrect" $
--           match (Concat (MatchChar 'c') (MatchChar 'z')) "ca" @?= False
--       , testCase "Three chars, correct" $
--           match (Concat (Concat (MatchChar 'c') (MatchChar 'a')) (MatchChar 't')) "cat" @?= True
--       ]
--
--     , testGroup "Alternative"
--       [ testCase "All empty" $
--           match (Alternative MatchEmpty MatchEmpty) "" @?= True
--       , testCase "One empty, correct char" $
--           match (Alternative (MatchChar 'c') MatchEmpty) "c" @?= True
--       , testCase "One empty, correct char" $
--           match (Alternative MatchEmpty (MatchChar 'c')) "c" @?= True
--       , testCase "One empty, incorrect char" $
--           match (Alternative (MatchChar 'z') MatchEmpty) "c" @?= True
--       , testCase "Two chars, first correct" $
--           match (Alternative (MatchChar 'c') (MatchChar 'a')) "c" @?= True
--       , testCase "Two chars, second correct" $
--           match (Alternative (MatchChar 'c') (MatchChar 'a')) "a" @?= True
--       , testCase "Two chars, correct prefix" $
--           match (Alternative (MatchChar 'c') (MatchChar 'a')) "cat" @?= True
--       , testCase "Two chars, both incorrect" $
--           match (Alternative (MatchChar 'z') (MatchChar 'a')) "ca" @?= False
--       , testCase "Three chars, correct" $
--           match (Alternative (Alternative (MatchChar 'c') (MatchChar 'a')) (MatchChar 't')) "t" @?= True
--       ]
--
--     , testGroup "Kleene"
--       [ testCase "All empty" $
--           match (Kleene MatchEmpty) "" @?= True
--       , testCase "Empty match, non-empty string" $
--           match (Kleene MatchEmpty) "c" @?= True
--       , testCase "One char" $
--           match (Kleene (MatchChar 'c')) "c" @?= True
--       , testCase "Three Chars" $
--           match (Kleene (MatchChar 'c')) "ccc" @?= True
--       , testCase "Group with concats" $
--           match (Kleene (Concat (MatchChar 'c') (MatchChar 'a'))) "caca" @?= True
--       , testCase "Group with alternative" $ match
--           (Kleene (Alternative (MatchChar 'c') (MatchChar 'a'))) "acac" @?= True
--       , testCase "Group with concats and alternative" $ match
--           (Kleene (Alternative (Concat (MatchChar '0') (MatchChar '1')) (Concat (MatchChar 'x') (MatchChar 'y')))) "0101xy01xy" @?= True
--       , testCase "Backtrack" $
--           match (Concat (Kleene (MatchChar 'a')) (MatchChar 'a')) "aaa" @?= True
--       ]
--     ]
--
test_parseMatch = let
  assertErr r = case parseRegex r of
      Right r' -> assertBool (printf "Expected parse failure, got %v" (show r')) False
      Left e' -> assertBool "" True
  assertNoMatch r s = case parseRegex r of
      Right r' -> assertBool "" $ case match r' s of
                                    Match _ -> False
                                    MatchFail -> True
      Left e' -> assertBool (printf "Expected parse success, got %v" (show e')) False
  assertMatch r s = case parseRegex r of
      Right r' -> assertBool "" $ case match r' s of
                                    Match _ -> True
                                    MatchFail -> False
      Left e' -> assertBool (printf "Expected parse success, got %v" (show e')) False
  testMatch r s = testCase (printf "\"%v\" should match \"%v\"" r s) $ assertMatch r s
  testNoMatch r s = testCase (printf "\"%v\" should not match \"%v\"" r s) $ assertNoMatch r s
  in
    [ testCase "Empty" $ assertMatch "" ""
    , testCase "Empty with char" $ assertMatch "" "a"
    , testCase "Single char" $ assertMatch "a" "a"
    , testCase "Multiple chars" $ assertMatch "cat" "cat"
    , testCase "Multiple chars with parens" $ assertMatch "(cat)" "cat"
    , testCase "Multiple chars with many parens" $ assertMatch "((ca)(t))" "cat"
    , testCase "Kleene with empty string" $ assertMatch "a*" ""
    , testCase "Kleene with one char" $ assertMatch "a*" "a"
    , testCase "Kleene with three chars" $ assertMatch "a*" "aaa"
    , testCase "Kleene with wrongs chars" $ assertMatch "a*" "bb"
    , testCase "Alternation with empty alternative" $ assertMatch "a|" ""
    , testCase "Alternation with empty alternative 2" $ assertMatch "a|" "a"
    , testCase "Alternation with empty alternative 3" $ assertMatch "a|" "b"
    , testCase "Alternation with two chars first" $ assertMatch "a|b" "a"
    , testCase "Alternation with two chars second" $ assertMatch "a|b" "b"
    , testCase "One plus no match" $ assertNoMatch "aa*" ""
    , testCase "One plus match single char" $ assertMatch "aa*" "a"
    , testCase "One plus match two chars" $ assertMatch "aa*" "aa"
    , testCase "Unmatched parenthesis" $ assertErr "("
    , testCase "Unmatched parenthesis 2" $ assertErr "(a|b"
    , testMatch "a*b" "ab"
    , testMatch "(a*)b" "ab"
    , testMatch "(a)*b" "ab"
    , testMatch "(ab)c" "abc"
    , testMatch "(ab)*c" "c"
    , testMatch "(ab)*c" "abc"
    , testMatch "((ab)|zz|yy)*c" "ababc"
    , testMatch "((ab)*|zz|yy)c" "ababc"
    , testMatch "(zz|yy|(ab)*)c" "ababc"
    , testMatch "(a*|)*" "aaaaa"
    , testMatch "a*b|ab*|(ab)*" "b"
    , testMatch "a*b|ab*|(ab)*" "a"
    , testMatch "a*b|ab*|(ab)*" ""
    , testMatch "a*b|ab*|(ab)*" "aaaab"
    , testMatch "a*b|ab*|(ab)*" "abbbb"
    , testMatch "a*b|ab*|(ab)*" "abab"
    , testMatch "(a*b|ab*|(ab)*)" "abab"
    , testMatch "(a*b|ab*|(ab)*)c" "ababc"
    , testMatch "(|(ab)*)c" "ababc"
    , testMatch "(|a*)c" "ac"
    , testMatch "(|a)c" "ac"
    , testMatch "(a*|)c" "ac"
    , testMatch "(a*b|(ac)*)d" "acd"
    , testMatch "(a*)*" ""
    , testMatch "(a*)*" "a"
    , testMatch "(a*)*" "aaaaaaaaa"
    , testMatch "(a*)*a" "aaaaaaaaa"
    , testMatch "a(a*)*" "aaaaaaaaa"
    , testMatch "a(a*)*(a|a)" "aaaaaaaaa"
    , testMatch "(a|a)*" "aaaaaaaaa"
    , testMatch "((a)*|(a)*)*" "aaaaaaaaa"
    , testMatch "((aa)*|(a)*)*" "aaaaaaaaaa"
    , testMatch "((aa)*|(a)*)*" "aa"
    , testNoMatch "((aa)*)*b" "aaab"
    -- , testNoMatch "((aa)*|)*" "aaa" -- TODO: Fix
    , testNoMatch "(a*b|ab*|(ab)*)c" "ababac"
    , testMatch "^aaa" "aaa"
    , testMatch "b*^aaa" "aaa"
    , testNoMatch "b*^aaa" "bbaaa"
    , testMatch "aaa$" "aaa"
    , testNoMatch "aaa$" "aaaa"
    , testMatch ".*" ""
    , testMatch ".*" "a"
    , testMatch ".*" "ab"
    , testMatch ".*" "abc"
    , testMatch ".*d" "abcd"
    , testMatch "a.*d" "abcd"
    , testMatch "ab?c" "abc"
    , testMatch "ab?c" "ac"
    , testMatch "a(bc)?d" "abcd"
    , testMatch "a(bc)?d" "ad"
    , testNoMatch "a(bc)+d" "ad"
    , testMatch "a(bc)+d" "abcd"
    , testMatch "a(bc)+d" "abcbcd"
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
