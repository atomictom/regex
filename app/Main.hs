module Main where

import Regex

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
runTest = print . parseRegex

main :: IO ()
main = mapM_ runTest tests
