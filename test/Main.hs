{-# LANGUAGE OverloadedStrings #-}
module Main where

import Language.Analyzer
import Language.AST
import Language.Parser
import qualified Data.Text as T
import Test.HUnit
import System.Exit (exitFailure)

parseOk :: String -> Expr
parseOk s = case parseExprText (fromString s) of
  Left e -> error e
  Right ast -> ast
  where
    fromString = T.pack

main :: IO ()
main = do
  counts <- runTestTT tests
  if errors counts + failures counts == 0 then pure () else exitFailure

tests :: Test
tests = TestList
  [ TestLabel "good program" $ TestCase $ do
      let ast = parseOk "let x = 10 in if x < 20 then x + 1 else x - 1"
      assertEqual "no diagnostics" [] (analyze ast)

  , TestLabel "undefined variable" $ TestCase $ do
      let ast = parseOk "x + 1"
      assertBool "reports undefined x" (any mentionsUndefined (analyze ast))

  , TestLabel "unused variable" $ TestCase $ do
      let ast = parseOk "let y = 1 in 2"
      assertBool "reports unused y" (any mentionsUnused (analyze ast))

  , TestLabel "type mismatch" $ TestCase $ do
      let ast = parseOk "if true then 1 else false"
      assertBool "reports branch type mismatch" (any mentionsBranchMismatch (analyze ast))

  , TestLabel "dead branch" $ TestCase $ do
      let ast = parseOk "if false then 1 else 2"
      assertBool "reports unreachable branch" (any mentionsUnreachable (analyze ast))
  ]

mentionsUndefined :: Diagnostic -> Bool
mentionsUndefined (Diagnostic _ _ msg) = "Undefined variable" `isPrefixOf` msg

mentionsUnused :: Diagnostic -> Bool
mentionsUnused (Diagnostic _ _ msg) = "Bound variable" `isPrefixOf` msg

mentionsBranchMismatch :: Diagnostic -> Bool
mentionsBranchMismatch (Diagnostic _ _ msg) = "Both branches" `isPrefixOf` msg

mentionsUnreachable :: Diagnostic -> Bool
mentionsUnreachable (Diagnostic _ _ msg) = "Unreachable" `isPrefixOf` msg

isPrefixOf :: String -> String -> Bool
isPrefixOf prefix s = take (length prefix) s == prefix
