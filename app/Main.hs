{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.Text.IO as TIO
import Language.Analyzer
import Language.AST
import Language.Parser
import System.Environment (getArgs)
import System.Exit (exitFailure)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path] -> runFile path
    _ -> do
      putStrLn "Usage: static-analyzer <file.expr>"
      putStrLn "Example: cabal run static-analyzer -- examples/bad.expr"
      exitFailure

runFile :: FilePath -> IO ()
runFile path = do
  input <- TIO.readFile path
  case parseExprFile path input of
    Left parseError -> do
      putStrLn "Parse error:"
      putStrLn parseError
      exitFailure
    Right ast -> do
      let diagnostics = analyze ast
      if null diagnostics
        then putStrLn "No static-analysis issues found."
        else mapM_ (putStrLn . prettyDiagnostic) diagnostics
