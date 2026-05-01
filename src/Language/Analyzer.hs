module Language.Analyzer
  ( analyze
  ) where

import Data.List (sortOn)
import Language.AST
import Language.DeadCode
import Language.Scope
import Language.TypeCheck

analyze :: Expr -> [Diagnostic]
analyze ast = sortOn key (scopeDiagnostics ast ++ typeDiagnostics ast ++ deadCodeDiagnostics ast)
  where
    key d = (diagnosticPos d, diagnosticSeverity d, diagnosticMessage d)
