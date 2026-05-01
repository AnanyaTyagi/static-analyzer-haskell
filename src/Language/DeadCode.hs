module Language.DeadCode
  ( deadCodeDiagnostics
  ) where

import Language.AST
import Text.Megaparsec.Pos (SourcePos)

deadCodeDiagnostics :: Expr -> [Diagnostic]
deadCodeDiagnostics expr = case expr of
  EInt _ _ -> []
  EBool _ _ -> []
  EVar _ _ -> []
  EAdd _ a b -> deadCodeDiagnostics a ++ deadCodeDiagnostics b
  ESub _ a b -> deadCodeDiagnostics a ++ deadCodeDiagnostics b
  ELt _ a b -> deadCodeDiagnostics a ++ deadCodeDiagnostics b
  EEq _ a b -> deadCodeDiagnostics a ++ deadCodeDiagnostics b
  ELet _ _ value body -> deadCodeDiagnostics value ++ deadCodeDiagnostics body
  ELam _ _ _ body -> deadCodeDiagnostics body
  EApp _ f a -> deadCodeDiagnostics f ++ deadCodeDiagnostics a
  EIf p cond yes no ->
    deadCodeDiagnostics cond
      ++ branchWarning p cond yes no
      ++ deadCodeDiagnostics yes
      ++ deadCodeDiagnostics no

branchWarning :: SourcePos -> Expr -> Expr -> Expr -> [Diagnostic]
branchWarning p cond yes no = case cond of
  EBool _ True -> [Diagnostic Warning (posOf no) "Unreachable else branch: if condition is always true"]
  EBool _ False -> [Diagnostic Warning (posOf yes) "Unreachable then branch: if condition is always false"]
  _ -> []
