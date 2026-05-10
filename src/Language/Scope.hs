module Language.Scope
  ( scopeDiagnostics
  , usedVars
  ) where

import qualified Data.Set as Set
import Language.AST

type Env = Set.Set Name

scopeDiagnostics :: Expr -> [Diagnostic]
scopeDiagnostics = go Set.empty
  where
    go :: Env -> Expr -> [Diagnostic]
    go env expr = case expr of
      EInt _ _ -> []
      EBool _ _ -> []
      EVar p x ->
        [Diagnostic Error p ("Undefined variable " ++ show x) | x `Set.notMember` env]
      EAdd _ a b -> go env a ++ go env b
      ESub _ a b -> go env a ++ go env b
      ELt _ a b -> go env a ++ go env b
      EEq _ a b -> go env a ++ go env b
      EIf _ c t f -> go env c ++ go env t ++ go env f
      ELet p x value body ->
        go env value
          ++ unused p x body
          ++ go (Set.insert x env) body
      ELam p x _ body ->
        unused p x body
          ++ go (Set.insert x env) body
      EApp _ f a -> go env f ++ go env a

    unused p x body =
      [Diagnostic Warning p ("Bound variable " ++ show x ++ " is never used") | x `Set.notMember` usedVars body]

usedVars :: Expr -> Set.Set Name
usedVars expr = case expr of
  EInt _ _ -> Set.empty
  EBool _ _ -> Set.empty
  EVar _ x -> Set.singleton x
  EAdd _ a b -> usedVars a `Set.union` usedVars b
  ESub _ a b -> usedVars a `Set.union` usedVars b
  ELt _ a b -> usedVars a `Set.union` usedVars b
  EEq _ a b -> usedVars a `Set.union` usedVars b
  EIf _ c t f -> usedVars c `Set.union` usedVars t `Set.union` usedVars f
  ELet _ x value body -> usedVars value `Set.union` Set.delete x (usedVars body)
  ELam _ x _ body -> Set.delete x (usedVars body)
  EApp _ f a -> usedVars f `Set.union` usedVars a
