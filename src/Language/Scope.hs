module Language.Scope
  ( scopeDiagnostics
  , freeVars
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
      [Diagnostic Warning p ("Bound variable " ++ show x ++ " is never used") | x `Set.notMember` freeVars body]

freeVars :: Expr -> Set.Set Name
freeVars expr = case expr of
  EInt _ _ -> Set.empty
  EBool _ _ -> Set.empty
  EVar _ x -> Set.singleton x
  EAdd _ a b -> freeVars a `Set.union` freeVars b
  ESub _ a b -> freeVars a `Set.union` freeVars b
  ELt _ a b -> freeVars a `Set.union` freeVars b
  EEq _ a b -> freeVars a `Set.union` freeVars b
  EIf _ c t f -> freeVars c `Set.union` freeVars t `Set.union` freeVars f
  ELet _ x value body -> freeVars value `Set.union` Set.delete x (freeVars body)
  ELam _ x _ body -> Set.delete x (freeVars body)
  EApp _ f a -> freeVars f `Set.union` freeVars a
