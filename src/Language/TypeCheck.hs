module Language.TypeCheck
  ( typeDiagnostics
  , inferType
  ) where

import qualified Data.Map.Strict as Map
import Language.AST
import Text.Megaparsec.Pos (SourcePos)

type TypeEnv = Map.Map Name Type

typeDiagnostics :: Expr -> [Diagnostic]
typeDiagnostics expr = snd (check Map.empty expr)

inferType :: Expr -> Either [Diagnostic] Type
inferType expr =
  case check Map.empty expr of
    (Just ty, []) -> Right ty
    (_, diagnostics) -> Left diagnostics

check :: TypeEnv -> Expr -> (Maybe Type, [Diagnostic])
check env expr = case expr of
  EInt _ _ -> (Just TInt, [])
  EBool _ _ -> (Just TBool, [])
  EVar _ x -> (Map.lookup x env, [])

  EAdd p a b -> checkBinaryInt p "+" env a b TInt
  ESub p a b -> checkBinaryInt p "-" env a b TInt
  ELt p a b -> checkBinaryInt p "<" env a b TBool

  EEq p a b ->
    let (ta, da) = check env a
        (tb, db) = check env b
        extra = case (ta, tb) of
          (Just x, Just y)
            | x == y && not (isFunction x) -> []
            | x == y -> [Diagnostic Error p "Cannot compare function values with =="]
            | otherwise -> [Diagnostic Error p ("== compares values of the same type, but got " ++ prettyType x ++ " and " ++ prettyType y)]
          _ -> []
    in (Just TBool, da ++ db ++ extra)

  EIf p c t f ->
    let (tc, dc) = check env c
        (tt, dt) = check env t
        (tf, df) = check env f
        condError = expect p TBool tc "The condition of if must be Bool"
        branchError = case (tt, tf) of
          (Just a, Just b)
            | a == b -> []
            | otherwise -> [Diagnostic Error p ("Both branches of if must have the same type, but got " ++ prettyType a ++ " and " ++ prettyType b)]
          _ -> []
        resultType = case (tt, tf) of
          (Just a, Just b) | a == b -> Just a
          _ -> Nothing
    in (resultType, dc ++ dt ++ df ++ condError ++ branchError)

  ELet _ x value body ->
    let (tv, dv) = check env value
        env' = maybe env (\ty -> Map.insert x ty env) tv
        (tb, db) = check env' body
    in (tb, dv ++ db)

  ELam _ x argTy body ->
    let (bodyTy, diagnostics) = check (Map.insert x argTy env) body
    in (TFun argTy <$> bodyTy, diagnostics)

  EApp p f a ->
    let (tf, df) = check env f
        (ta, da) = check env a
        appErrors = case (tf, ta) of
          (Just (TFun expected actual), Just given)
            | expected == given -> []
            | otherwise -> [Diagnostic Error p ("Function expected argument type " ++ prettyType expected ++ ", but got " ++ prettyType given)]
          (Just nonFunction, _) -> [Diagnostic Error p ("Tried to call a non-function value of type " ++ prettyType nonFunction)]
          _ -> []
        resultType = case tf of
          Just (TFun _ actual) -> Just actual
          _ -> Nothing
    in (resultType, df ++ da ++ appErrors)

checkBinaryInt :: SourcePos -> String -> TypeEnv -> Expr -> Expr -> Type -> (Maybe Type, [Diagnostic])
checkBinaryInt p op env a b result =
  let (ta, da) = check env a
      (tb, db) = check env b
      errors = expect p TInt ta (op ++ " left operand must be Int")
            ++ expect p TInt tb (op ++ " right operand must be Int")
  in (Just result, da ++ db ++ errors)

expect :: SourcePos -> Type -> Maybe Type -> String -> [Diagnostic]
expect p expected actual label = case actual of
  Just ty | ty /= expected -> [Diagnostic Error p (label ++ "; got " ++ prettyType ty)]
  _ -> []

isFunction :: Type -> Bool
isFunction (TFun _ _) = True
isFunction _ = False
