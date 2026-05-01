module Language.AST
  ( Name
  , Type(..)
  , Expr(..)
  , Severity(..)
  , Diagnostic(..)
  , posOf
  , prettyPos
  , prettyType
  , prettyDiagnostic
  ) where

import Text.Megaparsec.Pos (SourcePos, sourceColumn, sourceLine, sourceName, unPos)

type Name = String

data Type
  = TInt
  | TBool
  | TFun Type Type
  deriving (Eq, Ord)

instance Show Type where
  show = prettyType

prettyType :: Type -> String
prettyType TInt = "Int"
prettyType TBool = "Bool"
prettyType (TFun a b) = wrap a ++ " -> " ++ prettyType b
  where
    wrap t@(TFun _ _) = "(" ++ prettyType t ++ ")"
    wrap t = prettyType t

data Expr
  = EInt SourcePos Integer
  | EBool SourcePos Bool
  | EVar SourcePos Name
  | EAdd SourcePos Expr Expr
  | ESub SourcePos Expr Expr
  | ELt SourcePos Expr Expr
  | EEq SourcePos Expr Expr
  | EIf SourcePos Expr Expr Expr
  | ELet SourcePos Name Expr Expr
  | ELam SourcePos Name Type Expr
  | EApp SourcePos Expr Expr
  deriving (Eq, Show)

posOf :: Expr -> SourcePos
posOf (EInt p _) = p
posOf (EBool p _) = p
posOf (EVar p _) = p
posOf (EAdd p _ _) = p
posOf (ESub p _ _) = p
posOf (ELt p _ _) = p
posOf (EEq p _ _) = p
posOf (EIf p _ _ _) = p
posOf (ELet p _ _ _) = p
posOf (ELam p _ _ _) = p
posOf (EApp p _ _) = p

data Severity = Warning | Error
  deriving (Eq, Ord, Show)

data Diagnostic = Diagnostic
  { diagnosticSeverity :: Severity
  , diagnosticPos :: SourcePos
  , diagnosticMessage :: String
  } deriving (Eq, Show)

prettyPos :: SourcePos -> String
prettyPos p = sourceName p ++ ":" ++ show (unPos (sourceLine p)) ++ ":" ++ show (unPos (sourceColumn p))

prettyDiagnostic :: Diagnostic -> String
prettyDiagnostic (Diagnostic sev p msg) =
  show sev ++ " at " ++ prettyPos p ++ ": " ++ msg
