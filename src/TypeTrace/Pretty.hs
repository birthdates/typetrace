module TypeTrace.Pretty
  ( prettyType
  , prettyTypeNorm
  , prettyScheme
  , prettyExpr
  , prettyOp
  , prettyRule
  , prettyError
  , freeVarsType
  ) where

import Data.List (intercalate, nub)
import TypeTrace.AST

-- | Collect free type variables in left-to-right appearance order.
freeVarsType :: Type -> [TVar]
freeVarsType (TVar v)     = [v]
freeVarsType (TCon _)     = []
freeVarsType (TArr a b)   = nub (freeVarsType a ++ freeVarsType b)
freeVarsType (TTuple ts)  = nub (concatMap freeVarsType ts)
freeVarsType (TList t)    = freeVarsType t

-- | Generate clean alpha-renamed variable names: a, b, ..., z, t0, t1, ...
niceNames :: [String]
niceNames = map (:[]) ['a'..'z'] ++ map (\n -> "t" ++ show n) [(0::Int)..]

-- | Pretty-print a type with canonical variable names (a, b, c, ...).
prettyTypeNorm :: Type -> String
prettyTypeNorm t =
  let fvs = freeVarsType t
      renaming = zip fvs niceNames
      applyR (TVar v)    = case lookup v renaming of
                             Just n  -> TVar n
                             Nothing -> TVar v
      applyR (TCon c)    = TCon c
      applyR (TArr a b)  = TArr (applyR a) (applyR b)
      applyR (TTuple ts) = TTuple (map applyR ts)
      applyR (TList x)   = TList (applyR x)
  in prettyType (applyR t)

-- | Pretty-print a monomorphic type without renaming.
prettyType :: Type -> String
prettyType (TVar v) = v
prettyType (TCon c) = c
prettyType (TArr a b) =
  let lhs = case a of
              TArr _ _ -> "(" ++ prettyType a ++ ")"
              _        -> prettyType a
  in lhs ++ " -> " ++ prettyType b
prettyType (TTuple ts) = "(" ++ intercalate ", " (map prettyType ts) ++ ")"
prettyType (TList t)   = "[" ++ prettyType t ++ "]"

-- | Pretty-print a polymorphic type scheme.
prettyScheme :: Scheme -> String
prettyScheme (Forall [] t) = prettyType t
prettyScheme (Forall vs t) = "forall " ++ unwords vs ++ ". " ++ prettyType t

-- | Pretty-print a binary operator.
prettyOp :: BinOp -> String
prettyOp OpAdd    = "+"
prettyOp OpSub    = "-"
prettyOp OpMul    = "*"
prettyOp OpDiv    = "/"
prettyOp OpEq     = "=="
prettyOp OpNeq    = "/="
prettyOp OpLt     = "<"
prettyOp OpLe     = "<="
prettyOp OpGt     = ">"
prettyOp OpGe     = ">="
prettyOp OpAnd    = "&&"
prettyOp OpOr     = "||"
prettyOp OpCons   = ":"
prettyOp OpConcat = "++"

-- | Pretty-print an expression for trace display.
prettyExpr :: Expr -> String
prettyExpr (EVar x)          = x
prettyExpr (ELit (LInt n))   = show n
prettyExpr (ELit (LBool b))  = if b then "True" else "False"
prettyExpr (ELit (LString s))= show s
prettyExpr (ELit LUnit)      = "()"
prettyExpr (EBinOp op a b)   = "(" ++ prettyExpr a ++ " " ++ prettyOp op ++ " " ++ prettyExpr b ++ ")"
prettyExpr (EApp f x)        =
  let fx = case f of
             ELam _ _ -> "(" ++ prettyExpr f ++ ")"
             _        -> prettyExpr f
      ax = case x of
             EVar _   -> prettyExpr x
             ELit _   -> prettyExpr x
             ETuple _ -> prettyExpr x
             EList _  -> prettyExpr x
             _        -> "(" ++ prettyExpr x ++ ")"
  in fx ++ " " ++ ax
prettyExpr (ELam x e)        = "\\" ++ x ++ " -> " ++ prettyExpr e
prettyExpr (ELet x v b)      = "let " ++ x ++ " = " ++ prettyExpr v ++ " in " ++ prettyExpr b
prettyExpr (ELetRec x v b)   = "let rec " ++ x ++ " = " ++ prettyExpr v ++ " in " ++ prettyExpr b
prettyExpr (EIf c t e)       = "if " ++ prettyExpr c ++ " then " ++ prettyExpr t ++ " else " ++ prettyExpr e
prettyExpr (ETuple es)       = "(" ++ intercalate ", " (map prettyExpr es) ++ ")"
prettyExpr (EList es)        = "[" ++ intercalate ", " (map prettyExpr es) ++ "]"
prettyExpr (EAnn e t)        = "(" ++ prettyExpr e ++ " : " ++ prettyType t ++ ")"

-- | Short rule tag for UI badges and CLI output.
prettyRule :: TraceRule -> String
prettyRule RVar          = "T-Var"
prettyRule RLit          = "T-Lit"
prettyRule RBinOp        = "T-Op"
prettyRule RApp          = "T-App"
prettyRule RLam          = "T-Lam"
prettyRule RLet          = "T-Let"
prettyRule RLetRec       = "T-LetRec"
prettyRule RIf           = "T-If"
prettyRule RTuple        = "T-Tuple"
prettyRule RList         = "T-List"
prettyRule RAnn          = "T-Ann"
prettyRule RUnify        = "UNIFY"
prettyRule RInstantiate  = "INST"
prettyRule RGeneralize   = "GEN"
prettyRule ROccursFail   = "ERR-Occurs"
prettyRule RMismatchFail = "ERR-Mismatch"
prettyRule RUnboundVar   = "ERR-Unbound"

-- | Human-readable error message.
prettyError :: InferError -> String
prettyError (UnboundVariable x) =
  "Unbound variable: `" ++ x ++ "`"
prettyError (UnificationMismatch t1 t2 ctx) =
  "Cannot unify `" ++ prettyType t1 ++ "` with `" ++ prettyType t2 ++ "`"
  ++ (if null ctx then "" else " (" ++ ctx ++ ")")
prettyError (OccursCheckFailure v t) =
  "Occurs check failed: cannot construct infinite type `" ++ v ++ " ~ " ++ prettyType t ++ "`"
prettyError (ParseError msg) =
  "Parse error: " ++ msg
