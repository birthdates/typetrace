module TypeTrace.Infer
  ( inferSource
  , inferExpr
  , defaultEnv
  , applySubstType
  , composeSubst
  ) where

import Data.List (nub, (\\))
import TypeTrace.AST
import TypeTrace.Parser (parseExpr)
import TypeTrace.Pretty

-- | Built-in polymorphic prelude environment.
defaultEnv :: TypeEnv
defaultEnv =
  [ ("head",    Forall ["a"] (TArr (TList (TVar "a")) (TVar "a")))
  , ("tail",    Forall ["a"] (TArr (TList (TVar "a")) (TList (TVar "a"))))
  , ("null",    Forall ["a"] (TArr (TList (TVar "a")) (TCon "Bool")))
  , ("length",  Forall ["a"] (TArr (TList (TVar "a")) (TCon "Int")))
  , ("map",     Forall ["a", "b"] (TArr (TArr (TVar "a") (TVar "b"))
                                    (TArr (TList (TVar "a")) (TList (TVar "b")))))
  , ("filter",  Forall ["a"] (TArr (TArr (TVar "a") (TCon "Bool"))
                              (TArr (TList (TVar "a")) (TList (TVar "a")))))
  , ("foldl",   Forall ["a", "b"] (TArr (TArr (TVar "b") (TArr (TVar "a") (TVar "b")))
                                   (TArr (TVar "b") (TArr (TList (TVar "a")) (TVar "b")))))
  , ("fst",     Forall ["a", "b"] (TArr (TTuple [TVar "a", TVar "b"]) (TVar "a")))
  , ("snd",     Forall ["a", "b"] (TArr (TTuple [TVar "a", TVar "b"]) (TVar "b")))
  , ("not",     Forall [] (TArr (TCon "Bool") (TCon "Bool")))
  , ("id",      Forall ["a"] (TArr (TVar "a") (TVar "a")))
  , ("const",   Forall ["a", "b"] (TArr (TVar "a") (TArr (TVar "b") (TVar "a"))))
  , ("compose", Forall ["a", "b", "c"] (TArr (TArr (TVar "b") (TVar "c"))
                                        (TArr (TArr (TVar "a") (TVar "b"))
                                         (TArr (TVar "a") (TVar "c")))))
  , ("flip",    Forall ["a", "b", "c"] (TArr (TArr (TVar "a") (TArr (TVar "b") (TVar "c")))
                                        (TArr (TVar "b") (TArr (TVar "a") (TVar "c")))))
  , ("show",    Forall ["a"] (TArr (TVar "a") (TCon "String")))
  ]

-- | Substitution operations.
applySubstType :: Subst -> Type -> Type
applySubstType s (TVar v)    = case lookup v s of
                                 Just t  -> t
                                 Nothing -> TVar v
applySubstType _ (TCon c)    = TCon c
applySubstType s (TArr a b)  = TArr (applySubstType s a) (applySubstType s b)
applySubstType s (TTuple ts) = TTuple (map (applySubstType s) ts)
applySubstType s (TList t)   = TList (applySubstType s t)

applySubstScheme :: Subst -> Scheme -> Scheme
applySubstScheme s (Forall vs t) =
  let s' = filter (\(v, _) -> v `notElem` vs) s
  in Forall vs (applySubstType s' t)

applySubstEnv :: Subst -> TypeEnv -> TypeEnv
applySubstEnv s = map (\(x, sc) -> (x, applySubstScheme s sc))

freeVarsScheme :: Scheme -> [TVar]
freeVarsScheme (Forall vs t) = freeVarsType t \\ vs

freeVarsEnv :: TypeEnv -> [TVar]
freeVarsEnv env = nub (concatMap (freeVarsScheme . snd) env)

composeSubst :: Subst -> Subst -> Subst
composeSubst s1 s2 = map (\(v, t) -> (v, applySubstType s1 t)) s2 ++ s1

-- | Inference monad carrying fresh variable counter, depth, and accumulated trace.
data InferState = InferState
  { isFresh :: Int
  , isDepth :: Int
  , isTrace :: [TraceStep]
  , isNextIdx :: Int
  }

newtype Infer a = Infer { runInfer :: InferState -> (Either InferError a, InferState) }

instance Functor Infer where
  fmap f (Infer g) = Infer $ \st -> case g st of
    (Left e, st')  -> (Left e, st')
    (Right a, st') -> (Right (f a), st')

instance Applicative Infer where
  pure a = Infer $ \st -> (Right a, st)
  Infer gf <*> Infer ga = Infer $ \st -> case gf st of
    (Left e, st1)  -> (Left e, st1)
    (Right f, st1) -> case ga st1 of
      (Left e, st2)  -> (Left e, st2)
      (Right a, st2) -> (Right (f a), st2)

instance Monad Infer where
  Infer ga >>= f = Infer $ \st -> case ga st of
    (Left e, st1)  -> (Left e, st1)
    (Right a, st1) -> runInfer (f a) st1

throwErr :: InferError -> Infer a
throwErr e = Infer $ \st -> (Left e, st)

freshTVar :: String -> Infer Type
freshTVar prefix = Infer $ \st ->
  let n = isFresh st
      v = prefix ++ show n
  in (Right (TVar v), st { isFresh = n + 1 })

withDepth :: Infer a -> Infer a
withDepth action = Infer $ \st ->
  let (res, st') = runInfer action (st { isDepth = isDepth st + 1 })
  in (res, st' { isDepth = isDepth st })

formatEnv :: TypeEnv -> [(Name, String)]
formatEnv env = [(x, prettyScheme sc) | (x, sc) <- take 12 env]

formatSubst :: Subst -> [(TVar, String)]
formatSubst s = [(v, prettyType t) | (v, t) <- s]

emitStep :: TraceRule -> String -> TypeEnv -> String -> Maybe Type -> Maybe (Type, Type) -> Subst -> Bool -> Infer ()
emitStep rule exprStr env msg mTy mEq s isErr = Infer $ \st ->
  let step = TraceStep
        { tsIndex    = isNextIdx st
        , tsDepth    = isDepth st
        , tsRule     = rule
        , tsExpr     = exprStr
        , tsEnv      = formatEnv env
        , tsMessage  = msg
        , tsType     = fmap prettyType mTy
        , tsEquation = fmap (\(a, b) -> (prettyType a, prettyType b)) mEq
        , tsSubst    = formatSubst s
        , tsIsError  = isErr
        }
  in (Right (), st { isTrace = step : isTrace st, isNextIdx = isNextIdx st + 1 })

-- | Generalize a monomorphic type relative to the current environment.
generalize :: TypeEnv -> Type -> Scheme
generalize env t =
  let vs = freeVarsType t \\ freeVarsEnv env
  in Forall vs t

-- | Instantiate a polymorphic scheme with fresh type variables.
instantiate :: TypeEnv -> String -> Scheme -> Infer Type
instantiate env name (Forall [] t) = do
  emitStep RInstantiate name env ("Monomorphic binding `" ++ name ++ "`") (Just t) Nothing emptySubst False
  pure t
instantiate env name sc@(Forall vs t) = do
  freshs <- mapM (const (freshTVar "t")) vs
  let s = zip vs freshs
      t' = applySubstType s t
  emitStep RInstantiate name env
    ("Instantiate `" ++ prettyScheme sc ++ "` -> `" ++ prettyType t' ++ "`")
    (Just t') Nothing s False
  pure t'

-- | Robinson unification with occurs check and trace recording.
unify :: TypeEnv -> String -> Type -> Type -> Infer Subst
unify env ctx t1 t2
  | t1 == t2 = do
      emitStep RUnify ctx env ("Trivial unification: " ++ prettyType t1 ++ " ~ " ++ prettyType t2)
        (Just t1) (Just (t1, t2)) emptySubst False
      pure emptySubst
unify env ctx (TVar v) t = bindVar env ctx v t
unify env ctx t (TVar v) = bindVar env ctx v t
unify env ctx (TArr a1 b1) (TArr a2 b2) = do
  emitStep RUnify ctx env
    ("Decompose function types: " ++ prettyType (TArr a1 b1) ++ " ~ " ++ prettyType (TArr a2 b2))
    Nothing (Just (TArr a1 b1, TArr a2 b2)) emptySubst False
  s1 <- withDepth $ unify env (ctx ++ " (arg)") a1 a2
  s2 <- withDepth $ unify env (ctx ++ " (ret)") (applySubstType s1 b1) (applySubstType s1 b2)
  pure (composeSubst s2 s1)
unify env ctx (TList a) (TList b) = do
  emitStep RUnify ctx env
    ("Unify list elements: " ++ prettyType (TList a) ++ " ~ " ++ prettyType (TList b))
    Nothing (Just (TList a, TList b)) emptySubst False
  withDepth $ unify env (ctx ++ " (elem)") a b
unify env ctx (TTuple ts1) (TTuple ts2)
  | length ts1 == length ts2 = do
      emitStep RUnify ctx env
        ("Decompose " ++ show (length ts1) ++ "-tuples")
        Nothing (Just (TTuple ts1, TTuple ts2)) emptySubst False
      unifyList env ctx emptySubst (zip ts1 ts2)
  where
    unifyList _ _ s [] = pure s
    unifyList e c s ((a, b):rest) = do
      s1 <- withDepth $ unify e c (applySubstType s a) (applySubstType s b)
      unifyList e c (composeSubst s1 s) rest
unify env ctx t1 t2 = do
  emitStep RMismatchFail ctx env
    ("Type mismatch: cannot unify `" ++ prettyType t1 ++ "` with `" ++ prettyType t2 ++ "`")
    Nothing (Just (t1, t2)) emptySubst True
  throwErr (UnificationMismatch t1 t2 ctx)

bindVar :: TypeEnv -> String -> TVar -> Type -> Infer Subst
bindVar env ctx v t
  | t == TVar v = pure emptySubst
  | v `elem` freeVarsType t = do
      emitStep ROccursFail ctx env
        ("Occurs check failed: `" ++ v ++ "` occurs in `" ++ prettyType t ++ "`")
        Nothing (Just (TVar v, t)) emptySubst True
      throwErr (OccursCheckFailure v t)
  | otherwise = do
      let s = singletonSubst v t
      emitStep RUnify ctx env
        ("Bind `" ++ v ++ " := " ++ prettyType t ++ "`")
        (Just t) (Just (TVar v, t)) s False
      pure s

-- | Algorithm W type inference with full execution trace.
algoW :: TypeEnv -> Expr -> Infer (Subst, Type)
algoW env (ELit lit) = do
  let t = case lit of
            LInt _    -> TCon "Int"
            LBool _   -> TCon "Bool"
            LString _ -> TCon "String"
            LUnit     -> TCon "Unit"
  emitStep RLit (prettyExpr (ELit lit)) env
    ("Literal has type `" ++ prettyType t ++ "`")
    (Just t) Nothing emptySubst False
  pure (emptySubst, t)

algoW env (EVar x) =
  case lookupEnv x env of
    Nothing -> do
      emitStep RUnboundVar x env ("Unbound variable `" ++ x ++ "`") Nothing Nothing emptySubst True
      throwErr (UnboundVariable x)
    Just sc -> do
      t <- instantiate env x sc
      emitStep RVar x env
        ("Variable `" ++ x ++ "` : `" ++ prettyType t ++ "`")
        (Just t) Nothing emptySubst False
      pure (emptySubst, t)

algoW env expr@(ELam x body) = do
  tv <- freshTVar "a"
  let env' = extendEnv x (Forall [] tv) env
  emitStep RLam (prettyExpr expr) env'
    ("Assume parameter `" ++ x ++ " : " ++ prettyType tv ++ "`")
    (Just tv) Nothing emptySubst False
  (s1, tBody) <- withDepth $ algoW env' body
  let tParam = applySubstType s1 tv
      tFun   = TArr tParam tBody
  emitStep RLam (prettyExpr expr) env
    ("Inferred lambda type `" ++ prettyType tFun ++ "`")
    (Just tFun) Nothing s1 False
  pure (s1, tFun)

algoW env expr@(EApp e1 e2) = do
  tv <- freshTVar "r"
  emitStep RApp (prettyExpr expr) env
    ("Infer function and argument; fresh result `" ++ prettyType tv ++ "`")
    (Just tv) Nothing emptySubst False
  (s1, t1) <- withDepth $ algoW env e1
  (s2, t2) <- withDepth $ algoW (applySubstEnv s1 env) e2
  let lhs = applySubstType s2 t1
      rhs = TArr t2 tv
  s3 <- withDepth $ unify (applySubstEnv (composeSubst s2 s1) env) (prettyExpr expr) lhs rhs
  let sFinal = composeSubst s3 (composeSubst s2 s1)
      tRes   = applySubstType s3 tv
  emitStep RApp (prettyExpr expr) env
    ("Application yields `" ++ prettyType tRes ++ "`")
    (Just tRes) (Just (lhs, rhs)) sFinal False
  pure (sFinal, tRes)

algoW env expr@(ELet x e1 e2) = do
  emitStep RLet (prettyExpr expr) env
    ("Infer binding `" ++ x ++ "` before generalizing")
    Nothing Nothing emptySubst False
  (s1, t1) <- withDepth $ algoW env e1
  let env1 = applySubstEnv s1 env
      sc   = generalize env1 t1
      env2 = extendEnv x sc env1
  emitStep RGeneralize (x ++ " = " ++ prettyExpr e1) env2
    ("Generalize `" ++ x ++ "` to `" ++ prettyScheme sc ++ "`")
    (Just t1) Nothing s1 False
  (s2, t2) <- withDepth $ algoW env2 e2
  let sFinal = composeSubst s2 s1
  emitStep RLet (prettyExpr expr) env
    ("Let-expression yields `" ++ prettyType t2 ++ "`")
    (Just t2) Nothing sFinal False
  pure (sFinal, t2)

algoW env expr@(ELetRec x e1 e2) = do
  tv <- freshTVar "rec"
  let envRec = extendEnv x (Forall [] tv) env
  emitStep RLetRec (prettyExpr expr) envRec
    ("Bind recursive `" ++ x ++ " : " ++ prettyType tv ++ "` monomorphically")
    (Just tv) Nothing emptySubst False
  (s1, t1) <- withDepth $ algoW envRec e1
  s2 <- withDepth $ unify (applySubstEnv s1 env) (x ++ " (rec)") (applySubstType s1 tv) t1
  let s12  = composeSubst s2 s1
      env1 = applySubstEnv s12 env
      tRec = applySubstType s2 t1
      sc   = generalize env1 tRec
      env2 = extendEnv x sc env1
  emitStep RGeneralize (x ++ " (rec)") env2
    ("Generalize recursive `" ++ x ++ "` to `" ++ prettyScheme sc ++ "`")
    (Just tRec) Nothing s12 False
  (s3, t2) <- withDepth $ algoW env2 e2
  let sFinal = composeSubst s3 s12
  emitStep RLetRec (prettyExpr expr) env
    ("Recursive let yields `" ++ prettyType t2 ++ "`")
    (Just t2) Nothing sFinal False
  pure (sFinal, t2)

algoW env expr@(EIf c t e) = do
  emitStep RIf (prettyExpr expr) env "Infer condition, then-branch, and else-branch" Nothing Nothing emptySubst False
  (s1, tc) <- withDepth $ algoW env c
  sc <- withDepth $ unify env "if condition" tc (TCon "Bool")
  let s01 = composeSubst sc s1
  (s2, tt) <- withDepth $ algoW (applySubstEnv s01 env) t
  let s02 = composeSubst s2 s01
  (s3, te) <- withDepth $ algoW (applySubstEnv s02 env) e
  let s03 = composeSubst s3 s02
  sb <- withDepth $ unify env "if branches" (applySubstType s3 tt) te
  let sFinal = composeSubst sb s03
      tRes   = applySubstType sb te
  emitStep RIf (prettyExpr expr) env
    ("Branches unified to `" ++ prettyType tRes ++ "`")
    (Just tRes) Nothing sFinal False
  pure (sFinal, tRes)

algoW env expr@(EBinOp op e1 e2) = do
  (s1, t1) <- withDepth $ algoW env e1
  (s2, t2) <- withDepth $ algoW (applySubstEnv s1 env) e2
  let s12 = composeSubst s2 s1
      t1' = applySubstType s2 t1
  (sOp, tRes) <- case op of
    o | o `elem` [OpAdd, OpSub, OpMul, OpDiv] -> do
          sa <- unify env (prettyOp o ++ " lhs") t1' (TCon "Int")
          sb <- unify env (prettyOp o ++ " rhs") (applySubstType sa t2) (TCon "Int")
          pure (composeSubst sb sa, TCon "Int")
    o | o `elem` [OpEq, OpNeq, OpLt, OpLe, OpGt, OpGe] -> do
          sa <- unify env (prettyOp o) t1' t2
          pure (sa, TCon "Bool")
    o | o `elem` [OpAnd, OpOr] -> do
          sa <- unify env (prettyOp o ++ " lhs") t1' (TCon "Bool")
          sb <- unify env (prettyOp o ++ " rhs") (applySubstType sa t2) (TCon "Bool")
          pure (composeSubst sb sa, TCon "Bool")
    OpCons -> do
          sa <- unify env "cons (:)" (TList t1') t2
          let res = applySubstType sa t2
          pure (sa, res)
    OpConcat -> do
          tv <- freshTVar "elem"
          sa <- unify env "++ lhs" t1' (TList tv)
          sb <- unify env "++ rhs" (applySubstType sa t2) (applySubstType sa (TList tv))
          let sAB = composeSubst sb sa
          pure (sAB, applySubstType sAB (TList tv))
  let sFinal = composeSubst sOp s12
  emitStep RBinOp (prettyExpr expr) env
    ("Operator `" ++ prettyOp op ++ "` yields `" ++ prettyType tRes ++ "`")
    (Just tRes) Nothing sFinal False
  pure (sFinal, tRes)

algoW env expr@(ETuple es) = do
  (sFinal, ts) <- inferSeq env es emptySubst []
  let tRes = TTuple (reverse ts)
  emitStep RTuple (prettyExpr expr) env
    ("Tuple has type `" ++ prettyType tRes ++ "`")
    (Just tRes) Nothing sFinal False
  pure (sFinal, tRes)
  where
    inferSeq _ [] s acc = pure (s, acc)
    inferSeq e (x:xs) s acc = do
      (s1, t) <- withDepth $ algoW (applySubstEnv s e) x
      inferSeq e xs (composeSubst s1 s) (t : acc)

algoW env expr@(EList []) = do
  tv <- freshTVar "elem"
  let tRes = TList tv
  emitStep RList (prettyExpr expr) env
    ("Empty list has polymorphic type `" ++ prettyType tRes ++ "`")
    (Just tRes) Nothing emptySubst False
  pure (emptySubst, tRes)

algoW env expr@(EList (x:xs)) = do
  (s1, tHead) <- withDepth $ algoW env x
  (sFinal, tElem) <- unifyElems env s1 tHead xs
  let tRes = TList tElem
  emitStep RList (prettyExpr expr) env
    ("List has type `" ++ prettyType tRes ++ "`")
    (Just tRes) Nothing sFinal False
  pure (sFinal, tRes)
  where
    unifyElems _ s t [] = pure (s, t)
    unifyElems e s t (y:ys) = do
      (s2, ty) <- withDepth $ algoW (applySubstEnv s e) y
      s3 <- withDepth $ unify e "list element" (applySubstType s2 t) ty
      let sNext = composeSubst s3 (composeSubst s2 s)
      unifyElems e sNext (applySubstType s3 ty) ys

algoW env expr@(EAnn e annT) = do
  (s1, t1) <- withDepth $ algoW env e
  s2 <- withDepth $ unify env "type annotation" t1 annT
  let sFinal = composeSubst s2 s1
      tRes   = applySubstType s2 annT
  emitStep RAnn (prettyExpr expr) env
    ("Annotation verified: `" ++ prettyType tRes ++ "`")
    (Just tRes) (Just (t1, annT)) sFinal False
  pure (sFinal, tRes)

-- | Infer a parsed expression against the given environment.
inferExpr :: TypeEnv -> Expr -> InferResult
inferExpr env expr =
  let initState = InferState { isFresh = 0, isDepth = 0, isTrace = [], isNextIdx = 0 }
      (res, st) = runInfer (algoW env expr) initState
      steps = reverse (isTrace st)
  in case res of
       Left err -> InferResult
         { irSource     = prettyExpr expr
         , irOk         = False
         , irType       = Nothing
         , irRawType    = Nothing
         , irError      = Just (prettyError err)
         , irSteps      = steps
         , irFinalSubst = []
         , irFreshCount = isFresh st
         }
       Right (s, t) -> InferResult
         { irSource     = prettyExpr expr
         , irOk         = True
         , irType       = Just (prettyTypeNorm t)
         , irRawType    = Just (prettyType t)
         , irError      = Nothing
         , irSteps      = steps
         , irFinalSubst = formatSubst s
         , irFreshCount = isFresh st
         }

-- | Parse and infer a source expression string.
inferSource :: String -> InferResult
inferSource src = case parseExpr src of
  Left err -> InferResult
    { irSource     = src
    , irOk         = False
    , irType       = Nothing
    , irRawType    = Nothing
    , irError      = Just ("Parse error: " ++ err)
    , irSteps      = []
    , irFinalSubst = []
    , irFreshCount = 0
    }
  Right expr -> inferExpr defaultEnv expr
