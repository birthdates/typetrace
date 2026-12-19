module TypeTrace.AST
  ( Name
  , TVar
  , Lit(..)
  , BinOp(..)
  , Expr(..)
  , Type(..)
  , Scheme(..)
  , Subst
  , TypeEnv
  , TraceRule(..)
  , TraceStep(..)
  , InferError(..)
  , InferResult(..)
  , emptySubst
  , singletonSubst
  , lookupEnv
  , extendEnv
  , removeEnv
  ) where

-- | Identifier name.
type Name = String

-- | Type variable identifier.
type TVar = String

-- | Primitive literals.
data Lit
  = LInt Integer
  | LBool Bool
  | LString String
  | LUnit
  deriving (Eq, Show)

-- | Binary operators.
data BinOp
  = OpAdd | OpSub | OpMul | OpDiv
  | OpEq  | OpNeq | OpLt  | OpLe  | OpGt | OpGe
  | OpAnd | OpOr
  | OpCons
  | OpConcat
  deriving (Eq, Show)

-- | Surface expression AST.
data Expr
  = EVar Name
  | ELit Lit
  | EBinOp BinOp Expr Expr
  | EApp Expr Expr
  | ELam Name Expr
  | ELet Name Expr Expr
  | ELetRec Name Expr Expr
  | EIf Expr Expr Expr
  | ETuple [Expr]
  | EList [Expr]
  | EAnn Expr Type
  deriving (Eq, Show)

-- | Monomorphic types.
data Type
  = TVar TVar
  | TCon Name
  | TArr Type Type
  | TTuple [Type]
  | TList Type
  deriving (Eq, Show)

-- | Polymorphic type scheme: forall vars. type
data Scheme = Forall [TVar] Type
  deriving (Eq, Show)

-- | Substitution mapping type variables to types.
type Subst = [(TVar, Type)]

-- | Typing environment mapping term variables to type schemes.
type TypeEnv = [(Name, Scheme)]

-- | Inference rule labels emitted in execution traces.
data TraceRule
  = RVar
  | RLit
  | RBinOp
  | RApp
  | RLam
  | RLet
  | RLetRec
  | RIf
  | RTuple
  | RList
  | RAnn
  | RUnify
  | RInstantiate
  | RGeneralize
  | ROccursFail
  | RMismatchFail
  | RUnboundVar
  deriving (Eq, Show)

-- | Single step in the Algorithm W execution trace.
data TraceStep = TraceStep
  { tsIndex     :: Int
  , tsDepth     :: Int
  , tsRule      :: TraceRule
  , tsExpr      :: String
  , tsEnv       :: [(Name, String)]
  , tsMessage   :: String
  , tsType      :: Maybe String
  , tsEquation  :: Maybe (String, String)
  , tsSubst     :: [(TVar, String)]
  , tsIsError   :: Bool
  } deriving (Eq, Show)

-- | Structured inference error.
data InferError
  = UnboundVariable Name
  | UnificationMismatch Type Type String
  | OccursCheckFailure TVar Type
  | ParseError String
  deriving (Eq, Show)

-- | Complete result returned by the inference engine.
data InferResult = InferResult
  { irSource     :: String
  , irOk         :: Bool
  , irType       :: Maybe String
  , irRawType    :: Maybe String
  , irError      :: Maybe String
  , irSteps      :: [TraceStep]
  , irFinalSubst :: [(TVar, String)]
  , irFreshCount :: Int
  } deriving (Eq, Show)

emptySubst :: Subst
emptySubst = []

singletonSubst :: TVar -> Type -> Subst
singletonSubst v t = [(v, t)]

lookupEnv :: Name -> TypeEnv -> Maybe Scheme
lookupEnv = lookup

extendEnv :: Name -> Scheme -> TypeEnv -> TypeEnv
extendEnv x s env = (x, s) : filter ((/= x) . fst) env

removeEnv :: Name -> TypeEnv -> TypeEnv
removeEnv x = filter ((/= x) . fst)
