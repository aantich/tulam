{-# LANGUAGE OverloadedStrings #-}

-- | Type checker for tulam: bidirectional type checking with row polymorphism.
-- It produces checked elaboration/Stage-R before artifact construction.
--
-- Uses Expr from Surface.hs directly as the type representation.
-- No separate Ty/Row types — types ARE expressions (unified architecture).
module TypeCheck
  ( -- * Type checker state and monad
    TCState(..), TCEnv(..), TCMode(..), TCError(..), Constraint(..), LevelConstraint(..)
  , initTCState, emptyTCEnv
    -- * Core operations
  , runTC, freshMeta
  , normalizeTypeExpr
    -- * Generic type-expr traversal (Phase 1)
  , mapTypeChildren, foldMapTypeChildren
    -- * Unification & Subtyping
  , unify, definitionallyEqual, applySubst, subtype
    -- * Bidirectional checking
  , infer, check
    -- * Polymorphism
  , instantiate, instantiateDeclarationScheme, closeEnvironmentSchemeBinders
  , generalize, substTyVar, freeTermNames
    -- * Internal helpers (for testing)
  , tcBind, tcPure, tcWarn, tcWarnOrFail, tcHardWarn, tcTry, tcLocal, tcWithContext, tcFail, tcModify, withCompilerEnv
  , checkTopLevel, buildTCEnvFromEnvironment, inferLambda, inferLamType
  , resolveConstraints, showTCError, showExprBrief, showTy, showRow
  , tyToName, freeMetas, replaceMeta, occursIn
  , rowExtract  -- T2.9: exported for tests
  , freshLevelName, solveLevelConstraints, normalizeLevel
    -- * Type-level normalization
  , normalizeTy, clmToExpr, isConcreteTy
  , lambdaToNormalizationCLM, typeTermToNormalizationCLM
  , bind
    -- * Zonking (Phase 4)
  , zonk
    -- * Rigid variable analysis (for existential escape checking)
  , freeRigidVars
    -- * GADT support
  , gadtRefine, gadtExprToTy, extractTypeName, applyGADTRefinements
    -- * Elaboration (TC produces typed AST)
  , inferElab, checkElab, inferAppElab, inferLambdaElab
  , inferLetBindsElabAndBody, inferActionStmtElab
  , zonkExpr, checkTopLevelElab
    -- * Pipeline integration
  , typeCheckPass
  , typeAnnotatePass
  , annotateLambdaTypes
  , decomposePi
    -- * Post-TC meta resolution (Phase 1.2)
  , resolveMetasInEnvironment
  , generalizeEnvironmentMetas
  , findResidualMetas  -- T1.3: exported for tests
  , resolveMetasInLambda
  , resolveMetasInType
  , resolveMetasInExpr
  , toStageRLambda, resolveStageREvidence, resolveStageRLambdaEvidence
  , closeStageREnvironment
  ) where

import Surface
import State
import ClassNames (methodImplementationName, staticMethodImplementationName)
import ElabMetadata (binderInfoFromVar,
                     SemanticKind(..), SemanticId, ElabOrigin, mkSemanticId,
                     rootOrigin, childOrigin)
import qualified ElabMetadata as EM
import ElabCore
import ElabObligation
import EffectCore
import Evidence
import Compiler.TypeTraversal
import TypeElaborate (elaborateLambda)
import CLM (CLMExpr(..), CLMLam(..), CLMPatternCheck(..), evalCLMPure, inferTypePure)
import Logs hiding (mkLogPayload)

import Control.Monad (when, unless, zipWithM_, forM_, forM, foldM)
import Control.Monad.Trans.State.Strict (get, put, modify)
import Control.Monad.IO.Class (liftIO)
import Data.HashMap.Strict as Map
import qualified Data.IntSet as IntSet
import qualified Data.Set as Set
import Data.List (intercalate, nub, sortOn, isPrefixOf, isSuffixOf, (\\))
import qualified Data.Maybe as Maybe
import qualified Data.Char

mkLogPayload :: SourceInfo -> String -> LogPayload
mkLogPayload origin body = mkDiagnostic "TLC-TYPE-0001" stageTypeCheck
  SeverityError StaticDiagnostic origin "type checking failed" body

-- ============================================================================
-- Type Checker State & Monad
-- ============================================================================

data TCMode = TCStrict | TCRelaxed deriving (Show, Eq)

data TCError
  = Mismatch Expr Expr             -- ^ Expected vs actual type mismatch
  | OccursCheck Int Expr           -- ^ Infinite type detected
  | UnboundVar Name                -- ^ Variable not in scope
  | MissingField Name              -- ^ Record field not found
  | ArityMismatch Int Int          -- ^ Expected vs actual argument count
  | ConstraintUnsolved Constraint  -- ^ Unresolved structure constraint
  | AmbiguousEvidence Name (Maybe Name) [Expr] [String]
                                    -- ^ Multiple incomparable evidence heads match
  | EffectError String String       -- ^ Stable effect diagnostic code and message
  | OtherError String              -- ^ Generic error
  | WithContext String TCError     -- ^ Error with location context
  | WithSource SourceInfo TCError  -- ^ Error with source location (Phase 5)
  | SubtypeMismatch Expr Expr      -- ^ Subtype relationship doesn't hold
  deriving (Show)

data Constraint
  = CStructure Name (Maybe Name) [Expr] (Maybe Name)  -- ^ class, tag, type args, optional call-site method name
  | CRowLack Name Expr             -- ^ Field absence constraint for row unification
  | CEffect Name                   -- ^ Effect requirement: this function needs effect E (e.g. CEffect "Console")
  deriving (Show)

-- | Constraints over universe levels are kept separate from term/type
-- metavariables. Equality is symmetric conversion; 'LevelAtMost' is directed
-- cumulativity and must never be discharged by ordinary unification.
data TCState = TCState
  { nextMeta      :: !Int                       -- ^ Fresh metavariable counter
  , nextLevel     :: !Int                       -- ^ T2.7: Fresh level-variable counter
  , levelSubstitution :: HashMap Name Level     -- ^ Solved universe-level variables
  , levelConstraints :: [LevelConstraint]       -- ^ Residual symbolic level constraints
  , substitution  :: HashMap Int Expr           -- ^ Unified substitution (type vars AND row vars)
  , constraints   :: [Constraint]               -- ^ Deferred constraints
  , witnessMap    :: HashMap Name SemanticWitness -- ^ Selected semantic witnesses by method name
  , tcErrors      :: [TCError]                  -- ^ Accumulated errors (halt pipeline in strict mode)
  , tcMode        :: TCMode                     -- ^ Strict or relaxed
  } deriving (Show)

data TCEnv = TCEnv
  { varTypes    :: HashMap Name Expr            -- ^ Local variable types (gamma context)
  , tyVarScope  :: [Name]                       -- ^ In-scope type variables
  , effectLabelTypes :: HashMap Name Expr       -- ^ Ambient row label -> effect contract
  , constructorNarrowings :: [(Expr, Name)]      -- ^ Checked scrutinee -> constructor in this branch
  , envCompiler :: Maybe Environment            -- ^ Compiler environment for lookups
  , tcContext   :: [String]                      -- ^ Error context stack
  , tcSourceInfo :: Maybe SourceInfo            -- ^ Current source location for error messages (Phase 5)
  }

initTCState :: TCMode -> TCState
initTCState mode = TCState
  { nextMeta      = 0
  , nextLevel     = 0
  , levelSubstitution = Map.empty
  , levelConstraints = []
  , substitution  = Map.empty
  , constraints   = []
  , witnessMap    = Map.empty
  , tcErrors      = []
  , tcMode        = mode
  }

-- | T2.7: generate a fresh level variable name. Usable when desugaring
-- forall-quantifiers that should be level-polymorphic (as opposed to pinned at
-- Type 0 via the parser's current hardcode). Future work: thread these through
-- the checker with a dedicated level substitution.
freshLevelName :: TC Name
freshLevelName env st =
  let n = nextLevel st
  in Right ("ℓ" ++ show n, st { nextLevel = n + 1 })

-- | Canonical max-of-atoms form. Successor distributes over max, duplicate
-- atoms retain the largest offset, and ordering is stable for conversion.
normalizeLevel :: Level -> Level
normalizeLevel level =
  let atoms = Map.toList (Map.fromListWith max (levelAtomList level))
      hasVars = Prelude.any (maybe False (const True) . fst) atoms
      useful = if hasVars
               then Prelude.filter (\(base, offset) -> base /= Nothing || offset /= 0) atoms
               else atoms
      ordered = Data.List.sortOn (maybe "" id . fst) useful
  in case Prelude.map atomLevel ordered of
      [] -> LConst 0
      (x:xs) -> Prelude.foldl LMax x xs
  where
    atomLevel (Nothing, offset) = LConst offset
    atomLevel (Just n, offset) = Prelude.iterate LSucc (LVar n) !! offset

levelAtomList :: Level -> [(Maybe Name, Int)]
levelAtomList (LConst n) = [(Nothing, max 0 n)]
levelAtomList (LVar n) = [(Just n, 0)]
levelAtomList (LSucc l) = [(base, offset + 1) | (base, offset) <- levelAtomList l]
levelAtomList (LMax a b) = levelAtomList a ++ levelAtomList b

applyLevelSubstitution :: HashMap Name Level -> Level -> Level
applyLevelSubstitution subst = normalizeLevel . go
  where
    go (LVar n) = case Map.lookup n subst of
      Just l -> go l
      Nothing -> LVar n
    go (LSucc l) = LSucc (go l)
    go (LMax a b) = LMax (go a) (go b)
    go l = l

levelOccurs :: Name -> Level -> Bool
levelOccurs n (LVar m) = n == m
levelOccurs n (LSucc l) = levelOccurs n l
levelOccurs n (LMax a b) = levelOccurs n a || levelOccurs n b
levelOccurs _ _ = False

applyLevelConstraintSubst :: HashMap Name Level -> LevelConstraint -> LevelConstraint
applyLevelConstraintSubst subst (LevelEqual a b) =
  LevelEqual (applyLevelSubstitution subst a) (applyLevelSubstitution subst b)
applyLevelConstraintSubst subst (LevelAtMost a b) =
  LevelAtMost (applyLevelSubstitution subst a) (applyLevelSubstitution subst b)

-- | Normalize and solve universe constraints. Constraints that genuinely
-- depend on generalized variables are retained as scheme obligations; concrete
-- contradictions, successor inversions, max-left inequalities, cycles, and
-- incompatible lower/upper bounds are rejected here.
solveLevelConstraints
  :: HashMap Name Level
  -> [LevelConstraint]
  -> Either String (HashMap Name Level, [LevelConstraint])
solveLevelConstraints subst0 constraints0 = go subst0 constraints0 []
  where
    go subst [] residual =
      let residual' = Data.List.nub (Prelude.map (applyLevelConstraintSubst subst) (reverse residual))
      in validateBounds residual' >> Right (subst, residual')
    go subst (constraint:rest) residual =
      case applyLevelConstraintSubst subst constraint of
        LevelEqual a0 b0 ->
          let a = normalizeLevel a0
              b = normalizeLevel b0
          in if a == b then go subst rest residual else
          case (a, b) of
            (LConst _, LConst _) -> Left (inconsistent "=" a b)
            (LSucc x, LSucc y) -> go subst (LevelEqual x y : rest) residual
            (LSucc x, LConst n)
              | n > 0 -> go subst (LevelEqual x (LConst (n - 1)) : rest) residual
              | otherwise -> Left (inconsistent "=" a b)
            (LConst n, LSucc y)
              | n > 0 -> go subst (LevelEqual (LConst (n - 1)) y : rest) residual
              | otherwise -> Left (inconsistent "=" a b)
            _ -> case equalityBinding a b of
              Just (n, rhs)
                | levelOccurs n rhs ->
                    case selfMaxBounds n rhs of
                      Just bounds -> go subst (bounds ++ rest) residual
                      Nothing -> Left ("cyclic universe-level equation: "
                                       ++ n ++ " = " ++ showLevel rhs)
                | otherwise ->
                    let one = Map.singleton n rhs
                        subst' = Map.insert n rhs (Map.map (applyLevelSubstitution one) subst)
                        pending = Prelude.map (applyLevelConstraintSubst one) (rest ++ reverse residual)
                    in go subst' pending []
              Nothing ->
                -- Equality is represented canonically as both directed bounds.
                go subst (LevelAtMost a b : LevelAtMost b a : rest) residual
        LevelAtMost a0 b0 ->
          let a = normalizeLevel a0
              b = normalizeLevel b0
          in if a == b then go subst rest residual else
          case (a, b) of
            (LConst x, LConst y)
              | x <= y -> go subst rest residual
              | otherwise -> Left (inconsistent "<=" a b)
            (LMax x y, rhs) ->
              go subst (LevelAtMost x rhs : LevelAtMost y rhs : rest) residual
            (LSucc x, LSucc y) -> go subst (LevelAtMost x y : rest) residual
            (LSucc x, LConst n)
              | n > 0 -> go subst (LevelAtMost x (LConst (n - 1)) : rest) residual
              | otherwise -> Left (inconsistent "<=" a b)
            (LConst n, LSucc y)
              | n == 0 -> go subst rest residual
              | otherwise -> go subst (LevelAtMost (LConst (n - 1)) y : rest) residual
            _ | Just (Just x, xo) <- atomicLevel a
              , Just (Just y, yo) <- atomicLevel b
              , x == y ->
                if xo <= yo then go subst rest residual
                else Left (inconsistent "<=" a b)
            _ -> case levelLeq a b of
              Just True -> go subst rest residual
              Just False -> Left (inconsistent "<=" a b)
              Nothing -> go subst rest (LevelAtMost a b : residual)

    equalityBinding (LVar n) rhs = Just (n, rhs)
    equalityBinding lhs (LVar n) = Just (n, lhs)
    equalityBinding _ _ = Nothing

    selfMaxBounds n rhs =
      let atoms = Map.toList (Map.fromListWith max (levelAtomList rhs))
      in case Map.lookup (Just n) (Map.fromList atoms) of
          Just 0 -> Just
            [LevelAtMost (atomToLevel atom) (LVar n) | atom@(base, _) <- atoms, base /= Just n]
          _ -> Nothing

    atomToLevel (Nothing, offset) = LConst offset
    atomToLevel (Just n, offset) = Prelude.iterate LSucc (LVar n) !! offset

    inconsistent relation a b = "universe-level inconsistency: " ++ showLevel a
      ++ " " ++ relation ++ " " ++ showLevel b ++ " cannot hold"

    validateBounds constraints' =
      let lowers = Map.fromListWith max
            [ (n, max 0 (c - offset))
            | LevelAtMost (LConst c) rhs <- constraints'
            , Just (n, offset) <- [variableAtom rhs]
            ]
          uppers = Map.fromListWith min
            [ (n, c - offset)
            | LevelAtMost lhs (LConst c) <- constraints'
            , Just (n, offset) <- [variableAtom lhs]
            ]
          impossible =
            [ (n, lo, hi)
            | (n, lo) <- Map.toList lowers
            , Just hi <- [Map.lookup n uppers]
            , hi < 0 || lo > hi
            ]
      in case impossible of
          ((n, lo, hi):_) -> Left ("universe-level inconsistency: " ++ n
            ++ " must be at least " ++ show lo ++ " and at most " ++ show hi)
          [] -> validateDifferenceCycles constraints'

    -- Atomic level inequalities are ordinary difference constraints. A
    -- negative cycle is precisely an impossible successor cycle.
    validateDifferenceCycles constraints' =
      let edges =
            [ (rhsBase, lhsBase, rhsOffset - lhsOffset)
            | LevelAtMost lhs rhs <- constraints'
            , Just (lhsBase, lhsOffset) <- [atomicLevel lhs]
            , Just (rhsBase, rhsOffset) <- [atomicLevel rhs]
            ]
          variables = Data.List.nub
            ([base | (from, to, _) <- edges, base <- [from, to]] ++ [Nothing])
          nonnegative = [(Just n, Nothing, 0) | Just n <- variables]
          allEdges = edges ++ nonnegative
          initial = Map.fromList [(node, 0 :: Int) | node <- variables]
          relax distances (from, to, weight) =
            let fromDistance = Maybe.fromMaybe 0 (Map.lookup from distances)
                toDistance = Maybe.fromMaybe 0 (Map.lookup to distances)
                candidate = fromDistance + weight
            in if candidate < toDistance
               then Map.insert to candidate distances
               else distances
          rounds = Prelude.length variables
          beforeLast = Prelude.iterate (\d -> Prelude.foldl relax d allEdges) initial !! rounds
          afterLast = Prelude.foldl relax beforeLast allEdges
      in if afterLast /= beforeLast
         then Left "universe-level inconsistency: successor constraints contain a positive cycle"
         else Right ()

    variableAtom (LVar n) = Just (n, 0)
    variableAtom (LSucc l) = do
      (n, offset) <- variableAtom l
      Just (n, offset + 1)
    variableAtom _ = Nothing

    atomicLevel level = case Map.toList (Map.fromListWith max (levelAtomList level)) of
      [atom] -> Just atom
      _ -> Nothing

recordLevelConstraint :: LevelConstraint -> TC ()
recordLevelConstraint constraint =
  tcGet `tcBind` \st ->
    case solveLevelConstraints (levelSubstitution st)
           (constraint : levelConstraints st) of
      Left message -> tcFail (OtherError message)
      Right (subst, residual) -> tcPut st
        { levelSubstitution = subst
        , levelConstraints = residual
        }

emptyTCEnv :: TCEnv
emptyTCEnv = TCEnv
  { varTypes    = Map.empty
  , tyVarScope  = []
  , effectLabelTypes = Map.empty
  , constructorNarrowings = []
  , envCompiler = Nothing
  , tcContext   = []
  , tcSourceInfo = Nothing
  }

-- | The TC monad: state over TCState, with environment passed explicitly.
type TC a = TCEnv -> TCState -> Either [TCError] (a, TCState)

runTC :: TC a -> TCEnv -> TCState -> Either [TCError] (a, TCState)
runTC tc env st = tc env st

-- Monad-like operations for TC (manual since it's a function type)
tcPure :: a -> TC a
tcPure a _env st = Right (a, st)

tcBind :: TC a -> (a -> TC b) -> TC b
tcBind ma f env st = case ma env st of
  Left errs -> Left errs
  Right (a, st') -> f a env st'

tcGet :: TC TCState
tcGet _env st = Right (st, st)

tcPut :: TCState -> TC ()
tcPut st' _env _st = Right ((), st')

tcModify :: (TCState -> TCState) -> TC ()
tcModify f _env st = Right ((), f st)

tcAsk :: TC TCEnv
tcAsk env st = Right (env, st)

tcLocal :: (TCEnv -> TCEnv) -> TC a -> TC a
tcLocal f ma env st = ma (f env) st

-- | Run a TC action with added context for error messages
tcWithContext :: String -> TC a -> TC a
tcWithContext ctx = tcLocal (\env -> env { tcContext = ctx : tcContext env })

tcFail :: TCError -> TC a
tcFail err _env _st = Left [err]

-- | Fail with multiple errors (re-raise preserved errors)
tcFails :: [TCError] -> TC a
tcFails errs _env _st = Left errs

-- | Record a non-fatal error and continue (in relaxed mode) or fail (in strict mode).
-- With two-phase compilation, all unbound vars should be real errors.
tcWarn :: TCError -> TC ()
tcWarn = tcWarnOrFail

-- | Warn in relaxed mode, fail in strict mode. Attaches context and source info if available.
tcWarnOrFail :: TCError -> TC ()
tcWarnOrFail err env st =
  let withCtx = case tcContext env of
        []      -> err
        (ctx:_) -> WithContext ctx err
      wrapped = case tcSourceInfo env of
        Just si -> WithSource si withCtx
        Nothing -> withCtx
  in case tcMode st of
    TCStrict  -> Left [wrapped]
    TCRelaxed -> Right ((), st { tcErrors = wrapped : tcErrors st })

-- | Hard error: in relaxed mode still accumulates (so error is visible even when
-- permissive); in strict mode halts. Used for errors that MUST be reported
-- regardless of mode (branch type mismatch, non-function application on concrete
-- types). Previously this always accumulated; that was a soundness bug.
tcHardWarn :: TCError -> TC ()
tcHardWarn err env st =
  let withCtx = case tcContext env of
        []      -> err
        (ctx:_) -> WithContext ctx err
      wrapped = case tcSourceInfo env of
        Just si -> WithSource si withCtx
        Nothing -> withCtx
  in case tcMode st of
    TCStrict  -> Left [wrapped]
    TCRelaxed -> Right ((), st { tcErrors = wrapped : tcErrors st })

tcMapM :: (a -> TC b) -> [a] -> TC [b]
tcMapM _ [] = tcPure []
tcMapM f (x:xs) = f x `tcBind` \b -> tcMapM f xs `tcBind` \bs -> tcPure (b:bs)

tcMapM_ :: (a -> TC ()) -> [a] -> TC ()
tcMapM_ _ [] = tcPure ()
tcMapM_ f (x:xs) = f x `tcBind` \_ -> tcMapM_ f xs

tcFoldM :: (a -> b -> TC a) -> a -> [b] -> TC a
tcFoldM _ accumulator [] = tcPure accumulator
tcFoldM step accumulator (value:rest) =
  step accumulator value `tcBind` \next -> tcFoldM step next rest

-- | Access the compiler environment, applying a function if available.
-- Returns the default action when no compiler environment is set (e.g., in unit tests).
withCompilerEnv :: TC a -> (Environment -> TC a) -> TC a
withCompilerEnv def f =
  tcAsk `tcBind` \tenv ->
    case envCompiler tenv of
      Just cenv -> f cenv
      Nothing   -> def

-- ============================================================================
-- Fresh Variables
-- ============================================================================

-- | Generate a fresh unification metavariable
freshMeta :: TC Expr
freshMeta _env st =
  let v = nextMeta st
  in Right (Meta v, st { nextMeta = v + 1 })

-- ============================================================================
-- Expr → Type Normalization
-- ============================================================================

-- | Normalize a Surface AST expression into a form suitable for type checking.
-- Replaces exprToTy: most Expr forms are already valid types (Id, App, Pi, etc.).
-- Only a few forms need conversion. Closed products normalize to one n-ary
-- Telescope; open records retain row syntax for the row solver.
normalizeTypeExpr :: Expr -> TC Expr
normalizeTypeExpr UNDEFINED = freshMeta
normalizeTypeExpr (U l) = tcPure (U l)
normalizeTypeExpr (Lit l) = tcPure (Lit l)
normalizeTypeExpr (Id name) = tcPure (Id name)
normalizeTypeExpr (Meta n) = tcPure (Meta n)
normalizeTypeExpr (Typed e _) = normalizeTypeExpr e
normalizeTypeExpr RowEmpty = tcPure RowEmpty
normalizeTypeExpr (RowExtend n t r) =
  normalizeTypeExpr t `tcBind` \t' ->
    normalizeTypeExpr r `tcBind` \r' ->
      tcPure (RowExtend n t' r')
-- PropEq / PropEqT → App (Id "PropEq") [t, l, r]
normalizeTypeExpr (App (Id "PropEqT") [tyExpr, lhs, rhs]) =
  tcMapM normalizeTypeExpr [tyExpr, lhs, rhs] `tcBind` \args' ->
    tcPure (App (Id "PropEq") args')
normalizeTypeExpr (App (Id "PropEq") args@[_, _, _]) =
  tcMapM normalizeTypeExpr args `tcBind` \args' ->
    tcPure (App (Id "PropEq") args')
normalizeTypeExpr (App f args) =
  normalizeTypeExpr f `tcBind` \f' ->
    tcMapM normalizeTypeExpr args `tcBind` \args' ->
      tcPure (App f' args')
normalizeTypeExpr (Pi mn a b) =
  normalizeTypeExpr a `tcBind` \a' ->
    normalizeTypeExpr b `tcBind` \b' ->
      tcPure (Pi mn a' b')
normalizeTypeExpr (Sigma mn a b) =
  normalizeTypeExpr a `tcBind` \a' ->
    normalizeTypeExpr b `tcBind` \b' ->
      tcPure (Telescope [(mn, a'), (Nothing, b')])
normalizeTypeExpr (Exists binders payload) =
  normalizeExistentialBinders binders payload `tcBind` \(binders', payload') ->
    tcPure (Exists binders' payload')
  where
    normalizeExistentialBinders [] bodyTy =
      normalizeTypeExpr bodyTy `tcBind` \bodyTy' -> tcPure ([], bodyTy')
    normalizeExistentialBinders (v:vs) bodyTy =
      normalizeTypeExpr (typ v) `tcBind` \kind ->
        tcLocal (\env -> env { varTypes = Map.insert (name v) kind (varTypes env) })
          (normalizeExistentialBinders vs bodyTy) `tcBind` \(vs', bodyTy') ->
            tcPure (v { typ = kind } : vs', bodyTy')
normalizeTypeExpr (Telescope fields) =
  tcMapM normalizeTelescopeField fields `tcBind` \fields' ->
    tcPure (Telescope fields')
  where
    normalizeTelescopeField (mn, fieldTy) =
      normalizeTypeExpr fieldTy `tcBind` \fieldTy' -> tcPure (mn, fieldTy')
normalizeTypeExpr (Implicit inner) = normalizeTypeExpr inner
normalizeTypeExpr (NTuple fields) =
  tcMapM (\(mn, e) -> normalizeTypeExpr e `tcBind` \ty -> tcPure (mn, ty)) fields `tcBind` \typedFields ->
    tcPure (Telescope typedFields)
normalizeTypeExpr (RecordType fields isOpen) =
  tcMapM (\(n, tpExpr) -> normalizeTypeExpr tpExpr `tcBind` \ty -> tcPure (n, ty)) fields `tcBind` \typedFields ->
    if isOpen
    then freshMeta `tcBind` \rv ->
           tcPure (Prelude.foldr (\(n,t) r -> RowExtend n t r) rv typedFields)
    else tcPure (Telescope (Prelude.map (\(n, t) -> (Just n, t)) typedFields))
normalizeTypeExpr (EffType rowExpr resExpr) =
  normalizeEffRow rowExpr `tcBind` \row ->
    normalizeTypeExpr resExpr `tcBind` \resTy ->
      tcPure (EffType row resTy)
normalizeTypeExpr (Function lam) = inferLamType lam
normalizeTypeExpr (ConTuple (ConsTag cname _) args) =
  tcMapM normalizeTypeExpr args `tcBind` \tyArgs ->
    tcPure (App (Id cname) tyArgs)
-- Known declaration/statement forms — not types, map to fresh meta silently (Phase 7A: exhaustive)
normalizeTypeExpr (ModuleDecl _) = freshMeta
normalizeTypeExpr (Import _ _ _) = freshMeta
normalizeTypeExpr (Export _ _) = freshMeta
normalizeTypeExpr (PrivateDecl _) = freshMeta
normalizeTypeExpr (SumType _) = freshMeta
normalizeTypeExpr (Structure _ _) = freshMeta
normalizeTypeExpr (Instance _ _ _ _ _) = freshMeta
normalizeTypeExpr (ClassDecl _ _) = freshMeta
normalizeTypeExpr Intrinsic = freshMeta
normalizeTypeExpr Derive = freshMeta
-- Value-level forms that are not types (Phase 7A: explicit cases, no catch-all)
normalizeTypeExpr (BinaryOp _ _ _) = freshMeta
normalizeTypeExpr (UnaryOp _ _) = freshMeta
normalizeTypeExpr (Statements _) = freshMeta
normalizeTypeExpr (ActionBlock _) = freshMeta
normalizeTypeExpr (PatternMatches _) = freshMeta
normalizeTypeExpr (CaseOf _ _ _) = freshMeta
normalizeTypeExpr (ExpandedCase _ _ _) = freshMeta
normalizeTypeExpr (IfThenElse _ _ _) = freshMeta
normalizeTypeExpr (LetIn _ _) = freshMeta
normalizeTypeExpr (Unpack _ _ _ _) = freshMeta
normalizeTypeExpr (ExistentialPack _ _ _) = freshMeta
normalizeTypeExpr (Binding _) = freshMeta
normalizeTypeExpr (Value _ _) = freshMeta
normalizeTypeExpr (Primitive _) = freshMeta
normalizeTypeExpr (Action _) = freshMeta
normalizeTypeExpr (Constructors _) = freshMeta
normalizeTypeExpr (DeclBlock _) = freshMeta
normalizeTypeExpr (PatternGuard _ _) = freshMeta
normalizeTypeExpr (RecFieldAccess projection base) =
  normalizeTypeExpr base `tcBind` \base' ->
    tcPure (RecFieldAccess projection base')
normalizeTypeExpr (Repr _ _ _ _ _) = freshMeta
normalizeTypeExpr (ReprCast _ _) = freshMeta
normalizeTypeExpr (SubtypeCoerce e fromTy toTy) =
  normalizeTypeExpr fromTy `tcBind` \fromTy' ->
    normalizeTypeExpr toTy `tcBind` \toTy' ->
      tcPure (SubtypeCoerce e fromTy' toTy')
normalizeTypeExpr (LevelConstrained cs ty) =
  normalizeTypeExpr ty `tcBind` \ty' -> tcPure (LevelConstrained cs ty')
normalizeTypeExpr (Law _ _) = freshMeta
normalizeTypeExpr (PropEq _ _) = freshMeta
normalizeTypeExpr (Implies _ _) = freshMeta
normalizeTypeExpr (Open _) = freshMeta
normalizeTypeExpr (OpaqueTy _ _) = freshMeta
normalizeTypeExpr (TargetBlock _ _) = freshMeta
normalizeTypeExpr (TargetSwitch _) = freshMeta
normalizeTypeExpr (RecordConstruct _ _) = freshMeta
normalizeTypeExpr (RecordUpdate _ _) = freshMeta
normalizeTypeExpr (RecordPattern _ _) = freshMeta
normalizeTypeExpr (EffectDecl _ _ _ _) = freshMeta
normalizeTypeExpr (HandlerDecl _ _ _ _ _) = freshMeta
normalizeTypeExpr (HandlerReturn _ _) = freshMeta
normalizeTypeExpr (HandlerFinally _) = freshMeta
normalizeTypeExpr (HandleWith _ _) = freshMeta
normalizeTypeExpr (OverrideApp _ _ _) = freshMeta
normalizeTypeExpr (FixityDecl _ _ _) = freshMeta
normalizeTypeExpr (ERROR msg) =
  tcWarn (OtherError $ "Error node in type position: " ++ msg) `tcBind` \_ -> freshMeta

-- | Convert an effect row expression to an Expr row.
-- Effect rows always use the row solver, including syntactically closed rows.
normalizeEffRow :: Expr -> TC Expr
normalizeEffRow (RecordType fields isOpen) =
  let (ordinaryFields, sourceTail) =
        case Prelude.reverse fields of
          (tailName, UNDEFINED):rest | isOpen -> (Prelude.reverse rest, Just tailName)
          _ -> (fields, Nothing)
      labels = Prelude.map fst ordinaryFields
      duplicates = labels Data.List.\\ Data.List.nub labels
      checkDuplicates = if Prelude.null duplicates
        then tcPure ()
        else tcWarnOrFail (EffectError "TLC-EFFECT-0002"
          ("duplicate effect row label(s): " ++ intercalate ", " (Data.List.nub duplicates)))
  in checkDuplicates `tcBind` \_ ->
    tcMapM (\(n, tpExpr) -> normalizeTypeExpr tpExpr `tcBind` \ty -> tcPure (n, ty))
      ordinaryFields `tcBind` \typedFields ->
        let sortedFields = Data.List.sortOn fst typedFields
            build tailRow = Prelude.foldr (\(n,t) r -> RowExtend n t r) tailRow sortedFields
        in case (isOpen, sourceTail) of
          (False, _) -> tcPure (build RowEmpty)
          (True, Just tailName) -> tcPure (build (Id tailName))
          (True, Nothing) -> freshMeta `tcBind` \tailRow -> tcPure (build tailRow)
normalizeEffRow _ = freshMeta

effectLabelsFromType :: Expr -> HashMap Name Expr
effectLabelsFromType (EffType row _) = effectLabelsFromRow row
effectLabelsFromType _ = Map.empty

effectLabelsFromRow :: Expr -> HashMap Name Expr
effectLabelsFromRow (RowExtend label effectType rest) =
  Map.insert label effectType (effectLabelsFromRow rest)
effectLabelsFromRow _ = Map.empty

splitComputationType :: Expr -> (Expr, Expr)
splitComputationType (EffType row resultTy) = (row, resultTy)
splitComputationType resultTy = (RowEmpty, resultTy)

mkComputationType :: Expr -> Expr -> Expr
mkComputationType RowEmpty resultTy = resultTy
mkComputationType row resultTy = EffType row resultTy

combineBranchComputationTypes :: [Expr] -> TC Expr
combineBranchComputationTypes [] = freshMeta
combineBranchComputationTypes (firstTy:branchTypes) =
  let (firstRow, firstValueTy) = splitComputationType firstTy
  in tcFoldM (\combinedRow branchTy ->
       let (branchRow, branchValueTy) = splitComputationType branchTy
       in tcWithContext "pattern match branches must have same value type"
            (subtype branchValueTy firstValueTy) `tcBind` \_ ->
              rowUnion combinedRow branchRow
     ) firstRow branchTypes `tcBind` \combinedRow ->
       applySubst firstValueTy `tcBind` \valueTy ->
         tcPure (mkComputationType combinedRow valueTy)

combineSequentialComputationTypes :: [Expr] -> TC Expr
combineSequentialComputationTypes [] = tcPure (Id "Unit")
combineSequentialComputationTypes computationTypes =
  tcFoldM (\combined computationTy ->
    rowUnion combined (fst (splitComputationType computationTy)))
    RowEmpty computationTypes `tcBind` \combinedRow ->
      tcPure (mkComputationType combinedRow
        (snd (splitComputationType (Prelude.last computationTypes))))

combineConditionalComputationTypes :: Expr -> Expr -> Expr -> TC Expr
combineConditionalComputationTypes conditionTy thenTy elseTy =
  let (conditionRow, conditionValueTy) = splitComputationType conditionTy
      (thenRow, thenValueTy) = splitComputationType thenTy
      (elseRow, elseValueTy) = splitComputationType elseTy
  in subtype conditionValueTy (Id "Bool") `tcBind` \_ ->
       subtype elseValueTy thenValueTy `tcBind` \_ ->
         rowUnion conditionRow thenRow `tcBind` \partial ->
           rowUnion partial elseRow `tcBind` \combined ->
             tcPure (mkComputationType combined thenValueTy)

rowUnion :: Expr -> Expr -> TC Expr
rowUnion left right =
  let (leftFields, leftTail) = flattenRow left
      (rightFields, rightTail) = flattenRow right
      labels = Data.List.sortOn id (Data.List.nub
        (Prelude.map fst leftFields ++ Prelude.map fst rightFields))
      mergeField label = case (Prelude.lookup label leftFields, Prelude.lookup label rightFields) of
        (Just leftTy, Just rightTy) ->
          unify leftTy rightTy `tcBind` \_ -> applySubst leftTy `tcBind` \ty -> tcPure (label, ty)
        (Just ty, Nothing) -> tcPure (label, ty)
        (Nothing, Just ty) -> tcPure (label, ty)
        (Nothing, Nothing) -> tcFail (OtherError "internal effect-row union failure")
      mergeTail = case (leftTail, rightTail) of
        (RowEmpty, tailRow) -> tcPure tailRow
        (tailRow, RowEmpty) -> tcPure tailRow
        _ -> tcTry (definitionallyEqual leftTail rightTail) `tcBind` \same ->
          case same of
            Just _ -> applySubst leftTail
            Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0002"
              ("cannot form a precise union of unrelated open effect rows "
                ++ showRow leftTail ++ " and " ++ showRow rightTail)) `tcBind` \_ ->
                  freshMeta
  in tcMapM mergeField labels `tcBind` \fields ->
       mergeTail `tcBind` \tailRow ->
         tcPure (Prelude.foldr (\(label, effectTy) rest ->
           RowExtend label effectTy rest) tailRow fields)
  where
    flattenRow (RowExtend label effectTy rest) =
      let (fields, tailRow) = flattenRow rest
      in ((label, effectTy) : fields, tailRow)
    flattenRow RowEmpty = ([], RowEmpty)
    flattenRow tailRow = ([], tailRow)

rowIncludes :: Expr -> Expr -> TC ()
rowIncludes RowEmpty _ = tcPure ()
rowIncludes (RowExtend label effectTy rest) expected =
  rowExtract label expected `tcBind` \(expectedTy, expectedRest) ->
    definitionallyEqual effectTy expectedTy `tcBind` \_ ->
      rowIncludes rest expectedRest
rowIncludes actualTail expectedTail =
  tcTry (definitionallyEqual actualTail expectedTail) `tcBind` \same ->
    case same of
      Just _ -> tcPure ()
      Nothing -> tcFail (EffectError "TLC-EFFECT-0002"
        ("cannot discard open effect row tail " ++ showRow actualTail))

rowSubtractEffect :: Expr -> Expr -> TC (Name, Expr)
rowSubtractEffect row handledType =
  findMatches row `tcBind` \matches ->
    case matches of
      [(label, residual)] -> tcPure (label, residual)
      [] -> tcFail (EffectError "TLC-EFFECT-0003"
        ("handler effect " ++ showTy handledType ++ " is not present in computation row "
          ++ showRow row))
      _ -> tcFail (EffectError "TLC-EFFECT-0003"
        ("handler effect " ++ showTy handledType
          ++ " matches more than one row label; use a labelled handler installation telescope"))
  where
    findMatches RowEmpty = tcPure []
    findMatches (RowExtend label effectTy rest) =
      tcTry (definitionallyEqual effectTy handledType) `tcBind` \matchesHere ->
        findMatches rest `tcBind` \later ->
          let residual = rest
              rebuild (foundLabel, foundResidual) =
                (foundLabel, RowExtend label effectTy foundResidual)
          in case matchesHere of
            Just _ -> tcPure ((label, residual) : Prelude.map rebuild later)
            Nothing -> tcPure (Prelude.map rebuild later)
    findMatches tailRow = tcFail (EffectError "TLC-EFFECT-0002"
      ("cannot select a unique handled effect from unresolved row tail " ++ showRow tailRow))

-- ============================================================================
-- Substitution Application
-- ============================================================================

-- | Apply the current substitution to a type expression, fully resolving all known metavariables.
-- Uses mapTypeChildren for structural recursion; Meta gets special path-compression treatment (Phase 6B).
applySubst :: Expr -> TC Expr
applySubst (Meta v) =
  tcGet `tcBind` \st ->
    case Map.lookup v (substitution st) of
      Just ty -> applySubst ty `tcBind` \resolved ->
        -- Path compression (Phase 6B): point v directly to the final resolved type
        case resolved of
          Meta v' | v' == v -> tcPure resolved  -- avoid self-loop
          _ -> tcModify (\s -> s { substitution = Map.insert v resolved (substitution s) })
               `tcBind` \_ -> tcPure resolved
      Nothing -> tcPure (Meta v)
applySubst (U l) =
  tcGet `tcBind` \st -> tcPure (U (applyLevelSubstitution (levelSubstitution st) l))
applySubst e = applySubstChildren e
  where
    applySubstChildren (App c args) =
      applySubst c `tcBind` \c' ->
        tcMapM applySubst args `tcBind` \args' ->
          tcPure (App c' args')
    applySubstChildren (Pi mn a b) =
      applySubst a `tcBind` \a' ->
        applySubst b `tcBind` \b' ->
          tcPure (Pi mn a' b')
    applySubstChildren (Sigma mn a b) =
      applySubst a `tcBind` \a' ->
        applySubst b `tcBind` \b' ->
          tcPure (Sigma mn a' b')
    applySubstChildren (Telescope fields) =
      tcMapM (\(mn, fieldTy) -> applySubst fieldTy `tcBind` \fieldTy' -> tcPure (mn, fieldTy')) fields `tcBind` \fields' ->
        tcPure (Telescope fields')
    applySubstChildren (RowExtend l t r) =
      applySubst t `tcBind` \t' ->
        applySubst r `tcBind` \r' ->
          tcPure (RowExtend l t' r')
    applySubstChildren (EffType r t) =
      applySubst r `tcBind` \r' ->
        applySubst t `tcBind` \t' ->
          tcPure (EffType r' t')
    applySubstChildren (NTuple fields) =
      tcMapM (\(mn, e') -> applySubst e' `tcBind` \e'' -> tcPure (mn, e'')) fields `tcBind` \fields' ->
        tcPure (NTuple fields')
    applySubstChildren (ConTuple ct exprs) =
      tcMapM applySubst exprs `tcBind` \exprs' ->
        tcPure (ConTuple ct exprs')
    applySubstChildren (Typed e' t) =
      applySubst e' `tcBind` \e'' ->
        applySubst t `tcBind` \t' ->
          tcPure (Typed e'' t')
    applySubstChildren (ArrayLit exprs) =
      tcMapM applySubst exprs `tcBind` \exprs' ->
        tcPure (ArrayLit exprs')
    applySubstChildren (Implicit e') =
      applySubst e' `tcBind` \e'' -> tcPure (Implicit e'')
    applySubstChildren (RecordType fields isOpen) =
      tcMapM (\(n, e') -> applySubst e' `tcBind` \e'' -> tcPure (n, e'')) fields `tcBind` \fields' ->
        tcPure (RecordType fields' isOpen)
    applySubstChildren (SubtypeCoerce e' fromTy toTy) =
      applySubst e' `tcBind` \e'' ->
        applySubst fromTy `tcBind` \fromTy' ->
          applySubst toTy `tcBind` \toTy' ->
            tcPure (SubtypeCoerce e'' fromTy' toTy')
    applySubstChildren (LevelConstrained cs ty) =
      tcGet `tcBind` \st ->
        applySubst ty `tcBind` \ty' ->
          tcPure (LevelConstrained
            (Prelude.map (applyLevelConstraintSubst (levelSubstitution st)) cs) ty')
    applySubstChildren other = tcPure other  -- Id, U, Lit, RowEmpty, UNDEFINED, etc.

-- ============================================================================
-- Unification
-- ============================================================================

-- | Bind a metavariable to a type (with occurs check)
bind :: Int -> Expr -> TC ()
bind v ty =
  applySubst ty `tcBind` \ty' ->
    case ty' of
      Meta v' | v == v' -> tcPure ()  -- already same
      _ -> if occursIn v ty'
           then tcFail (OccursCheck v ty')
           else tcModify (\st -> st { substitution = Map.insert v ty' (substitution st) })

-- | Check if a metavariable occurs in an expression.
-- Uses foldMapTypeChildren for structural recursion (Phase 1).
occursIn :: Int -> Expr -> Bool
occursIn v = go
  where
    go (Meta v') = v == v'
    go e = Prelude.any go (typeChildren e)

-- | Unification uses the same conversion engine as explicit definitional
-- equality. It never consults nominal subtyping.
unify :: Expr -> Expr -> TC ()
unify = unifyWithConversion

unifyWithConversion :: Expr -> Expr -> TC ()
unifyWithConversion t1 t2
  | t1 == t2  = tcPure ()  -- structural equality short-circuit
  | otherwise =
  applySubst t1 `tcBind` \t1' ->
    applySubst t2 `tcBind` \t2' ->
      tcTryE (unify' t1' t2') `tcBind` \result ->
        case result of
          Right _ -> tcPure ()
          Left origErrs ->
            withCompilerEnv (tcFails origErrs) (\env ->
              let t1n = normalizeTyWHNF env t1'
                  t2n = normalizeTyWHNF env t2'
              in tcTryE (unify' t1n t2n) `tcBind` \r2 ->
                   case r2 of
                     Right _ -> tcPure ()
                     Left _  -> tcFails origErrs)  -- normalization didn't help, re-raise original error

-- | Conversion checking is deliberately a separate API from nominal
-- subtyping. It may solve inference metavariables through 'unify', but it never
-- consults the class hierarchy or accepts a runtime coercion.
definitionallyEqual :: Expr -> Expr -> TC ()
definitionallyEqual = unifyWithConversion

-- | Shared helper for Pi/Sigma unification (Phase 1: unifyBinder).
-- Uses "#$sk_" prefix for Skolem variables — # and $ cannot appear in user identifiers (Phase 2A).
unifyBinder :: Maybe Name -> Expr -> Expr -> Maybe Name -> Expr -> Expr -> TC ()
unifyBinder mn1 a1 r1 mn2 a2 r2 =
  unify a1 a2 `tcBind` \_ ->
  case (mn1, mn2) of
    (Just n1, Just n2) | n1 /= n2 ->
      if isLevelDomain a1 && isLevelDomain a2
      then freshLevelName `tcBind` \fresh ->
        let rigidLevel = U (LVar fresh)
        in unify (substTyVar n1 rigidLevel r1) (substTyVar n2 rigidLevel r2)
      else tcGet `tcBind` \st ->
        let freshName = "#$sk_" ++ show (nextMeta st)
            rigid = Id freshName
        in tcModify (\s -> s { nextMeta = nextMeta s + 1 }) `tcBind` \_ ->
          unify (substTyVar n1 rigid r1) (substTyVar n2 rigid r2)
    _ -> unify r1 r2

unify' :: Expr -> Expr -> TC ()
unify' (Meta v) t = bind v t
unify' t (Meta v) = bind v t
unify' (Id a) (Id b) | a == b = tcPure ()
unify' (U l1) (U l2) = case levelEq l1 l2 of
  Just True -> tcPure ()
  Nothing -> recordLevelConstraint (LevelEqual l1 l2)
  -- Cumulativity (U n <= U m) is handled in subtype', not here.
  -- Unification requires exact equality of universe levels.
  Just False -> tcFail (OtherError $ "universe-level inconsistency: "
    ++ showLevel l1 ++ " = " ++ showLevel l2 ++ " cannot hold")
-- Pi/Sigma unification uses shared helper (Phase 1: unifyBinder)
unify' (Pi mn1 a1 r1) (Pi mn2 a2 r2) = unifyBinder mn1 a1 r1 mn2 a2 r2
unify' (Sigma mn1 a1 r1) (Sigma mn2 a2 r2) = unifyBinder mn1 a1 r1 mn2 a2 r2
unify' (Sigma mn1 a1 r1) t2 = unify (Telescope [(mn1, a1), (Nothing, r1)]) t2
unify' t1 (Sigma mn2 a2 r2) = unify t1 (Telescope [(mn2, a2), (Nothing, r2)])
unify' (Telescope fields1) (Telescope fields2)
  | Prelude.length fields1 == Prelude.length fields2 = unifyTelescopeFields fields1 fields2
unify' (Telescope fields) row@(RowExtend _ _ _)
  | Just actualRow <- namedTelescopeRow fields = unify actualRow row
unify' row@(RowExtend _ _ _) (Telescope fields)
  | Just actualRow <- namedTelescopeRow fields = unify row actualRow
unify' (Lit l1) (Lit l2) | l1 == l2 = tcPure ()
-- Parsed/runtime constructors and normalized type-level constructors use two
-- equivalent representations. Conversion compares their tags and fields.
unify' (ConTuple (ConsTag n1 _) as1) (ConTuple (ConsTag n2 _) as2)
  | n1 == n2 && Prelude.length as1 == Prelude.length as2 =
      tcMapM_ (\(a, b) -> unify a b) (Prelude.zip as1 as2)
unify' (ConTuple (ConsTag n _) as) (App (Id n') as')
  | n == n' && Prelude.length as == Prelude.length as' =
      tcMapM_ (\(a, b) -> unify a b) (Prelude.zip as as')
unify' (App (Id n) as) (ConTuple (ConsTag n' _) as')
  | n == n' && Prelude.length as == Prelude.length as' =
      tcMapM_ (\(a, b) -> unify a b) (Prelude.zip as as')
unify' (ConTuple (ConsTag n _) []) (Id n') | n == n' = tcPure ()
unify' (Id n) (ConTuple (ConsTag n' _) []) | n == n' = tcPure ()
unify' (App f1 as1) (App f2 as2)
  | Prelude.length as1 == Prelude.length as2 =
      unify f1 f2 `tcBind` \_ ->
        tcMapM_ (\(a, b) -> unify a b) (Prelude.zip as1 as2)
-- A named projection's resolved slot is elaboration metadata. Conversion is
-- defined by its source-visible label and base term. Anonymous projections
-- have no such label and therefore compare by their numeric slot.
unify' (RecFieldAccess (name1, idx1) base1) (RecFieldAccess (name2, idx2) base2)
  | name1 /= "" && name1 == name2 = unify base1 base2
  | name1 == "" && name2 == "" && idx1 == idx2 = unify base1 base2
unify' (SubtypeCoerce e1 from1 to1) (SubtypeCoerce e2 from2 to2) =
  unify from1 from2 `tcBind` \_ ->
    unify to1 to2 `tcBind` \_ ->
      unify e1 e2
unify' (LevelConstrained cs1 t1) t2 =
  tcMapM_ recordLevelConstraint cs1 `tcBind` \_ -> unify t1 t2
unify' t1 (LevelConstrained cs2 t2) =
  tcMapM_ recordLevelConstraint cs2 `tcBind` \_ -> unify t1 t2
-- Row unification (Remy-style) — merged into unify'
unify' (RowExtend l1 t1 r1) row2 =
  rowExtract l1 row2 `tcBind` \(t2, r2') ->
    unify t1 t2 `tcBind` \_ ->
      unify r1 r2'
unify' RowEmpty RowEmpty = tcPure ()
unify' (EffType r1 t1) (EffType r2 t2) =
  unify r1 r2 `tcBind` \_ -> unify t1 t2
-- Structural subtyping: Id (nominal record) vs RowExtend (structural record)
unify' (Id name) row@(RowExtend _ _ _) =
  tcAsk `tcBind` \env ->
    case envCompiler env of
      Just cenv -> case expandNominalToRow name cenv of
        Just nomRow -> unify nomRow row
        Nothing -> tcFail (Mismatch (Id name) row)
      Nothing -> tcFail (Mismatch (Id name) row)
unify' row@(RowExtend _ _ _) (Id name) =
  tcAsk `tcBind` \env ->
    case envCompiler env of
      Just cenv -> case expandNominalToRow name cenv of
        Just nomRow -> unify row nomRow
        Nothing -> tcFail (Mismatch row (Id name))
      Nothing -> tcFail (Mismatch row (Id name))
unify' t1 t2 = tcFail (Mismatch t1 t2)

-- Telescope labels are observable projection names, so their shapes must
-- agree. Dependency binders scope over every later field and are compared
-- left-to-right after their domains have unified.
unifyTelescopeFields :: [(Maybe Name, Expr)] -> [(Maybe Name, Expr)] -> TC ()
unifyTelescopeFields [] [] = tcPure ()
unifyTelescopeFields ((mn1, t1):rest1) ((mn2, t2):rest2)
  | mn1 == mn2 = unify t1 t2 `tcBind` \_ -> unifyTelescopeFields rest1 rest2
  | otherwise = tcFail (Mismatch (Telescope ((mn1, t1):rest1)) (Telescope ((mn2, t2):rest2)))
unifyTelescopeFields fields1 fields2 = tcFail (Mismatch (Telescope fields1) (Telescope fields2))

namedTelescopeRow :: [(Maybe Name, Expr)] -> Maybe Expr
namedTelescopeRow fields =
  if Prelude.all (\(label, _) -> maybe False (const True) label) fields
  then Just (Prelude.foldr
        (\(label, fieldTy) rest -> RowExtend label fieldTy rest)
        RowEmpty [(label, fieldTy) | (Just label, fieldTy) <- fields])
  else Nothing

-- | Extract a field from a row. When the row is an open meta tail, emit a
-- CRowLack constraint on the new (fresh) tail so that a later attempt to add
-- the same field is detected as a duplicate (T2.9).
rowExtract :: Name -> Expr -> TC (Expr, Expr)
rowExtract l (RowExtend l' t r)
  | l == l'   = tcPure (t, r)
  | otherwise = rowExtract l r `tcBind` \(t', r') ->
                  tcPure (t', RowExtend l' t r')
rowExtract l (Meta v) =
  freshMeta `tcBind` \t ->
    freshMeta `tcBind` \r ->
      bind v (RowExtend l t r) `tcBind` \_ ->
        -- The fresh tail `r` represents "the rest of the row after removing l".
        -- It must not itself contain l, or we'd have a duplicate field.
        tcModify (\s -> s { constraints = CRowLack l r : constraints s }) `tcBind` \_ ->
          tcPure (t, r)
rowExtract l RowEmpty = tcFail (MissingField l)
rowExtract l (Id n) = tcFail (OtherError $ "Cannot extract field " ++ l ++ " from rigid row " ++ n)
rowExtract l _ = tcFail (MissingField l)

-- | Expand a nominal type to a structural row, if it's a single-constructor type (record).
expandNominalToRow :: Name -> Environment -> Maybe Expr
expandNominalToRow typeName env =
  case lookupConstructor typeName env of
    Just (lam, _tag) ->
      let ps = params lam
      in if not (Prelude.null ps) && Prelude.all (\v -> Surface.name v /= "" && Surface.name v /= "_") ps
         then Just (Prelude.foldr (\v r -> RowExtend (Surface.name v) (typ v) r) RowEmpty ps)
         else Nothing
    Nothing -> Nothing

-- ============================================================================
-- Subtype Checking
-- ============================================================================

-- | Check if t1 is a subtype of t2 (t1 <: t2).
subtype :: Expr -> Expr -> TC ()
subtype (U l1) (U l2) = subtype' (U l1) (U l2)
subtype t1 t2 =
  applySubst t1 `tcBind` \t1' ->
    applySubst t2 `tcBind` \t2' ->
      tcTry (definitionallyEqual t1' t2') `tcBind` \result ->
        case result of
          Just _  -> tcPure ()
          Nothing -> subtype' t1' t2'

subtype' :: Expr -> Expr -> TC ()
subtype' (EffType actualRow actualTy) (EffType expectedRow expectedTy) =
  rowIncludes actualRow expectedRow `tcBind` \_ -> subtype actualTy expectedTy
subtype' actualTy (EffType _expectedRow expectedTy) = subtype actualTy expectedTy
subtype' (EffType RowEmpty actualTy) expectedTy = subtype actualTy expectedTy
subtype' (EffType actualRow _) expectedTy =
  tcFail (EffectError "TLC-EFFECT-0006"
    ("unhandled effect row " ++ showRow actualRow
      ++ " cannot inhabit pure result type " ++ showTy expectedTy))
subtype' (Pi actualBinder actualDomain actualCodomain)
         (Pi expectedBinder expectedDomain expectedCodomain) =
  -- Function inputs are contravariant; results are covariant.  Compare
  -- dependent codomains under one rigid term so binder spelling is irrelevant.
  subtype expectedDomain actualDomain `tcBind` \_ ->
    case (actualBinder, expectedBinder) of
      (Nothing, Nothing) -> subtype actualCodomain expectedCodomain
      _ -> tcGet `tcBind` \st ->
        let rigidName = "#$sk_sub_" ++ show (nextMeta st)
            rigid = Id rigidName
            actualResult = maybe actualCodomain
              (\binder -> substTyVar binder rigid actualCodomain) actualBinder
            expectedResult = maybe expectedCodomain
              (\binder -> substTyVar binder rigid expectedCodomain) expectedBinder
        in tcModify (\state -> state { nextMeta = nextMeta state + 1 }) `tcBind` \_ ->
             subtype actualResult expectedResult
subtype' (Id a) (Id b) =
  tcAsk `tcBind` \env ->
    case envCompiler env of
      Just cenv | isSubclassOf a b cenv -> tcPure ()
      _ -> tcFail (SubtypeMismatch (Id a) (Id b))
subtype' (App (Id a) as1) (App (Id b) as2)
  | a == b && Prelude.length as1 == Prelude.length as2 =
      tcMapM_ (\(x,y) -> subtype x y) (Prelude.zip as1 as2)
  | otherwise =
      tcAsk `tcBind` \env ->
        case envCompiler env of
          Just cenv | isSubclassOf a b cenv && Prelude.length as1 == Prelude.length as2 ->
            tcMapM_ (\(x,y) -> subtype x y) (Prelude.zip as1 as2)
          _ -> tcFail (SubtypeMismatch (App (Id a) as1) (App (Id b) as2))
subtype' (Id "Level") (Id "Level") = tcPure ()
subtype' (U l1) (U l2) = case levelLeq l1 l2 of
  Just True -> tcPure ()
  Nothing -> recordLevelConstraint (LevelAtMost l1 l2)
  Just False -> tcFail (OtherError $ "universe-level inconsistency: "
    ++ showLevel l1 ++ " <= " ++ showLevel l2 ++ " cannot hold")
subtype' t1 t2 = tcFail (SubtypeMismatch t1 t2)

-- | Validate the checked OOP downcast operation. The target must be the same
-- nominal class or a subclass of the source's static class.
checkDowncastTypes :: Expr -> Expr -> TC ()
checkDowncastTypes sourceTy targetTy =
  withCompilerEnv
    (tcFail (OtherError "downcast requires class metadata"))
    (\cenv ->
      let sourceName = extractTypeName sourceTy
          targetName = extractTypeName targetTy
          sourceKnown = Map.member sourceName (classDecls cenv)
          targetKnown = Map.member targetName (classDecls cenv)
      in if sourceKnown && targetKnown && isSubclassOf targetName sourceName cenv
         then tcPure ()
         else tcFail (OtherError $ "Invalid class downcast from " ++ showTy sourceTy
                    ++ " to " ++ showTy targetTy))

-- ============================================================================
-- Polymorphism: Instantiation & Generalization
-- ============================================================================

-- | Instantiate a polymorphic type by replacing bound type variables with fresh metavars.
-- Handles any universe level (Type, Type1, Type2, ...), not just Type.
-- Phase 2C: also recognizes Id "Type", Id "Type1" etc. as universe-like domains.
instantiate :: Expr -> TC Expr
instantiate (Pi (Just levelName) dom bodyTy)
  | isLevelDomain dom =
    freshLevelName `tcBind` \freshName ->
      instantiate (substTyVar levelName (U (LVar freshName)) bodyTy)
instantiate (Pi (Just a) dom bodyTy)
  | isUniverseLike dom =
    freshMeta `tcBind` \freshVar ->
      instantiate (substTyVar a freshVar bodyTy)
instantiate (LevelConstrained cs ty) =
  tcMapM_ recordLevelConstraint cs `tcBind` \_ -> instantiate ty
instantiate ty = tcPure ty

-- | Instantiate only the quantifiers owned by a declaration's checked type
-- scheme.  Quantifiers already represented by leading Pi binders are handled
-- by 'instantiate'; the metadata supplies binders erased from the runtime
-- Lambda (for example source @[a:Type]@ parameters and data indices).
instantiateDeclarationScheme :: [SchemeBinder] -> Expr -> TC Expr
instantiateDeclarationScheme binders ty =
  let encoded = Set.fromList (leadingSchemeBinderNames ty)
      extras = Prelude.filter
        (\binder -> Set.notMember (schemeBinderName binder) encoded) binders
  in instantiateExtraBinders extras ty `tcBind` instantiate
  where
    instantiateExtraBinders [] current = tcPure current
    instantiateExtraBinders (binder:rest) current =
      let binderName = schemeBinderName binder
          occurs = Set.member binderName (freeTermNamesSet current)
            || Set.member binderName (freeRowVariables current)
            || Set.member binderName (freeLevelVars current)
      in if not occurs
         then instantiateExtraBinders rest current
         else if isLevelDomain (schemeBinderDomain binder)
              then freshLevelName `tcBind` \freshName ->
                instantiateExtraBinders rest
                  (substTyVar binderName (U (LVar freshName)) current)
              else freshMeta `tcBind` \fresh ->
                instantiateExtraBinders rest
                  (substTyVar binderName fresh current)

    leadingSchemeBinderNames (Pi (Just binderName) domain codomain)
      | isLevelDomain domain || isUniverseLike domain =
          binderName : leadingSchemeBinderNames codomain
    leadingSchemeBinderNames (LevelConstrained _ constrained) =
      leadingSchemeBinderNames constrained
    leadingSchemeBinderNames _ = []

isLevelDomain :: Expr -> Bool
isLevelDomain (Id "Level") = True
isLevelDomain _ = False

-- | Check if an expression represents a universe type (for instantiation).
-- Recognizes U _, Id "Type", Id "Type1", Id "Type2", etc.
isUniverseLike :: Expr -> Bool
isUniverseLike (U _) = True
isUniverseLike (Id "Type") = True
isUniverseLike (Id "Type1") = True
isUniverseLike (Id "Type2") = True
isUniverseLike _ = False

-- | Substitute a term or type expression for a named variable. Pi, Sigma, and
-- telescope binders are capture-avoiding. A telescope binder scopes over all
-- later fields, never over its own field type.
substTyVar :: Name -> Expr -> Expr -> Expr
substTyVar n r = go
  where
    go (Id m) | n == m = r
    go (Pi mn a b) = substScopedBinder Pi mn a b
    go (Sigma mn a b) = substScopedBinder Sigma mn a b
    go (Telescope []) = Telescope []
    go (Telescope ((mn, fieldTy):rest)) =
      substScopedBinder (prependField rest) mn fieldTy (Telescope rest)
    go (Exists binders payload) = substExists binders payload
    go (Unpack package witness payload bodyExpr) =
      let body' = if n == witness || n == payload then bodyExpr else go bodyExpr
      in Unpack (go package) witness payload body'
    go (ExistentialPack witnesses payload resultTy) =
      ExistentialPack (Prelude.map go witnesses) (go payload) (go resultTy)
    go (U l) = U (substLevel n (exprToLevel r) l)
    go (LevelConstrained cs ty) =
      LevelConstrained (Prelude.map substConstraint cs) (go ty)
    go e = mapTypeChildren go e

    substConstraint (LevelEqual a b) =
      LevelEqual (substLevel n (exprToLevel r) a) (substLevel n (exprToLevel r) b)
    substConstraint (LevelAtMost a b) =
      LevelAtMost (substLevel n (exprToLevel r) a) (substLevel n (exprToLevel r) b)

    -- Pi codomains and n-ary telescope tails use one capture-avoiding binder
    -- primitive. A binder scopes over the tail, never over its own domain.
    substScopedBinder ctor mn domain tail =
      let domain' = go domain
      in case mn of
          Just bound
            | bound == n -> ctor mn domain' tail
            | Set.member bound replacementFree ->
                let used = replacementFree `Set.union` freeTermNamesSet tail `Set.union` Set.singleton n
                    fresh = freshBinderName bound used
                    renamedTail = substTyVar bound (Id fresh) tail
                in ctor (Just fresh) domain' (go renamedTail)
          _ -> ctor mn domain' (go tail)

    prependField originalRest label fieldTy tail =
      case tail of
        Telescope rest' -> Telescope ((label, fieldTy) : rest')
        _ -> Telescope ((label, fieldTy) : originalRest)

    substExists [] payload = Exists [] (go payload)
    substExists (v:vs) payload =
      let kind' = go (typ v)
          bound = name v
      in if bound == n
         then Exists (v { typ = kind' } : vs) payload
         else if Set.member bound replacementFree
              then
                let restExpr = Exists vs payload
                    used = replacementFree `Set.union` freeTermNamesSet restExpr `Set.union` Set.singleton n
                    fresh = freshBinderName bound used
                    renamedRest = substTyVar bound (Id fresh) restExpr
                in case renamedRest of
                    Exists vs' payload' ->
                      case substExists vs' payload' of
                        Exists tailBinders finalPayload ->
                          Exists (v { name = fresh, typ = kind' } : tailBinders) finalPayload
                        other -> other
                    _ -> Exists (v { typ = kind' } : vs) (go payload)
              else case substExists vs payload of
                Exists tailBinders finalPayload ->
                  Exists (v { typ = kind' } : tailBinders) finalPayload
                other -> other

    replacementFree = freeTermNamesSet r
    -- Phase 2D fix: handle Id "Type" / Id "Type1" in level conversion
    exprToLevel (U l') = l'
    exprToLevel (Id "Type") = LConst 0
    exprToLevel (Id "Type1") = LConst 1
    exprToLevel (Id "Type2") = LConst 2
    exprToLevel _ = LConst 0  -- conservative fallback

-- | Free term/type names in the unified expression representation. This is
-- deliberately broader than freeRigidVars: capture avoidance must account for
-- ordinary value variables as well as lowercase type variables.
freeTermNames :: Expr -> [Name]
freeTermNames = Set.toList . freeTermNamesSet

freeTermNamesSet :: Expr -> Set.Set Name
freeTermNamesSet (Id name') = Set.singleton name'
freeTermNamesSet (Pi (Just bound) a b) =
  freeTermNamesSet a `Set.union` Set.delete bound (freeTermNamesSet b)
freeTermNamesSet (Sigma (Just bound) a b) =
  freeTermNamesSet a `Set.union` Set.delete bound (freeTermNamesSet b)
freeTermNamesSet (Telescope fields) = freeNamesInTelescope Set.empty fields
  where
    freeNamesInTelescope _ [] = Set.empty
    freeNamesInTelescope bound ((mn, fieldTy):rest) =
      (freeTermNamesSet fieldTy `Set.difference` bound) `Set.union`
        freeNamesInTelescope (maybe bound (`Set.insert` bound) mn) rest
freeTermNamesSet (Exists binders payload) = freeNamesInExists Set.empty binders payload
  where
    freeNamesInExists bound [] bodyTy = freeTermNamesSet bodyTy `Set.difference` bound
    freeNamesInExists bound (v:vs) bodyTy =
      (freeTermNamesSet (typ v) `Set.difference` bound) `Set.union`
        freeNamesInExists (Set.insert (name v) bound) vs bodyTy
freeTermNamesSet (Unpack package witness payload bodyExpr) =
  freeTermNamesSet package `Set.union`
    (freeTermNamesSet bodyExpr `Set.difference` Set.fromList [witness, payload])
freeTermNamesSet (ExistentialPack witnesses payload resultTy) = Set.unions
  (Prelude.map freeTermNamesSet (payload : resultTy : witnesses))
freeTermNamesSet (RecFieldAccess _ e) = freeTermNamesSet e
freeTermNamesSet (ReprCast e t) = freeTermNamesSet e `Set.union` freeTermNamesSet t
freeTermNamesSet (SubtypeCoerce e fromTy toTy) =
  freeTermNamesSet e `Set.union` freeTermNamesSet fromTy `Set.union` freeTermNamesSet toTy
freeTermNamesSet (LevelConstrained _ e) = freeTermNamesSet e
freeTermNamesSet (Lit (LList es)) = Set.unions (Prelude.map freeTermNamesSet es)
freeTermNamesSet (Lit (LVec es)) = Set.unions (Prelude.map freeTermNamesSet es)
freeTermNamesSet (Lit (LNTuple fields)) = Set.unions (Prelude.map (freeTermNamesSet . snd) fields)
freeTermNamesSet e = Set.unions (Prelude.map freeTermNamesSet (typeChildren e))

-- | Close every declaration namespace over explicit scheme binders and over
-- legacy implicitly generalized variables that remain genuinely unresolved
-- after global name resolution.  The latter compatibility path is
-- binder-aware and never converts a resolved declaration identity into a
-- metavariable.
closeEnvironmentSchemeBinders :: Environment -> Environment
closeEnvironmentSchemeBinders env = env
  { topLambdaSchemeBinders = closeLambdaMap
      (topLambdas env) (topLambdaSchemeBinders env)
  , instanceLambdaSchemeBinders = closeLambdaMap
      (instanceLambdas env) (instanceLambdaSchemeBinders env)
  , constructorSchemeBinders = closeConstructorMap
      (constructors env) (constructorSchemeBinders env)
  , handlerSchemeBinders = closeHandlerMap
      (effectHandlers env) (handlerSchemeBinders env)
  }
  where
    globalNames = allEnvNames env `Set.union` compilerTypeNames

    closeLambdaMap declarations prior = Map.mapWithKey
      (\declarationName lambda ->
        let signature = lambdaSignatureSyntax lambda
        in closeSignatureWithRoles declarationName signature
          (maybe [] id (Map.lookup declarationName prior)))
      declarations

    closeConstructorMap declarations prior = Map.mapWithKey
      (\declarationName (lambda, _) ->
        let signature = lambdaSignatureSyntax lambda
        in closeSignatureWithRoles declarationName signature
          (maybe [] id (Map.lookup declarationName prior)))
      declarations

    closeHandlerMap declarations prior = Map.mapWithKey
      (\declarationName handler ->
        let signature = handlerSignatureSyntax handler
        in closeSignatureWithRoles declarationName signature
          (maybe [] id (Map.lookup declarationName prior)))
      declarations

    closeSignatureWithRoles declarationName signature prior =
      closeSignature declarationName signature
        (deduplicateSchemeBinders
          (prior ++ collectSignatureRoleBinders signature))

    -- Scheme closure is role-directed for every declaration namespace. Tulam
    -- deliberately shares Expr between terms and types, so spelling alone
    -- cannot decide whether a lowercase identity is a quantifier. Applications
    -- inherit argument roles from their checked declaration parameters:
    -- universe-domain arguments may own scheme variables, while value-index
    -- arguments retain resolved term identities.
    collectSignatureRoleBinders = collectTypeRole Set.empty (U (LConst 0))

    collectTypeRole bound expected expression = case expression of
      Id binderName
        | isUniverseLike expected
        , isLowercaseTypeVar binderName
        , Set.notMember binderName bound ->
            [inferredRoleBinder binderName expected]
      Pi binder domain codomain ->
        collectTypeRole bound (U (LConst 0)) domain
          ++ collectTypeRole (extendBound binder bound) (U (LConst 0)) codomain
      Sigma binder domain codomain ->
        collectTypeRole bound (U (LConst 0)) domain
          ++ collectTypeRole (extendBound binder bound) (U (LConst 0)) codomain
      Telescope fields -> collectTelescopeRoles bound fields
      RecordType fields _ -> Prelude.concat
        [collectTypeRole bound (U (LConst 0)) fieldType
          | (_, fieldType) <- fields]
      EffType row result ->
        collectRowRoles bound row
          ++ collectTypeRole bound (U (LConst 0)) result
      App (Id headName) arguments ->
        let headBinders =
              [inferredRoleBinder headName (U (LConst 1))
              | isLowercaseTypeVar headName
              , Set.notMember headName bound
              , Set.notMember headName globalNames]
            domains = declarationParameterDomains headName
            argumentBinders = case domains of
              Just expectedDomains -> Prelude.concat
                (Prelude.zipWith (collectArgumentRole bound)
                  expectedDomains arguments)
              Nothing -> Prelude.concat
                [collectTypeRole bound (U (LConst 0)) argument
                  | argument <- arguments]
        in if isUniverseLike expected
           then headBinders ++ argumentBinders
           else []
      Typed _ annotation -> collectTypeRole bound (U (LConst 0)) annotation
      LevelConstrained _ value -> collectTypeRole bound expected value
      _ -> []

    collectArgumentRole bound expected argument
      | isUniverseLike (stripImplicitDomain expected) =
          collectTypeRole bound (stripImplicitDomain expected) argument
      | otherwise = []

    collectTelescopeRoles _ [] = []
    collectTelescopeRoles bound ((binder, fieldType):rest) =
      collectTypeRole bound (U (LConst 0)) fieldType
        ++ collectTelescopeRoles (extendBound binder bound) rest

    collectRowRoles bound (RowExtend _ effectType rest) =
      collectTypeRole bound (U (LConst 0)) effectType
        ++ collectRowRoles bound rest
    collectRowRoles _ _ = []

    extendBound Nothing bound = bound
    extendBound (Just binderName) bound = Set.insert binderName bound

    inferredRoleBinder binderName domain = SchemeBinder
      { schemeBinderName = binderName
      , schemeBinderDomain = domain
      , schemeBinderOrigin = SchemeInferred
      }

    declarationParameterDomains declarationName =
      case Map.lookup declarationName (effectDecls env) of
        Just declaration -> Just
          (Prelude.map (stripImplicitDomain . typ)
            (effectParameters declaration))
        Nothing -> case Map.lookup declarationName (types env) of
          Just declaration -> Just
            (Prelude.map (stripImplicitDomain . typ)
              (typeDeclarationParameters declaration))
          Nothing -> case Map.lookup declarationName (constructors env) of
            Just (lambda, _) -> Just
              (Prelude.map (stripImplicitDomain . typ) (params lambda))
            Nothing -> case Map.lookup declarationName (topLambdas env) of
              Just lambda -> Just
                (Prelude.map (stripImplicitDomain . typ) (params lambda))
              Nothing -> Nothing

    typeDeclarationParameters declaration = case declaration of
      SumType lambda -> params lambda
      Primitive lambda -> params lambda
      ClassDecl lambda _ -> params lambda
      OpaqueTy lambda _ -> params lambda
      _ -> []

    stripImplicitDomain (Implicit domain) = domain
    stripImplicitDomain domain = domain

    deduplicateSchemeBinders = Prelude.foldl
      (\kept binder ->
        if schemeBinderName binder `Prelude.elem`
            Prelude.map schemeBinderName kept
        then kept
        else kept ++ [binder]) []

    closeSignature declarationName signature prior =
      let rowVariables = freeRowVariables signature
          levelVariables = freeLevelVars signature
          signatureFree = freeTermNamesSet signature
            `Set.union` rowVariables
            `Set.union` levelVariables
          registered = Prelude.filter
            (\binder -> schemeBinderOrigin binder == SchemeExplicit
              || Set.member (schemeBinderName binder) signatureFree) prior
          registeredNames = Set.fromList
            (Prelude.map schemeBinderName registered)
          unresolved = signatureFree
            `Set.difference` globalNames
            `Set.difference` registeredNames
          inferredNames = Prelude.filter isLowercaseTypeVar
            (Set.toAscList unresolved)
          appHeads = appHeadNames signature
          inferred = Prelude.map
            (inferredBinder rowVariables levelVariables appHeads) inferredNames
          -- A declaration name is global even while rebuilding its own entry.
          withoutSelf = Prelude.filter
            ((/= declarationName) . schemeBinderName) inferred
      in registered ++ withoutSelf

    inferredBinder rowVariables levelVariables appHeads binderName = SchemeBinder
      { schemeBinderName = binderName
      , schemeBinderDomain = inferredDomain rowVariables levelVariables
          appHeads binderName
      , schemeBinderOrigin = SchemeInferred
      }

    inferredDomain rowVariables levelVariables appHeads binderName
      | Set.member binderName levelVariables = Id "Level"
      | Set.member binderName rowVariables = Id "Row"
      | Set.member binderName appHeads = U (LConst 1)
      | otherwise = U (LConst 0)

    compilerTypeNames = Set.fromList
      [ "Type", "Type1", "Type2", "Level", "Eff", "Row", "Void"
      , "__EffectHandler"
      ]

-- A pure signature view used only to discover scheme ownership.  Leading
-- implicit source binders remain quantifiers; ordinary binders remain proper
-- dependent Pi binders and therefore scope over the codomain.
lambdaSignatureSyntax :: Lambda -> Expr
lambdaSignatureSyntax lambda =
  let (implicitParameters, valueParameters) =
        span isImplicitVar (params lambda)
      resultType = case lamType lambda of
        Function nested -> lambdaSignatureSyntax nested
        other -> other
      withValues = Prelude.foldr valuePi resultType valueParameters
  in Prelude.foldr implicitPi withValues implicitParameters
  where
    valuePi variable codomain = Pi (binderName variable)
      (stripImplicit (typ variable)) codomain
    implicitPi variable codomain = Pi (Just (name variable))
      (stripImplicit (typ variable)) codomain
    binderName variable
      | name variable == "" || name variable == "_" = Nothing
      | otherwise = Just (name variable)
    stripImplicit (Implicit domain) = domain
    stripImplicit domain = domain

handlerSignatureSyntax :: HandlerDeclInfo -> Expr
handlerSignatureSyntax handler = Prelude.foldr
  (\parameter result -> Pi (handlerBinderName parameter)
      (handlerDomain parameter) result)
  (App (Id "__EffectHandler") [handlerEffectType handler])
  (handlerParameters handler)
  where
    handlerBinderName parameter
      | name parameter == "" || name parameter == "_" = Nothing
      | otherwise = Just (name parameter)
    handlerDomain parameter = case typ parameter of
      Implicit domain -> domain
      domain -> domain

appHeadNames :: Expr -> Set.Set Name
appHeadNames (App (Id headName) arguments) = Set.insert headName
  (Set.unions (Prelude.map appHeadNames arguments))
appHeadNames (Pi (Just binderName) domain codomain) =
  appHeadNames domain `Set.union` Set.delete binderName (appHeadNames codomain)
appHeadNames (Sigma (Just binderName) domain codomain) =
  appHeadNames domain `Set.union` Set.delete binderName (appHeadNames codomain)
appHeadNames expression = Set.unions
  (Prelude.map appHeadNames (typeChildren expression))

-- | Free variables used specifically as effect-row tails. Surface effect rows
-- retain a named tail as the final @RecordType (name, UNDEFINED)@ marker until
-- type normalization; normalized signatures carry the same role as an Id at
-- the end of a RowExtend chain. Generic expression traversal cannot recover a
-- variable stored in a field label, so scheme closure handles the row grammar
-- explicitly and respects every enclosing dependent binder.
freeRowVariables :: Expr -> Set.Set Name
freeRowVariables = go Set.empty
  where
    go bound (Pi (Just binderName) domain codomain) =
      go bound domain `Set.union` go (Set.insert binderName bound) codomain
    go bound (Pi Nothing domain codomain) =
      go bound domain `Set.union` go bound codomain
    go bound (Sigma (Just binderName) domain codomain) =
      go bound domain `Set.union` go (Set.insert binderName bound) codomain
    go bound (Sigma Nothing domain codomain) =
      go bound domain `Set.union` go bound codomain
    go bound (Telescope fields) = goTelescope bound fields
    go bound (Exists binders payload) = goExists bound binders payload
    go bound (Unpack package witness payload bodyExpr) =
      go bound package `Set.union`
        go (Set.insert witness (Set.insert payload bound)) bodyExpr
    go bound (EffType row resultTy) =
      goRow bound row `Set.union` go bound resultTy
    go bound expression = Set.unions
      (Prelude.map (go bound) (typeChildren expression))

    goTelescope _ [] = Set.empty
    goTelescope bound ((maybeName, fieldTy):rest) =
      go bound fieldTy `Set.union`
        goTelescope (maybe bound (`Set.insert` bound) maybeName) rest

    goExists bound [] payload = go bound payload
    goExists bound (variable:rest) payload =
      go bound (typ variable) `Set.union`
        goExists (Set.insert (name variable) bound) rest payload

    goRow bound (RecordType fields isOpen) =
      let (ordinaryFields, sourceTail) = case Prelude.reverse fields of
            (tailName, UNDEFINED):rest | isOpen ->
              (Prelude.reverse rest, Just tailName)
            _ -> (fields, Nothing)
          fieldVariables = Set.unions
            (Prelude.map (go bound . snd) ordinaryFields)
          tailVariables = case sourceTail of
            Just tailName | Set.notMember tailName bound -> Set.singleton tailName
            _ -> Set.empty
      in fieldVariables `Set.union` tailVariables
    goRow bound (RowExtend _ fieldTy tailRow) =
      go bound fieldTy `Set.union` goRow bound tailRow
    goRow bound (Id rowName)
      | Set.notMember rowName bound = Set.singleton rowName
    goRow _ (Meta _) = Set.empty
    goRow _ RowEmpty = Set.empty
    goRow bound expression = go bound expression

freshBinderName :: Name -> Set.Set Name -> Name
freshBinderName base used = Prelude.head
  [candidate i | i <- [(0 :: Int)..], Set.notMember (candidate i) used]
  where
    candidate i = base ++ "$" ++ show i

-- | Generalize a type by quantifying over free metavariables
-- that are not bound in the environment.
-- Phase 2B: uses U 1 for metas that appear as type constructor heads.
generalize :: Expr -> TC Expr
generalize ty =
  applySubst ty `tcBind` \ty' ->
    tcAsk `tcBind` \env ->
      tcGet `tcBind` \st ->
      let freeVars = nub (freeMetas ty')
          envVars = freeEnvVars env
          genVars = Prelude.filter (`Prelude.notElem` envVars) freeVars
          -- Phase 2B: collect metas appearing as App heads (type constructors need U 1)
          appHeadMetas = collectAppHeadMetas ty'
          metaKind v = if IntSet.member v appHeadMetas then U (LConst 1) else U (LConst 0)
          names = Prelude.zipWith (\v i -> (v, "t" ++ show i)) genVars [(0::Int)..]
          substed = Prelude.foldl (\t (v, nm) -> replaceMeta v (Id nm) t) ty' names
          envLevels = Set.unions (Prelude.map freeLevelVars (Map.elems (varTypes env)))
          allLevelConstraints = levelConstraints st
          levelVars = Set.toList
            ((freeLevelVars substed `Set.union`
              Set.unions (Prelude.map levelConstraintVars allLevelConstraints))
             `Set.difference` envLevels)
          generalizedSet = Set.fromList levelVars
          isGeneralized c = not (Set.null (levelConstraintVars c `Set.intersection` generalizedSet))
          generalizedConstraints = Prelude.filter isGeneralized allLevelConstraints
          remainingConstraints = Prelude.filter (not . isGeneralized) allLevelConstraints
          constrained = if Prelude.null generalizedConstraints
                        then substed
                        else LevelConstrained generalizedConstraints substed
          withTypes = Prelude.foldr (\(v, nm) t -> Pi (Just nm) (metaKind v) t) constrained names
          withLevels = Prelude.foldr (\levelName t -> Pi (Just levelName) (Id "Level") t)
                            withTypes levelVars
      in tcPut st { levelConstraints = remainingConstraints } `tcBind` \_ ->
           tcPure withLevels

freeLevelVars :: Expr -> Set.Set Name
freeLevelVars (U l) = levelVars l
freeLevelVars (Pi (Just n) dom bodyTy)
  | isLevelDomain dom = freeLevelVars dom `Set.union` Set.delete n (freeLevelVars bodyTy)
freeLevelVars (Pi _ a b) = freeLevelVars a `Set.union` freeLevelVars b
freeLevelVars (Sigma _ a b) = freeLevelVars a `Set.union` freeLevelVars b
freeLevelVars (Telescope fields) = Set.unions (Prelude.map (freeLevelVars . snd) fields)
freeLevelVars (LevelConstrained cs ty) =
  Set.unions (freeLevelVars ty : Prelude.map levelConstraintVars cs)
freeLevelVars e = Set.unions (Prelude.map freeLevelVars (typeChildren e))

levelConstraintVars :: LevelConstraint -> Set.Set Name
levelConstraintVars (LevelEqual a b) = levelVars a `Set.union` levelVars b
levelConstraintVars (LevelAtMost a b) = levelVars a `Set.union` levelVars b

levelVars :: Level -> Set.Set Name
levelVars (LVar n) = Set.singleton n
levelVars (LSucc l) = levelVars l
levelVars (LMax a b) = levelVars a `Set.union` levelVars b
levelVars _ = Set.empty

-- | T1.3: Generalize residual metavariables across a Lambda's types (params,
-- return, body) into fresh rigid type variables. Each unique meta becomes a
-- new Id "t<N>" and is substituted everywhere it appears in the lambda. This
-- implements classic Hindley-Milner generalization at the top-level binding.
--
-- We do NOT wrap the lambda in outer Pi quantifiers here; the existing
-- convention is that top-level lambdas are implicitly polymorphic over their
-- type variables. Downstream code (monomorphization, CLM) treats Id "tN" as
-- a type variable the same way it treats user-written names.
generalizeLambdaMetas :: Lambda -> TC (Lambda, [SchemeBinder])
generalizeLambdaMetas lam =
  tcAsk `tcBind` \env ->
    let paramTys  = Prelude.map typ (params lam)
        retTy     = lamType lam
    -- First apply current substitution to each so we see "resolved" metas
    in tcMapM applySubst paramTys `tcBind` \paramTys' ->
       applySubst retTy `tcBind` \retTy' ->
         let metasInParams = Prelude.concatMap freeMetas paramTys'
             metasInRet    = freeMetas retTy'
             envMetas      = freeEnvVars env
             uniqMetas     = Data.List.nub (metasInParams ++ metasInRet)
             genMetas      = Prelude.filter (`Prelude.notElem` envMetas) uniqMetas
             appHeadMetas  = Prelude.foldl IntSet.union IntSet.empty
               (Prelude.map collectAppHeadMetas (retTy' : paramTys'))
             metaKind metaId = if IntSet.member metaId appHeadMetas
               then U (LConst 1) else U (LConst 0)
             compilerNames = maybe Set.empty allEnvNames (envCompiler env)
             usedNames = compilerNames `Set.union`
               Set.unions (Prelude.map freeTermNamesSet (retTy' : paramTys'))
             chooseName metaId alreadyUsed =
               let base = "t" ++ show metaId
                   candidates = base : [base ++ "$" ++ show index
                     | index <- [(0 :: Int)..]]
                   selected = Prelude.head
                     (Prelude.filter (`Set.notMember` alreadyUsed) candidates)
               in (selected, Set.insert selected alreadyUsed)
             (names, _) = Prelude.foldl
               (\(acc, alreadyUsed) metaId ->
                 let (selected, nextUsed) = chooseName metaId alreadyUsed
                 in (acc ++ [(metaId, selected)], nextUsed))
               ([], usedNames) genMetas
             subs          = [(m, Id rigidName) | (m, rigidName) <- names]
             binders       = [SchemeBinder rigidName (metaKind metaId) SchemeInferred
                             | (metaId, rigidName) <- names]
             substType t   = Prelude.foldl (\acc (m, rigid) -> replaceMeta m rigid acc) t subs
             newParams     = Prelude.zipWith (\v t -> v { typ = substType t }) (params lam) paramTys'
             newRetTy      = substType retTy'
         in if Prelude.null genMetas
            then tcPure (lam, [])
            else
              -- Register each generalized meta in the TC substitution too.
              -- This makes the post-TC resolveMetasInEnvironment pass see
              -- them and replace Meta n with Id "tN" in the raw lambda maps,
              -- so findResidualMetas shows no "?tN" placeholders for them.
              tcModify (\st -> st { substitution =
                Prelude.foldl (\acc (m, rigid) -> Map.insert m rigid acc)
                              (substitution st) subs }) `tcBind` \_ ->
              tcPure (lam { params = newParams, lamType = newRetTy }, binders)

-- | Collect metavariable IDs that appear as the head of an App node.
-- These represent type constructors and should be quantified at U 1.
collectAppHeadMetas :: Expr -> IntSet.IntSet
collectAppHeadMetas (App (Meta v) _) = IntSet.singleton v `IntSet.union`
  IntSet.empty  -- don't recurse into args for the head itself
collectAppHeadMetas e = Prelude.foldl (\acc child -> acc `IntSet.union` collectAppHeadMetas child) IntSet.empty (typeChildren e)

-- ============================================================================
-- Zonking (Phase 4)
-- ============================================================================

-- | Deep substitution pass: resolves all known metavars and replaces remaining
-- unresolved metas with readable names (e.g., "?t0", "?t1").
-- Apply after type checking to clean up types for error messages and annotations.
zonk :: Expr -> TC Expr
zonk e =
  applySubst e `tcBind` \e' ->
    tcPure (zonkRemaining e')
  where
    -- Replace unresolved Meta n with Id "?tN" for readable output
    zonkRemaining (Meta n) = Id ("?t" ++ show n)
    zonkRemaining expr = mapTypeChildren zonkRemaining expr

-- | Find free (unresolved) metavariables in a type expression.
-- Uses IntSet internally (Phase 6A) for O(n log n) instead of O(n^2) list concat.
freeMetas :: Expr -> [Int]
freeMetas e = IntSet.toList (freeMetasSet e)

-- | IntSet variant of freeMetas for efficient accumulation.
freeMetasSet :: Expr -> IntSet.IntSet
freeMetasSet (Meta v) = IntSet.singleton v
freeMetasSet e = Prelude.foldl (\acc child -> acc `IntSet.union` freeMetasSet child) IntSet.empty (typeChildren e)

-- | Find all free metavars in the environment's varTypes
freeEnvVars :: TCEnv -> [Int]
freeEnvVars env = Prelude.concatMap freeMetas (Map.elems (varTypes env))

-- | Collect free rigid variable names from a type (for existential escape checking).
-- Uses Set internally (Phase 6A) for efficient accumulation.
-- Pi/Sigma binders shadow their bound name in the body.
freeRigidVars :: Expr -> [Name]
freeRigidVars e = Set.toList (freeRigidVarsSet e)

freeRigidVarsSet :: Expr -> Set.Set Name
freeRigidVarsSet (Id n)
  | not (Prelude.null n) && Prelude.head n >= 'a' && Prelude.head n <= 'z' = Set.singleton n
  | otherwise = Set.empty
freeRigidVarsSet (Pi (Just n) a b) = freeRigidVarsSet a `Set.union` Set.delete n (freeRigidVarsSet b)
freeRigidVarsSet (Sigma (Just n) a b) = freeRigidVarsSet a `Set.union` Set.delete n (freeRigidVarsSet b)
freeRigidVarsSet (Telescope fields) = freeRigidsInTelescope Set.empty fields
  where
    freeRigidsInTelescope _ [] = Set.empty
    freeRigidsInTelescope bound ((mn, fieldTy):rest) =
      (freeRigidVarsSet fieldTy `Set.difference` bound) `Set.union`
        freeRigidsInTelescope (maybe bound (`Set.insert` bound) mn) rest
freeRigidVarsSet e = Prelude.foldl (\acc child -> acc `Set.union` freeRigidVarsSet child) Set.empty (typeChildren e)

-- | Replace a Meta with an Expr throughout a type.
-- Uses mapTypeChildren for structural recursion (Phase 1).
replaceMeta :: Int -> Expr -> Expr -> Expr
replaceMeta v r = go
  where
    go (Meta v') | v == v' = r
    go e = mapTypeChildren go e

-- ============================================================================
-- GADT Type Refinement
-- ============================================================================

-- | Extract GADT type refinements from ExpandedCase pattern checks.
gadtRefine :: [Expr] -> TC [(Name, Expr)]
gadtRefine checks =
  withCompilerEnv (tcPure []) (\cenv ->
    let tagChecks = [(ct, scrut) | PatternGuard (PCheckTag ct) scrut <- checks]
        in case tagChecks of
             [] -> tcPure []
             ((ConsTag cname _, scrutExpr) : _) ->
               case lookupConstructor cname cenv of
                 Nothing -> tcPure []
                 Just (conLam, _) ->
                   let parentName = extractTypeName (lamType conLam)
                   in case Map.lookup parentName (types cenv) of
                        Nothing -> tcPure []
                        Just (SumType parentLam) ->
                          let typeParams = Prelude.map name (params parentLam)
                          -- Only apply GADT refinement when the constructor has a
                          -- non-default return type. For regular constructors like
                          -- Pair(a,b) : Pair(a,b), the return type trivially matches
                          -- the parent type and no refinement is needed. Applying
                          -- refinement to non-GADT constructors causes false type
                          -- errors when the function's type variables shadow the
                          -- constructor's type params.
                          in if Prelude.null typeParams || not (isGADTConstructor typeParams conLam)
                             then tcPure []
                             else gadtRefineWithParams typeParams conLam scrutExpr
                        _ -> tcPure [])

-- | Check if a constructor is a GADT constructor (has a non-default return type).
-- A default return type is `TypeName(a, b, ...)` where the args are exactly the
-- parent's type params in order. GADT constructors have more specific return types
-- like `TypeName(Int, b)` or `TypeName(a, a)`.
isGADTConstructor :: [Name] -> Lambda -> Bool
isGADTConstructor typeParams conLam =
  case lamType conLam of
    App (Id _) args ->
      -- Check if args are exactly the type params as Ids, in order
      not (Prelude.length args == Prelude.length typeParams
        && Prelude.and (Prelude.zipWith (\arg tp -> case arg of Id n -> n == tp; _ -> False) args typeParams))
    Id _ -> not (Prelude.null typeParams)  -- Nullary but has type params → GADT
    _ -> True  -- Complex return type → likely GADT

-- | Extract the type name from an expression
extractTypeName :: Expr -> Name
extractTypeName (App (Id n) _) = n
extractTypeName (Id n) = n
extractTypeName (Typed ty _) = extractTypeName ty
extractTypeName (LevelConstrained _ ty) = extractTypeName ty
extractTypeName _ = ""

-- | Perform GADT refinement.
-- T1.6: when the constructor's return type cannot unify with the scrutinee
-- type, the pattern is UNREACHABLE (absurd). Example: matching `VCons` against
-- a scrutinee of type `Vec(a, Z)` — the VCons return type is `Vec(a, Succ n)`
-- which cannot equal `Vec(a, Z)`. Emit a diagnostic instead of silently
-- ignoring the branch, because accepting the branch would let the programmer
-- extract a value that doesn't exist.
gadtRefineWithParams :: [Name] -> Lambda -> Expr -> TC [(Name, Expr)]
gadtRefineWithParams typeParams conLam scrutExpr =
  tcGet `tcBind` \st ->
    let start = nextMeta st
        branchNames = ["#$gadt_" ++ show (start + i) | i <- [0 .. Prelude.length typeParams - 1]]
        branchTerms = Prelude.map Id branchNames
        mapping = Prelude.zip typeParams branchTerms
        branchSet = Set.fromList branchNames
    in tcModify (\s -> s { nextMeta = nextMeta s + Prelude.length typeParams }) `tcBind` \_ ->
       gadtExprToTy mapping (lamType conLam) `tcBind` \constructorResult ->
       infer scrutExpr `tcBind` \scrutTy ->
       applySubst scrutTy `tcBind` \scrutTy' ->
         case matchGADTResult branchSet constructorResult scrutTy' of
           Left _ ->
             tcHardWarn (OtherError
               ("unreachable pattern: constructor "
                ++ lamName conLam
                ++ " has return type "
                ++ showTy constructorResult
                ++ " which cannot equal scrutinee type "
                ++ showTy scrutTy'))
             `tcBind` \_ -> tcPure []
           Right refinements -> tcPure refinements

-- | Match a constructor result containing branch-local rigid indices against
-- the scrutinee type. Constructor variables are solved from the scrutinee;
-- lowercase scrutinee indices are refined by constructor structure.
matchGADTResult :: Set.Set Name -> Expr -> Expr -> Either String [(Name, Expr)]
matchGADTResult branchNames patternTy actualTy =
  fmap (Map.toList . snd) (go Map.empty Map.empty patternTy actualTy)
  where
    go branchSubst refinements patternExpr actualExpr =
      let pattern' = applyNamedSubst branchSubst (strip patternExpr)
          actual' = strip actualExpr
      in case pattern' of
        Id branch | Set.member branch branchNames ->
          case Map.lookup branch branchSubst of
            Nothing -> Right (Map.insert branch actual' branchSubst, refinements)
            Just prior | prior == actual' -> Right (branchSubst, refinements)
            Just prior -> go branchSubst refinements prior actual'
        Id rigid | isLowercaseTypeVar rigid && not (Set.member rigid branchNames) ->
          refine rigid actual' branchSubst refinements
        _ -> case actual' of
          Id rigid | isLowercaseTypeVar rigid && not (Set.member rigid branchNames) ->
            refine rigid pattern' branchSubst refinements
          _ -> matchStructure branchSubst refinements pattern' actual'

    refine rigid replacement branchSubst refinements =
      case Map.lookup rigid refinements of
        Nothing -> Right (branchSubst, Map.insert rigid replacement refinements)
        Just prior | prior == replacement -> Right (branchSubst, refinements)
        Just prior -> go branchSubst refinements prior replacement

    matchStructure branchSubst refinements (App pf pas) (App af aas)
      | Prelude.length pas == Prelude.length aas =
          go branchSubst refinements pf af `bindEither` \(branchSubst', refinements') ->
            foldPairs branchSubst' refinements' (Prelude.zip pas aas)
    matchStructure branchSubst refinements
      (ConTuple (ConsTag pn _) pas) (ConTuple (ConsTag an _) aas)
      | pn == an && Prelude.length pas == Prelude.length aas =
          foldPairs branchSubst refinements (Prelude.zip pas aas)
    matchStructure branchSubst refinements (Id pn) (ConTuple (ConsTag an _) [])
      | pn == an = Right (branchSubst, refinements)
    matchStructure branchSubst refinements (ConTuple (ConsTag pn _) []) (Id an)
      | pn == an = Right (branchSubst, refinements)
    matchStructure branchSubst refinements pattern' actual'
      | pattern' == actual' = Right (branchSubst, refinements)
      | otherwise = Left "constructor and scrutinee indices differ"

    foldPairs branchSubst refinements [] = Right (branchSubst, refinements)
    foldPairs branchSubst refinements ((patternExpr, actualExpr):rest) =
      go branchSubst refinements patternExpr actualExpr `bindEither`
        \(branchSubst', refinements') -> foldPairs branchSubst' refinements' rest

    applyNamedSubst substitutions expr = Map.foldlWithKey'
      (\acc binder replacement -> substTyVar binder replacement acc) expr substitutions
    strip (Typed expr _) = strip expr
    strip (LevelConstrained _ expr) = strip expr
    strip expr = expr
    bindEither (Left err) _ = Left err
    bindEither (Right value) next = next value

-- | Convert a GADT return type expression, using fresh vars for type params.
gadtExprToTy :: [(Name, Expr)] -> Expr -> TC Expr
gadtExprToTy mapping (Id n) =
  case Prelude.lookup n mapping of
    Just tv -> tcPure tv
    Nothing -> tcPure (Id n)
gadtExprToTy mapping (App (Id n) args) =
  tcMapM (gadtExprToTy mapping) args `tcBind` \tyArgs ->
    tcPure (App (Id n) tyArgs)
gadtExprToTy mapping (Pi mn a b) =
  gadtExprToTy mapping a `tcBind` \ta ->
    gadtExprToTy mapping b `tcBind` \tb ->
      tcPure (Pi mn ta tb)
gadtExprToTy mapping (Telescope fields) =
  tcMapM (\(mn, e) -> gadtExprToTy mapping e `tcBind` \ty -> tcPure (mn, ty)) fields `tcBind` \fields' ->
    tcPure (Telescope fields')
gadtExprToTy mapping (NTuple fields) =
  tcMapM (\(mn, e) -> gadtExprToTy mapping e `tcBind` \ty -> tcPure (mn, ty)) fields `tcBind` \fields' ->
    tcPure (Telescope fields')
gadtExprToTy _ (U l) = tcPure (U l)
gadtExprToTy _ (Lit l) = tcPure (Lit l)
gadtExprToTy _ e = normalizeTypeExpr e

-- | Apply GADT refinements to the type environment.
applyGADTRefinements :: [(Name, Expr)] -> TCEnv -> TCEnv
applyGADTRefinements [] env = env
applyGADTRefinements refinements env =
  env { varTypes = Prelude.foldl
          (\types' branch -> Map.insert branch (U (LConst 0)) types')
          (Map.map applyRefs (varTypes env)) branchRigids }
  where
    applyRefs ty = Prelude.foldl (\t (n, r) -> substTyVar n r t) ty refinements
    branchRigids = nub
      [ n
      | (_, rhs) <- refinements
      , n <- freeTermNames rhs
      , "#$gadt_" `isPrefixOf` n
      ]

-- | A constructor guard narrows projections from that exact scrutinee for the
-- branch body. This is distinct from index refinement: even an ordinary sum
-- such as Either(a,b) needs the Left proof before slot 0 has type a rather
-- than the incompatible union of Left.a and Right.b.
applyConstructorNarrowings :: [Expr] -> TCEnv -> TCEnv
applyConstructorNarrowings checks env = env
  { constructorNarrowings = branchNarrowings ++ constructorNarrowings env }
  where
    branchNarrowings =
      [ (stripAllTypedExpr scrutinee, constructorName)
      | ExprConsTagCheck (ConsTag constructorName _) scrutinee <- checks
      ]

-- ============================================================================
-- Type-Level Normalization
-- ============================================================================

-- | Monadic variant of normalizeTy: applies substitution first (Phase 7B).
-- Precondition: envCompiler must be set in the TCEnv.
normalizeTyTC :: Expr -> TC Expr
normalizeTyTC ty =
  applySubst ty `tcBind` \ty' ->
    withCompilerEnv (tcPure ty') (\env -> tcPure (normalizeTy env ty'))

-- | Normalize a type expression with controlled declaration transparency.
-- Beta reduction is always available. Named iota/unfolding is restricted to
-- declarations admitted by the termination/purity pass.
normalizeTy :: Environment -> Expr -> Expr
normalizeTy env = normalForm
  where
    normalForm expr =
      let headNormal = normalizeTyWHNF env expr
      in case headNormal of
          App f args ->
            let rebuilt = App (normalForm f) (Prelude.map normalForm args)
                reduced = normalizeTyWHNF env rebuilt
            in if reduced == rebuilt then rebuilt else normalForm reduced
          Pi mn a b -> Pi mn (normalForm a) (normalForm b)
          Sigma mn a b -> Sigma mn (normalForm a) (normalForm b)
          Telescope fields -> Telescope (Prelude.map (\(mn, fieldTy) -> (mn, normalForm fieldTy)) fields)
          Exists binders payload -> Exists
            (Prelude.map (\v -> v { typ = normalForm (typ v) }) binders)
            (normalForm payload)
          RowExtend l t r -> RowExtend l (normalForm t) (normalForm r)
          EffType row t -> EffType (normalForm row) (normalForm t)
          SubtypeCoerce e fromTy toTy ->
            SubtypeCoerce (normalForm e) (normalForm fromTy) (normalForm toTy)
          LevelConstrained cs ty -> LevelConstrained cs (normalForm ty)
          other -> other

-- | Weak-head normalization used by conversion. Child types are forced only
-- when structural comparison demands them through recursive unification.
normalizeTyWHNF :: Environment -> Expr -> Expr
normalizeTyWHNF env = loop (128 :: Int)
  where
    loop 0 expr = expr
    loop fuel expr = case expr of
      Typed e _ -> loop (fuel - 1) e
      App (Function lam) args ->
        case betaApply lam args of
          Just reduced | reduced /= expr -> loop (fuel - 1) reduced
          _ -> expr
      App (Id name) args ->
        let reduced = tryReduce name args
        in if reduced == expr then expr else loop (fuel - 1) reduced
      _ -> expr

    betaApply lam args
      | Prelude.length args < Prelude.length (params lam) = Nothing
      | otherwise =
          let (accepted, rest) = Prelude.splitAt (Prelude.length (params lam)) args
              reduced = Prelude.foldl
                (\acc (param, arg) -> substTyVar (Surface.name param) arg acc)
                (body lam) (Prelude.zip (params lam) accepted)
          in Just (if Prelude.null rest then reduced else App reduced rest)

    tryReduce name argTys
        | Prelude.any containsCoercion argTys = App (Id name) argTys
        | Prelude.all isConcreteTy argTys =
            let argCLMs = Prelude.map (typeTermToNormalizationCLM env) argTys
                isTransparent key = Map.lookup key (conversionTransparent env) == Just True
                lookupFn n
                  | not (isTransparent n) = Nothing
                  | otherwise = lambdaToNormalizationCLM env <$> lookupLambda n env
                consLookup cn = lookupTypeOfConstructor cn env
                lookupInstanceFn funcNm args =
                    let typeNames = [t | Just t <- Prelude.map (inferTypePure consLookup) args]
                    in if Prelude.null typeNames then Nothing
                       else tryInstanceLookup funcNm typeNames
                tryInstance funcNm tns =
                    let base = mkInstanceKey funcNm tns Nothing
                        prefix = base ++ "\0"
                        allKeys = Map.keys (instanceLambdas env)
                        candidates = base : Prelude.filter (Data.List.isPrefixOf prefix) allKeys
                        lookupKey key
                          | not (isTransparent key) = Nothing
                          | otherwise = lambdaToNormalizationCLM env <$>
                              Map.lookup key (instanceLambdas env)
                    in firstJust lookupKey candidates
                tryInstanceLookup funcNm typeNames =
                    case tryInstance funcNm typeNames of
                        Just clm -> Just clm
                        Nothing ->
                            let tryKeys [] = Nothing
                                tryKeys (t:ts) = case tryInstance funcNm [t] of
                                  Just clm -> Just clm
                                  Nothing  -> tryKeys ts
                            in tryKeys (Data.List.nub typeNames)
                result = evalCLMPure lookupFn lookupInstanceFn 0 (CLMAPP (CLMID name) argCLMs)
            in case clmToExpr result of
                Just ty -> ty
                Nothing -> App (Id name) argTys
        | otherwise = App (Id name) argTys

    containsCoercion (SubtypeCoerce _ _ _) = True
    containsCoercion e = Prelude.any containsCoercion (typeChildren e)

    firstJust _ [] = Nothing
    firstJust f (x:xs) = case f x of
      Just value -> Just value
      Nothing -> firstJust f xs

-- | Encode a checked type-level term for the private pure normalizer.
--
-- This is deliberately not artifact lowering: it is called only by
-- 'normalizeTy', returns no program, is never stored in 'Environment', and
-- cannot be consumed by a target provider. Runtime artifacts are built only
-- from Stage-R by 'ElabToCLM'.
lambdaToNormalizationCLM :: Environment -> Lambda -> CLMLam
lambdaToNormalizationCLM env (Lambda _ _ Intrinsic _ _ _) = CLMLam [] CLMPRIMCALL
lambdaToNormalizationCLM env (Lambda _ _ Derive _ _ _) = CLMLam [] CLMPRIMCALL
lambdaToNormalizationCLM env lam =
    let lam' = stripAllTypedLambda lam
        bdy = body lam'
        ps = params lam'
    in case bdy of
        PatternMatches exs -> CLMLamCases (normalizationVars env ps)
          (Prelude.map (typeTermToNormalizationCLM env) exs)
        _ -> CLMLam (normalizationVars env ps)
          (typeTermToNormalizationCLM env bdy)

typeTermToNormalizationCLM :: Environment -> Expr -> CLMExpr
typeTermToNormalizationCLM _ UNDEFINED = CLMEMPTY
typeTermToNormalizationCLM env (Id name) =
    case lookupConstructor name env of
        Just (_, idx) -> CLMCON (ConsTag name idx) []
        Nothing -> CLMID name
typeTermToNormalizationCLM env (App f args) =
    let f' = stripTypedExpr f
        args' = Prelude.map stripTypedExpr args
    in case f' of
        Id name -> case lookupConstructor name env of
            Just (lam, idx) | Prelude.length args' == arity lam ->
                CLMCON (ConsTag name idx)
                  (Prelude.map (typeTermToNormalizationCLM env) args')
            _ -> CLMAPP (CLMID name)
              (Prelude.map (typeTermToNormalizationCLM env) args')
        _ -> CLMAPP (typeTermToNormalizationCLM env f')
          (Prelude.map (typeTermToNormalizationCLM env) args')
  where
    stripTypedExpr (Typed e _) = stripTypedExpr e
    stripTypedExpr e = e
typeTermToNormalizationCLM env (ConTuple ct fields) = CLMCON ct
  (Prelude.map (typeTermToNormalizationCLM env) fields)
typeTermToNormalizationCLM env (NTuple fields) = CLMTUPLE
  (Prelude.map (\(mn, ex) -> (mn, typeTermToNormalizationCLM env ex)) fields)
typeTermToNormalizationCLM env (SubtypeCoerce e _ _) = typeTermToNormalizationCLM env e
typeTermToNormalizationCLM env (LevelConstrained _ e) = typeTermToNormalizationCLM env e
typeTermToNormalizationCLM env (Function lam) = CLMLAM (lambdaToNormalizationCLM env lam)
typeTermToNormalizationCLM env (PatternMatches exs) = CLMAPP CLMEMPTY
  (Prelude.map (typeTermToNormalizationCLM env) exs)
typeTermToNormalizationCLM env (ExpandedCase checks ex _) = CLMCASE
  (Prelude.map (normalizationPatternCheck env) checks)
  (typeTermToNormalizationCLM env ex)
typeTermToNormalizationCLM _ (Lit l) = CLMLIT l
typeTermToNormalizationCLM _ (U l) = CLMU l
typeTermToNormalizationCLM env (RecFieldAccess ac e) = CLMFieldAccess ac
  (typeTermToNormalizationCLM env e)
typeTermToNormalizationCLM _ Intrinsic = CLMPRIMCALL
typeTermToNormalizationCLM env (Typed e _) = typeTermToNormalizationCLM env e
typeTermToNormalizationCLM _ (Pi _ _ _) = CLMEMPTY
typeTermToNormalizationCLM _ _ = CLMEMPTY

normalizationPatternCheck :: Environment -> Expr -> CLMPatternCheck
normalizationPatternCheck env (Typed e _) = normalizationPatternCheck env e
normalizationPatternCheck env (PatternGuard (PCheckTag ct) ex) =
  CLMCheckTag ct (typeTermToNormalizationCLM env ex)
normalizationPatternCheck env (PatternGuard (PCheckLit lit) ex) =
  CLMCheckLit lit (typeTermToNormalizationCLM env ex)
normalizationPatternCheck _ _ = CLMCheckTag (ConsTag "ERROR" (-1)) CLMEMPTY

normalizationVars :: Environment -> [Var] -> [(Name, CLMExpr)]
normalizationVars env = Prelude.map
  (\v -> (name v, typeTermToNormalizationCLM env (val v)))

-- | Convert CLMExpr → Expr (for reading back evaluation results).
clmToExpr :: CLMExpr -> Maybe Expr
clmToExpr (CLMCON (ConsTag name _) [])   = Just (Id name)
clmToExpr (CLMCON (ConsTag name _) args) = App (Id name) <$> mapM clmToExpr args
clmToExpr (CLMTUPLE fields) = NTuple <$> mapM (\(mn, ex) -> (,) mn <$> clmToExpr ex) fields
clmToExpr (CLMID "__Level")              = Just (Id "Level")
clmToExpr (CLMID name)                   = Just (Id name)
clmToExpr (CLMU l)                       = Just (U l)
clmToExpr (CLMLIT l)                     = Just (Lit l)
clmToExpr (CLMAPP f args)               = App <$> clmToExpr f <*> mapM clmToExpr args
clmToExpr (CLMIAP f args)               = App <$> clmToExpr f <*> mapM clmToExpr args
clmToExpr (CLMFieldAccess (nm, idx) e)  = RecFieldAccess (nm, idx) <$> clmToExpr e
clmToExpr CLMEMPTY                       = Nothing
clmToExpr _                              = Nothing

-- | Is an Expr fully concrete (no unification metavariables)?
-- Uses typeChildren for structural recursion (Phase 1).
isConcreteTy :: Expr -> Bool
isConcreteTy (Meta _) = False
isConcreteTy e = Prelude.all isConcreteTy (typeChildren e)

-- ============================================================================
-- Bidirectional Type Checking
-- ============================================================================

-- | Try an action, returning Nothing on failure
tcTry :: TC a -> TC (Maybe a)
tcTry action env st = case action env st of
  Left _        -> Right (Nothing, st)
  Right (a, st') -> Right (Just a, st')

-- | Try an action, returning Left errors on failure (preserves error info)
tcTryE :: TC a -> TC (Either [TCError] a)
tcTryE action env st = case action env st of
  Left errs      -> Right (Left errs, st)
  Right (a, st') -> Right (Right a, st')

-- | Lookup a variable in the local TCEnv, then in the compiler Environment
lookupVarType :: Name -> TC (Maybe Expr)
lookupVarType name =
  tcAsk `tcBind` \env ->
    case Map.lookup name (varTypes env) of
      Just ty -> tcPure (Just ty)
      Nothing -> case envCompiler env of
        Nothing -> tcPure Nothing
        Just cenv -> lookupFromCompilerEnv name cenv

lookupEffectOperationType :: Maybe Name -> Name -> TC (Maybe Expr)
lookupEffectOperationType qualifier operation =
  tcAsk `tcBind` \tcEnv ->
    case envCompiler tcEnv of
      Nothing -> tcPure Nothing
      Just cenv -> case Map.lookup operation (effectOps cenv) of
        Nothing -> tcPure Nothing
        Just operationIds ->
          resolveCandidates tcEnv cenv operationIds `tcBind` \candidates ->
            case candidates of
              [] -> tcPure Nothing
              [(_, rowLabel, effectTy, declaration, operationDecl)] ->
                operationType declaration effectTy operationDecl `tcBind` \functionTy ->
                  let row = RowExtend rowLabel effectTy RowEmpty
                  in tcPure (Just (mapResultType (mkComputationType row) functionTy))
              _ -> tcWarnOrFail (EffectError "TLC-EFFECT-0001"
                     (ambiguityMessage candidates)) `tcBind` \_ ->
                     tcPure Nothing
  where
    resolveCandidates tcEnv cenv operationIds =
      let ambient = Map.toList (effectLabelTypes tcEnv)
          declared =
            [ (operationId, label, effectTy, declaration, operationDecl)
            | operationId <- operationIds
            , Just declaration <- [Map.lookup (operationEffect operationId) (effectDecls cenv)]
            , operationDecl <- effectOperations declaration
            , lamName operationDecl == operationName operationId
            , (label, effectTy) <- ambient
            , effectTypeHead effectTy == Just (operationEffect operationId)
            ]
      in case qualifier of
        Just label ->
          case Map.lookup label (effectLabelTypes tcEnv) of
            Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0001"
              ("unknown effect row label '" ++ label ++ "' for operation " ++ operation))
                `tcBind` \_ -> tcPure []
            Just effectTy ->
              let matches =
                    [ (operationId, label, effectTy, declaration, operationDecl)
                    | operationId <- operationIds
                    , operationEffect operationId == maybe "" id (effectTypeHead effectTy)
                    , Just declaration <- [Map.lookup (operationEffect operationId) (effectDecls cenv)]
                    , operationDecl <- effectOperations declaration
                    , lamName operationDecl == operationName operationId
                    ]
              in tcPure matches
        Nothing | not (Prelude.null declared) -> tcPure declared
        Nothing -> tcMapM (freshCandidate cenv) operationIds `tcBind` \fresh ->
          tcPure (Maybe.mapMaybe id fresh)

    freshCandidate cenv operationId =
      case Map.lookup (operationEffect operationId) (effectDecls cenv) of
        Nothing -> tcPure Nothing
        Just declaration ->
          case [op | op <- effectOperations declaration,
                     lamName op == operationName operationId] of
            operationDecl:_ ->
              tcMapM (const freshMeta) (effectParameters declaration) `tcBind` \arguments ->
                let effectTy = case arguments of
                      [] -> Id (operationEffect operationId)
                      _ -> App (Id (operationEffect operationId)) arguments
                    label = defaultEffectLabel (operationEffect operationId)
                in tcPure (Just (operationId, label, effectTy, declaration, operationDecl))
            [] -> tcPure Nothing

    operationType declaration effectTy operationDecl =
      let effectArguments = case effectTy of
            App (Id _) arguments -> arguments
            _ -> []
          mapping = Prelude.zip (Prelude.map name (effectParameters declaration)) effectArguments
          substitute value = Prelude.foldl
            (\current (binder, argument) -> substTyVar binder argument current) value mapping
          instantiated = operationDecl
            { params = Prelude.map (\v -> v { typ = substitute (typ v) }) (params operationDecl)
            , lamType = substitute (lamType operationDecl)
            }
      in inferLamType instantiated `tcBind` \ty -> instantiate ty

    mapResultType transform (Pi binder domain codomain) =
      Pi binder domain (mapResultType transform codomain)
    mapResultType transform resultTy = transform resultTy

    defaultEffectLabel [] = "effect"
    defaultEffectLabel (first:rest) = Data.Char.toLower first : rest

    ambiguityMessage candidates =
      "operation '" ++ operation ++ "' is ambiguous; qualify it with one of: "
        ++ intercalate ", "
          [label ++ "." ++ operation | (_, label, _, _, _) <- candidates]

lookupHandlerType :: Name -> TC (Maybe Expr)
lookupHandlerType handlerName =
  tcAsk `tcBind` \tcEnv -> case envCompiler tcEnv of
    Nothing -> tcPure Nothing
    Just cenv -> case Map.lookup handlerName (effectHandlers cenv) of
      Nothing -> tcPure Nothing
      Just handlerInfo ->
        let resultTy = App (Id "__EffectHandler") [handlerEffectType handlerInfo]
            signature = Prelude.foldr
              (\parameter result -> Pi (Just (name parameter)) (typ parameter) result)
              resultTy (handlerParameters handlerInfo)
        in normalizeTypeExpr signature `tcBind` \normalized ->
             instantiateDeclarationScheme
               (lookupHandlerSchemeBinders handlerName cenv) normalized
               `tcBind` \instantiated ->
               tcPure (Just instantiated)

handlerEffectFromType :: Expr -> Maybe Expr
handlerEffectFromType (App (Id "__EffectHandler") [effectTy]) = Just effectTy
handlerEffectFromType (EffType _ valueTy) = handlerEffectFromType valueTy
handlerEffectFromType (Typed _ valueTy) = handlerEffectFromType valueTy
handlerEffectFromType (LevelConstrained _ valueTy) = handlerEffectFromType valueTy
handlerEffectFromType _ = Nothing

-- | Look up a name's type from the compiler environment
lookupFromCompilerEnv :: Name -> Environment -> TC (Maybe Expr)
lookupFromCompilerEnv name cenv =
  case lookupConstructor name cenv of
    Just (lam, _tag) -> inferLamType lam `tcBind` \ty ->
      instantiateDeclarationScheme
        (lookupConstructorSchemeBinders name cenv) ty
        `tcBind` \ty' -> tcPure (Just ty')
    Nothing ->
      case lookupParameterizedTypeKind name cenv of
        Just kind -> tcPure (Just kind)
        Nothing -> case lookupLambda name cenv of
          Just lam ->
            inferLamType lam `tcBind` \ty ->
              (if hasImplicit lam
               then emitStructConstraint name lam
               else tcPure ()) `tcBind` \_ ->
                -- Emit effect constraint if this function is an effect operation
                emitEffectConstraint name cenv `tcBind` \_ ->
                instantiateDeclarationScheme
                  (lookupTopLambdaSchemeBinders name cenv) ty
                  `tcBind` \ty' -> tcPure (Just ty')
          Nothing -> case lookupType name cenv of
            Just _ -> tcPure (Just (U (LConst 0)))
            Nothing -> tcPure Nothing
  where
    lookupParameterizedTypeKind typeName env =
      case lookupType typeName env of
        Just decl ->
          let declarationParams = case decl of
                SumType lam -> params lam
                Primitive lam -> params lam
                ClassDecl lam _ -> params lam
                OpaqueTy lam _ -> params lam
                _ -> []
          in case declarationParams of
              [] -> Nothing
              ps -> Just (Prelude.foldr (\v result -> Pi Nothing (typ v) result)
                    (U (LConst 0)) ps)
        Nothing -> Nothing

-- | Emit an effect constraint if the function is a known effect operation.
-- Looks up the function name in the effectOps reverse map.
emitEffectConstraint :: Name -> Environment -> TC ()
emitEffectConstraint funcName cenv =
  case Map.lookup funcName (effectOps cenv) of
    Just (operation:_) -> tcModify (\st -> st
      { constraints = CEffect (operationEffect operation) : constraints st })
    Nothing -> tcPure ()
    Just [] -> tcPure ()

-- | Emit a structure constraint for an implicit-param function
emitStructConstraint :: Name -> Lambda -> TC ()
emitStructConstraint funcName lam =
  case params lam of
    (Var _ (Implicit implTy) _ : _) ->
      emitStructConstraintFromType funcName implTy
    _ -> tcPure ()

emitStructConstraintFromType :: Name -> Expr -> TC ()
emitStructConstraintFromType methodName implTy =
  case implTy of
    -- Tagged: Implicit (NamedRef (App (Id "Semigroup") [Id "a"]) "Additive")
    NamedRef (App (Id structName) typeArgs) tag ->
      tcMapM normalizeTypeExpr typeArgs `tcBind` \tyArgs ->
        tcModify (\st -> st { constraints = CStructure structName (Just tag) tyArgs (Just methodName) : constraints st })
    NamedRef (Id structName) tag ->
      tcModify (\st -> st { constraints = CStructure structName (Just tag) [] (Just methodName) : constraints st })
    -- Untagged: Implicit (App (Id "Eq") [Id "a"])
    App (Id structName) typeArgs ->
      tcMapM normalizeTypeExpr typeArgs `tcBind` \tyArgs ->
        tcModify (\st -> st { constraints = CStructure structName Nothing tyArgs (Just methodName) : constraints st })
    Id structName ->
      tcModify (\st -> st { constraints = CStructure structName Nothing [] (Just methodName) : constraints st })
    _ -> tcPure ()

-- | Convert a Lambda's signature to a type (params → return type).
-- For implicit-param lambdas, wraps in Pi (Just n) (U (LConst 0)) for type params.
-- Preserves parameter names as Pi (Just name) for dependent types.
inferLamType :: Lambda -> TC Expr
inferLamType lam =
  let (implVars, ps) = let (imps, rest) = span isImplicitVar (params lam)
                        in (Prelude.map name imps, rest)
      retExpr = lamType lam
  in tcMapM (\(Var nm tp _) -> normalizeTypeExpr tp `tcBind` \ty -> tcPure (nm, ty)) ps `tcBind` \namedParams ->
       normalizeTypeExpr retExpr `tcBind` \retTy ->
         let piTy = Prelude.foldr (\(nm, ty) acc ->
               if nm == "" || nm == "_"
               then Pi Nothing ty acc
               else Pi (Just nm) ty acc) retTy namedParams
         in tcPure (Prelude.foldr (\n t -> Pi (Just n) (U (LConst 0)) t) piTy implVars)

-- | Extract type variable names from implicit params
extractImplicitTypeVars :: Lambda -> [Name]
extractImplicitTypeVars lam =
  Prelude.map name (takeWhile isImplicitVar (params lam))

-- | Infer the universe level of a type expression.
-- Returns the Level such that the type lives in U(level).
-- For non-type expressions or unknowns, defaults to LConst 0.
inferUniverse :: Expr -> TC Level
inferUniverse expr =
  infer expr `tcBind` \ty ->
    applySubst ty `tcBind` \ty' ->
      case ty' of
        U l -> tcPure l
        _   -> tcPure (LConst 0)  -- default: assume Type-level

-- | Resolve field type from constructor definitions for parameterized types.
-- Given a RecFieldAccess on a type like Pair(Int, Bool), looks up the constructor
-- fields and substitutes type arguments to produce the concrete field type.
resolveConstructorField :: Name -> Int -> Expr -> Expr -> TC Expr
resolveConstructorField fieldName idx base eTy =
  resolveConstructorFieldInfo fieldName idx base eTy `tcBind` \(_, fieldTy) -> tcPure fieldTy

resolveConstructorFieldInfo :: Name -> Int -> Expr -> Expr -> TC (Int, Expr)
resolveConstructorFieldInfo fieldName idx base eTy =
  tcAsk `tcBind` \checkerEnv ->
  withCompilerEnv fallback (\cenv ->
    let typeName = extractTypeName eTy
        typeArgs = extractTypeArgs eTy
        narrowedConstructor = Prelude.lookup
          (stripAllTypedExpr base) (constructorNarrowings checkerEnv)
    in case Map.lookup typeName (classDecls cenv) of
      Just classMeta -> resolveClassField classMeta
      Nothing -> case Map.lookup typeName (types cenv) of
        Just (SumType parentLam) ->
          let typeParams = Prelude.map Surface.name (params parentLam)
          in case body parentLam of
            Constructors constrs ->
              resolveFieldFromConstrs fieldName idx base typeName typeParams typeArgs
                (selectNarrowedConstructors narrowedConstructor constrs)
            _ -> fallback  -- non-sum type body, field access not applicable
        _ -> fallback)  -- type not found in env
  where
    fallback = freshMeta `tcBind` \fieldTy -> tcPure (idx, fieldTy)
    resolveClassField classMeta =
      let fields = cmAllFields classMeta
          resolvedIndex = if fieldName /= ""
            then Map.lookup fieldName (cmFieldIndices classMeta)
            else if idx >= 0 && idx < Prelude.length fields then Just idx else Nothing
      in case resolvedIndex of
        Just fieldIndex | fieldIndex < Prelude.length fields ->
          normalizeTypeExpr (typ (fields !! fieldIndex)) `tcBind` \fieldTy ->
            tcPure (fieldIndex, fieldTy)
        _ -> case Map.lookup fieldName (cmMethods classMeta) of
          Nothing -> fallback
          Just method -> resolveClassMethod method
    resolveClassMethod method =
      let receiverType = stripTypeAnnotations eTy
          instantiated = instantiateClassSelf (extractTypeName receiverType) method
      in inferLamType instantiated `tcBind` applySubst `tcBind` \methodType ->
           case methodType of
             Pi receiverBinder declaredReceiver callableType ->
               subtype receiverType declaredReceiver `tcBind` \_ ->
                 tcTry (definitionallyEqual receiverType declaredReceiver) `tcBind` \same ->
                   let acceptedReceiver = case same of
                         Just _ -> stripAllTypedExpr base
                         Nothing -> SubtypeCoerce (stripAllTypedExpr base)
                           receiverType declaredReceiver
                       resultType = substituteDependentTail receiverBinder
                         acceptedReceiver callableType
                   in tcPure (idx, resultType)
             _ -> tcWarnOrFail (OtherError
                    ("instance method '" ++ fieldName
                      ++ "' has no receiver parameter")) `tcBind` \_ -> fallback
    stripTypeAnnotations expression = case expression of
      Typed _ annotation -> stripTypeAnnotations annotation
      LevelConstrained _ inner -> stripTypeAnnotations inner
      other -> other
    extractTypeArgs (App _ args) = args
    extractTypeArgs (Typed ty _) = extractTypeArgs ty
    extractTypeArgs (LevelConstrained _ ty) = extractTypeArgs ty
    extractTypeArgs _ = []

    selectNarrowedConstructors Nothing constructors = constructors
    selectNarrowedConstructors (Just constructorName) constructors =
      Prelude.filter ((== constructorName) . lamName) constructors

-- | Resolve a constructor field against the actual indexed result type. For a
-- GADT branch this solves constructor-local indices first, so projecting the
-- tail of `Vec(a, Succ(n))` yields `Vec(a, n)`.
resolveFieldFromConstrs :: Name -> Int -> Expr -> Name -> [Name] -> [Expr] -> [Lambda] -> TC (Int, Expr)
resolveFieldFromConstrs fieldName idx base typeName typeParams typeArgs constrs =
  let actualResult = if Prelude.null typeArgs
        then Id typeName
        else App (Id typeName) typeArgs
      candidates = Maybe.mapMaybe (fieldCandidate actualResult) constrs
  in tcMapM (\(fieldIndex, fields) ->
       resolveTelescopeField "" fieldIndex base fields `tcBind` normalizeTypeExpr `tcBind` \fieldTy ->
         tcPure (fieldIndex, fieldTy)) candidates
       `tcBind` \normalized ->
       case normalized of
         [] -> freshMeta `tcBind` \fieldTy -> tcPure (idx, fieldTy)
         first:rest
           | Prelude.all (== first) rest -> tcPure first
           | otherwise -> freshMeta `tcBind` \fieldTy -> tcPure (idx, fieldTy)
  where
    fieldCandidate actualResult constructor = do
      fieldIndex <- selectFieldIndex constructor
      mapping <- matchConstructorResult typeParams (lamType constructor) actualResult
      let mappedFields =
            [ (Just (name field), Prelude.foldl
                (\fieldTy (binder, argument) -> substTyVar binder argument fieldTy)
                (typ field) mapping)
            | field <- params constructor
            ]
      pure (fieldIndex, mappedFields)

    selectFieldIndex constructor
      | fieldName /= "" =
          case [i | (i, field) <- zip [0..] (params constructor), Surface.name field == fieldName] of
            fieldIndex:_ -> Just fieldIndex
            [] -> Nothing
      | idx < Prelude.length (params constructor) = Just idx
      | otherwise = Nothing

matchConstructorResult :: [Name] -> Expr -> Expr -> Maybe [(Name, Expr)]
matchConstructorResult variables patternTy actualTy =
  fmap Map.toList (go Map.empty (strip patternTy) (strip actualTy))
  where
    variableSet = Set.fromList variables
    go mapping (Id variable) actual
      | Set.member variable variableSet =
          case Map.lookup variable mapping of
            Nothing -> Just (Map.insert variable actual mapping)
            Just prior | prior == actual -> Just mapping
            Just _ -> Nothing
    go mapping (App patternHead patternArgs) (App actualHead actualArgs)
      | Prelude.length patternArgs == Prelude.length actualArgs =
          go mapping patternHead actualHead >>= \mapping' ->
            foldPairs mapping' (Prelude.zip patternArgs actualArgs)
    go mapping (ConTuple (ConsTag pn _) patternArgs) (ConTuple (ConsTag an _) actualArgs)
      | pn == an && Prelude.length patternArgs == Prelude.length actualArgs =
          foldPairs mapping (Prelude.zip patternArgs actualArgs)
    go mapping (Id pn) (ConTuple (ConsTag an _) []) | pn == an = Just mapping
    go mapping (ConTuple (ConsTag pn _) []) (Id an) | pn == an = Just mapping
    go mapping patternExpr actualExpr
      | patternExpr == actualExpr = Just mapping
      | otherwise = Nothing

    foldPairs mapping [] = Just mapping
    foldPairs mapping ((patternExpr, actualExpr):rest) =
      go mapping patternExpr actualExpr >>= \mapping' -> foldPairs mapping' rest
    strip (Typed expr _) = strip expr
    strip (LevelConstrained _ expr) = strip expr
    strip expr = expr

-- | Find a field type in constructors by name (if non-empty) or by index.
findField :: Name -> Int -> [Lambda] -> Maybe Expr
findField fieldName idx constrs
  -- Named field access: search all constructors for matching field name
  | fieldName /= "" =
    let allFields = Prelude.concatMap (\c -> params c) constrs
    in case Prelude.filter (\v -> Surface.name v == fieldName) allFields of
         (v:_) -> Just (typ v)
         []    -> Nothing
  -- Positional field access: only resolve when all constructors that have this
  -- index agree on the field type. Otherwise it's ambiguous (e.g., Leaf.0:a vs
  -- Branch.0:Tree(a)) and we return Nothing to let the TC use freshMeta.
  | otherwise =
    let candidates = Prelude.filter (\c -> idx < Prelude.length (params c)) constrs
        fieldTypes = Prelude.map (\c -> typ (params c !! idx)) candidates
    in case fieldTypes of
      []    -> Nothing
      (t:ts) | Prelude.all (== t) ts -> Just t  -- All agree
      _     -> Nothing  -- Ambiguous — different types at same index

-- | Resolve a projection from a canonical telescope. Before moving to each
-- later field, substitute the preceding binder with a projection from the
-- same tuple value. This makes the result of projecting a dependent field
-- mention the actual preceding components, not an out-of-scope binder name.
resolveTelescopeField :: Name -> Int -> Expr -> [(Maybe Name, Expr)] -> TC Expr
resolveTelescopeField fieldName requestedIndex base fields =
  resolveTelescopeFieldInfo fieldName requestedIndex base fields `tcBind` \(_, fieldTy) ->
    tcPure fieldTy

-- Return both the stable slot and its dependent type. Keeping the resolved
-- slot in elaborated field-access nodes is what lets later IRs erase labels
-- without guessing layout from global declarations.
resolveTelescopeFieldInfo :: Name -> Int -> Expr -> [(Maybe Name, Expr)] -> TC (Int, Expr)
resolveTelescopeFieldInfo fieldName requestedIndex base = go 0
  where
    go _ [] = tcFail (MissingField (if fieldName == "" then show requestedIndex else fieldName))
    go current ((mn, fieldTy):rest)
      | selects current mn = tcPure (current, fieldTy)
      | otherwise =
          let projection = RecFieldAccess (maybe "" id mn, current) base
              rest' = case mn of
                Just binder -> case substTyVar binder projection (Telescope rest) of
                  Telescope substituted -> substituted
                  _ -> rest
                Nothing -> rest
          in go (current + 1) rest'

    selects current mn
      | fieldName /= "" = mn == Just fieldName
      | otherwise = current == requestedIndex

resolveRowFieldInfo :: Name -> Expr -> Maybe (Int, Expr)
resolveRowFieldInfo requested = go 0
  where
    go index (RowExtend label fieldTy rest)
      | requested == label = Just (index, fieldTy)
      | otherwise = go (index + 1) rest
    go _ _ = Nothing

-- | Resolve a nominal existential declaration and instantiate any public type
-- parameters. Hidden binders remain explicit until introduction/elimination.
lookupExistentialType :: Environment -> Expr -> Maybe ([Var], Expr)
lookupExistentialType cenv requestedTy = do
  (typeName, typeArgs) <- typeHead requestedTy
  SumType declaration <- Map.lookup typeName (types cenv)
  Exists hidden payload <- pure (body declaration)
  let publicParams = params declaration
  if Prelude.length publicParams /= Prelude.length typeArgs
    then Nothing
    else
      let publicSubst expr = Prelude.foldl
            (\acc (param, arg) -> substTyVar (name param) arg acc)
            expr
            (Prelude.zip publicParams typeArgs)
          hidden' = Prelude.map (\v -> v { typ = publicSubst (typ v) }) hidden
      in Just (hidden', publicSubst payload)
  where
    typeHead (Id n) = Just (n, [])
    typeHead (App (Id n) args) = Just (n, args)
    typeHead (Typed ty _) = typeHead ty
    typeHead (LevelConstrained _ ty) = typeHead ty
    typeHead _ = Nothing

resolveExistentialType :: Expr -> TC (Maybe ([Var], Expr))
resolveExistentialType requestedTy =
  withCompilerEnv (tcPure Nothing) (\cenv -> tcPure (lookupExistentialType cenv requestedTy))

-- | Expand a nominal single-constructor product to its canonical ordered
-- telescope. Public type arguments are substituted before dependent fields
-- are checked left to right.
lookupNominalProductFields :: Environment -> Expr -> Maybe [(Maybe Name, Expr)]
lookupNominalProductFields cenv requestedTy = do
  (typeName, typeArgs) <- typeHead requestedTy
  SumType declaration <- Map.lookup typeName (types cenv)
  Constructors [constructor] <- pure (body declaration)
  let publicParams = params declaration
  if Prelude.length publicParams /= Prelude.length typeArgs
    then Nothing
    else
      let mapping = Prelude.zip (Prelude.map name publicParams) typeArgs
          applyMapping expr = Prelude.foldl
            (\acc (binder, argument) -> substTyVar binder argument acc)
            expr mapping
      in Just
          [ (Just (name field), applyMapping (typ field))
          | field <- params constructor
          ]
  where
    typeHead (Id n) = Just (n, [])
    typeHead (App (Id n) args) = Just (n, args)
    typeHead (Typed ty _) = typeHead ty
    typeHead (LevelConstrained _ ty) = typeHead ty
    typeHead _ = Nothing

resolveNominalProductFields :: Expr -> TC (Maybe [(Maybe Name, Expr)])
resolveNominalProductFields requestedTy =
  withCompilerEnv (tcPure Nothing) (\cenv -> tcPure (lookupNominalProductFields cenv requestedTy))

-- | Create inference metavariables for hidden witnesses and substitute them
-- through the payload type left-to-right. These witnesses are compile-time
-- terms; the runtime package contains only the payload.
instantiateExistentialPayload :: [Var] -> Expr -> TC (Expr, [Expr])
instantiateExistentialPayload hidden payload = go [] hidden
  where
    applyMapping mapping expr = Prelude.foldl
      (\acc (binder, witness) -> substTyVar binder witness acc) expr mapping
    go mapping [] =
      normalizeTypeExpr (applyMapping mapping payload) `tcBind` \payloadTy ->
        tcPure (payloadTy, Prelude.map snd mapping)
    go mapping (binder:rest) =
      normalizeTypeExpr (applyMapping mapping (typ binder)) `tcBind` \kind ->
        inferUniverse kind `tcBind` \_ ->
          freshMeta `tcBind` \witness ->
            go (mapping ++ [(name binder, witness)]) rest

validateExistentialWitnesses :: [Expr] -> TC ()
validateExistentialWitnesses witnesses =
  tcMapM applySubst witnesses `tcBind` \resolved ->
    let unresolved = Prelude.concatMap freeMetas resolved
    in if Prelude.null unresolved
       then tcPure ()
       else tcWarnOrFail (OtherError
         "ambiguous existential witness: payload does not determine every hidden type")

checkExistentialIntroduction :: Expr -> [Var] -> Expr -> TC ()
checkExistentialIntroduction expr hidden payload =
  instantiateExistentialPayload hidden payload `tcBind` \(payloadTy, witnesses) ->
    check expr payloadTy `tcBind` \_ -> validateExistentialWitnesses witnesses

checkExistentialIntroductionElab :: Expr -> Expr -> [Var] -> Expr -> TC Expr
checkExistentialIntroductionElab expr expectedTy hidden payload =
  instantiateExistentialPayload hidden payload `tcBind` \(payloadTy, witnesses) ->
    checkElab expr payloadTy `tcBind` \expr' ->
      validateExistentialWitnesses witnesses `tcBind` \_ ->
        tcMapM applySubst witnesses `tcBind` \resolvedWitnesses ->
          tcPure (Typed (ExistentialPack resolvedWitnesses expr' expectedTy) expectedTy)

-- | Skolemize a package for one lexical unpack scope. Multi-witness packages
-- receive generated names after the source-visible first witness; all names
-- participate in escape checking.
prepareExistentialOpen :: Expr -> Name -> TC (Maybe (Expr, [(Name, Expr)], [Name]))
prepareExistentialOpen packageTy sourceWitness =
  resolveExistentialType packageTy `tcBind` \mInfo ->
    case mInfo of
      Nothing -> tcPure Nothing
      Just ([], _) -> tcWarnOrFail (OtherError
          "unpack requires a type with at least one hidden existential witness")
        `tcBind` \_ -> tcPure Nothing
      Just (hidden, payload) ->
        tcGet `tcBind` \st ->
          let generated = ["#$exists_" ++ show (nextMeta st + i) | i <- [1 .. Prelude.length hidden - 1]]
              openNames = sourceWitness : generated
              mapping = Prelude.zip (Prelude.map name hidden) (Prelude.map Id openNames)
              applyMapping expr = Prelude.foldl
                (\acc (binder, witness) -> substTyVar binder witness acc) expr mapping
              kinds = Prelude.zipWith (\openName binder -> (openName, applyMapping (typ binder))) openNames hidden
              payloadTy = applyMapping payload
          in tcModify (\s -> s { nextMeta = nextMeta s + Prelude.length hidden }) `tcBind` \_ ->
               normalizeTypeExpr payloadTy `tcBind` \payloadTy' ->
                 tcPure (Just (payloadTy', kinds, openNames))

checkExistentialEscape :: [Name] -> Expr -> TC Expr
checkExistentialEscape skolems resultTy =
  applySubst resultTy `tcBind` \resultTy' ->
    let escaped = Set.toList (freeTermNamesSet resultTy' `Set.intersection` Set.fromList skolems)
    in if Prelude.null escaped
       then tcPure resultTy'
       else tcWarnOrFail (OtherError
          ("existential witness escapes unpack scope: " ++ intercalate ", " escaped))
          `tcBind` \_ -> tcPure resultTy'

checkProposition :: Expr -> TC ()
checkProposition proposition =
  infer proposition `tcBind` \propositionTy ->
    applySubst propositionTy `tcBind` \resolvedTy ->
      case resolvedTy of
        Id "Bool" -> tcPure ()
        U _ -> tcPure ()
        _ -> tcWarnOrFail (OtherError
              ("law expression is not a proposition or Bool: " ++ showTy resolvedTy))

inferFieldAccess :: Expr -> TC Expr
inferFieldAccess (RecFieldAccess (fieldName, idx) e) =
  infer e `tcBind` \eTy ->
    applySubst eTy `tcBind` \eTy' ->
      case eTy' of
        Telescope fields ->
          tcTry (resolveTelescopeField fieldName idx e fields) `tcBind` \result ->
            case result of
              Just ty -> tcPure ty
              Nothing -> resolveConstructorField fieldName idx e eTy'
        RowExtend _ _ _ ->
          case resolveRowFieldInfo fieldName eTy' of
            Just (_, ty) -> tcPure ty
            Nothing -> tcTry (rowExtract fieldName eTy') `tcBind` \result ->
              case result of
                Just (ty, _) -> tcPure ty
                Nothing -> resolveConstructorField fieldName idx e eTy'
        _ -> resolveConstructorField fieldName idx e eTy'
inferFieldAccess expression = infer expression

-- | Synthesize/infer the type of an expression
infer :: Expr -> TC Expr
-- Literals
infer (Lit (LInt _))    = tcPure (Id "Int")
infer (Lit (LFloat _))  = tcPure (Id "Float64")
infer (Lit (LString _)) = tcPure (Id "String")
infer (Lit (LChar _))   = tcPure (Id "Char")
infer (Lit (LInt8 _))   = tcPure (Id "Int8")
infer (Lit (LInt16 _))  = tcPure (Id "Int16")
infer (Lit (LInt32 _))  = tcPure (Id "Int32")
infer (Lit (LInt64 _))  = tcPure (Id "Int64")
infer (Lit (LWord8 _))  = tcPure (Id "UInt8")
infer (Lit (LWord16 _)) = tcPure (Id "UInt16")
infer (Lit (LWord32 _)) = tcPure (Id "UInt32")
infer (Lit (LWord64 _)) = tcPure (Id "UInt64")
infer (Lit (LFloat32 _)) = tcPure (Id "Float32")
infer (Lit (LList []))  = freshMeta `tcBind` \a -> tcPure (App (Id "List") [a])
infer (Lit (LList (x:_))) = infer x `tcBind` \ty -> tcPure (App (Id "List") [ty])

-- Variables / Identifiers
infer (Id name) =
  tcAsk `tcBind` \tcEnv ->
    case Map.lookup name (varTypes tcEnv) of
      Just ty -> instantiate ty
      Nothing -> lookupHandlerType name `tcBind` \handlerTy ->
        case handlerTy of
          Just ty -> tcPure ty
          Nothing -> lookupEffectOperationType Nothing name `tcBind` \effectTy ->
            case effectTy of
              Just ty -> tcPure ty
              Nothing -> lookupFromCompiler name tcEnv
  where
    lookupFromCompiler name' tcEnv = case envCompiler tcEnv of
      Just cenv -> lookupFromCompilerEnv name' cenv `tcBind` \mty ->
        case mty of
          Just ty -> instantiate ty
          Nothing -> unbound
      Nothing -> unbound
    -- Module loading remains tolerant here; strict artifact checks reject any
    -- unresolved operation or ordinary identifier later in the pass.
    unbound
      | name == "resume" = tcWarnOrFail (EffectError "TLC-EFFECT-0004"
          "resume is only available inside a resumable handler operation clause")
          `tcBind` \_ -> freshMeta
      | otherwise = tcWarn (UnboundVar name) `tcBind` \_ -> freshMeta

-- Typed expression: e : T
infer (Typed e tExpr) =
  normalizeTypeExpr tExpr `tcBind` \ty ->
    check e ty `tcBind` \_ ->
      tcPure ty

-- Class constructor: ClassName.new(args)
infer (App (RecFieldAccess ("new", _) (Id className)) args) =
  tcAsk `tcBind` \env ->
    case envCompiler env of
      Nothing -> tcMapM infer args `tcBind` \_ -> tcPure (Id className)
      Just cenv -> case lookupClass className cenv of
        Nothing -> tcMapM infer args `tcBind` \_ -> tcPure (Id className)
        Just cm
          | cmModifier cm == ClassAbstract ->
            tcWarnOrFail (OtherError $ "Cannot instantiate abstract class " ++ className)
              `tcBind` \_ -> tcPure (Id className)
          | otherwise ->
            let expected = Prelude.length (cmAllFields cm)
                actual = Prelude.length args
            in (if expected /= actual
                then tcWarnOrFail (ArityMismatch expected actual)
                else tcPure ()) `tcBind` \_ ->
              tcMapM infer args `tcBind` \_ ->
                tcPure (Id className)

-- Function application: f(args)
-- Resume is checked at its lexical application site. A former declaration-level
-- pre-scan rechecked arguments outside action/lambda binders, so a correctly
-- scoped value could be reported as unbound. Keeping the diagnostic here gives
-- it the same environment and effect-row accounting as every other call.
infer (App (Id "resume") [argument]) =
  infer (Id "resume") `tcBind` \resumeFunction ->
    applySubst resumeFunction `tcBind` \resolvedResume ->
      case resolvedResume of
        Pi _ expectedResult handlerResult ->
          infer argument `tcBind` \argumentComputation ->
            let (argumentRow, actualResult) = splitComputationType argumentComputation
            in tcTry (subtype actualResult expectedResult) `tcBind` \accepted ->
                 case accepted of
                   Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0004"
                     ("resume expects " ++ showTy expectedResult ++ ", got "
                       ++ showTy actualResult)) `tcBind` \_ ->
                     let (resultRow, resultType) = splitComputationType handlerResult
                     in rowUnion argumentRow resultRow `tcBind` \combined ->
                          tcPure (mkComputationType combined resultType)
                   Just _ ->
                     let (resultRow, resultType) = splitComputationType handlerResult
                     in rowUnion argumentRow resultRow `tcBind` \combined ->
                          tcPure (mkComputationType combined resultType)
        _ -> tcWarnOrFail (EffectError "TLC-EFFECT-0004"
          "resume is not bound to a continuation function") `tcBind` \_ -> freshMeta
infer (App (Id sequencing) [value, Function continuation])
  | sequencing == "effectBind" || sequencing == "effectSeq" =
      infer value `tcBind` \valueComputation ->
        let (valueRow, valueTy) = splitComputationType valueComputation
            binders = params continuation
        in case binders of
          [binder] ->
            let extend env = env
                  { varTypes = Map.insert (name binder) valueTy (varTypes env) }
            in tcLocal extend (infer (body continuation)) `tcBind` \restComputation ->
                 let (restRow, restTy) = splitComputationType restComputation
                 in rowUnion valueRow restRow `tcBind` \combined ->
                      tcPure (mkComputationType combined restTy)
          _ -> tcWarnOrFail (ArityMismatch 1 (Prelude.length binders)) `tcBind` \_ -> freshMeta
infer (App qualified@(RecFieldAccess (operation, _) (Id label)) args) =
  tcAsk `tcBind` \tcEnv ->
    if Map.member label (varTypes tcEnv)
    then infer qualified `tcBind` \functionTy ->
      applySubst functionTy `tcBind` \functionTy' -> inferApp functionTy' args
    else lookupEffectOperationType (Just label) operation `tcBind` \resolved ->
      case resolved of
        Just functionTy -> inferApp functionTy args
        Nothing -> infer qualified `tcBind` \functionTy ->
          applySubst functionTy `tcBind` \functionTy' -> inferApp functionTy' args
infer (App (Id "downcast") [targetExpr, valueExpr]) =
  normalizeTypeExpr targetExpr `tcBind` \targetTy ->
    infer valueExpr `tcBind` \sourceTy ->
      checkDowncastTypes sourceTy targetTy `tcBind` \_ ->
        tcPure (App (Id "Maybe") [targetTy])
infer (App (Id methodName) args) =
  tcAsk `tcBind` \tcEnv ->
    case envCompiler tcEnv of
      Just compilerEnv -> case structureMethodRootCandidates compilerEnv methodName of
        candidates@(_:_:_) -> inferOverloadedStructureMethod methodName args candidates
        _ -> infer (Id methodName) `tcBind` \functionTy ->
          applySubst functionTy `tcBind` \functionTy' -> inferApp functionTy' args
      Nothing -> infer (Id methodName) `tcBind` \functionTy ->
        applySubst functionTy `tcBind` \functionTy' -> inferApp functionTy' args
infer (App f args) =
  infer f `tcBind` \fTy ->
    applySubst fTy `tcBind` \fTy' ->
      inferApp fTy' args

-- Constructor tuple: Tag(args) — with GADT support
infer (ConTuple (ConsTag name _tag) args) =
  tcAsk `tcBind` \env ->
    case envCompiler env of
      Nothing -> freshMeta
      Just cenv -> case lookupConstructor name cenv of
        Nothing -> freshMeta
        Just (lam, _) ->
          let ps = params lam
          in if Prelude.length ps /= Prelude.length args
             then tcWarnOrFail (ArityMismatch (Prelude.length ps) (Prelude.length args)) `tcBind` \_ -> freshMeta
             else
               let parentName = extractTypeName (lamType lam)
                   mParentLam = case Map.lookup parentName (types cenv) of
                                  Just (SumType pl) -> Just pl
                                  _ -> Nothing
                   typeParams = case mParentLam of
                                  Just pl -> Prelude.map Surface.name (params pl)
                                  Nothing -> []
               in if Prelude.null typeParams
                  then
                    tcMapM (\(Var _ tp _, arg) -> normalizeTypeExpr tp `tcBind` \pty -> infer arg `tcBind` \aty ->
                      tcTry (unify pty aty) `tcBind` \result ->
                        case result of
                          Just _  -> tcPure ()
                          Nothing -> tcWarnOrFail (Mismatch pty aty))
                      (Prelude.zip ps args) `tcBind` \_ ->
                    normalizeTypeExpr (lamType lam)
                  else
                    tcMapM (\_ -> freshMeta) typeParams `tcBind` \freshVars ->
                    let mapping = Prelude.zip typeParams freshVars
                    in tcMapM (\(Var _ tp _, arg) ->
                         gadtExprToTy mapping tp `tcBind` \pty ->
                           infer arg `tcBind` \aty ->
                             tcTry (unify pty aty) `tcBind` \result ->
                               case result of
                                 Just _  -> tcPure ()
                                 Nothing -> tcWarnOrFail (Mismatch pty aty))
                         (Prelude.zip ps args) `tcBind` \_ ->
                       gadtExprToTy mapping (lamType lam)

-- Every tuple literal synthesizes one type-level telescope with the same
-- arity and labels. Singleton tuples remain singleton tuples.
infer (NTuple fields) =
  tcMapM (\(mn, e) -> infer e `tcBind` \ty -> tcPure (mn, ty)) fields `tcBind` \typedFields ->
    tcPure (Telescope typedFields)

-- Function definition (source info set inside inferLambda)
infer (Function lam) = inferLambda lam
infer (Action lam) = inferLambda lam

-- Pattern matches: infer every branch, require one value type, and union rows.
infer (PatternMatches cases) =
  tcMapM infer cases `tcBind` combineBranchComputationTypes

-- CaseOf: bind pattern variables before inferring body
infer (CaseOf pats bodyExpr _si) =
  let bindings = [(Surface.name v, typ v) | v <- pats, Surface.name v /= "", Surface.name v /= "_"]
  in tcMapM (\(n, tpExpr) -> normalizeTypeExpr tpExpr `tcBind` \ty -> tcPure (n, ty)) bindings `tcBind` \typedBindings ->
       let extendEnv env = env { varTypes = Prelude.foldl (\m (n,t) -> Map.insert n t m) (varTypes env) typedBindings }
       in tcLocal extendEnv (infer bodyExpr)

-- ExpandedCase: apply GADT refinements (Phase 5: set source info)
-- Only update tcSourceInfo when si is a real source position (not SourceInteractive).
-- SourceInteractive comes from desugared IfThenElse/LetIn — overwriting with it would
-- lose the enclosing function's source info, producing <interactive>:0:0 in errors.
infer (ExpandedCase checks bodyExpr si) =
  let updateSi env = case si of
        SourceInteractive -> env
        _                 -> env { tcSourceInfo = Just si }
      narrow = applyConstructorNarrowings checks
  in tcLocal updateSi $
    gadtRefine checks `tcBind` \refinements ->
      if Prelude.null refinements
      then tcLocal narrow (infer bodyExpr)
      else tcLocal (applyGADTRefinements refinements . narrow) (infer bodyExpr)

-- Statements
infer (Statements stmts) =
  tcMapM infer stmts `tcBind` combineSequentialComputationTypes

-- Unary/Binary ops
infer (UnaryOp name e) = infer (App (Id name) [e])
infer (BinaryOp name e1 e2) = infer (App (Id name) [e1, e2])

-- Universe
infer (U l) = tcPure (U (levelSucc l))

-- Sum types
infer (SumType lam) =
  if Prelude.null (params lam)
  then tcPure (U (LConst 0))
  else
    tcMapM (\(Var _ tp _) -> normalizeTypeExpr tp) (params lam) `tcBind` \paramKinds ->
    let kind = Prelude.foldr (\k acc -> Pi Nothing k acc) (U (LConst 0)) paramKinds
    in tcPure kind

-- Structure definitions
infer (Structure _ _) = tcPure (U (LConst 0))

-- Primitives
infer (Primitive _) = tcPure (U (LConst 0))

-- Instance, Intrinsic, etc.
infer (Instance _ _ _ _ _) = tcPure (Id "Unit")
infer Intrinsic = freshMeta
infer Derive = freshMeta
infer UNDEFINED = freshMeta

-- Pi type expression: universe is max of domain and codomain universes
infer (Pi mn domTy codTy) =
  inferUniverse domTy `tcBind` \domLevel ->
    inferUniverse codTy `tcBind` \codLevel ->
      tcPure (U (levelMax domLevel codLevel))

-- A telescope is formed left-to-right. Each named field is available as a
-- term in every later field type, which is the defining dependency rule.
infer (Telescope fields) = inferTelescopeUniverse fields (LConst 0)
  where
    inferTelescopeUniverse [] level = tcPure (U level)
    inferTelescopeUniverse ((mn, fieldTy):rest) level =
      normalizeTypeExpr fieldTy `tcBind` \fieldTy' ->
        inferUniverse fieldTy' `tcBind` \fieldLevel ->
          let next = inferTelescopeUniverse rest (levelMax level fieldLevel)
          in case mn of
              Just binder -> tcLocal (\env -> env { varTypes = Map.insert binder fieldTy' (varTypes env) }) next
              Nothing -> next

-- Existential formation mirrors a telescope, except every binder is hidden
-- from clients after the declaration boundary.
infer (Exists binders payload) = inferExists binders (LConst 0)
  where
    inferExists [] level =
      inferUniverse payload `tcBind` \payloadLevel -> tcPure (U (levelMax level payloadLevel))
    inferExists (v:vs) level =
      normalizeTypeExpr (typ v) `tcBind` \kind ->
        inferUniverse kind `tcBind` \kindLevel ->
          tcLocal (\env -> env { varTypes = Map.insert (name v) kind (varTypes env) })
            (inferExists vs (levelMax level kindLevel))

-- Binary Sigma remains an admissible mathematical view, but immediately
-- delegates formation to the canonical two-field telescope.
infer (Sigma mn a b) = infer (Telescope [(mn, a), (Nothing, b)])

-- If-then-else
infer (IfThenElse cond thenE elseE) =
  infer cond `tcBind` \conditionTy ->
    infer thenE `tcBind` \thenTy ->
      infer elseE `tcBind` \elseTy ->
        combineConditionalComputationTypes conditionTy thenTy elseTy

-- Let-in
infer (LetIn binds bodyExpr) = inferLetBindsAndBody binds bodyExpr

-- Existential elimination introduces a rigid witness and a payload binding for
-- exactly the body scope, then rejects any result type that mentions it.
infer (Unpack package witnessName payloadName bodyExpr) =
  infer package `tcBind` \packageTy ->
    prepareExistentialOpen packageTy witnessName `tcBind` \opened ->
      case opened of
        Nothing -> tcWarnOrFail (OtherError
            ("cannot unpack non-existential type " ++ showTy packageTy))
          `tcBind` \_ -> freshMeta
        Just (payloadTy, witnessKinds, skolems) ->
          let extend env = env { varTypes =
                Map.insert payloadName payloadTy
                  (Prelude.foldl (\m (n, kind) -> Map.insert n kind m)
                    (varTypes env) witnessKinds) }
          in tcLocal extend (infer bodyExpr) `tcBind` \resultTy ->
               checkExistentialEscape skolems resultTy
infer (ExistentialPack _ _ resultTy) = tcPure resultTy

-- PropEq, Implies, Law. A proposition declaration is checked, not assumed:
-- equality operands share one type and implication connects propositions (or
-- Bool through the standard proposition bridge).
infer (PropEq lhs rhs) =
  infer lhs `tcBind` \lhsTy ->
    check rhs lhsTy `tcBind` \_ -> tcPure (U (LConst 0))
infer (Implies premise conclusion) =
  checkProposition premise `tcBind` \_ ->
    checkProposition conclusion `tcBind` \_ -> tcPure (U (LConst 0))
infer (Law _ _) = tcPure (Id "Unit")

-- Repr, ReprCast
infer (Repr _ _ _ _ _) = tcPure (Id "Unit")
infer (ReprCast e tp) =
  infer e `tcBind` \sourceTy ->
    applySubst sourceTy `tcBind` \resolvedSourceTy ->
      normalizeTypeExpr tp `tcBind` \targetTy ->
        tcAsk `tcBind` \env ->
          case envCompiler env of
            Just cenv | isClassType targetTy cenv ->
              tcWarnOrFail (OtherError "'as' selects repr evidence and cannot downcast classes; use downcast(TargetClass, value)")
                `tcBind` \_ -> tcPure targetTy
            Just cenv -> case resolveReprCast resolvedSourceTy targetTy cenv of
              Right _ -> tcPure targetTy
              Left message -> tcWarnOrFail (OtherError
                  ("repr conversion rejected: " ++ message)) `tcBind` \_ -> tcPure targetTy
            Nothing -> tcWarnOrFail (OtherError
                "repr conversion cannot be resolved without a compiler environment")
              `tcBind` \_ -> tcPure targetTy
  where
    isClassType (Id n) cenv = Map.member n (classDecls cenv)
    isClassType _ _ = False
infer (SubtypeCoerce e fromTy toTy) =
  check e fromTy `tcBind` \_ ->
    subtype fromTy toTy `tcBind` \_ ->
      tcPure toTy
infer (LevelConstrained cs ty) =
  tcMapM_ recordLevelConstraint cs `tcBind` \_ -> infer ty
infer (Value v _) = normalizeTypeExpr (typ v)

-- Record type expression: universe is max of all field type universes
infer (RecordType fields _isOpen) =
  if Prelude.null fields
  then tcPure (U (LConst 0))
  else
    tcMapM (\(_, fTy) -> inferUniverse fTy) fields `tcBind` \levels ->
      tcPure (U (Prelude.foldl1 levelMax levels))

-- A qualified effect operation is also a first-class effectful function.  It
-- must use the same row-label resolution as a direct qualified call; treating
-- it as an ordinary record projection loses both the operation identity and
-- its effect row before higher-order elaboration.
infer access@(RecFieldAccess (operation, _) (Id label)) =
  tcAsk `tcBind` \tcEnv ->
    let isOperation = case envCompiler tcEnv of
          Just cenv -> Map.member operation (effectOps cenv)
          Nothing -> False
    in if Map.member label (varTypes tcEnv) || not isOperation
       then inferFieldAccess access
       else lookupEffectOperationType (Just label) operation `tcBind` \resolved ->
         case resolved of
           Just functionTy -> tcPure functionTy
           Nothing -> inferFieldAccess access
infer access@RecFieldAccess{} = inferFieldAccess access

-- Array literal
infer (ArrayLit []) = freshMeta `tcBind` \a -> tcPure (App (Id "Array") [a])
infer (ArrayLit (x:_)) = infer x `tcBind` \ty -> tcPure (App (Id "Array") [ty])

-- Module system nodes
infer (ModuleDecl _) = tcPure (Id "Unit")
infer (Import _ _ _) = tcPure (Id "Unit")
infer (Open _) = tcPure (Id "Unit")
infer (Export _ _) = tcPure (Id "Unit")
infer (PrivateDecl e) = infer e
infer (OpaqueTy _ _) = tcPure (U (LConst 0))
infer (TargetBlock _ _) = tcPure (Id "Unit")
infer (TargetSwitch _) = tcPure (Id "Unit")

-- Effect system nodes
infer (EffectDecl _ _ _ _) = tcPure (Id "Unit")
infer (HandlerDecl _ _ _ _ _) = tcPure (Id "Unit")
infer (HandlerReturn _ _) = tcPure (Id "Unit")
infer (HandlerFinally _) = tcPure (Id "Unit")
infer (HandleWith computation installations) =
  validateInstallationTelescope installations `tcBind` \_ ->
    inferHandleInstallations computation installations
-- Handler override at call site: func [overrides] (args) — infer the inner call
infer (OverrideApp func _overrides args) = infer (App func args)
infer (ActionBlock stmts) =
  tcMapM inferActionStmt stmts `tcBind` combineSequentialComputationTypes
infer (EffType rowExpr resExpr) = tcPure (U (LConst 0))

-- Implicit, Binding, Constructors, etc.
infer (Implicit e) = infer e
infer (Binding v) = normalizeTypeExpr (typ v)
infer (Constructors _) = tcPure (U (LConst 0))
infer (ERROR msg) = tcWarnOrFail (OtherError $ "ERROR node: " ++ msg) `tcBind` \_ -> freshMeta

-- Catch-all
infer e =
  tcWarnOrFail (OtherError $ "Cannot infer type: " ++ showExprBrief e)
    `tcBind` \_ -> freshMeta

validateInstallationTelescope :: [(Maybe Name, Expr)] -> TC ()
validateInstallationTelescope installations =
  case installations of
    [] -> invalid "a handler installation telescope cannot be empty"
    [(Nothing, _)] -> tcPure ()
    _ | Prelude.all (Maybe.isJust . fst) installations ->
          let labels = [label | (Just label, _) <- installations]
              duplicates = labels \\ nub labels
          in case duplicates of
            duplicate:_ -> invalid
              ("handler installation label '" ++ duplicate ++ "' appears more than once")
            [] -> tcPure ()
      | otherwise -> invalid
          "a grouped handler installation must name every telescope field"
  where
    invalid message = tcWarnOrFail (EffectError "TLC-EFFECT-0003" message)

inferHandleInstallations :: Expr -> [(Maybe Name, Expr)] -> TC Expr
inferHandleInstallations computation [] = infer computation
inferHandleInstallations computation ((requestedLabel, handler):rest) =
  infer handler `tcBind` \handlerComputation ->
    let (handlerRow, handlerValueTy) = splitComputationType handlerComputation
    in case handlerEffectFromType handlerValueTy of
      Nothing -> tcWarnOrFail (OtherError
        ("handle expects an effect handler, got " ++ showTy handlerValueTy)) `tcBind` \_ ->
          freshMeta
      Just handledEffect ->
        provisionalInstallationLabel requestedLabel handledEffect `tcBind` \provisionalLabel ->
          tcLocal (installEffectLabel provisionalLabel handledEffect)
            (inferHandleInstallations computation rest) `tcBind` \compTy ->
              applySubst compTy `tcBind` \compTy' ->
                let (computationRow, resultTy) = splitComputationType compTy'
                in subtractInstallation requestedLabel computationRow handledEffect
                    `tcBind` \(_, residual) ->
                      rowUnion handlerRow residual `tcBind` \combined ->
                        inferHandlerReturnType handler handledEffect resultTy combined

provisionalInstallationLabel :: Maybe Name -> Expr -> TC Name
provisionalInstallationLabel (Just label) _ = tcPure label
provisionalInstallationLabel Nothing effectTy =
  tcAsk `tcBind` \env ->
    let matching =
          [label | (label, candidate) <- Map.toList (effectLabelTypes env),
                   effectTypeHead candidate == effectTypeHead effectTy]
    in tcPure $ case matching of
      label:_ -> label
      [] -> maybe "effect" defaultEffectLabel (effectTypeHead effectTy)
  where
    defaultEffectLabel [] = "effect"
    defaultEffectLabel (first:rest) = Data.Char.toLower first : rest

installEffectLabel :: Name -> Expr -> TCEnv -> TCEnv
installEffectLabel label effectTy env = env
  { effectLabelTypes = Map.insert label effectTy (effectLabelTypes env) }

subtractInstallation :: Maybe Name -> Expr -> Expr -> TC (Name, Expr)
subtractInstallation Nothing row handledEffect = rowSubtractEffect row handledEffect
subtractInstallation (Just label) row handledEffect =
  tcTry (rowExtract label row) `tcBind` \selected ->
    case selected of
      Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0003"
        ("handler installation label '" ++ label
          ++ "' is not present in computation row " ++ showRow row)) `tcBind` \_ ->
            tcPure (label, row)
      Just (selectedEffect, residual) ->
        tcTry (definitionallyEqual selectedEffect handledEffect) `tcBind` \matches ->
          case matches of
            Just _ -> tcPure (label, residual)
            Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0003"
              ("handler for " ++ showTy handledEffect ++ " cannot handle row label '"
                ++ label ++ "' whose contract is " ++ showTy selectedEffect)) `tcBind` \_ ->
                  tcPure (label, residual)

inferHandlerReturnType :: Expr -> Expr -> Expr -> Expr -> TC Expr
inferHandlerReturnType handlerExpr handledEffect inputTy residualRow =
  tcAsk `tcBind` \tcEnv -> case envCompiler tcEnv >>= resolveSource of
    Nothing -> tcPure (mkComputationType residualRow inputTy)
    Just (handlerInfo, substitutions) ->
      let members = Prelude.map (substituteTerms substitutions) (handlerMembers handlerInfo)
          returns = [(binder, value) | HandlerReturn binder value <- members]
          finalizers = [value | HandlerFinally value <- members]
          effectName = Maybe.fromMaybe "" (effectTypeHead handledEffect)
          declaration = envCompiler tcEnv >>= \compilerEnv ->
            Map.lookup effectName (effectDecls compilerEnv)
          operationNames = maybe [] (Prelude.map lamName . effectOperations) declaration
          helpers = [member | member <- members, isHandlerLocal operationNames member]
          operationMembers = [operation | Function operation <- members,
            lamName operation `Prelude.elem` operationNames]
          inferReturn = case returns of
            [] -> tcPure (RowEmpty, inputTy)
            [(binder, value)] ->
              tcLocal (\env -> env
                { varTypes = Map.insert (name binder) inputTy (varTypes env) })
                (infer value) `tcBind` \returnTy ->
                  tcPure (splitComputationType returnTy)
            _ -> tcWarnOrFail (EffectError "TLC-EFFECT-0005"
                "handler declares return more than once")
              `tcBind` \_ -> tcPure (RowEmpty, inputTy)
          inferFinalizers [] = tcPure RowEmpty
          inferFinalizers [value] = infer value `tcBind` \finalizerTy ->
            let (row, valueTy) = splitComputationType finalizerTy
            in subtype valueTy (Id "Unit") `tcBind` \_ -> tcPure row
          inferFinalizers _ = tcWarnOrFail (EffectError "TLC-EFFECT-0005"
            "handler declares finally more than once") `tcBind` \_ -> tcPure RowEmpty
      in inferHandlerLocals helpers RowEmpty $ \localRow ->
           inferReturn `tcBind` \(returnRow, outputTy) ->
             inferFinalizers finalizers `tcBind` \finalizerRow ->
               inferOperationRows declaration operationMembers outputTy `tcBind` \operationRow ->
                 tcFoldM rowUnion residualRow
                   [localRow, returnRow, finalizerRow, operationRow] `tcBind` \combined ->
                     tcPure (mkComputationType combined outputTy)
  where
    resolveSource cenv = case handlerExpr of
      Id handlerName -> case Map.lookup handlerName (effectHandlers cenv) of
        Just info -> Just (info, [])
        Nothing -> Nothing
      App (Id handlerName) arguments -> do
        info <- Map.lookup handlerName (effectHandlers cenv)
        pure (info, Prelude.zip (Prelude.map name (handlerParameters info)) arguments)
      Typed value _ -> case value of
        Id handlerName -> case Map.lookup handlerName (effectHandlers cenv) of
          Just info -> Just (info, [])
          Nothing -> Nothing
        App (Id handlerName) arguments -> do
          info <- Map.lookup handlerName (effectHandlers cenv)
          pure (info, Prelude.zip (Prelude.map name (handlerParameters info)) arguments)
        _ -> Nothing
      _ -> Nothing

    substituteTerms substitutions expression = Prelude.foldl
      (\current (binder, replacement) ->
        traverseExpr (\node -> case node of
          Id candidate | candidate == binder -> replacement
          other -> other) current)
      expression substitutions

    inferHandlerLocals [] accumulated continuation = continuation accumulated
    inferHandlerLocals (Function helper:rest) accumulated continuation
      | Prelude.null (params helper) =
          infer (body helper) `tcBind` \helperComputation ->
            let (helperRow, helperType) = splitComputationType helperComputation
            in rowUnion accumulated helperRow `tcBind` \combined ->
                 tcLocal (insertValueBinding (lamName helper) helperType)
                   (inferHandlerLocals rest combined continuation)
      | otherwise = inferLambda helper `tcBind` \helperType ->
          tcLocal (insertValueBinding (lamName helper) helperType)
            (inferHandlerLocals rest accumulated continuation)
    inferHandlerLocals (Value variable value:rest) accumulated continuation =
      infer value `tcBind` \localComputation ->
        let (localRow, localType) = splitComputationType localComputation
        in rowUnion accumulated localRow `tcBind` \combined ->
             tcLocal (insertValueBinding (name variable) localType)
               (inferHandlerLocals rest combined continuation)
    inferHandlerLocals (_:rest) accumulated continuation =
      inferHandlerLocals rest accumulated continuation

    isHandlerLocal operationNames (Function helper) =
      lamName helper `Prelude.notElem` operationNames
    isHandlerLocal _ Value{} = True
    isHandlerLocal _ _ = False

    inferOperationRows Nothing _ _ = tcPure RowEmpty
    inferOperationRows (Just declaration) implementations outputType =
      let effectArguments = case effectTypeApplication handledEffect of
            Just (_, arguments) -> arguments
            Nothing -> []
          effectMapping = Prelude.zip
            (Prelude.map name (effectParameters declaration)) effectArguments
      in tcMapM (inferOperationRow declaration effectMapping outputType)
           implementations `tcBind` \rows -> tcFoldM rowUnion RowEmpty rows

    inferOperationRow declaration effectMapping outputType implementation =
      case [operation | operation <- effectOperations declaration,
                        lamName operation == lamName implementation] of
        [] -> tcPure RowEmpty
        operation:_ ->
          withOperationBindings effectMapping operation implementation $ \mapping ->
            let expectedOperationResult = substituteEffectTerms mapping
                  (lamType operation)
                resumeType = Pi Nothing expectedOperationResult outputType
                inferBody = case body implementation of
                  Intrinsic -> tcPure RowEmpty
                  UNDEFINED -> tcPure RowEmpty
                  implementationBody -> infer implementationBody `tcBind` \bodyComputation ->
                    let (bodyRow, bodyType) = splitComputationType bodyComputation
                    in tcTry (subtype bodyType outputType) `tcBind` \accepted ->
                      case accepted of
                        Just _ -> tcPure bodyRow
                        Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0003"
                          ("handler operation " ++ lamName implementation
                            ++ " returns " ++ showTy bodyType
                            ++ ", but this installation returns "
                            ++ showTy outputType)) `tcBind` \_ -> tcPure bodyRow
            in case effectResumptionMode declaration of
                ResumptionAbort -> inferBody
                _ -> tcLocal (insertValueBinding "resume" resumeType) inferBody

    withOperationBindings initialMapping operation implementation continuation =
      if Prelude.length (params operation) /= Prelude.length (params implementation)
      then tcFail (EffectError "TLC-EFFECT-0003"
        ("handler operation " ++ lamName implementation
          ++ " has incompatible parameter arity"))
      else go initialMapping (params operation) (params implementation)
      where
        go mapping [] [] = continuation mapping
        go mapping (expected:expectedRest) (actual:actualRest) =
          let expectedType = substituteEffectTerms mapping
                (unwrapImplicit (typ expected))
              nextMapping
                | name expected == "" || name expected == "_" = mapping
                | otherwise = (name expected, Id (name actual)) : mapping
          in normalizeTypeExpr expectedType `tcBind` \normalizedExpected ->
               tcLocal (insertValueBinding (name actual) normalizedExpected)
                 (go nextMapping expectedRest actualRest)
        go _ _ _ = tcFail (EffectError "TLC-EFFECT-0003"
          "internal handler operation arity mismatch")

-- | Apply a function type to arguments
inferApp :: Expr -> [Expr] -> TC Expr
inferApp functionTy arguments = go RowEmpty functionTy arguments
  where
    go accumulated ty [] =
      let (resultRow, resultTy) = splitComputationType ty
      in rowUnion accumulated resultRow `tcBind` \combined ->
           tcPure (mkComputationType combined resultTy)
    go accumulated (Pi binder paramTy retTy) (argument:rest) =
      inferArgument argument paramTy `tcBind` \(argumentRow, acceptedTy, acceptedTerm) ->
        tcWithContext "argument of application" (subtype acceptedTy paramTy) `tcBind` \_ ->
          rowUnion accumulated argumentRow `tcBind` \accumulated' ->
            let substituted = substituteDependentTail binder acceptedTerm retTy
            in withCompilerEnv (tcPure substituted)
                (\env -> tcPure (normalizeTy env substituted)) `tcBind` \retTy' ->
                  applySubst retTy' `tcBind` \retTy'' ->
                    go accumulated' retTy'' rest
    go accumulated (Meta variable) remaining =
      inferArguments remaining `tcBind` \(argumentRows, argumentTypes) ->
        freshMeta `tcBind` \retTy ->
          let inferredFunction = Prelude.foldr (\a b -> Pi Nothing a b) retTy argumentTypes
          in bind variable inferredFunction `tcBind` \_ ->
               rowUnion accumulated argumentRows `tcBind` \combined ->
                 tcPure (mkComputationType combined retTy)
    go accumulated ty@(Id n) remaining
      | not (Prelude.null n) && Data.Char.isLower (Prelude.head n) =
          inferArguments remaining `tcBind` \(argumentRows, argumentTypes) ->
            freshMeta `tcBind` \retTy ->
              let inferredFunction = Prelude.foldr (\a b -> Pi Nothing a b) retTy argumentTypes
              in tcTry (unify ty inferredFunction) `tcBind` \_ ->
                   rowUnion accumulated argumentRows `tcBind` \combined ->
                     tcPure (mkComputationType combined retTy)
    go accumulated ty remaining =
      inferArguments remaining `tcBind` \(argumentRows, _) ->
        let isConcrete = case ty of
              Id n -> not (Prelude.null n) && Data.Char.isUpper (Prelude.head n)
              App (Id n) _ -> not (Prelude.null n) && Data.Char.isUpper (Prelude.head n)
              U _ -> True
              _ -> False
            problem = OtherError $ "Cannot apply non-function type '" ++ showTy ty
              ++ "' to " ++ show (Prelude.length remaining) ++ " argument(s)"
            report = if isConcrete then tcHardWarn problem else tcWarnOrFail problem
        in report `tcBind` \_ -> freshMeta `tcBind` \retTy ->
             rowUnion accumulated argumentRows `tcBind` \combined ->
               tcPure (mkComputationType combined retTy)

    inferArgument argument@(Function _) expectedTy =
      checkElab argument expectedTy `tcBind` \accepted ->
        tcPure (RowEmpty, expectedTy, stripAccepted accepted)
    inferArgument argument@(Lit (LVec _)) expectedTy =
      check argument expectedTy `tcBind` \_ ->
        tcPure (RowEmpty, expectedTy, argument)
    inferArgument argument@(Lit (LString _)) expectedTy =
      checkElab argument expectedTy `tcBind` \accepted ->
        tcPure (RowEmpty, expectedTy, stripAccepted accepted)
    inferArgument argument expectedTy =
      tcTry (infer argument) `tcBind` \inferred ->
        case inferred of
          Just computationTy ->
            let (row, valueTy) = splitComputationType computationTy
            in tcPure (row, valueTy, argument)
          Nothing -> checkElab argument expectedTy `tcBind` \accepted ->
            tcPure (RowEmpty, expectedTy, stripAccepted accepted)

    inferArguments values =
      tcMapM (\value -> infer value `tcBind` \computationTy ->
        let (row, valueTy) = splitComputationType computationTy
        in tcPure (row, valueTy)) values `tcBind` \parts ->
          tcFoldM (\combined (row, _) -> rowUnion combined row) RowEmpty parts `tcBind` \rows ->
            tcPure (rows, Prelude.map snd parts)

    stripAccepted (Typed value _) = stripAccepted value
    stripAccepted value = value

type StructureMethodCandidate = (Name, Lambda, Lambda)

-- Resolve unrelated same-named algebra members by checking each declared
-- signature from the same inference state. Only a candidate that accepts the
-- complete argument telescope without adding a recovery error is admissible.
-- The selected structure constraint is then resolved by the ordinary evidence
-- engine; overload selection does not bypass coherence.
inferOverloadedStructureMethod :: Name -> [Expr] -> [StructureMethodCandidate]
                               -> TC Expr
inferOverloadedStructureMethod methodName arguments candidates =
  selectUniqueStructureMethod methodName
    [ (structureName,
        instantiateStructureMethodCandidate structureLambda signature
          `tcBind` \(functionTy, structureArgs) ->
            inferApp functionTy arguments `tcBind` \resultTy ->
              ensureConcreteStructureCandidate structureName methodName
                structureArgs `tcBind` \_ ->
              emitSelectedStructureConstraint structureName methodName
                structureArgs `tcBind` \_ ->
                  tcPure resultTy)
    | (structureName, structureLambda, signature) <- candidates
    ]

inferOverloadedStructureMethodElab :: Name -> [Expr]
                                   -> [StructureMethodCandidate]
                                   -> TC (Expr, Expr)
inferOverloadedStructureMethodElab methodName arguments candidates =
  selectUniqueStructureMethod methodName
    [ (structureName,
        instantiateStructureMethodCandidate structureLambda signature
          `tcBind` \(functionTy, structureArgs) ->
            inferAppElab (Typed (Id methodName) functionTy)
              functionTy arguments `tcBind` \result ->
                ensureConcreteStructureCandidate structureName methodName
                  structureArgs `tcBind` \_ ->
                emitSelectedStructureConstraint structureName methodName
                  structureArgs `tcBind` \_ ->
                    tcPure result)
    | (structureName, structureLambda, signature) <- candidates
    ]

selectUniqueStructureMethod :: Name -> [(Name, TC a)] -> TC a
selectUniqueStructureMethod methodName attempts env st =
  let initialErrorCount = Prelude.length (tcErrors st)
      successes =
        [ (structureName, value, nextState)
        | (structureName, attempt) <- attempts
        , Right (value, nextState) <- [attempt env st]
        , Prelude.length (tcErrors nextState) == initialErrorCount
        ]
      candidateNames = Prelude.map fst attempts
      failure message = tcFail (OtherError message) env st
  in case successes of
      [(_, value, nextState)] -> Right (value, nextState)
      [] -> failure ("no matching algebra method '" ++ methodName
        ++ "' among " ++ intercalate ", " candidateNames)
      _ -> failure ("ambiguous algebra method '" ++ methodName
        ++ "'; matching owners: "
        ++ intercalate ", " [owner | (owner, _, _) <- successes])

instantiateStructureMethodCandidate :: Lambda -> Lambda -> TC (Expr, [Expr])
instantiateStructureMethodCandidate structureLambda signature =
  tcMapM (\variable -> freshMeta `tcBind` \meta -> tcPure (variable, meta))
    typeVariables `tcBind` \bindings ->
      let signature' = Prelude.foldl substituteSignature signature bindings
          structureArgs =
            [ Maybe.fromMaybe (Id variable) (Prelude.lookup variable bindings)
            | variable <- Prelude.map name (params structureLambda)
            ]
      in inferLamType signature' `tcBind` \functionTy ->
           tcPure (functionTy, structureArgs)
  where
    valueBinderNames = Prelude.map name (params signature)
    signatureTypes = lamType signature : Prelude.map typ (params signature)
    freeSignatureVariables =
      [ variable
      | variable <- Set.toAscList
          (Set.unions (Prelude.map collectFreeTypeVarIds signatureTypes))
      , isLowercaseTypeVar variable
      , variable `Prelude.notElem` valueBinderNames
      ]
    typeVariables = nub
      (Prelude.map name (params structureLambda) ++ freeSignatureVariables)

    substituteSignature lambda (variable, replacement) = lambda
      { params = Prelude.map
          (\parameter -> parameter
            { typ = substTyVar variable replacement (typ parameter) })
          (params lambda)
      , lamType = substTyVar variable replacement (lamType lambda)
      }

-- Signature matching alone cannot distinguish Textual.slice(Array(a), ...)
-- from Indexable.slice(Array(a), ...): both unify structurally, but only the
-- latter has concrete evidence. Keep unresolved generic candidates for lexical
-- requirements and reject only a fully closed candidate whose evidence is
-- definitely absent.
ensureConcreteStructureCandidate :: Name -> Name -> [Expr] -> TC ()
ensureConcreteStructureCandidate structureName methodName structureArgs =
  tcMapM applySubst structureArgs `tcBind` \resolvedArgs ->
    if not (Prelude.all isClosedStructureArgument resolvedArgs)
    then tcPure ()
    else tcAsk `tcBind` \checkerEnv ->
      case envCompiler checkerEnv of
        Nothing -> tcPure ()
        Just compilerEnv -> case resolveEvidence structureName resolvedArgs
                                   Nothing compilerEnv of
          EvidenceMissing -> tcFail (OtherError
            ("no evidence for overloaded member " ++ structureName ++ "."
              ++ methodName))
          _ -> tcPure ()
  where
    isClosedStructureArgument argument =
      isConcreteTy argument
        && Set.null (Set.filter isLowercaseTypeVar
          (collectFreeTypeVarIds argument))

emitSelectedStructureConstraint :: Name -> Name -> [Expr] -> TC ()
emitSelectedStructureConstraint structureName methodName structureArgs =
  tcModify (\state -> state
    { constraints = CStructure structureName Nothing structureArgs
        (Just methodName) : constraints state
    })

-- | Infer type of a Lambda definition
inferLambda :: Lambda -> TC Expr
inferLambda lam =
  let ps = case params lam of
        (Var _ (Implicit _) _):rest -> rest
        p -> p
      selfName = lamName lam
      ctx = if selfName /= "" then "function '" ++ selfName ++ "'" else "anonymous lambda"
      -- Always set source info from the lambda so errors report the right location
      setSrcInfo env = case lamSrcInfo lam of
        SourceInteractive -> env
        si -> env { tcSourceInfo = Just si }
  in tcLocal setSrcInfo $ tcWithContext ctx (
    tcMapM (\(Var n tp _) ->
       normalizeTypeExpr tp `tcBind` \ty -> tcPure (n, ty)) ps `tcBind` \paramBindings ->
     normalizeTypeExpr (lamType lam) `tcBind` \retTy ->
     -- Self-reference: when return type is known, use the declared signature so
     -- recursive calls type-check correctly. When unknown, use a fresh meta.
     -- Note: only add self-reference when the name is NOT in the compiler environment,
     -- since global lookup provides the correct polymorphic type (with fresh metas)
     -- and avoids issues where instance methods shadow global dispatch
     -- (e.g., show(val:a) inside Show(Maybe(a)) should dispatch globally, not self-recurse).
     let paramTys0 = Prelude.map snd paramBindings
         paramNames = Prelude.map fst paramBindings
     in tcAsk `tcBind` \tcEnv ->
     let nameInGlobalEnv = case envCompiler tcEnv of
           Nothing -> False
           Just cenv -> case lookupLambda selfName cenv of
             Just _ -> True
             Nothing -> case lookupConstructor selfName cenv of
               Just _ -> True
               Nothing -> False
     in (case retTy of
           Meta _ -> freshMeta
           _      -> tcPure (Prelude.foldr (\a b -> Pi Nothing a b) retTy paramTys0)
        ) `tcBind` \selfTy ->
     let extendEnv env = env { varTypes =
           (if selfName /= "" && selfName `Prelude.notElem` paramNames && not nameInGlobalEnv
            then Map.insert selfName selfTy else id) $
           Prelude.foldl (\m (n,t) -> Map.insert n t m) (varTypes env) paramBindings
          , effectLabelTypes = Map.union (effectLabelsFromType retTy)
              (effectLabelTypes env) }
     in tcLocal extendEnv (
            case retTy of
              Meta _ -> infer (body lam)
              _      -> check (body lam) retTy `tcBind` \_ -> tcPure retTy
          ) `tcBind` \bodyTy ->
            let paramTys = Prelude.map snd paramBindings
                funcTy = Prelude.foldr (\a b -> Pi Nothing a b) bodyTy paramTys
            in tcPure funcTy
    )

-- | Collect all free Id names that look like type variables from a type expression.
-- Descends into Pi, App, Sigma, etc. Respects Pi/Sigma binders (but for simplicity
-- we just collect all Ids — the caller filters by known types).
collectFreeTypeVarIds :: Expr -> Set.Set Name
collectFreeTypeVarIds (Id n) = Set.singleton n
collectFreeTypeVarIds (App f args) = collectFreeTypeVarIds f <> foldMap collectFreeTypeVarIds args
collectFreeTypeVarIds (Pi _ a b) = collectFreeTypeVarIds a <> collectFreeTypeVarIds b
collectFreeTypeVarIds (Sigma _ a b) = collectFreeTypeVarIds a <> collectFreeTypeVarIds b
collectFreeTypeVarIds (Telescope fields) = Set.unions (Prelude.map (collectFreeTypeVarIds . snd) fields)
collectFreeTypeVarIds (RowExtend _ t r) = collectFreeTypeVarIds t <> collectFreeTypeVarIds r
collectFreeTypeVarIds (EffType row resultTy) =
  collectFreeTypeVarIds row <> collectFreeTypeVarIds resultTy
collectFreeTypeVarIds _ = Set.empty

-- | Check if a name looks like a type variable (lowercase start, short).
isLowercaseTypeVar :: Name -> Bool
isLowercaseTypeVar [] = False
isLowercaseTypeVar (c:_) = c >= 'a' && c <= 'z'

-- | Check if a name is a known type in the environment (types map, constructors, or built-in primitives).
isKnownTypeName :: Name -> TCEnv -> Bool
isKnownTypeName n env =
  case envCompiler env of
    Nothing -> False
    Just cenv -> Map.member n (types cenv)
             || Map.member n (constructors cenv)
             || Map.member n (topLambdas cenv)

-- | Infer the type of an action statement
inferActionStmt :: ActionStmt -> TC Expr
inferActionStmt (ActionBind _name expr) = infer expr
inferActionStmt (ActionLet _name expr) = infer expr
inferActionStmt (ActionExpr expr) = infer expr

-- | Infer let bindings and extend environment.
-- Phase 1.1: Generalize each binding's type (let-polymorphism) so that
-- a let-bound generic function like `id = fn(x) = x` gets type `∀t. t -> t`
-- and each use site instantiates fresh metas, preventing type pollution.
inferLetBinds :: [(Var, Expr)] -> TC ()
inferLetBinds [] = tcPure ()
inferLetBinds ((v, e):rest) =
  infer e `tcBind` \computationTy ->
    let (_, valueTy) = splitComputationType computationTy
    in generalize valueTy `tcBind` \genTy ->
      tcLocal (\env -> env { varTypes = Map.insert (name v) genTy (varTypes env) }) (
        inferLetBinds rest
      )

-- | Infer let bindings with body (with let-polymorphism).
inferLetBindsAndBody :: [(Var, Expr)] -> Expr -> TC Expr
inferLetBindsAndBody [] bodyExpr = infer bodyExpr
inferLetBindsAndBody ((v, e):rest) bodyExpr =
  infer e `tcBind` \bindingComputation ->
    let (bindingRow, valueTy) = splitComputationType bindingComputation
    in generalize valueTy `tcBind` \genTy ->
      tcLocal (\env -> env { varTypes = Map.insert (name v) genTy (varTypes env) }) (
        inferLetBindsAndBody rest bodyExpr
      ) `tcBind` \bodyComputation ->
        let (bodyRow, bodyTy) = splitComputationType bodyComputation
        in rowUnion bindingRow bodyRow `tcBind` \combined ->
             tcPure (mkComputationType combined bodyTy)

-- Constructor names may be qualified by module loading, and expected types may
-- retain internal wrappers. Keep equality introduction recognition independent
-- of those representation details.
isReflIntroduction :: Expr -> Bool
isReflIntroduction (Id n) = n == "Refl" || ".Refl" `isSuffixOf` n
isReflIntroduction (ConTuple (ConsTag n _) _) =
  n == "Refl" || ".Refl" `isSuffixOf` n
isReflIntroduction (App f _) = isReflIntroduction f
isReflIntroduction (Typed e _) = isReflIntroduction e
isReflIntroduction (LevelConstrained _ e) = isReflIntroduction e
isReflIntroduction _ = False

propEqIndices :: Expr -> Maybe (Expr, Expr, Expr)
propEqIndices (App f [valueTy, lhs, rhs])
  | typeHeadName f == Just "PropEq" = Just (valueTy, lhs, rhs)
propEqIndices (ConTuple (ConsTag n _) [valueTy, lhs, rhs])
  | n == "PropEq" || ".PropEq" `isSuffixOf` n = Just (valueTy, lhs, rhs)
propEqIndices (Typed ty _) = propEqIndices ty
propEqIndices (LevelConstrained _ ty) = propEqIndices ty
propEqIndices _ = Nothing

checkReflIndices :: Expr -> Expr -> TC ()
checkReflIndices lhs rhs =
  applySubst lhs `tcBind` \lhs' ->
    applySubst rhs `tcBind` \rhs' ->
      withCompilerEnv
        (definitionallyEqual lhs' rhs')
        (\env -> definitionallyEqual
          (normalizeTy env lhs') (normalizeTy env rhs'))

typeHeadName :: Expr -> Maybe Name
typeHeadName (Id n)
  | n == "PropEq" || ".PropEq" `isSuffixOf` n = Just "PropEq"
  | otherwise = Just n
typeHeadName (Typed e _) = typeHeadName e
typeHeadName (LevelConstrained _ e) = typeHeadName e
typeHeadName _ = Nothing

vectorLiteralExpectation :: Expr -> Maybe (Int, Expr)
vectorLiteralExpectation expression = case expression of
  App (Id vectorName) [laneType] ->
    fmap (\arity -> (arity, laneType)) (vectorArity vectorName)
  Typed value _ -> vectorLiteralExpectation value
  LevelConstrained _ value -> vectorLiteralExpectation value
  _ -> Nothing
  where
    vectorArity "Vec2" = Just 2
    vectorArity "Vec4" = Just 4
    vectorArity "Vec8" = Just 8
    vectorArity "Vec16" = Just 16
    vectorArity _ = Nothing

checkVectorLiteral :: [Expr] -> Expr -> TC ()
checkVectorLiteral values expectedTy =
  applySubst expectedTy `tcBind` \expectedTy' ->
    case vectorLiteralExpectation expectedTy' of
      Just (expectedArity, laneType)
        | Prelude.length values /= expectedArity ->
            tcWarnOrFail (ArityMismatch expectedArity (Prelude.length values))
        | otherwise -> tcMapM_ (`check` laneType) values
      Nothing -> tcWarnOrFail (OtherError
        ("vector literal requires an expected Vec2, Vec4, Vec8, or Vec16 type; got "
          ++ showTy expectedTy'))

checkVectorLiteralElab :: [Expr] -> Expr -> TC [Expr]
checkVectorLiteralElab values expectedTy =
  applySubst expectedTy `tcBind` \expectedTy' ->
    case vectorLiteralExpectation expectedTy' of
      Just (expectedArity, laneType)
        | Prelude.length values /= expectedArity ->
            tcWarnOrFail (ArityMismatch expectedArity (Prelude.length values))
              `tcBind` \_ -> tcPure values
        | otherwise -> tcMapM (`checkElab` laneType) values
      Nothing -> tcWarnOrFail (OtherError
        ("vector literal requires an expected Vec2, Vec4, Vec8, or Vec16 type; got "
          ++ showTy expectedTy')) `tcBind` \_ -> tcPure values

-- | Check that an expression has the expected type
check :: Expr -> Expr -> TC ()

-- A source literal is validated as semantic String first. It uses an expected
-- non-String type only when that exact type has FromString evidence; a generic
-- method parameter without selected evidence must continue to infer String.
stringLiteralUsesExpectedType :: Expr -> TC Bool
stringLiteralUsesExpectedType expectedTy = case expectedTy of
  Id "String" -> tcPure False
  Meta _ -> tcPure False
  UNDEFINED -> tcPure False
  _ -> tcAsk `tcBind` \typeEnv -> case envCompiler typeEnv of
    Nothing -> tcPure False
    Just compilerEnv -> case resolveEvidence "FromString" [expectedTy] Nothing compilerEnv of
      EvidenceResolved evidenceMatch -> tcPure
        ("fromStringLiteral" `Prelude.elem`
          evidenceMethods (matchedEvidence evidenceMatch))
      _ -> tcPure False

check literal@(Lit (LString _)) expectedTy =
  applySubst expectedTy `tcBind` \expectedTy' ->
    stringLiteralUsesExpectedType expectedTy' `tcBind` \usesExpected ->
      if usesExpected
      then check (App (Id "fromStringLiteral") [literal]) expectedTy'
      else checkByInference literal expectedTy'

-- Vector literals are bidirectional introductions. Their fixed arity and lane
-- type come from the expected VecN(a) type; no context-free vector default is
-- invented here.
check (Lit (LVec values)) expectedTy =
  checkVectorLiteral values expectedTy `tcBind` \_ -> tcPure ()

-- Inline `match scrutinee | ...` is represented as an anonymous pattern-lambda
-- application. Push the enclosing expected type through that representation so
-- each GADT branch is checked under its own refinement instead of synthesizing
-- incompatible sibling result types first.
check (App (Function lam) [scrutinee]) expectedTy
  | PatternMatches _ <- body lam =
      checkMatchApplicationElab lam scrutinee expectedTy `tcBind` \_ -> tcPure ()

-- Lambda checking is genuinely bidirectional. In particular, a lambda passed
-- to a higher-rank parameter is checked under rigid quantified binders instead
-- of first inventing unrelated metavariables.
check (Function lam) expectedTy = checkLambdaAgainst lam expectedTy

-- A checked package is already an existential introduction form. Rechecking
-- an annotation must compare its abstract interface, not try to infer hidden
-- witnesses from the package node as though it were the raw payload again.
check (ExistentialPack _ _ resultTy) expectedTy =
  definitionallyEqual resultTy expectedTy

-- Telescope introduction is checked component-by-component so later field
-- types can depend on the actual earlier component terms.
check tuple@(NTuple fields) expectedTy =
  applySubst expectedTy `tcBind` \expectedTy' ->
    case expectedTy' of
      Telescope expectedFields -> checkTelescopeFields fields expectedFields
      row@(RowExtend _ _ _) ->
        infer tuple `tcBind` \actualTy -> definitionallyEqual actualTy row
      _ -> resolveNominalProductFields expectedTy' `tcBind` \mProduct ->
        case mProduct of
          Just expectedFields -> checkTelescopeFields fields expectedFields
          Nothing -> resolveExistentialType expectedTy' `tcBind` \mExistential ->
            case mExistential of
              Just (hidden, payload) -> checkExistentialIntroduction tuple hidden payload
              Nothing -> checkByInference tuple expectedTy'

-- Pattern matches
check (PatternMatches cases) expectedTy =
  tcMapM_ (\c -> check c expectedTy) cases

-- CaseOf
check (CaseOf pats bodyExpr si) expectedTy =
  let bindings = [(name v, tp) | v@(Var n tp val) <- pats, n /= ""]
  in tcMapM (\(n, tpExpr) -> normalizeTypeExpr tpExpr `tcBind` \ty -> tcPure (n, ty)) bindings `tcBind` \typedBindings ->
       let extendEnv env = env { varTypes = Prelude.foldl (\m (n,t) -> Map.insert n t m) (varTypes env) typedBindings }
       in tcLocal extendEnv (check bodyExpr expectedTy)

-- ExpandedCase: apply GADT refinements
check (ExpandedCase checks bodyExpr _si) expectedTy =
  gadtRefine checks `tcBind` \refinements ->
    if Prelude.null refinements
    then check bodyExpr expectedTy
    else
      let refinedExpected = Prelude.foldl (\t (n, r) -> substTyVar n r t) expectedTy refinements
      in tcLocal (applyGADTRefinements refinements) (check bodyExpr refinedExpected)

-- Refl is an introduction form and must be checked from its expected indices.
-- Inferring it first invents fresh indices, which discards the concrete terms
-- needed for conversion (including transparent unfolding and beta reduction).
check Intrinsic _ = tcPure ()

check expr expectedTy
  | isReflIntroduction expr
  , Just (_valueTy, lhs, rhs) <- propEqIndices expectedTy =
      checkReflIndices lhs rhs

-- Subsumption
check expr expectedTy =
  applySubst expectedTy `tcBind` \expectedTy' ->
    resolveExistentialType expectedTy' `tcBind` \mExistential ->
      case mExistential of
        Just (hidden, payload) ->
          -- An expression may already have the abstract package type (for
          -- example, a function returning it). Only fall back to implicit
          -- existential introduction when ordinary checking cannot accept it.
          tcTry (checkByInference expr expectedTy') `tcBind` \accepted ->
            case accepted of
              Just _ -> tcPure ()
              Nothing -> checkExistentialIntroduction expr hidden payload
        Nothing -> checkByInference expr expectedTy'

checkByInference :: Expr -> Expr -> TC ()
checkByInference expr expectedTy =
  tcLocal (withExpectedEffectLabels expectedTy) (infer expr) `tcBind` \inferredTy ->
    tcTry (definitionallyEqual inferredTy expectedTy) `tcBind` \result ->
      case result of
        Just _  -> tcPure ()
        Nothing ->
          tcTry (subtype inferredTy expectedTy) `tcBind` \subResult ->
            case subResult of
              Just _  -> tcPure ()
              Nothing -> case effectCheckMismatch expectedTy inferredTy of
                Just effectError -> tcWarnOrFail effectError
                Nothing -> tcWarnOrFail (Mismatch expectedTy inferredTy)

checkLambdaAgainst :: Lambda -> Expr -> TC ()
checkLambdaAgainst lam expectedTy =
  checkLambdaElabAgainst lam expectedTy `tcBind` \_ -> tcPure ()

checkLambdaElabAgainst :: Lambda -> Expr -> TC Expr
checkLambdaElabAgainst lam expectedTy =
  openExpectedForalls expectedTy `tcBind` \(valueTy, typeBindings) ->
    let extendTypes env = env { varTypes = Prelude.foldl
          (\m (n, kind) -> Map.insert n kind m) (varTypes env) typeBindings }
    in tcLocal extendTypes (checkLambdaParams (params lam) valueTy) `tcBind`
      \(typedParams, body', resultTy) ->
        let lam' = lam { params = typedParams, body = body', lamType = resultTy }
        in tcPure (Typed (Function lam') expectedTy)
  where
    checkLambdaParams [] resultTy =
      checkElab (body lam) resultTy `tcBind` \body' -> tcPure ([], body', resultTy)
    checkLambdaParams (v:vs) functionTy =
      applySubst functionTy `tcBind` \functionTy' ->
        case functionTy' of
          Pi binder domain codomain ->
            checkDeclaredParam v domain `tcBind` \_ ->
              let codomain' = substituteDependentTail binder (Id (name v)) codomain
                  extend env = env { varTypes = Map.insert (name v) domain (varTypes env) }
                  typedParam = v { typ = domain }
              in tcLocal extend (checkLambdaParams vs codomain') `tcBind`
                   \(typedRest, body', resultTy) ->
                     tcPure (typedParam : typedRest, body', resultTy)
          _ -> tcWarnOrFail (ArityMismatch (Prelude.length (params lam))
                 (Prelude.length (params lam) - Prelude.length (v:vs))) `tcBind` \_ ->
                 freshMeta `tcBind` \resultTy -> tcPure (v:vs, body lam, resultTy)

    checkDeclaredParam v domain
      | typ v == UNDEFINED = tcPure ()
      | otherwise = normalizeTypeExpr (typ v) `tcBind` \declared ->
          definitionallyEqual declared domain

openExpectedForalls :: Expr -> TC (Expr, [(Name, Expr)])
openExpectedForalls = go []
  where
    go bindings (Pi (Just binder) kind bodyTy)
      | isTypeLevelBinderType kind =
          tcGet `tcBind` \st ->
            let rigidName = "#$forall_" ++ show (nextMeta st)
                bodyTy' = substTyVar binder (Id rigidName) bodyTy
            in tcModify (\s -> s { nextMeta = nextMeta s + 1 }) `tcBind` \_ ->
                 go (bindings ++ [(rigidName, kind)]) bodyTy'
    go bindings ty = tcPure (ty, bindings)

checkTelescopeFields :: [(Maybe Name, Expr)] -> [(Maybe Name, Expr)] -> TC ()
checkTelescopeFields [] [] = tcPure ()
checkTelescopeFields actual expected
  | Prelude.length actual /= Prelude.length expected =
      tcWarnOrFail (ArityMismatch (Prelude.length expected) (Prelude.length actual))
checkTelescopeFields ((actualName, actualExpr):actualRest) ((expectedName, expectedTy):expectedRest) =
  checkTelescopeLabel actualName expectedName `tcBind` \_ ->
    check actualExpr expectedTy `tcBind` \_ ->
      let expectedRest' = substituteTelescopeTail expectedName actualExpr expectedRest
      in checkTelescopeFields actualRest expectedRest'
checkTelescopeFields _ _ = tcPure ()

checkTelescopeLabel :: Maybe Name -> Maybe Name -> TC ()
checkTelescopeLabel Nothing _ = tcPure ()
checkTelescopeLabel actual expected
  | actual == expected = tcPure ()
  | otherwise = tcWarnOrFail (OtherError $ "tuple field label mismatch: expected "
      ++ maybe "an unnamed field" id expected ++ " but got " ++ maybe "an unnamed field" id actual)

substituteTelescopeTail :: Maybe Name -> Expr -> [(Maybe Name, Expr)] -> [(Maybe Name, Expr)]
substituteTelescopeTail binder acceptedTerm rest =
  case substituteDependentTail binder acceptedTerm (Telescope rest) of
    Telescope rest' -> rest'
    _ -> rest

-- | Open a dependent codomain or telescope tail with the accepted term. This
-- is the checker-facing counterpart of the shared capture-avoiding binder
-- implementation in 'substTyVar'.
substituteDependentTail :: Maybe Name -> Expr -> Expr -> Expr
substituteDependentTail Nothing _ tailExpr = tailExpr
substituteDependentTail (Just binder) acceptedTerm tailExpr =
  substTyVar binder acceptedTerm tailExpr

-- ============================================================================
-- Elaboration: TC produces Typed-wrapped AST
-- ============================================================================

inferHandleInstallationsElab
  :: Expr -> [(Maybe Name, Expr)]
  -> TC (Expr, [(Maybe Name, Expr)], Expr)
inferHandleInstallationsElab computation [] =
  inferElab computation `tcBind` \(computation', computationTy) ->
    tcPure (computation', [], computationTy)
inferHandleInstallationsElab computation ((requestedLabel, handler):rest) =
  inferElab handler `tcBind` \(handler', handlerComputation) ->
    let (handlerRow, handlerValueTy) = splitComputationType handlerComputation
    in case handlerEffectFromType handlerValueTy of
      Nothing -> tcWarnOrFail (OtherError
        ("handle expects an effect handler, got " ++ showTy handlerValueTy)) `tcBind` \_ ->
          freshMeta `tcBind` \resultTy ->
            tcPure (computation, [(requestedLabel, handler')], resultTy)
      Just handledEffect ->
        provisionalInstallationLabel requestedLabel handledEffect `tcBind` \provisionalLabel ->
          tcLocal (installEffectLabel provisionalLabel handledEffect)
            (inferHandleInstallationsElab computation rest) `tcBind`
              \(computation', rest', computationTy) ->
                applySubst computationTy `tcBind` \computationTy' ->
                  let (computationRow, inputTy) = splitComputationType computationTy'
                  in subtractInstallation requestedLabel computationRow handledEffect
                      `tcBind` \(resolvedLabel, residual) ->
                        rowUnion handlerRow residual `tcBind` \combined ->
                          inferHandlerReturnType handler handledEffect inputTy combined
                            `tcBind` \resultTy ->
                              tcPure (computation',
                                (Just resolvedLabel, handler') : rest', resultTy)

inferFieldAccessElab :: Expr -> TC (Expr, Expr)
inferFieldAccessElab (RecFieldAccess (fieldName, idx) e) =
  inferElab e `tcBind` \(e', eTy) ->
    applySubst eTy `tcBind` \eTy' ->
      (case eTy' of
        Telescope fields ->
          tcTry (resolveTelescopeFieldInfo fieldName idx e fields) `tcBind` \result ->
            case result of
              Just fieldInfo -> tcPure fieldInfo
              Nothing -> resolveConstructorFieldInfo fieldName idx (stripAllTypedExpr e') eTy'
        RowExtend _ _ _ ->
          case resolveRowFieldInfo fieldName eTy' of
            Just fieldInfo -> tcPure fieldInfo
            Nothing -> tcTry (rowExtract fieldName eTy') `tcBind` \result ->
              case result of
                Just (ty, _) -> tcPure (idx, ty)
                Nothing -> resolveConstructorFieldInfo fieldName idx (stripAllTypedExpr e') eTy'
        _ -> resolveConstructorFieldInfo fieldName idx (stripAllTypedExpr e') eTy') `tcBind` \(resolvedIndex, resTy) ->
        tcPure (Typed (RecFieldAccess (fieldName, resolvedIndex) e') resTy, resTy)
inferFieldAccessElab expression = inferElab expression

-- | Infer the type of an expression and return the elaborated (Typed-wrapped) expression.
-- Returns (elaboratedExpr, inferredType).
inferElab :: Expr -> TC (Expr, Expr)

-- Literals: wrap with concrete type
inferElab e@(Lit _) =
  infer e `tcBind` \ty -> tcPure (Typed e ty, ty)

-- Variables: wrap with looked-up type
inferElab e@(Id _) =
  infer e `tcBind` \ty -> tcPure (Typed e ty, ty)

-- Already-typed: elaborate inner, preserve annotation
inferElab (Typed e tExpr) =
  normalizeTypeExpr tExpr `tcBind` \ty ->
    checkElab e ty `tcBind` \e' ->
      tcPure (Typed e' ty, ty)

-- Class constructor: ClassName.new(args). Preserve the typed arguments in
-- Stage-R; constructor intent is classified separately by callKindForExpr.
inferElab e@(App (RecFieldAccess field@("new", _) classExpr@(Id _)) args) =
  infer e `tcBind` \ty ->
    tcMapM inferElab args `tcBind` \elabArgs ->
      let args' = Prelude.map fst elabArgs
      in tcPure (Typed (App (RecFieldAccess field classExpr) args') ty, ty)

inferElab (App (Id "downcast") [targetExpr, valueExpr]) =
  inferElab valueExpr `tcBind` \(valueExpr', sourceTy) ->
    normalizeTypeExpr targetExpr `tcBind` \targetTy ->
      checkDowncastTypes sourceTy targetTy `tcBind` \_ ->
        let resultTy = App (Id "Maybe") [targetTy]
            -- The target is a type argument used to select class metadata. Its
            -- kind annotation makes erasure explicit in the Stage-R telescope.
            targetExpr' = Typed targetExpr (U (LConst 0))
        in tcPure (Typed (App (Id "downcast") [targetExpr', valueExpr']) resultTy, resultTy)

inferElab (App (Id sequencing) [value, Function continuation])
  | sequencing == "effectBind" || sequencing == "effectSeq" =
      inferElab value `tcBind` \(value', valueComputation) ->
        let (valueRow, valueTy) = splitComputationType valueComputation
        in case params continuation of
          [binder] ->
            let typedBinder = binder { typ = valueTy }
                extend env = env
                  { varTypes = Map.insert (name binder) valueTy (varTypes env) }
            in tcLocal extend (inferElab (body continuation)) `tcBind` \(rest', restComputation) ->
                 let (restRow, restTy) = splitComputationType restComputation
                     continuation' = continuation
                       { params = [typedBinder], body = rest', lamType = restComputation }
                 in rowUnion valueRow restRow `tcBind` \combined ->
                      let resultTy = mkComputationType combined restTy
                      in tcPure (Typed (App (Function continuation') [value']) resultTy, resultTy)
          binders -> tcWarnOrFail (ArityMismatch 1 (Prelude.length binders)) `tcBind` \_ ->
            freshMeta `tcBind` \ty -> tcPure (Typed value' ty, ty)

-- Immediate unary lambdas are the checked core form of action-local `x = e`
-- bindings as well as ordinary IIFEs. Infer the argument first so an omitted
-- binder annotation is closed before Stage-R and evidence selection.
inferElab (App (Function continuation) [value]) =
  inferElab value `tcBind` \(value', valueComputation) ->
    let (valueRow, valueTy) = splitComputationType valueComputation
    in case params continuation of
      [binder] ->
        let binderTy = if typ binder == UNDEFINED then valueTy else typ binder
            typedBinder = binder { typ = binderTy }
            extend env = env
              { varTypes = Map.insert (name binder) binderTy (varTypes env) }
        in tcWithContext "argument of immediate lambda"
             (subtype valueTy binderTy) `tcBind` \_ ->
             tcLocal extend (inferElab (body continuation))
               `tcBind` \(body', bodyComputation) ->
                 let (bodyRow, bodyTy) = splitComputationType bodyComputation
                     continuation' = continuation
                       { params = [typedBinder]
                       , body = body'
                       , lamType = bodyComputation
                       }
                 in rowUnion valueRow bodyRow `tcBind` \combined ->
                      let resultTy = mkComputationType combined bodyTy
                      in tcPure
                        (Typed (App (Function continuation') [value']) resultTy,
                         resultTy)
      binders -> tcWarnOrFail (ArityMismatch 1 (Prelude.length binders)) `tcBind` \_ ->
        freshMeta `tcBind` \ty -> tcPure (Typed value' ty, ty)

inferElab (App qualified@(RecFieldAccess (operation, _) (Id label)) args) =
  tcAsk `tcBind` \tcEnv ->
    if Map.member label (varTypes tcEnv)
    then inferElab qualified `tcBind` \(qualified', functionTy) ->
      applySubst functionTy `tcBind` \functionTy' ->
        inferAppElab qualified' functionTy' args
    else lookupEffectOperationType (Just label) operation `tcBind` \resolved ->
      case resolved of
        Just functionTy -> inferAppElab (Typed qualified functionTy) functionTy args
        Nothing -> inferElab qualified `tcBind` \(qualified', functionTy) ->
          applySubst functionTy `tcBind` \functionTy' ->
            inferAppElab qualified' functionTy' args

inferElab (App (Id methodName) args) =
  tcAsk `tcBind` \tcEnv ->
    case envCompiler tcEnv of
      Just compilerEnv -> case structureMethodRootCandidates compilerEnv methodName of
        candidates@(_:_:_) -> inferOverloadedStructureMethodElab methodName args candidates
        _ -> inferElab (Id methodName) `tcBind` \(function', functionTy) ->
          applySubst functionTy `tcBind` \functionTy' ->
            inferAppElab function' functionTy' args
      Nothing -> inferElab (Id methodName) `tcBind` \(function', functionTy) ->
        applySubst functionTy `tcBind` \functionTy' ->
          inferAppElab function' functionTy' args

-- Function application: f(args)
inferElab (App f args) =
  inferElab f `tcBind` \(f', fTy) ->
    applySubst fTy `tcBind` \fTy' ->
      inferAppElab f' fTy' args

-- Constructor tuple: Tag(args)
inferElab (ConTuple ct@(ConsTag cname _tag) args) =
  tcMapM inferElab args `tcBind` \elabPairs ->
    let args' = Prelude.map fst elabPairs
    in infer (ConTuple ct args) `tcBind` \ty ->
      tcPure (Typed (ConTuple ct args') ty, ty)

-- NTuple: positional or named
inferElab (NTuple fields) =
  tcMapM (\(mn, e) -> inferElab e `tcBind` \(e', _) -> tcPure (mn, e')) fields `tcBind` \elabFields ->
    infer (NTuple fields) `tcBind` \ty ->
      tcPure (Typed (NTuple elabFields) ty, ty)

-- Function definition
inferElab (Function lam) = inferLambdaElab lam
inferElab (Action lam) = inferLambdaElab lam

-- Pattern matches: elaborate every branch, require one value type, and union rows.
inferElab (PatternMatches cases) =
  case cases of
    [] -> freshMeta `tcBind` \ty -> tcPure (Typed (PatternMatches []) ty, ty)
    _ -> tcMapM inferElab cases `tcBind` \elabPairs ->
      combineBranchComputationTypes (Prelude.map snd elabPairs) `tcBind` \resultTy ->
        tcPure (Typed (PatternMatches (Prelude.map fst elabPairs)) resultTy, resultTy)

-- CaseOf: bind pattern variables before inferring body
inferElab (CaseOf pats bodyExpr si) =
  let bindings = [(Surface.name v, typ v) | v <- pats, Surface.name v /= "", Surface.name v /= "_"]
  in tcMapM (\(n, tpExpr) -> normalizeTypeExpr tpExpr `tcBind` \ty -> tcPure (n, ty)) bindings `tcBind` \typedBindings ->
       let extendEnv env = env { varTypes = Prelude.foldl (\m (n,t) -> Map.insert n t m) (varTypes env) typedBindings }
       in tcLocal extendEnv (inferElab bodyExpr) `tcBind` \(body', bodyTy) ->
            tcPure (Typed (CaseOf pats body' si) bodyTy, bodyTy)

-- ExpandedCase: apply GADT refinements
inferElab (ExpandedCase checks bodyExpr si) =
  let updateSi env = case si of
        SourceInteractive -> env
        _                 -> env { tcSourceInfo = Just si }
      narrow = applyConstructorNarrowings checks
  in tcLocal updateSi $
    gadtRefine checks `tcBind` \refinements ->
      if Prelude.null refinements
      then tcLocal narrow (inferElab bodyExpr) `tcBind` \(body', bodyTy) ->
             tcPure (Typed (ExpandedCase checks body' si) bodyTy, bodyTy)
      else tcLocal (applyGADTRefinements refinements . narrow)
             (inferElab bodyExpr) `tcBind` \(body', bodyTy) ->
               tcPure (Typed (ExpandedCase checks body' si) bodyTy, bodyTy)

-- Statements
inferElab (Statements stmts) =
  tcMapM inferElab stmts `tcBind` \elabPairs ->
    combineSequentialComputationTypes (Prelude.map snd elabPairs) `tcBind` \resultTy ->
      tcPure (Typed (Statements (Prelude.map fst elabPairs)) resultTy, resultTy)

-- Unary/Binary ops: delegate to App elaboration
inferElab (UnaryOp opName e) = inferElab (App (Id opName) [e])
inferElab (BinaryOp opName e1 e2) = inferElab (App (Id opName) [e1, e2])

-- Universe
inferElab e@(U l) = tcPure (Typed e (U (levelSucc l)), U (levelSucc l))

-- If-then-else
inferElab (IfThenElse cond thenE elseE) =
  inferElab cond `tcBind` \(cond', conditionTy) ->
    inferElab thenE `tcBind` \(then', tTy) ->
      inferElab elseE `tcBind` \(else', elseTy) ->
        combineConditionalComputationTypes conditionTy tTy elseTy `tcBind` \resultTy ->
          tcPure (Typed (IfThenElse cond' then' else') resultTy, resultTy)

-- Let-in
inferElab (LetIn binds bodyExpr) = inferLetBindsElabAndBody binds bodyExpr

inferElab (Unpack package witnessName payloadName bodyExpr) =
  inferElab package `tcBind` \(package', packageTy) ->
    prepareExistentialOpen packageTy witnessName `tcBind` \opened ->
      case opened of
        Nothing -> tcWarnOrFail (OtherError
            ("cannot unpack non-existential type " ++ showTy packageTy))
          `tcBind` \_ -> freshMeta `tcBind` \ty -> tcPure (package', ty)
        Just (payloadTy, witnessKinds, skolems) ->
          let extend env = env { varTypes =
                Map.insert payloadName payloadTy
                  (Prelude.foldl (\m (n, kind) -> Map.insert n kind m)
                    (varTypes env) witnessKinds) }
          in tcLocal extend (inferElab bodyExpr) `tcBind` \(body', resultTy) ->
               checkExistentialEscape skolems resultTy `tcBind` \resultTy' ->
                 tcPure (Typed (Unpack package' witnessName payloadName body') resultTy', resultTy')

inferElab (ExistentialPack witnesses payload resultTy) =
  tcPure (Typed (ExistentialPack witnesses payload resultTy) resultTy, resultTy)

-- Preserve qualified effect operations as typed symbolic selectors.  Stage-R
-- then eta-expands the value into an EffectCall closure carrying the checked
-- row slot; no backend-visible field projection survives.
inferElab access@(RecFieldAccess (operation, _) (Id label)) =
  tcAsk `tcBind` \tcEnv ->
    let isOperation = case envCompiler tcEnv of
          Just cenv -> Map.member operation (effectOps cenv)
          Nothing -> False
    in if Map.member label (varTypes tcEnv) || not isOperation
       then inferFieldAccessElab access
       else lookupEffectOperationType (Just label) operation `tcBind` \resolved ->
         case resolved of
           Just functionTy -> tcPure (Typed access functionTy, functionTy)
           Nothing -> inferFieldAccessElab access
inferElab access@RecFieldAccess{} = inferFieldAccessElab access

-- Array literal
inferElab (ArrayLit es) =
  tcMapM inferElab es `tcBind` \elabPairs ->
    let es' = Prelude.map fst elabPairs
    in infer (ArrayLit es) `tcBind` \ty ->
      tcPure (Typed (ArrayLit es') ty, ty)

-- ActionBlock
inferElab (ActionBlock stmts) =
  tcMapM inferActionStmtElab stmts `tcBind` \elabPairs ->
    combineSequentialComputationTypes (Prelude.map snd elabPairs) `tcBind` \resultTy ->
      tcPure (Typed (ActionBlock (Prelude.map fst elabPairs)) resultTy, resultTy)

-- ReprCast
inferElab (ReprCast e tp) =
  inferElab e `tcBind` \(e', _) ->
    infer (ReprCast e tp) `tcBind` \ty ->
      tcPure (Typed (ReprCast e' tp) ty, ty)

inferElab (SubtypeCoerce e fromTy toTy) =
  inferElab e `tcBind` \(e', _) ->
    subtype fromTy toTy `tcBind` \_ ->
      tcPure (Typed (SubtypeCoerce e' fromTy toTy) toTy, toTy)

-- HandleWith
inferElab (HandleWith comp installations) =
  validateInstallationTelescope installations `tcBind` \_ ->
    inferHandleInstallationsElab comp installations `tcBind`
      \(comp', installations', resultTy) ->
        tcPure (Typed (HandleWith comp' installations') resultTy, resultTy)

-- OverrideApp: infer the inner call
inferElab (OverrideApp func overrides args) =
  inferElab (App func args) `tcBind` \(elab, ty) ->
    -- Preserve the checked callee and argument telescope. Brackets may select
    -- named evidence as well as effect handlers, so Stage-R must see the same
    -- typed arguments as an ordinary application.
    case elab of
      Typed (App func' args') _ ->
        tcPure (Typed (OverrideApp func' overrides args') ty, ty)
      _ -> tcPure (Typed (OverrideApp func overrides args) ty, ty)

-- Implicit
inferElab (Implicit e) =
  inferElab e `tcBind` \(e', ty) -> tcPure (Typed (Implicit e') ty, ty)

-- Value
inferElab (Value v e) =
  normalizeTypeExpr (typ v) `tcBind` \ty ->
    tcPure (Typed (Value v e) ty, ty)

-- PropEq, Implies, Law
inferElab e@(PropEq _ _) = tcPure (e, U (LConst 0))
inferElab e@(Implies _ _) = tcPure (e, U (LConst 0))
inferElab e@(Law _ _) = tcPure (e, Id "Unit")

-- For non-value expressions (Structure, SumType, Instance, Module nodes, etc.)
-- just delegate to existing `infer` and don't wrap
inferElab e@(SumType _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Structure _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Instance _ _ _ _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Primitive _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(ClassDecl _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@Intrinsic = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@Derive = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@UNDEFINED = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(ModuleDecl _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Import _ _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Open _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Export _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(PrivateDecl _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(OpaqueTy _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(TargetBlock _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(TargetSwitch _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(EffectDecl _ _ _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(HandlerDecl _ _ _ _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(HandlerReturn _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(HandlerFinally _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(EffType _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Repr _ _ _ _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(FixityDecl _ _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Constructors _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Binding _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Pi _ _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Sigma _ _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Telescope _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(Exists _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(RecordType _ _) = infer e `tcBind` \ty -> tcPure (e, ty)
inferElab e@(DeclBlock _) = infer e `tcBind` \ty -> tcPure (e, ty)
-- Catch-all: delegate to infer
inferElab e = infer e `tcBind` \ty -> tcPure (e, ty)

-- | Check an expression against an expected type and return the elaborated expression.
checkElab :: Expr -> Expr -> TC Expr

checkElab Intrinsic expectedTy = tcPure (Typed Intrinsic expectedTy)

checkElab literal@(Lit (LString _)) expectedTy =
  applySubst expectedTy `tcBind` \expectedTy' ->
    stringLiteralUsesExpectedType expectedTy' `tcBind` \usesExpected ->
      if usesExpected
      then checkElab (App (Id "fromStringLiteral") [literal]) expectedTy'
      else checkElabByInference literal expectedTy'

checkElab (Lit (LVec values)) expectedTy =
  checkVectorLiteralElab values expectedTy `tcBind` \values' ->
    tcPure (Typed (Lit (LVec values')) expectedTy)

checkElab (App (Function lam) [scrutinee]) expectedTy
  | PatternMatches _ <- body lam =
      checkMatchApplicationElab lam scrutinee expectedTy

checkElab (Function lam) expectedTy = checkLambdaElabAgainst lam expectedTy

checkElab package@(ExistentialPack _ _ resultTy) expectedTy =
  definitionallyEqual resultTy expectedTy `tcBind` \_ ->
    tcPure (Typed package expectedTy)

checkElab tuple@(NTuple fields) expectedTy =
  applySubst expectedTy `tcBind` \expectedTy' ->
    case expectedTy' of
      Telescope expectedFields ->
        checkTelescopeFieldsElab fields expectedFields `tcBind` \fields' ->
          tcPure (Typed (NTuple fields') expectedTy')
      row@(RowExtend _ _ _) ->
        checkRowLiteralElab fields row `tcBind` \fields' ->
          tcPure (Typed (NTuple fields') expectedTy')
      _ -> resolveNominalProductFields expectedTy' `tcBind` \mProduct ->
        case mProduct of
          Just expectedFields ->
            checkTelescopeFieldsElab fields expectedFields `tcBind` \fields' ->
              tcPure (Typed (NTuple fields') expectedTy')
          Nothing -> resolveExistentialType expectedTy' `tcBind` \mExistential ->
            case mExistential of
              Just (hidden, payload) ->
                checkExistentialIntroductionElab tuple expectedTy' hidden payload
              Nothing -> checkElabByInference tuple expectedTy'

-- Pattern matches: check each case
checkElab (PatternMatches cases) expectedTy =
  tcMapM (\c -> checkElab c expectedTy) cases `tcBind` \cases' ->
    tcPure (Typed (PatternMatches cases') expectedTy)

-- CaseOf: bind patterns, check body
checkElab (CaseOf pats bodyExpr si) expectedTy =
  let bindings = [(Surface.name v, typ v) | v <- pats, Surface.name v /= "", Surface.name v /= "_"]
  in tcMapM (\(n, tpExpr) -> normalizeTypeExpr tpExpr `tcBind` \ty -> tcPure (n, ty)) bindings `tcBind` \typedBindings ->
       let extendEnv env = env { varTypes = Prelude.foldl (\m (n,t) -> Map.insert n t m) (varTypes env) typedBindings }
       in tcLocal extendEnv (checkElab bodyExpr expectedTy) `tcBind` \body' ->
            tcPure (Typed (CaseOf pats body' si) expectedTy)

-- ExpandedCase: GADT refinements
checkElab (ExpandedCase checks bodyExpr si) expectedTy =
  gadtRefine checks `tcBind` \refinements ->
    let narrow = applyConstructorNarrowings checks in
    if Prelude.null refinements
    then tcLocal narrow (checkElab bodyExpr expectedTy) `tcBind` \body' ->
           tcPure (Typed (ExpandedCase checks body' si) expectedTy)
    else
      let refinedExpected = Prelude.foldl (\t (n, r) -> substTyVar n r t) expectedTy refinements
      in tcLocal (applyGADTRefinements refinements . narrow)
           (checkElab bodyExpr refinedExpected) `tcBind` \body' ->
             tcPure (Typed (ExpandedCase checks body' si) expectedTy)

-- Preserve the expected indices while elaborating equality introduction.
checkElab refl expectedTy
  | isReflIntroduction refl
  , Just (_valueTy, lhs, rhs) <- propEqIndices expectedTy =
      checkReflIndices lhs rhs `tcBind` \_ ->
        tcPure (Typed refl expectedTy)

-- Subsumption fallback: infer then unify
checkElab expr expectedTy =
  applySubst expectedTy `tcBind` \expectedTy' ->
    resolveExistentialType expectedTy' `tcBind` \mExistential ->
      case mExistential of
        Just (hidden, payload) ->
          tcTry (checkElabByInference expr expectedTy') `tcBind` \accepted ->
            case accepted of
              Just elaborated -> tcPure elaborated
              Nothing -> checkExistentialIntroductionElab expr expectedTy' hidden payload
        Nothing -> checkElabByInference expr expectedTy'

checkElabByInference :: Expr -> Expr -> TC Expr
checkElabByInference expr expectedTy =
  tcLocal (withExpectedEffectLabels expectedTy) (inferElab expr) `tcBind` \(elab, inferredTy) ->
    tcTry (definitionallyEqual inferredTy expectedTy) `tcBind` \result ->
      case result of
        Just _  -> tcPure (Typed elab expectedTy)
        Nothing ->
          tcTry (subtype inferredTy expectedTy) `tcBind` \subResult ->
            case subResult of
              Just _  -> tcPure (Typed (SubtypeCoerce elab inferredTy expectedTy) expectedTy)
              Nothing ->
                let mismatch = Maybe.fromMaybe (Mismatch expectedTy inferredTy)
                      (effectCheckMismatch expectedTy inferredTy)
                in tcWarnOrFail mismatch `tcBind` \_ ->
                     tcPure elab  -- keep untyped on error

effectCheckMismatch :: Expr -> Expr -> Maybe TCError
effectCheckMismatch expectedTy (EffType actualRow actualTy) =
  case expectedTy of
    EffType expectedRow _ -> Just (EffectError "TLC-EFFECT-0002"
      ("effect row " ++ showRow actualRow ++ " is not compatible with expected row "
        ++ showRow expectedRow))
    _ -> Just (EffectError "TLC-EFFECT-0006"
      ("unhandled effect row " ++ showRow actualRow
        ++ " cannot inhabit pure result type " ++ showTy expectedTy
        ++ " (computed value type " ++ showTy actualTy ++ ")"))
effectCheckMismatch _ _ = Nothing

withExpectedEffectLabels :: Expr -> TCEnv -> TCEnv
withExpectedEffectLabels expectedTy env = env
  { effectLabelTypes = Map.union (effectLabelsFromType expectedTy)
      (effectLabelTypes env) }

checkMatchApplicationElab :: Lambda -> Expr -> Expr -> TC Expr
checkMatchApplicationElab lam scrutinee expectedTy =
  inferElab scrutinee `tcBind` \(scrutinee', scrutineeTy) ->
    case params lam of
      [param] ->
        let param' = param { typ = scrutineeTy }
            lam' = lam { params = [param'], lamType = expectedTy }
            functionTy = Pi Nothing scrutineeTy expectedTy
        in checkLambdaElabAgainst lam' functionTy `tcBind` \function' ->
             tcPure (Typed (App function' [scrutinee']) expectedTy)
      ps -> tcWarnOrFail (ArityMismatch 1 (Prelude.length ps)) `tcBind` \_ ->
        tcPure (Typed (App (Function lam) [scrutinee']) expectedTy)

checkTelescopeFieldsElab :: [(Maybe Name, Expr)] -> [(Maybe Name, Expr)] -> TC [(Maybe Name, Expr)]
checkTelescopeFieldsElab [] [] = tcPure []
checkTelescopeFieldsElab actual expected
  | Prelude.length actual /= Prelude.length expected =
      tcWarnOrFail (ArityMismatch (Prelude.length expected) (Prelude.length actual)) `tcBind` \_ ->
        tcMapM (\(mn, e) -> inferElab e `tcBind` \(e', _) -> tcPure (mn, e')) actual
checkTelescopeFieldsElab ((actualName, actualExpr):actualRest) ((expectedName, expectedTy):expectedRest) =
  checkTelescopeLabel actualName expectedName `tcBind` \_ ->
    checkElab actualExpr expectedTy `tcBind` \actualExpr' ->
      let expectedRest' = substituteTelescopeTail expectedName
            (stripElabAnnotation actualExpr') expectedRest
      in checkTelescopeFieldsElab actualRest expectedRest' `tcBind` \rest' ->
           tcPure ((actualName, actualExpr') : rest')
checkTelescopeFieldsElab _ _ = tcPure []

stripElabAnnotation :: Expr -> Expr
stripElabAnnotation = stripAllTypedExpr

-- Named row literals are reordered to the declaration's stable field order.
-- Open-row extras follow the required prefix in their original source order.
checkRowLiteralElab :: [(Maybe Name, Expr)] -> Expr -> TC [(Maybe Name, Expr)]
checkRowLiteralElab actual expectedRow =
  let required = knownRowFields expectedRow
      requiredNames = Prelude.map fst required
      actualNamed = [(label, expr) | (Just label, expr) <- actual]
      duplicateNames = actualLabels \\ nub actualLabels
      actualLabels = Prelude.map fst actualNamed
      missing = Prelude.filter (`Prelude.notElem` actualLabels) requiredNames
      extras = Prelude.filter (\(label, _) -> label `Prelude.notElem` requiredNames) actualNamed
      isOpen = rowHasOpenTail expectedRow
      reportProblems =
        (if Prelude.null duplicateNames then tcPure ()
         else tcWarnOrFail (OtherError ("duplicate row field(s): " ++ intercalate ", " duplicateNames))) `tcBind` \_ ->
        (if Prelude.null missing then tcPure ()
         else tcWarnOrFail (OtherError ("missing row field(s): " ++ intercalate ", " missing))) `tcBind` \_ ->
        (if isOpen || Prelude.null extras then tcPure ()
         else tcWarnOrFail (OtherError ("unknown row field(s): " ++ intercalate ", " (Prelude.map fst extras))))
  in reportProblems `tcBind` \_ ->
       tcMapM (\(label, fieldTy) ->
          case Prelude.lookup label actualNamed of
            Just expr -> checkElab expr fieldTy `tcBind` \expr' -> tcPure (Just label, expr')
            Nothing -> tcPure (Just label, UNDEFINED)) required `tcBind` \required' ->
         tcMapM (\(label, expr) ->
           inferElab expr `tcBind` \(expr', _) -> tcPure (Just label, expr')) extras `tcBind` \extras' ->
             tcPure (required' ++ extras')
  where
    knownRowFields (RowExtend label fieldTy rest) = (label, fieldTy) : knownRowFields rest
    knownRowFields _ = []
    rowHasOpenTail (RowExtend _ _ rest) = rowHasOpenTail rest
    rowHasOpenTail RowEmpty = False
    rowHasOpenTail _ = True

-- | Apply a function type to arguments, producing elaborated output.
-- Takes elaborated f, its type, and raw args.
-- Returns (Typed (App f' args') retTy, retTy).
inferAppElab :: Expr -> Expr -> [Expr] -> TC (Expr, Expr)
inferAppElab f' fTy args =
    emitCalleeConstraint f' `tcBind` \_ ->
      goApp RowEmpty fTy args [] `tcBind` \(elabArgs, retTy) ->
        -- Parentheses are semantically significant even when the argument list
        -- is empty: f is a function value, while f() invokes a nullary
        -- function. Dropping App here made downstream codegen emit a closure
        -- instead of a call.
        tcPure (Typed (App f' (Prelude.reverse elabArgs)) retTy, retTy)
  where
    emitCalleeConstraint expr =
      case calleeExprHead expr of
        Just fname ->
          tcAsk `tcBind` \tcEnv ->
            case envCompiler tcEnv of
              Just cenv ->
                case lookupLambda fname cenv of
                  Just lam ->
                    if hasSemanticImplicitLambda lam
                      then emitStructConstraint fname lam
                      else tcPure ()
                  Nothing -> tcPure ()
              Nothing -> tcPure ()
        Nothing -> tcPure ()

    goApp accumulated ty [] acc =
      let (resultRow, resultTy) = splitComputationType ty
      in rowUnion accumulated resultRow `tcBind` \combined ->
           tcPure (acc, mkComputationType combined resultTy)
    goApp accumulated (Pi binder paramTy retTy) (arg:rest) acc =
      elaborateArgument arg paramTy `tcBind` \(acceptedArg, argumentRow) ->
        rowUnion accumulated argumentRow `tcBind` \accumulated' ->
          let acceptedTerm = stripOuterType acceptedArg
              substituted = substituteDependentTail binder acceptedTerm retTy
          in withCompilerEnv (tcPure substituted)
               (\env -> tcPure (normalizeTy env substituted)) `tcBind` \retTy' ->
                 applySubst retTy' `tcBind` \retTy'' ->
                   goApp accumulated' retTy'' rest (acceptedArg:acc)
    -- Unknown function type: create fresh vars
    goApp accumulated (Meta v) remaining acc =
      tcMapM inferElab remaining `tcBind` \pairs ->
        let parts = Prelude.map (splitComputationType . snd) pairs
            args' = Prelude.zipWith
              (\(expression, _) (_, valueTy) -> annotateValue valueTy expression)
              pairs parts
            argTys = Prelude.map snd parts
        in tcFoldM (\row (nextRow, _) -> rowUnion row nextRow)
             accumulated parts `tcBind` \combined ->
               freshMeta `tcBind` \retTy ->
                 let fnTy = Prelude.foldr (\a b -> Pi Nothing a b) retTy argTys
                 in bind v fnTy `tcBind` \_ ->
                      tcPure (Prelude.reverse acc ++ args', mkComputationType combined retTy)
    -- Type variable (Id "a") — might be a function type
    goApp accumulated ty@(Id n) remaining acc
      | not (Prelude.null n) && Data.Char.isLower (Prelude.head n) =
      tcMapM inferElab remaining `tcBind` \pairs ->
        let parts = Prelude.map (splitComputationType . snd) pairs
            args' = Prelude.zipWith
              (\(expression, _) (_, valueTy) -> annotateValue valueTy expression)
              pairs parts
            argTys = Prelude.map snd parts
        in tcFoldM (\row (nextRow, _) -> rowUnion row nextRow)
             accumulated parts `tcBind` \combined ->
               freshMeta `tcBind` \retTy ->
                 let fnTy = Prelude.foldr (\a b -> Pi Nothing a b) retTy argTys
                 in tcTry (unify ty fnTy) `tcBind` \_ ->
                      tcPure (Prelude.reverse acc ++ args', mkComputationType combined retTy)
    -- Not an arrow type — error
    goApp accumulated ty remaining acc =
      let isConcrete = case ty of
            Id n -> not (Prelude.null n) && (Prelude.head n >= 'A' && Prelude.head n <= 'Z')
            App (Id n) _ -> not (Prelude.null n) && (Prelude.head n >= 'A' && Prelude.head n <= 'Z')
            U _ -> True
            _ -> False
          errMsg = OtherError $ "Cannot apply non-function type '" ++ showTy ty ++ "' to " ++ show (Prelude.length remaining) ++ " argument(s)"
          reportErr = if isConcrete then tcHardWarn errMsg else tcWarnOrFail errMsg
      in tcMapM inferElab remaining `tcBind` \pairs ->
           let args' = Prelude.map fst pairs
               parts = Prelude.map (splitComputationType . snd) pairs
           in tcFoldM (\row (nextRow, _) -> rowUnion row nextRow)
                accumulated parts `tcBind` \combined ->
                  reportErr `tcBind` \_ ->
                    freshMeta `tcBind` \retTy ->
                      tcPure (Prelude.reverse acc ++ args', mkComputationType combined retTy)

    stripOuterType (Typed e _) = stripOuterType e
    stripOuterType e = e

    elaborateArgument argument@(Function _) expectedTy =
      checkElab argument expectedTy `tcBind` \accepted ->
        tcPure (accepted, RowEmpty)
    elaborateArgument argument@(Lit (LVec _)) expectedTy =
      checkElab argument expectedTy `tcBind` \accepted ->
        tcPure (accepted, RowEmpty)
    elaborateArgument argument@(Lit (LString _)) expectedTy =
      checkElab argument expectedTy `tcBind` \accepted ->
        tcPure (accepted, RowEmpty)
    elaborateArgument argument expectedTy =
      inferElab argument `tcBind` \(argument', argumentTy) ->
        let (argumentRow, argumentValueTy) = splitComputationType argumentTy
        in acceptArgument argument' argumentValueTy expectedTy `tcBind` \accepted ->
             tcPure (accepted, argumentRow)

    acceptArgument elaborated inferredTy expectedTy =
      tcTry (definitionallyEqual inferredTy expectedTy) `tcBind` \equal ->
        case equal of
          Just _ -> tcPure (annotateValue expectedTy elaborated)
          Nothing -> tcWithContext "argument of elaborated application"
            (subtype inferredTy expectedTy) `tcBind` \_ ->
              tcPure (Typed
                (SubtypeCoerce (stripOuterType elaborated) inferredTy expectedTy)
                expectedTy)

    annotateValue valueTy typed@(Typed _ computationTy)
      | computationTy == valueTy = typed
      | otherwise = Typed typed valueTy
    annotateValue valueTy expression = Typed expression valueTy

-- | Infer type of a Lambda definition and return elaborated form.
-- Returns (Function elaboratedLam, funcType).
calleeExprHead :: Expr -> Maybe Name
calleeExprHead (Typed e _) = calleeExprHead e
calleeExprHead (Id n) = Just n
calleeExprHead (Function lam) = Just (lamName lam)
calleeExprHead _ = Nothing

exprToTypeNameR :: Expr -> Maybe Name
exprToTypeNameR (Typed expression ty) = case exprToTypeNameR ty of
  Just typeName | isLowercaseTypeVar typeName ->
    case exprToTypeNameR expression of
      Just concrete -> Just concrete
      Nothing -> Just typeName
  result -> result
exprToTypeNameR (Lit literal) = litTypeName literal
exprToTypeNameR (Id n) = Just n
exprToTypeNameR (App (Id n) _) = Just n
exprToTypeNameR _ = Nothing

obligationFromImplicitType :: Name -> ObligationOrigin -> [Expr] -> Expr -> Maybe SemanticObligation
obligationFromImplicitType methodName origin exprArgs implTy =
  case implTy of
    NamedRef (App (Id structName) typeArgs) tag ->
      mkStructure structName (Just tag) (Maybe.mapMaybe exprToTypeNameR typeArgs)
    NamedRef (Id structName) tag ->
      mkStructure structName (Just tag) []
    App (Id structName) typeArgs ->
      mkStructure structName Nothing (Maybe.mapMaybe exprToTypeNameR typeArgs)
    Id structName ->
      mkStructure structName Nothing []
    _ -> Nothing
  where
    mkStructure structName tag typeArgs = Just StructureObligation
      { oblMethod = methodName
      , oblId = obligationSemanticId methodName structName tag typeArgs
      , oblClass = structName
      , oblTag = tag
      , oblTypeArgs = typeArgs
      , oblExprArgs = exprArgs
      , oblOrigin = origin
      }

callKindForHead :: Environment -> Maybe SemanticWitness -> Name -> [Expr] -> Expr -> ElabCallKind
callKindForHead cenv mWitness fname exprArgs fTy =
  case mWitness of
    Just w -> EvidenceCall w
    Nothing | Just request <- effectRequestFor cenv Nothing fname fTy ->
      EffectCall request
    Nothing | Just operationIds <- Map.lookup fname (effectOps cenv) ->
      let effectName = case operationIds of
            operation:_ -> operationEffect operation
            [] -> ""
      in HandlerCall HandlerObligation
          { oblMethod = fname
          , oblId = obligationSemanticId fname effectName Nothing []
          , oblClass = effectName
          , oblTag = Nothing
          , oblTypeArgs = []
          , oblExprArgs = exprArgs
          , oblOrigin = OriginCallSite
          }
    Nothing ->
      case lookupLambda fname cenv of
        Just lam ->
          if isCompilerIntrinsicLambda lam
          then IntrinsicCall fname
          else case obligationFromStructureMethod cenv fname exprArgs of
              -- Structure ownership is authoritative. Method wrappers may
              -- expose an implicit type binder rather than an evidence binder,
              -- or lose that binder after checked elaboration.
              Just obligation -> SemanticCall obligation
              Nothing -> case params lam of
                (Var _ (Implicit implTy) _ : _) ->
                  maybe DirectCall SemanticCall
                    (obligationFromImplicitType fname OriginCallSite exprArgs implTy)
                _ -> DirectCall
        Nothing -> DirectCall

-- Standalone intrinsic declarations are stored as ordinary implicit wrappers
-- so calls participate in inference. Classification must inspect the wrapped
-- provider marker as well as a bare intrinsic body; otherwise one intrinsic
-- may inline opportunistically while another leaks as a direct runtime call.
isCompilerIntrinsicLambda :: Lambda -> Bool
isCompilerIntrinsicLambda lambda = body lambda == Intrinsic || wrapped (body lambda)
  where
    wrapped expression = case expression of
      PatternMatches [CaseOf [] (Function implementation) _] ->
        body implementation == Intrinsic
      PatternMatches [ExpandedCase [] (Function implementation) _] ->
        body implementation == Intrinsic
      Typed inner _ -> wrapped inner
      _ -> False

-- Structure method wrappers retain the structure's implicit type binders, but
-- their semantic owner is recorded by the Structure declaration. Recover that
-- owner while declarations are still available so later IR never has to infer
-- a multi-parameter structure's argument order from runtime values.
obligationFromStructureMethod :: Environment -> Name -> [Expr]
                              -> Maybe SemanticObligation
obligationFromStructureMethod env methodName exprArgs =
  selected >>= \(structureName, structureLambda, bindings) ->
    let typeArgs =
          [ Maybe.fromMaybe variable
              (Map.lookup variable bindings >>= exprToTypeNameR)
          | variable <- Prelude.map name (params structureLambda)
          ]
    in Just StructureObligation
        { oblMethod = methodName
        , oblId = obligationSemanticId methodName structureName Nothing typeArgs
        , oblClass = structureName
        , oblTag = Nothing
        , oblTypeArgs = typeArgs
        , oblExprArgs = exprArgs
        , oblOrigin = OriginCallSite
        }
  where
    roots = structureMethodRootCandidates env methodName
    matching =
      [ (structureName, structureLambda, bindings)
      | (structureName, structureLambda, signature) <- roots
      , Just bindings <-
          [structureMethodArgumentBindings structureLambda signature exprArgs]
      ]
    selected = case structureMethodOwners env methodName of
      [(structureName, structureLambda, signature)] ->
        let bindings = Maybe.fromMaybe Map.empty
              (structureMethodArgumentBindings structureLambda signature exprArgs)
        in Just (structureName, structureLambda, bindings)
      _ -> case matching of
        [candidate] -> Just candidate
        _ -> Nothing

-- Stage-R must preserve the same owner selected by overload checking. Match
-- the checked argument types against each root member telescope and retain the
-- structure-variable substitution. A constructor variable in head position,
-- such as @c@ in @c(a)@, binds to the concrete constructor rather than to the
-- whole applied type.
structureMethodArgumentBindings :: Lambda -> Lambda -> [Expr]
                                -> Maybe (Map.HashMap Name Expr)
structureMethodArgumentBindings structureLambda signature arguments
  | Prelude.length parameters /= Prelude.length arguments = Nothing
  | otherwise = Prelude.foldl step (Just Map.empty)
      (Prelude.zip parameters arguments)
  where
    parameters = params signature
    valueBinderNames = Prelude.map name parameters
    signatureTypes = lamType signature : Prelude.map typ parameters
    freeSignatureVariables =
      [ variable
      | variable <- Set.toAscList
          (Set.unions (Prelude.map collectFreeTypeVarIds signatureTypes))
      , isLowercaseTypeVar variable
      , variable `Prelude.notElem` valueBinderNames
      ]
    typeVariables = Set.fromList
      (Prelude.map name (params structureLambda) ++ freeSignatureVariables)

    step Nothing _ = Nothing
    step bindings (parameter, argument) =
      case structureArgumentType argument of
        Nothing -> bindings
        Just argumentTy -> bindings >>= \current ->
          matchStructureMethodType typeVariables current
            (typ parameter) argumentTy

structureArgumentType :: Expr -> Maybe Expr
structureArgumentType expression = case expression of
  Typed inner ty
    | isOpenAnnotation ty -> case structureArgumentType inner of
        Just concrete -> Just concrete
        Nothing -> Just ty
    | otherwise -> Just ty
  Lit literal -> Id <$> litTypeName literal
  SubtypeCoerce _ _ targetTy -> Just targetTy
  ReprCast _ targetTy -> Just targetTy
  _ -> Nothing
  where
    isOpenAnnotation ty = case ty of
      Id typeName -> isLowercaseTypeVar typeName
      App (Id typeName) _ -> isLowercaseTypeVar typeName
      Typed _ inner -> isOpenAnnotation inner
      Meta _ -> True
      UNDEFINED -> True
      _ -> False

matchStructureMethodType :: Set.Set Name -> Map.HashMap Name Expr -> Expr -> Expr
                         -> Maybe (Map.HashMap Name Expr)
matchStructureMethodType variables bindings patternTy actualTy =
  case (stripType patternTy, stripType actualTy) of
    (Id variable, actual)
      | Set.member variable variables -> bind variable actual
    (Id expected, Id actual)
      | expected == actual -> Just bindings
    (App (Id variable) patternArgs, App actualHead actualArgs)
      | Set.member variable variables
      , Prelude.length patternArgs == Prelude.length actualArgs ->
          bind variable actualHead >>= \withHead ->
            matchMany withHead patternArgs actualArgs
    (App patternHead patternArgs, App actualHead actualArgs)
      | Prelude.length patternArgs == Prelude.length actualArgs ->
          matchStructureMethodType variables bindings patternHead actualHead
            >>= \withHead -> matchMany withHead patternArgs actualArgs
    (Pi patternName patternArg patternResult,
     Pi actualName actualArg actualResult)
      | patternName == actualName ->
          matchStructureMethodType variables bindings patternArg actualArg
            >>= \withArg ->
              matchStructureMethodType variables withArg patternResult actualResult
    (Telescope patternFields, Telescope actualFields)
      | Prelude.length patternFields == Prelude.length actualFields
      , Prelude.and (Prelude.zipWith compatible patternFields actualFields) ->
          matchMany bindings (Prelude.map snd patternFields)
            (Prelude.map snd actualFields)
    (expected, actual)
      | expected == actual -> Just bindings
    _ -> Nothing
  where
    stripType (Typed _ ty) = stripType ty
    stripType (Implicit ty) = stripType ty
    stripType ty = ty

    bind variable actual = case Map.lookup variable bindings of
      Nothing -> Just (Map.insert variable actual bindings)
      Just previous | previous == actual -> Just bindings
      _ -> Nothing

    matchMany initial patterns actuals = Prelude.foldl matchOne (Just initial)
      (Prelude.zip patterns actuals)
    matchOne Nothing _ = Nothing
    matchOne (Just current) (patternPart, actualPart) =
      matchStructureMethodType variables current patternPart actualPart

    compatible (patternName, _) (actualName, _) =
      actualName == Nothing || patternName == actualName

structureMethodOwners :: Environment -> Name -> [(Name, Lambda, Lambda)]
structureMethodOwners env methodName =
  [ owner
  | owner@(structureName, _, _) <- roots
  , Prelude.all (isRootOf structureName) roots
  ]
  where
    roots = structureMethodRootCandidates env methodName
    -- Extending a structure copies inherited members into the child
    -- declaration. Their semantic owner remains the nearest common root that
    -- introduced the member; unrelated same-name members stay ambiguous.
    isRootOf rootName (candidateName, _, _) =
      rootName `Prelude.elem` getAllParents candidateName env

-- Same-named methods in unrelated algebras are ordinary evidence overloads.
-- Keep only the declaration that introduced each inherited method family;
-- copied child members are not independent overload candidates.
structureMethodRootCandidates :: Environment -> Name -> [(Name, Lambda, Lambda)]
structureMethodRootCandidates env methodName =
  [ candidate
  | candidate@(candidateName, _, _) <- candidates
  , not (Prelude.any (isStrictAncestorOf candidateName) candidates)
  ]
  where
    candidates =
      [ (structureName, structureLambda, signature)
      | (structureName, Structure structureLambda _) <- Map.toList (types env)
      , signature <- structureMethodSignatures structureLambda methodName
      ]
    isStrictAncestorOf candidateName (otherName, _, _) =
      otherName /= candidateName
        && otherName `Prelude.elem` getAllParents candidateName env

structureMethodSignatures :: Lambda -> Name -> [Lambda]
structureMethodSignatures structureLambda methodName = case body structureLambda of
  DeclBlock members -> case Prelude.reverse
      [ signature
      | member <- members
      , Just signature <- [structureMemberSignature member]
      , lamName signature == methodName
      ] of
    -- A declaration followed by a default body defines one algebra member.
    -- The body-side signature is authoritative because it is the executable
    -- declaration checked against the preceding contract.
    signature:_ -> [signature]
    [] -> []
  _ -> []

structureMemberSignature :: Expr -> Maybe Lambda
structureMemberSignature (Function signature) = Just signature
structureMemberSignature (Value value valueBody) =
  Just (mkLambda (Surface.name value) [] valueBody (typ value))
structureMemberSignature _ = Nothing

isGlobalValue :: Environment -> Name -> Bool
isGlobalValue env memberName = Map.member memberName (topBindings env)
  || Prelude.any ownsValue
  [structureLambda
  | Structure structureLambda _ <- Map.elems (types env)
  ]
  where
    ownsValue structureLambda = case body structureLambda of
      DeclBlock members -> Prelude.any isNamedValue members
      _ -> False
    isNamedValue (Value value _) = Surface.name value == memberName
    isNamedValue _ = False

callKindForExpr :: Environment -> Maybe SemanticWitness -> Expr -> [Expr] -> Expr -> ElabCallKind
callKindForExpr env mWitness callee exprArgs fTy =
  case unwrap callee of
    RecFieldAccess (methodName, _) receiver
      | isSuperReceiver receiver -> SuperCall methodName
    RecFieldAccess ("new", _) (Id className)
      | Map.member className (classDecls env) -> MethodCall "new"
    RecFieldAccess (operationName', _) (Id rowLabel)
      | Just request <- effectRequestFor env (Just rowLabel) operationName' fTy ->
          EffectCall request
    RecFieldAccess (methodName, _) receiver
      | Just className <- classReceiverName receiver
      , Just classMeta <- Map.lookup className (classDecls env)
      , Map.member methodName (cmStaticMethods classMeta) -> MethodCall methodName
      | isClassReceiver receiver -> MethodCall methodName
      | otherwise -> DirectCall
    other -> case calleeExprHead other of
      Just fname -> callKindForHead env mWitness fname exprArgs fTy
      Nothing -> DirectCall
  where
    unwrap (Typed e _) = unwrap e
    unwrap e = e
    isSuperReceiver receiver = case unwrap receiver of
      Id "super" -> True
      _ -> False
    classReceiverName receiver = case unwrap receiver of
      Id className -> Just className
      _ -> Nothing
    isClassReceiver receiver = case expressionType receiver of
      Just receiverType -> maybe False (`Map.member` classDecls env)
        (exprToTypeNameR receiverType)
      Nothing -> False
    expressionType (Typed _ ty) = Just ty
    expressionType (SubtypeCoerce _ _ toTy) = Just toTy
    expressionType _ = Nothing

effectRequestFor :: Environment -> Maybe Name -> Name -> Expr -> Maybe EffectRequest
effectRequestFor env requestedLabel operationName' computationTy = do
  operationIds <- Map.lookup operationName' (effectOps env)
  let (row, resultTy) = splitComputationType computationTy
      matches =
        [ (operationId, label, effectTy, declaration)
        | operationId <- operationIds
        , (label, effectTy) <- rowFields row
        , maybe True (== label) requestedLabel
        , effectTypeHead effectTy == Just (operationEffect operationId)
        , Just declaration <- [Map.lookup (operationEffect operationId) (effectDecls env)]
        ]
  (operationId, label, effectTy, declaration) <- case matches of
    [single] -> Just single
    [] -> recoverUniqueOperation operationIds
    _ -> Nothing
  slot <- effectSlotId label effectTy
  pure EffectRequest
    { requestOperation = operationId
    , requestSlot = slot
    , requestRowLabel = label
    , requestEffectType = effectTy
    , requestResultType = resultTy
    , requestResumption = effectResumptionMode declaration
    }
  where
    rowFields (RowExtend label effectTy rest) =
      (label, effectTy) : rowFields rest
    rowFields _ = []

    -- Sequencing checks an effectful expression and then presents its value to
    -- an immediate continuation. That value-only annotation can surround the
    -- original computation annotation by the time Stage-R is constructed.
    -- Static checking has already resolved the call; recover only the
    -- unambiguous, non-parameterized case here. Qualified and same-name calls
    -- must retain an exact row match above.
    recoverUniqueOperation [operationId]
      | requestedLabel == Nothing
      , Just declaration <- Map.lookup (operationEffect operationId) (effectDecls env)
      , Prelude.null (effectParameters declaration) =
          Just ( operationId
               , defaultEffectLabel (operationEffect operationId)
               , Id (operationEffect operationId)
               , declaration
               )
      | otherwise = Nothing
    recoverUniqueOperation _ = Nothing

    defaultEffectLabel [] = "effect"
    defaultEffectLabel (first:rest) = Data.Char.toLower first : rest

hasSemanticImplicitLambda :: Lambda -> Bool
hasSemanticImplicitLambda lam =
  case params lam of
    (Var _ (Implicit implTy) _ : _) ->
      case implTy of
        Id _ -> True
        App (Id _) _ -> True
        NamedRef (Id _) _ -> True
        NamedRef (App (Id _) _) _ -> True
        _ -> False
    _ -> False

inferLambdaElab :: Lambda -> TC (Expr, Expr)
inferLambdaElab lam =
  let ps = case params lam of
        (Var _ (Implicit _) _):rest -> rest
        p -> p
      selfName = lamName lam
      ctx = if selfName /= "" then "function '" ++ selfName ++ "'" else "anonymous lambda"
      setSrcInfo env = case lamSrcInfo lam of
        SourceInteractive -> env
        si -> env { tcSourceInfo = Just si }
  in tcLocal setSrcInfo $ tcWithContext ctx (
    tcMapM (\(Var n tp _) ->
       normalizeTypeExpr tp `tcBind` \ty -> tcPure (n, ty)) ps `tcBind` \paramBindings ->
     normalizeTypeExpr (lamType lam) `tcBind` \retTy ->
     let paramTys0 = Prelude.map snd paramBindings
         paramNames = Prelude.map fst paramBindings
     in tcAsk `tcBind` \tcEnv ->
     let nameInGlobalEnv = case envCompiler tcEnv of
           Nothing -> False
           Just cenv -> case lookupLambda selfName cenv of
             Just _ -> True
             Nothing -> case lookupConstructor selfName cenv of
               Just _ -> True
               Nothing -> False
     in (case retTy of
           Meta _ -> freshMeta
           _      -> tcPure (Prelude.foldr (\a b -> Pi Nothing a b) retTy paramTys0)
        ) `tcBind` \selfTy ->
     let extendEnv env = env { varTypes =
           (if selfName /= "" && selfName `Prelude.notElem` paramNames && not nameInGlobalEnv
            then Map.insert selfName selfTy else id) $
           Prelude.foldl (\m (n,t) -> Map.insert n t m) (varTypes env) paramBindings }
     in tcLocal extendEnv (
            case retTy of
              Meta _ -> inferElab (body lam)
              _      -> checkElab (body lam) retTy `tcBind` \body' -> tcPure (body', retTy)
          ) `tcBind` \(elabBody, bodyTy) ->
            let paramTys = Prelude.map snd paramBindings
                funcTy = Prelude.foldr (\a b -> Pi Nothing a b) bodyTy paramTys
                -- Lambda stores its parameter telescope separately; lamType is
                -- therefore the result type, matching raw and Stage-R lambdas.
                elabLam = lam { body = elabBody, lamType = bodyTy }
            in tcPure (Function elabLam, funcTy)
    )

-- | Infer let bindings with elaboration and body (with let-polymorphism).
inferLetBindsElabAndBody :: [(Var, Expr)] -> Expr -> TC (Expr, Expr)
inferLetBindsElabAndBody binds bodyExpr = goLet binds [] RowEmpty `tcBind` \(elabBinds, body', bodyTy) ->
  tcPure (Typed (LetIn (Prelude.reverse elabBinds) body') bodyTy, bodyTy)
  where
    goLet [] acc accumulatedRow =
      inferElab bodyExpr `tcBind` \(body', bodyComputation) ->
        let (bodyRow, bodyTy) = splitComputationType bodyComputation
        in rowUnion accumulatedRow bodyRow `tcBind` \combined ->
             tcPure (acc, body', mkComputationType combined bodyTy)
    goLet ((v, e):rest) acc accumulatedRow =
      inferElab e `tcBind` \(e', computationTy) ->
        let (bindingRow, valueTy) = splitComputationType computationTy
        in generalize valueTy `tcBind` \genTy ->
          rowUnion accumulatedRow bindingRow `tcBind` \combined ->
            tcLocal (\env -> env { varTypes = Map.insert (Surface.name v) genTy (varTypes env) })
              (goLet rest ((v, e'):acc) combined)

-- | Infer the type of an action statement with elaboration.
inferActionStmtElab :: ActionStmt -> TC (ActionStmt, Expr)
inferActionStmtElab (ActionBind n expr) =
  inferElab expr `tcBind` \(e', ty) -> tcPure (ActionBind n e', ty)
inferActionStmtElab (ActionLet n expr) =
  inferElab expr `tcBind` \(e', ty) -> tcPure (ActionLet n e', ty)
inferActionStmtElab (ActionExpr expr) =
  inferElab expr `tcBind` \(e', ty) -> tcPure (ActionExpr e', ty)

-- | Zonk an elaborated AST: resolve all Meta variables in Typed wrappers.
zonkExpr :: Expr -> TC Expr
zonkExpr (Typed e t) =
  zonkExpr e `tcBind` \e' ->
    zonk t `tcBind` \t' ->
      tcPure (Typed e' t')
zonkExpr (App f args) =
  zonkExpr f `tcBind` \f' ->
    tcMapM zonkExpr args `tcBind` \args' ->
      tcPure (App f' args')
zonkExpr (Function lam) =
  zonkExpr (body lam) `tcBind` \body' ->
    zonk (lamType lam) `tcBind` \lt' ->
      tcMapM (\v -> zonk (typ v) `tcBind` \t' -> tcPure (v { typ = t' })) (params lam) `tcBind` \ps' ->
        tcPure (Function (lam { body = body', params = ps', lamType = lt' }))
zonkExpr (LetIn binds bodyExpr) =
  tcMapM (\(v, e) -> zonkExpr e `tcBind` \e' -> tcPure (v, e')) binds `tcBind` \binds' ->
    zonkExpr bodyExpr `tcBind` \body' ->
      tcPure (LetIn binds' body')
zonkExpr (Unpack package witness payload bodyExpr) =
  zonkExpr package `tcBind` \package' ->
    zonkExpr bodyExpr `tcBind` \body' ->
      tcPure (Unpack package' witness payload body')
zonkExpr (ExistentialPack witnesses payload resultTy) =
  tcMapM zonk witnesses `tcBind` \witnesses' ->
    zonkExpr payload `tcBind` \payload' ->
      zonk resultTy `tcBind` \resultTy' ->
        tcPure (ExistentialPack witnesses' payload' resultTy')
zonkExpr (IfThenElse c t e) =
  zonkExpr c `tcBind` \c' ->
    zonkExpr t `tcBind` \t' ->
      zonkExpr e `tcBind` \e' ->
        tcPure (IfThenElse c' t' e')
zonkExpr (CaseOf cv ex si) =
  tcMapM (\v -> zonkExpr (val v) `tcBind` \v' -> tcPure (v { val = v' })) cv `tcBind` \cv' ->
    zonkExpr ex `tcBind` \ex' ->
      tcPure (CaseOf cv' ex' si)
zonkExpr (ExpandedCase checks bodyExpr si) =
  tcMapM zonkCheck checks `tcBind` \checks' ->
    zonkExpr bodyExpr `tcBind` \body' ->
      tcPure (ExpandedCase checks' body' si)
zonkExpr (PatternMatches cases) =
  tcMapM zonkExpr cases `tcBind` \cases' ->
    tcPure (PatternMatches cases')
zonkExpr (ConTuple ct args) =
  tcMapM zonkExpr args `tcBind` \args' ->
    tcPure (ConTuple ct args')
zonkExpr (NTuple fields) =
  tcMapM (\(mn, e) -> zonkExpr e `tcBind` \e' -> tcPure (mn, e')) fields `tcBind` \fs' ->
    tcPure (NTuple fs')
zonkExpr (Telescope fields) =
  tcMapM (\(mn, fieldTy) -> zonk fieldTy `tcBind` \fieldTy' -> tcPure (mn, fieldTy')) fields `tcBind` \fields' ->
    tcPure (Telescope fields')
zonkExpr (ActionBlock stmts) =
  tcMapM zonkActionStmt stmts `tcBind` \stmts' ->
    tcPure (ActionBlock stmts')
zonkExpr (BinaryOp op l r) =
  zonkExpr l `tcBind` \l' ->
    zonkExpr r `tcBind` \r' ->
      tcPure (BinaryOp op l' r')
zonkExpr (UnaryOp op e) =
  zonkExpr e `tcBind` \e' ->
    tcPure (UnaryOp op e')
zonkExpr (ArrayLit es) =
  tcMapM zonkExpr es `tcBind` \es' ->
    tcPure (ArrayLit es')
zonkExpr (RecFieldAccess ac e) =
  zonkExpr e `tcBind` \e' ->
    tcPure (RecFieldAccess ac e')
zonkExpr (ReprCast e t) =
  zonkExpr e `tcBind` \e' ->
    tcPure (ReprCast e' t)
zonkExpr (SubtypeCoerce e fromTy toTy) =
  zonkExpr e `tcBind` \e' ->
    applySubst fromTy `tcBind` \fromTy' ->
      applySubst toTy `tcBind` \toTy' ->
        tcPure (SubtypeCoerce e' fromTy' toTy')
zonkExpr (LevelConstrained cs ty) =
  applySubst ty `tcBind` \ty' -> tcPure (LevelConstrained cs ty')
zonkExpr (HandleWith c h) =
  zonkExpr c `tcBind` \c' ->
    tcMapM (\(label, handler) -> zonkExpr handler `tcBind` \handler' ->
      tcPure (label, handler')) h `tcBind` \h' ->
        tcPure (HandleWith c' h')
zonkExpr (Statements stmts) =
  tcMapM zonkExpr stmts `tcBind` \stmts' ->
    tcPure (Statements stmts')
zonkExpr (Implicit e) =
  zonkExpr e `tcBind` \e' ->
    tcPure (Implicit e')
-- Atoms and non-value exprs: return as-is
zonkExpr e = tcPure e

-- | Zonk a pattern check expression
zonkCheck :: Expr -> TC Expr
zonkCheck (PatternGuard pc e) =
  zonkExpr e `tcBind` \e' -> tcPure (PatternGuard pc e')
zonkCheck other = tcPure other

-- | Zonk an action statement
zonkActionStmt :: ActionStmt -> TC ActionStmt
zonkActionStmt (ActionExpr e) =
  zonkExpr e `tcBind` \e' -> tcPure (ActionExpr e')
zonkActionStmt (ActionBind n e) =
  zonkExpr e `tcBind` \e' -> tcPure (ActionBind n e')
zonkActionStmt (ActionLet n e) =
  zonkExpr e `tcBind` \e' -> tcPure (ActionLet n e')

-- | Constraints named by a function's `requires` clause are discharged by
-- its lexical evidence binders. Call sites must still supply concrete,
-- coherent evidence; Stage-R records these binders and their member witnesses.
dischargeRequiredConstraints :: [Expr] -> TC ()
dischargeRequiredConstraints requirements =
  let names = Prelude.map requirementName requirements
  in tcModify (\st -> st { constraints = Prelude.filter
      (not . suppliedBy names) (constraints st) })
  where
    requirementName (Id n) = n
    requirementName (App (Id n) _) = n
    requirementName (NamedRef (Id n) _) = n
    requirementName (NamedRef (App (Id n) _) _) = n
    requirementName _ = ""
    suppliedBy names (CStructure structureName _ _ _) = structureName `Prelude.elem` names
    suppliedBy _ _ = False

-- Functions and named actions share one checked lambda representation after
-- environment construction. Both must therefore cross the same elaboration
-- boundary: validation alone is insufficient because Stage-R consumes the
-- resolved terms produced here (including exact effect-installation slots).
checkTopLevelLambdaElab :: Lambda -> TC [(Name, Lambda, [SchemeBinder])]
checkTopLevelLambdaElab lam =
  let setSrcInfo env = case lamSrcInfo lam of
        SourceInteractive -> env
        si -> env { tcSourceInfo = Just si }
  in tcLocal setSrcInfo (
    inferLambdaElab lam `tcBind` \(elabExpr, _funcTy) ->
      dischargeRequiredConstraints (lamRequires lam) `tcBind` \_ ->
      resolveConstraints `tcBind` \_ ->
        case elabExpr of
          Function elabLam ->
            -- T1.3: generalize residual metas into fresh rigid type variables
            -- before zonking. This is classic Hindley-Milner generalization: free
            -- metas that don't escape through the environment become polymorphic
            -- type params, so downstream passes see `(t0)` not `?t0`.
            generalizeLambdaMetas elabLam `tcBind` \(genLam, schemeBinders) ->
            zonkExpr (body genLam) `tcBind` \zonkedBody ->
              tcMapM (\v -> zonk (typ v) `tcBind` \t -> tcPure (v { typ = t })) (params genLam) `tcBind` \zonkedParams ->
                zonk (lamType genLam) `tcBind` \zonkedRetTy ->
                  let finalLam = genLam { body = zonkedBody, params = zonkedParams, lamType = zonkedRetTy }
                  in tcPure [(lamName finalLam, finalLam, schemeBinders)]
          _ -> tcPure []
    )

-- | Elaborate a top-level declaration and return elaborated Lambdas together
-- with the exact metavariables generalized into their declaration schemes.
-- Returns a list of (name, elaboratedLambda, inferredSchemeBinders) triples.
-- For others: returns []
checkTopLevelElab :: Expr -> TC [(Name, Lambda, [SchemeBinder])]
checkTopLevelElab (PrivateDecl declaration) = checkTopLevelElab declaration
checkTopLevelElab (Function lam) = checkTopLevelLambdaElab lam
checkTopLevelElab (Action lam) = checkTopLevelLambdaElab lam

checkTopLevelElab (Instance structName mTag targs impls reqs) =
  -- First run the existing checkTopLevel logic for validation
  checkTopLevel (Instance structName mTag targs impls reqs) `tcBind` \_ ->
    -- Then elaborate each Function impl body
    tcMapM (\impl -> case impl of
      Function implLam ->
        tcTry (inferLambdaElab implLam) `tcBind` \mResult ->
          case mResult of
            Just (Function elabLam, _) ->
              -- T1.3: same generalization as for top-level functions.
              generalizeLambdaMetas elabLam `tcBind` \(genLam, schemeBinders) ->
              zonkExpr (body genLam) `tcBind` \zonkedBody ->
                tcMapM (\v -> zonk (typ v) `tcBind` \t -> tcPure (v { typ = t })) (params genLam) `tcBind` \zonkedParams ->
                  zonk (lamType genLam) `tcBind` \zonkedRetTy ->
                    let typeNames = Prelude.map instanceKeyTypeName targs
                        key = mkInstanceKey (lamName genLam) typeNames mTag
                    in tcPure [(key, genLam
                          { body = zonkedBody
                          , params = zonkedParams
                          , lamType = zonkedRetTy
                          }, schemeBinders)]
            _ -> tcPure []
      _ -> tcPure []
    ) impls `tcBind` \results ->
      tcPure (Prelude.concat results)
  where
    instanceKeyTypeName = semanticTypeKey

checkTopLevelElab reprDecl@(Repr userType storageType _ members _) =
  checkTopLevel reprDecl `tcBind` \_ ->
    tcMapM elaborateConversion members `tcBind` \results ->
      tcPure (Maybe.mapMaybe id results)
  where
    userKey = mkReprKey userType
    storageKey = mkReprKey storageType
    conversionKey conversionName
      | conversionName == "toRepr" =
          Just (reprConversionKey ReprToStorage userKey storageKey)
      | conversionName == "fromRepr" =
          Just (reprConversionKey ReprFromStorage userKey storageKey)
      | otherwise = Nothing
    elaborateConversion (Function conversion) =
      case conversionKey (lamName conversion) of
        Nothing -> tcPure Nothing
        Just key ->
          tcTry (inferLambdaElab conversion) `tcBind` \result ->
            case result of
              Just (Function elaborated, _) ->
                generalizeLambdaMetas elaborated `tcBind` \(generalized, schemeBinders) ->
                  zonkExpr (body generalized) `tcBind` \zonkedBody ->
                    tcMapM (\variable -> zonk (typ variable) `tcBind` \resolvedType ->
                      tcPure (variable { typ = resolvedType }))
                      (params generalized) `tcBind` \zonkedParams ->
                        zonk (lamType generalized) `tcBind` \zonkedResult ->
                          let renameSelf expression = case expression of
                                Id name' | name' == lamName conversion -> Id key
                                other -> other
                              finalLambda = generalized
                                { lamName = key
                                , body = traverseExpr renameSelf zonkedBody
                                , params = zonkedParams
                                , lamType = zonkedResult
                                }
                          in tcPure (Just (key, finalLambda, schemeBinders))
              _ -> tcPure Nothing
    elaborateConversion _ = tcPure Nothing

checkTopLevelElab classDecl@(ClassDecl classLam cinfo) =
  checkTopLevel classDecl `tcBind` \_ ->
    let className = lamName classLam
        methods = case body classLam of
          DeclBlock exs -> [instantiateClassSelf className lam | Function lam <- exs]
          _ -> []
        isStatic methodName =
          Prelude.lookup methodName (classMethodMods cinfo) == Just MStatic
        implementationName methodName
          | isStatic methodName = staticMethodImplementationName className methodName
          | otherwise = methodImplementationName className methodName
        methodEnv env = env { varTypes =
          case classParent cinfo of
            Just (parentName, _) -> Map.insert "super" (Id parentName)
                (Map.insert "self" (Id className) (varTypes env))
            Nothing -> Map.insert "self" (Id className) (varTypes env) }
        elaborateMethod methodLam = tcLocal methodEnv $
          inferLambdaElab methodLam `tcBind` \(elabExpr, _) ->
            resolveConstraints `tcBind` \_ ->
              case elabExpr of
                Function elabLam ->
                  generalizeLambdaMetas elabLam `tcBind` \(genLam, schemeBinders) ->
                    zonkExpr (body genLam) `tcBind` \zonkedBody ->
                      tcMapM (\v -> zonk (typ v) `tcBind` \t ->
                          tcPure (v { typ = t })) (params genLam) `tcBind` \zonkedParams ->
                        zonk (lamType genLam) `tcBind` \zonkedRetTy ->
                          let compilerName = implementationName (lamName methodLam)
                              finalLam = genLam
                                { lamName = compilerName
                                , body = zonkedBody
                                , params = zonkedParams
                                , lamType = zonkedRetTy
                                }
                              instanceName = mkInstanceKey
                                (lamName methodLam) [className] Nothing
                              instanceLam = finalLam { lamName = lamName methodLam }
                          in tcPure $
                            if isStatic (lamName methodLam)
                              then [(compilerName, finalLam, schemeBinders)]
                              else [ (compilerName, finalLam, schemeBinders)
                                   , (instanceName, instanceLam, schemeBinders)
                                   ]
                _ -> tcFail (OtherError $ "class method '" ++ lamName methodLam
                    ++ "' did not elaborate to a function")
    in tcMapM elaborateMethod methods `tcBind` (tcPure . Prelude.concat)

-- For non-function top-level exprs, delegate to existing checkTopLevel
checkTopLevelElab expr = checkTopLevel expr `tcBind` \_ -> tcPure []

-- ============================================================================
-- Pipeline Integration
-- ============================================================================

-- | Type check pass — the strict gate into checked elaboration and Stage-R.
typeCheckPass :: IntState ()
typeCheckPass = do
    st <- get
    let env = closeEnvironmentSchemeBinders (currentEnvironment st)
        md  = parsedModule st
        isStrict = strictTypes (currentFlags st)
        mode = if isStrict then TCStrict else TCRelaxed
        tcSt = initTCState mode
        tcEnv = buildTCEnvFromEnvironment env
        logFn = if isStrict then logError else logWarning
        tl = topLambdas env
        il = instanceLambdas env
        -- Use post-optimization lambdas from topLambdas/instanceLambdas when
        -- available. Case optimization (Pass 2) transforms CaseOf patterns
        -- into ExpandedCase/PatternGuard forms in topLambdas but does NOT
        -- update parsedModule. Using pre-optimization CaseOf causes false
        -- "unbound variable" warnings because pattern-bound variables (from
        -- val fields) aren't in the TC's scope.
        useOptimized (Function lam, si) =
            case Map.lookup (lamName lam) tl of
                Just optLam -> (Function optLam, si)
                Nothing     -> (Function lam, si)
        useOptimized (PrivateDecl declaration, si) =
            let (optimized, _) = useOptimized (declaration, si)
            in (PrivateDecl optimized, si)
        useOptimized (Instance sn mTag targs impls reqs, si) =
            let typeNames = Prelude.map exprToName targs
                optImpl (Function implLam) =
                    let key = mkInstanceKey (lamName implLam) typeNames mTag
                    in case Map.lookup key il of
                        Just optLam -> Function optLam
                        Nothing     -> Function implLam
                optImpl other = other
            in (Instance sn mTag targs (Prelude.map optImpl impls) reqs, si)
        useOptimized (Repr userType storageType isDefault members invariant, si) =
            let userKey = mkReprKey userType
                storageKey = mkReprKey storageType
                optimizedMember (Function conversion) =
                    let direction = if lamName conversion == "toRepr"
                            then Just ReprToStorage
                            else if lamName conversion == "fromRepr"
                              then Just ReprFromStorage
                              else Nothing
                        optimizedKey = fmap (\d -> reprConversionKey d userKey storageKey)
                            direction
                    in case optimizedKey >>= (\key -> Map.lookup key il) of
                        Just optimized ->
                          let sourceName = lamName conversion
                              restoreSelf expression = case expression of
                                Id name' | name' == lamName optimized -> Id sourceName
                                other -> other
                          in Function optimized
                            { lamName = sourceName
                            , body = traverseExpr restoreSelf (body optimized)
                            }
                        Nothing -> Function conversion
                optimizedMember other = other
            in (Repr userType storageType isDefault
                  (Prelude.map optimizedMember members) invariant, si)
        useOptimized (ClassDecl classLam cinfo, si) =
            let className = lamName classLam
                isStatic methodName =
                    Prelude.lookup methodName (classMethodMods cinfo) == Just MStatic
                optimizedMethod (Function methodLam) =
                    let methodName = lamName methodLam
                        compilerName = if isStatic methodName
                            then staticMethodImplementationName className methodName
                            else methodImplementationName className methodName
                    in case Map.lookup compilerName tl of
                        Just optimized -> Function optimized { lamName = methodName }
                        Nothing -> Function methodLam
                optimizedMethod other = other
                classLam' = case body classLam of
                    DeclBlock members -> classLam
                        { body = DeclBlock (Prelude.map optimizedMethod members) }
                    _ -> classLam
            in (ClassDecl classLam' cinfo, si)
        useOptimized other = other
        exprToName = semanticTypeKey
        md' = Prelude.map useOptimized md
    modify (\state -> state { currentEnvironment = env })
    (tcStFinal, allElabLams) <- foldM (\(accSt, accLams) (expr, srcInfo) ->
        case runTC (checkTopLevelElab expr) tcEnv accSt of
            Left errs -> do
                forM_ errs $ \err ->
                    logFn (mkTCLogPayload srcInfo err)
                modify (\s -> s { tcErrorCount = tcErrorCount s + Prelude.length errs })
                return (accSt, accLams)
            Right (elabLams, tcSt') -> do
                let newErrors = tcErrors tcSt'
                forM_ newErrors $ \err ->
                    logFn (mkTCLogPayload srcInfo err)
                unless (Prelude.null newErrors) $
                    modify (\s -> s { tcErrorCount = tcErrorCount s + Prelude.length newErrors })
                return (tcSt' { tcErrors = [] }, elabLams ++ accLams)
      ) (tcSt, []) md'
    stMid <- get
    let envMid = currentEnvironment stMid
        wmap = witnessMap tcStFinal
        stageReadyLams = Prelude.map
          (\(name', lambda, _) -> (name', elaborateLambda envMid lambda))
          allElabLams
    -- Write elaborated lambdas into separate elab maps (not overwriting raw canonical maps).
    -- Type normalization reads raw checked terms; artifact planning and
    -- specialization consume elaborated/Stage-R maps.
    let env3 = Prelude.foldl (\e (n, lam) ->
                  let e' = storeElaboratedLambda n lam e
                  in storeElaboratedBinderInfo n (Prelude.map binderInfoFromVar (params lam)) e'
               ) envMid stageReadyLams
        envWithSchemes = Prelude.foldl
          (\e (n, _, binders) -> storeInferredSchemeBinders n binders e)
          env3 allElabLams
    modify (\s -> s { currentEnvironment = envWithSchemes })
    -- Phase 1.2: Post-TC meta resolution — resolve all remaining metas in raw lambda maps
    -- using the final TC substitution. This ensures downstream passes (TypeElaborate,
    -- Monomorphize) see concrete types instead of Meta n placeholders.
    let subst = substitution tcStFinal
    unless (Map.null subst) $ do
        st3 <- get
        let env4 = currentEnvironment st3
            env5 = resolveMetasInEnvironment subst env4
        modify (\s -> s { currentEnvironment = env5 })
    -- T1.3: environment-wide generalization. Runs AFTER resolveMetasInEnvironment
    -- (which rewrites unresolved Meta n → Id "?tN"). We then:
    --   (1) substitute any remaining raw Meta nodes with fresh rigid names
    --   (2) rename Id "?tN" → Id "tN" (drop the "unresolved" marker)
    -- Both are classic Hindley-Milner top-level generalization: free type
    -- variables at top level become implicitly polymorphic.
    modify (\s -> s { currentEnvironment = closeEnvironmentSchemeBinders
        (generalizeEnvironmentMetas (currentEnvironment s)) })
    -- Stage-R is a checked boundary, so freeze it only after the final TC
    -- substitution and declaration generalization have closed the elaborated
    -- lambdas. Building it earlier leaves a stale copy of solved metas even
    -- though the canonical elaborated maps have already been zonked.
    stResolved <- get
    let envResolved = currentEnvironment stResolved
        finalizedStageInputs = Maybe.mapMaybe
          (\(name', _) -> case Map.lookup name' (topLambdasElab envResolved) of
              Just lambda -> Just (name', lambda)
              Nothing -> case Map.lookup name' (instanceLambdasElab envResolved) of
                Just lambda -> Just (name', lambda)
                Nothing -> Nothing)
          stageReadyLams
        stageRLams = Maybe.mapMaybe
          (toStageRLambda envResolved wmap) finalizedStageInputs
        envWithStageR = Prelude.foldl
          (\e (name', lambda) -> storeElaboratedLambdaR name' lambda e)
          envResolved stageRLams
    modify (\s -> s { currentEnvironment = envWithStageR })
    -- Some declarations enter through module/declaration paths that validate
    -- them without returning a checkTopLevelElab result. Give every remaining
    -- lambda a typed Stage-R form so compiled targets never need a wholesale
    -- Surface fallback. Existing witness-rich forms are preserved.
    modify (\s -> s { currentEnvironment = ensureStageRRepresentations (currentEnvironment s) })
    -- Close every Stage-R body against the complete checked environment. Some
    -- declarations (notably propagated structure defaults and restored module
    -- slices) are created before all nominal owners are available. Re-running
    -- this idempotent closure here resolves their evidence and projection slots
    -- without making Stage-R depend on module or cache load order.
    modify (\s -> s { currentEnvironment = closeStageREnvironment
        (currentEnvironment s) })
    -- T1.3: after substitution, surface any remaining "?tN" placeholders. Those
    -- mark metavariables that escaped the type checker — a soundness issue
    -- because downstream passes (CLM, mono, codegen) can't reason about them.
    -- The default (allowUnresolvedMetas=True) logs them as warnings so they
    -- stay visible without halting compilation; flip to False to make them
    -- fatal (pipeline halts via tcErrorCount).
    stFinalEnv <- get
    let flagsFinal = currentFlags stFinalEnv
        residuals  = findResidualMetas (currentEnvironment stFinalEnv)
        msgFor (lamName', metas) = mkLogPayload SourceInteractive
            ("[TC] unresolved type metavariable(s) escaped type checker in '"
             ++ lamName' ++ "': " ++ intercalate ", " metas
             ++ ". This usually means the function or call lacks a type annotation.\n")
    if allowUnresolvedMetas flagsFinal
      then forM_ residuals (logWarning . msgFor)
      else do
        forM_ residuals (logError . msgFor)
        unless (Prelude.null residuals) $
            modify (\s -> s { tcErrorCount = tcErrorCount s + Prelude.length residuals })
    verboseLog "  Pass 3 (typecheck): meta resolution complete"

ensureStageRRepresentations :: Environment -> Environment
ensureStageRRepresentations env = Prelude.foldl addMissing env candidates
  where
    candidates = Map.toList (topLambdasByRep ElabLambdaRep env)
        ++ Map.toList (instanceLambdasByRep ElabLambdaRep env)
    addMissing e item@(key, _)
        | Map.member key (topLambdasR e) || Map.member key (instanceLambdasR e) = e
        | otherwise =
            -- Compiler-generated declarations (derive members, propagated
            -- defaults, target helpers) do not necessarily occur as source
            -- items in checkTopLevelElab. They still must receive the same
            -- top-down type elaboration before Stage-R; otherwise field
            -- projections retain recipe variables such as `a` and evidence
            -- closure becomes name-based guesswork.
            let elaboratedItem = case item of
                  (name', lambda) -> (name', elaborateLambda e lambda)
            in case toStageRLambda e Map.empty elaboratedItem of
            Just (n, rlam) -> storeElaboratedLambdaR n rlam e
            Nothing -> e

-- | T1.3: After Phase 1.2 rewrote unresolved metas to Id "?tN", scan every
-- lambda (types, params, body) and return the list of residual placeholders
-- per-lambda. Returns [(funcName, [residualMetaNames])] for any lambda that
-- has at least one residual; empty list means the type checker fully resolved
-- the environment. This is the hard-invariant check: in a sound state, no
-- residual should exist.
findResidualMetas :: Environment -> [(Name, [String])]
findResidualMetas env =
    let lams = Map.elems (topLambdas env)
              ++ Map.elems (instanceLambdas env)
              ++ Map.elems (topLambdasElab env)
              ++ Map.elems (instanceLambdasElab env)
        scan lam =
            let fromRet    = collectResidualsInExpr (lamType lam)
                fromParams = concatMap (collectResidualsInExpr . typ) (params lam)
                fromBody   = collectResidualsInExpr (body lam)
                all'       = Data.List.nub (fromRet ++ fromParams ++ fromBody)
            in if Prelude.null all' then Nothing else Just (lamName lam, all')
    in Maybe.mapMaybe scan lams

-- | Collect all "?tN" placeholders introduced by resolveMetasInType.
collectResidualsInExpr :: Expr -> [String]
collectResidualsInExpr e = Data.List.nub (go e)
  where
    go (Id s) | Prelude.take 2 s == "?t" = [s]
    go (Meta n) = ["?t" ++ show n]  -- raw Meta that survived (shouldn't happen, but be safe)
    go other = concatMap go (childrenOfExpr other)

-- | Collect immediate expression children for traversal. A partial mirror of
-- traverseExpr scoped to "what might contain a residual type meta": types are
-- in positions reachable via mapTypeChildren, but bodies may also carry type
-- annotations via Typed / Pi / App.
childrenOfExpr :: Expr -> [Expr]
childrenOfExpr e = case e of
    Pi _ dom cod  -> [dom, cod]
    Sigma _ dom cod -> [dom, cod]
    Telescope fs  -> Prelude.map snd fs
    ArrowType a b -> [a, b]
    App f xs      -> f : xs
    NTuple fs     -> Prelude.map snd fs
    Tuple xs      -> xs
    RowExtend _ t r -> [t, r]
    RecordType fs _ -> Prelude.map snd fs
    Typed x t     -> [x, t]
    Function lam  -> [lamType lam, body lam] ++ Prelude.map typ (params lam)
    _             -> []

-- | T1.3: Post-TC generalization pass. Walks every lambda in topLambdas /
-- instanceLambdas / *Elab and substitutes two kinds of "unresolved" markers
-- with proper rigid type variable names:
--   * Raw `Meta n` nodes (when resolveMetasInEnvironment hasn't run yet)
--   * `Id "?tN"` placeholders (produced by earlier annotate passes' zonkRemaining)
-- Both become `Id "tN"`, treated as rigid type variables by downstream passes.
-- This implements classic Hindley-Milner top-level generalization, closing the
-- gap that left ~900 residual placeholders in stdlib.
generalizeEnvironmentMetas :: Environment -> Environment
generalizeEnvironmentMetas env =
    let allLams =
            Map.elems (topLambdas env)
         ++ Map.elems (instanceLambdas env)
         ++ Map.elems (topLambdasElab env)
         ++ Map.elems (instanceLambdasElab env)
        -- Collect free Meta indices across all lambdas.
        allMetas = Data.List.nub $ concatMap
            (\lam -> concatMap freeMetas (lamType lam : Prelude.map typ (params lam)))
            allLams
        metaSubst = Map.fromList [(m, Id ("t" ++ show m)) | m <- allMetas]
        env1 = if Map.null metaSubst
                 then env
                 else resolveMetasInEnvironment metaSubst env
        -- Second pass: rename Id "?tN" → Id "tN". These were produced by the
        -- annotate pass when TC inference left a meta unresolved.
        stripQuestion = transformIdsInEnv dropQMark
        dropQMark (Id s) | Prelude.take 2 s == "?t" = Id (Prelude.drop 1 s)
        dropQMark e = e
    in stripQuestion env1

-- | Apply an Expr→Expr rewrite to every type position in every lambda in an
-- Environment. Used by generalization to strip the "?" marker from unresolved-
-- meta placeholders, turning them into proper rigid type variable names.
transformIdsInEnv :: (Expr -> Expr) -> Environment -> Environment
transformIdsInEnv f env = env
    { topLambdas           = Map.map (transformLambdaTypes f) (topLambdas env)
    , instanceLambdas      = Map.map (transformLambdaTypes f) (instanceLambdas env)
    , topLambdasElab       = Map.map (transformLambdaTypes f) (topLambdasElab env)
    , instanceLambdasElab  = Map.map (transformLambdaTypes f) (instanceLambdasElab env)
    }
  where
    transformLambdaTypes :: (Expr -> Expr) -> Lambda -> Lambda
    transformLambdaTypes fn lam = lam
      { lamType = walk fn (lamType lam)
      , params  = Prelude.map (\v -> v { typ = walk fn (typ v) }) (params lam)
      , body    = fn $ traverseExpr fn (body lam)
      }
    walk :: (Expr -> Expr) -> Expr -> Expr
    walk fn e =
      let e' = fn e
      in case e' of
           Pi mn a b -> Pi mn (walk fn a) (walk fn b)
           Sigma mn a b -> Sigma mn (walk fn a) (walk fn b)
           Telescope fs -> Telescope [(mn, walk fn fieldTy) | (mn, fieldTy) <- fs]
           ArrowType a b -> ArrowType (walk fn a) (walk fn b)
           App h xs -> App (walk fn h) (Prelude.map (walk fn) xs)
           NTuple fs -> NTuple [(n, walk fn v) | (n, v) <- fs]
           Tuple xs -> Tuple (Prelude.map (walk fn) xs)
           RowExtend n t r -> RowExtend n (walk fn t) (walk fn r)
           RecordType fs isOpen -> RecordType [(n, walk fn v) | (n, v) <- fs] isOpen
           Typed x t -> Typed (walk fn x) (walk fn t)
           other -> other

-- | Phase 1.2: Resolve all Meta nodes in the environment's lambda maps
-- using the TC substitution. Metas that have no solution are converted to
-- Id "?tN" (same as zonkRemaining) so downstream passes never see raw Meta nodes.
resolveMetasInEnvironment :: HashMap Int Expr -> Environment -> Environment
resolveMetasInEnvironment subst env = env
    { topLambdas = Map.map (resolveMetasInLambda subst) (topLambdas env)
    , instanceLambdas = Map.map (resolveMetasInLambda subst) (instanceLambdas env)
    , topLambdasElab = Map.map (resolveMetasInLambda subst) (topLambdasElab env)
    , instanceLambdasElab = Map.map (resolveMetasInLambda subst) (instanceLambdasElab env)
    }

-- | Resolve metas in a Lambda's body, params, and return type.
resolveMetasInLambda :: HashMap Int Expr -> Lambda -> Lambda
resolveMetasInLambda subst lam = lam
    { body = resolveMetasInExpr subst (body lam)
    , params = Prelude.map (\v -> v { typ = resolveMetasInType subst (typ v) }) (params lam)
    , lamType = resolveMetasInType subst (lamType lam)
    }

-- | Resolve Meta nodes in a type expression (pure).
-- Applies the substitution map, then converts any remaining unresolved metas to Id "?tN".
resolveMetasInType :: HashMap Int Expr -> Expr -> Expr
resolveMetasInType subst = go
  where
    go (Meta n) = case Map.lookup n subst of
        Just ty -> go ty  -- recursively resolve (handles chains)
        Nothing -> Id ("?t" ++ show n)  -- unsolved → readable name
    go e = mapTypeChildren go e

-- | Resolve Meta nodes in a full expression tree (including non-type positions).
-- Uses traverseExpr to reach into Lambda bodies, let-bindings, etc.
resolveMetasInExpr :: HashMap Int Expr -> Expr -> Expr
resolveMetasInExpr subst = resolveDeep
  where
    resolveType = resolveMetasInType subst
    resolveDeep (Meta n) = case Map.lookup n subst of
        Just ty -> resolveType ty
        Nothing -> Id ("?t" ++ show n)
    resolveDeep (Typed e t) = Typed (resolveDeep e) (resolveType t)
    resolveDeep (Function lam) = Function $ lam
        { body = resolveDeep (body lam)
        , params = Prelude.map (\v -> v { typ = resolveType (typ v) }) (params lam)
        , lamType = resolveType (lamType lam)
        }
    resolveDeep (LetIn binds bodyExpr) =
        LetIn (Prelude.map (\(v, e) -> (v { typ = resolveType (typ v) }, resolveDeep e)) binds) (resolveDeep bodyExpr)
    resolveDeep (Unpack package witness payload bodyExpr) =
        Unpack (resolveDeep package) witness payload (resolveDeep bodyExpr)
    resolveDeep (ExistentialPack witnesses payload resultTy) =
        ExistentialPack (Prelude.map resolveType witnesses) (resolveDeep payload) (resolveType resultTy)
    resolveDeep (App f args) = App (resolveDeep f) (Prelude.map resolveDeep args)
    resolveDeep (CaseOf cv ex si) =
        CaseOf (Prelude.map (\v -> v { typ = resolveType (typ v), val = resolveDeep (val v) }) cv)
               (resolveDeep ex) si
    resolveDeep (ExpandedCase checks bodyExpr si) =
        ExpandedCase (Prelude.map resolveDeep checks) (resolveDeep bodyExpr) si
    resolveDeep (PatternMatches cases) = PatternMatches (Prelude.map resolveDeep cases)
    resolveDeep (ConTuple ct args) = ConTuple ct (Prelude.map resolveDeep args)
    resolveDeep (NTuple fields) = NTuple (Prelude.map (\(mn, e) -> (mn, resolveDeep e)) fields)
    resolveDeep (Telescope fields) = Telescope (Prelude.map (\(mn, fieldTy) -> (mn, resolveType fieldTy)) fields)
    resolveDeep (BinaryOp op l r) = BinaryOp op (resolveDeep l) (resolveDeep r)
    resolveDeep (UnaryOp op e) = UnaryOp op (resolveDeep e)
    resolveDeep (IfThenElse c t e) = IfThenElse (resolveDeep c) (resolveDeep t) (resolveDeep e)
    resolveDeep (ArrayLit es) = ArrayLit (Prelude.map resolveDeep es)
    resolveDeep (RecFieldAccess ac e) = RecFieldAccess ac (resolveDeep e)
    resolveDeep (ReprCast e t) = ReprCast (resolveDeep e) (resolveType t)
    resolveDeep (SubtypeCoerce e fromTy toTy) =
        SubtypeCoerce (resolveDeep e) (resolveType fromTy) (resolveType toTy)
    resolveDeep (LevelConstrained cs ty) = LevelConstrained cs (resolveType ty)
    resolveDeep (HandleWith c h) = HandleWith (resolveDeep c)
        [(label, resolveDeep handler) | (label, handler) <- h]
    resolveDeep (ActionBlock stmts) = ActionBlock (Prelude.map resolveDeepStmt stmts)
    resolveDeep (PatternGuard pc e) = PatternGuard pc (resolveDeep e)
    resolveDeep (Pi mn a b) = Pi mn (resolveType a) (resolveType b)
    resolveDeep (Sigma mn a b) = Sigma mn (resolveType a) (resolveType b)
    resolveDeep (RowExtend l t r) = RowExtend l (resolveType t) (resolveType r)
    resolveDeep (EffType r t) = EffType (resolveType r) (resolveType t)
    resolveDeep (Implicit e) = Implicit (resolveDeep e)
    resolveDeep (DeclBlock exs) = DeclBlock (Prelude.map resolveDeep exs)
    resolveDeep (RecordConstruct nm fields) = RecordConstruct nm (Prelude.map (\(n,e) -> (n, resolveDeep e)) fields)
    resolveDeep (RecordUpdate e fields) = RecordUpdate (resolveDeep e) (Prelude.map (\(n,ex) -> (n, resolveDeep ex)) fields)
    resolveDeep (Statements stmts) = Statements (Prelude.map resolveDeep stmts)
    resolveDeep e = e  -- Id, Lit, U, RowEmpty, UNDEFINED, etc.

    resolveDeepStmt (ActionExpr e) = ActionExpr (resolveDeep e)
    resolveDeepStmt (ActionBind n e) = ActionBind n (resolveDeep e)
    resolveDeepStmt (ActionLet n e) = ActionLet n (resolveDeep e)

-- | Build a TCEnv from the compiler's Environment
toStageRBinder :: Var -> ElabBinder
toStageRBinder v =
  let origin = rootOrigin SourceInteractive
      bid = mkSemanticId BinderIdentity Nothing SourceInteractive (name v) 0
  in ElabBinder bid (name v) (typ v) (binderInfoFromVar v) origin

toStageRField :: Int -> Maybe Name -> Expr -> ElabExpr -> ElabField
toStageRField index label fieldTy valueR =
  let fieldName = maybe ("__field_" ++ show index) id label
      origin = rootOrigin SourceInteractive
      fieldId = mkSemanticId BinderIdentity Nothing SourceInteractive fieldName index
      binder = ElabBinder fieldId fieldName fieldTy
        (binderInfoFromVar (Var fieldName fieldTy UNDEFINED)) origin
  in ElabField binder valueR

toStageRArg :: Environment -> HashMap Name SemanticWitness -> Int -> Expr -> ElabArg
toStageRArg env wmap index arg =
  let argTy = case arg of
        Typed _ ty -> ty
        _ -> UNDEFINED
      argName = "__arg_" ++ show index
      field = toStageRField index (Just argName) argTy (toStageRExpr env wmap arg)
  in ElabArg (elabFieldValue field) (elabFieldBinder field)

toStageRArgs :: Environment -> HashMap Name SemanticWitness -> [Expr]
             -> ([ElabArg], TelescopeLayout)
toStageRArgs env wmap args =
  let elaborated = [toStageRArg env wmap i arg | (i, arg) <- zip [0..] args]
  in (elaborated, mkTelescopeLayout (Prelude.map elabArgBinder elaborated))

-- An effect operation used as a value is a checked effectful closure, not a
-- global runtime function.  Direct operation applications become ECall nodes
-- earlier; this eta expansion covers higher-order use such as
-- @readLine() |> putStrLn@ without inventing a backend-visible operation
-- symbol.  Scope resolution invokes this only for EGlobal, so a lexical value
-- shadowing an operation name remains an ordinary local function.
stageREffectOperationValue :: Environment -> Maybe Name -> Name -> Expr -> Maybe ElabExpr
stageREffectOperationValue env qualifier operationName functionTy
  | Map.member operationName (effectOps env)
  , (parameters@(_:_), resultTy) <- collectParameters 0 functionTy
  , isEffectResult resultTy =
      let variables =
            [ Var parameterName parameterTy UNDEFINED
            | (parameterName, parameterTy) <- parameters
            ]
          arguments =
            [ Typed (Id parameterName) parameterTy
            | (parameterName, parameterTy) <- parameters
            ]
          operationHead = case qualifier of
            Nothing -> Id operationName
            Just label -> RecFieldAccess (operationName, 0) (Id label)
          bodyExpr = Typed (App operationHead arguments) resultTy
      in Just (ELam (Prelude.map toStageRBinder variables)
            (toStageRExpr env Map.empty bodyExpr) resultTy)
  | otherwise = Nothing
  where
    collectParameters index typeExpr = case typeExpr of
      Pi binder domain codomain ->
        let parameterName = Maybe.fromMaybe
              ("__effect_argument_" ++ show index) binder
            (rest, resultTy) = collectParameters (index + 1) codomain
        in ((parameterName, domain) : rest, resultTy)
      LevelConstrained _ inner -> collectParameters index inner
      other -> ([], other)

    isEffectResult resultTy = case resultTy of
      EffType _ _ -> True
      Typed _ ty -> isEffectResult ty
      LevelConstrained _ ty -> isEffectResult ty
      _ -> False

tupleFieldTypes :: Environment -> Expr -> [(Maybe Name, Expr)]
tupleFieldTypes _ (Telescope fields) = fields
tupleFieldTypes env (RowExtend label fieldTy rest) =
  (Just label, fieldTy) : tupleFieldTypes env rest
tupleFieldTypes env (Typed ty _) = tupleFieldTypes env ty
tupleFieldTypes env (LevelConstrained _ ty) = tupleFieldTypes env ty
tupleFieldTypes env nominalTy = Maybe.fromMaybe [] (lookupNominalProductFields env nominalTy)

toStageRTuple :: Environment -> HashMap Name SemanticWitness
              -> [(Maybe Name, Expr)] -> Expr -> ElabExpr
toStageRTuple env wmap fields tupleTy =
  let expected = tupleFieldTypes env tupleTy
      fieldAt index sourceLabel value =
        let (label, fieldTy) = case drop index expected of
              ((expectedLabel, expectedTy):_) ->
                (case sourceLabel of Nothing -> expectedLabel; _ -> sourceLabel, expectedTy)
              [] -> (sourceLabel, case value of Typed _ ty -> ty; _ -> UNDEFINED)
        in toStageRField index label fieldTy (toStageRExpr env wmap value)
      elaborated = [fieldAt i label value | (i, (label, value)) <- zip [0..] fields]
  in ETuple elaborated (mkTelescopeLayout (Prelude.map elabFieldBinder elaborated)) tupleTy

toStageRConstructor :: Environment -> HashMap Name SemanticWitness
                    -> ConsTag -> [Expr] -> Expr -> ElabExpr
toStageRConstructor env wmap tag args resultTy =
  let constructorName = case tag of ConsTag n _ -> n
      declaredParams = case lookupConstructor constructorName env of
        Just (constructor, _) -> params constructor
        Nothing -> []
      fieldAt index arg =
        let declared = case drop index declaredParams of
              (v:_) -> v
              [] -> Var ("__field_" ++ show index)
                    (case arg of Typed _ ty -> ty; _ -> UNDEFINED) UNDEFINED
        in toStageRField index (Just (name declared)) (typ declared)
             (toStageRExpr env wmap arg)
      elaborated = [fieldAt i arg | (i, arg) <- zip [0..] args]
  in EConstructor tag elaborated
       (mkTelescopeLayout (Prelude.map elabFieldBinder elaborated)) resultTy

existentialStageBinders :: Environment -> Expr -> [ElabBinder]
existentialStageBinders env existentialTy =
  case lookupExistentialType env existentialTy of
    Just (hidden, _) -> Prelude.map toStageRBinder hidden
    Nothing -> []

payloadStageBinders :: Expr -> ElabExpr -> [ElabBinder]
payloadStageBinders payloadTy payloadR =
  case payloadR of
    EAnn inner _ -> payloadStageBinders payloadTy inner
    ETuple fields _ _ -> Prelude.map elabFieldBinder fields
    _ -> [elabFieldBinder (toStageRField 0 (Just "__payload") payloadTy payloadR)]

existentialPayloadType :: Environment -> Expr -> Expr
existentialPayloadType env existentialTy =
  case lookupExistentialType env existentialTy of
    Just (_, payloadTy) -> payloadTy
    Nothing -> UNDEFINED

-- | Enrich a SemanticCall obligation's type args by resolving type variables
-- against concrete argument types and the known return type.
-- E.g., for toEnum(65) : Char, the obligation has oblTypeArgs = ["a"] (from Enum(a)).
-- We match value params against actual args and return type to get {a -> Char},
-- then substitute to produce oblTypeArgs = ["Char"].
enrichCallKindTypeArgs :: Environment -> ElabCallKind -> [Expr] -> Expr -> ElabCallKind
enrichCallKindTypeArgs env (SemanticCall obl@StructureObligation{}) args retTy =
    let oblTAs = oblTypeArgs obl
        -- Check if any oblTypeArgs are type variables (lowercase)
        hasTypeVars = Prelude.any (\n -> not (Prelude.null n) && head n >= 'a' && head n <= 'z') oblTAs
    in if not hasTypeVars then SemanticCall obl
       else case obligationSignature env obl of
         Nothing -> SemanticCall obl
         Just (typeVariables, valParams, resultType) ->
           let implParamNames = Prelude.map name typeVariables
               -- Build type-var substitution from matching value params against actual arg types
               argBindings = Maybe.catMaybes
                   [ case (exprToTypeNameR argExpr, safeIdx i valParams) of
                       (Just tn, Just vp) -> matchTyVar implParamNames (typ vp) tn
                       _ -> Nothing
                   | (i, argExpr) <- zip [0..] args
                   ]
               -- Also match return type against lambda return type
               retBindings = case exprToTypeNameR retTy of
                   Just rtn -> case matchTyVar implParamNames resultType rtn of
                       Just bs -> bs
                       Nothing -> []
                   Nothing -> []
               tvSubst = Map.fromList (concat argBindings ++ retBindings)
               -- Apply substitution to oblTypeArgs
               enrichedTAs = Prelude.map (\ta -> Maybe.fromMaybe ta (Map.lookup ta tvSubst)) oblTAs
           in SemanticCall (obl { oblTypeArgs = enrichedTAs })
  where
    obligationSignature compilerEnv obligation =
      case lookupType (oblClass obligation) compilerEnv of
        Just (Structure structureLambda _) ->
          case structureMethodSignatures structureLambda (oblMethod obligation) of
            [signature] -> Just
              (params structureLambda, params signature, lamType signature)
            _ -> Nothing
        _ -> case lookupLambda (oblMethod obligation) compilerEnv of
          Just lambda -> Just
            ( Prelude.filter isImplicitVar (params lambda)
            , Prelude.filter (not . isImplicitVar) (params lambda)
            , lamType lambda
            )
          Nothing -> Nothing
    safeIdx i xs = if i < length xs then Just (xs !! i) else Nothing
    -- Match a param type against a concrete type name to extract a type variable binding.
    matchTyVar tvNames (Id n) concrete
        | n `elem` tvNames = Just [(n, concrete)]
    matchTyVar tvNames (App (Id n) _) concrete
        | n `elem` tvNames = Just [(n, concrete)]
    matchTyVar _ _ _ = Nothing
enrichCallKindTypeArgs _ ck _ _ = ck

-- | Close a symbolic source projection against the checked semantic owner
-- before Stage-R is constructed. Most source declarations already carry the
-- slot assigned by 'inferElab'; compiler-generated defaults can instead reach
-- this boundary through the pure elaborator. Stage-R must not preserve that
-- path distinction or admit a negative physical slot.
resolveStageRProjection :: Environment -> (Name, Int) -> Expr -> (Name, Int)
resolveStageRProjection env projection base =
  case surfaceType base of
    Just baseType -> resolveStageRProjectionForType env projection baseType
    Nothing -> projection
  where
    surfaceType expression = case expression of
      Typed _ ty -> Just ty
      SubtypeCoerce _ _ toTy -> Just toTy
      LevelConstrained _ inner -> surfaceType inner
      _ -> Nothing

resolveStageRProjectionForType :: Environment -> (Name, Int) -> Expr
                               -> (Name, Int)
resolveStageRProjectionForType env projection@(fieldName, requestedIndex) baseType =
  case fieldsForType baseType of
    Just fields -> case select fields of
      Just resolvedIndex -> (fieldName, resolvedIndex)
      Nothing -> projection
    Nothing -> projection
  where
    fieldsForType requestedType =
      case stripType requestedType of
        Telescope fields -> Just fields
        nominalType -> lookupNominalProductFields env nominalType
          `orElseFields` classFields nominalType

    classFields requestedType = do
      owner <- typeHeadName requestedType
      metadata <- Map.lookup owner (classDecls env)
      pure [(Just (name field), typ field) | field <- cmAllFields metadata]

    select fields
      | fieldName /= "" =
          case [index | (index, (Just label, _)) <- zip [0..] fields,
                        label == fieldName] of
            index:_ -> Just index
            [] -> Nothing
      | requestedIndex >= 0 && requestedIndex < Prelude.length fields =
          Just requestedIndex
      | otherwise = Nothing

    stripType expression = case expression of
      Typed _ ty -> stripType ty
      LevelConstrained _ inner -> stripType inner
      other -> other

    typeHeadName expression = case stripType expression of
      Id owner -> Just owner
      App (Id owner) _ -> Just owner
      _ -> Nothing

    orElseFields (Just fields) _ = Just fields
    orElseFields Nothing fallback = fallback

toStageRHandlerInstallation
  :: Environment -> HashMap Name SemanticWitness -> Int
  -> (Maybe Name, Expr) -> ElabHandlerInstallation
toStageRHandlerInstallation env wmap _ (maybeLabel, handler) =
  let label = Maybe.fromMaybe "<unresolved-effect-slot>" maybeLabel
      handlerTy = case handler of
        Typed _ ty -> ty
        LevelConstrained _ ty -> ty
        _ -> UNDEFINED
      handledEffect = Maybe.fromMaybe UNDEFINED (handlerEffectFromType handlerTy)
      slot = Maybe.fromMaybe (EffectSlotId label "<invalid-effect>")
        (effectSlotId label handledEffect)
  in ElabHandlerInstallation slot handledEffect (toStageRExpr env wmap handler)

-- Expanded constructor checks form an ordered refinement path. Preserve the
-- checked type of each intermediate projection so nested patterns do not lose
-- their branch-local owner before Stage-R validation.
toStageRPatternChecks :: Environment -> HashMap Name SemanticWitness
                      -> [Expr] -> [ElabExpr]
toStageRPatternChecks env wmap = snd . Prelude.foldl step (Map.empty, [])
  where
    step (knownTypes, completed) checkExpression = case checkExpression of
      PatternGuard patternCheck value ->
        let valueWithKnownBases = annotateKnown knownTypes value
            expectedType = patternValueType patternCheck valueWithKnownBases
            checkedValue = if expectedType == UNDEFINED
              then valueWithKnownBases
              else Typed valueWithKnownBases expectedType
            knownTypes' = if expectedType == UNDEFINED
              then knownTypes
              else Map.insert (patternExpressionKey value) expectedType knownTypes
        in (knownTypes', completed ++
              [EPatternGuard patternCheck (toStageRExpr env wmap checkedValue)])
      other -> (knownTypes, completed ++ [toStageRExpr env wmap other])

    patternValueType patternCheck value =
      Maybe.fromMaybe (checkType patternCheck) (surfaceAnnotation value)

    checkType (PCheckTag (ConsTag constructorName _)) =
      maybe UNDEFINED (lamType . fst) (lookupConstructor constructorName env)
    checkType (PCheckLit literal) = Maybe.maybe UNDEFINED Id (litTypeName literal)

    surfaceAnnotation expression = case expression of
      Typed _ annotation | annotation /= UNDEFINED -> Just annotation
      LevelConstrained _ inner -> surfaceAnnotation inner
      _ -> Nothing

    annotateKnown knownTypes expression =
      let rebuilt = case expression of
            Typed inner annotation -> Typed (annotateKnown knownTypes inner) annotation
            LevelConstrained constraints inner ->
              LevelConstrained constraints (annotateKnown knownTypes inner)
            RecFieldAccess projection base ->
              RecFieldAccess projection (annotateKnown knownTypes base)
            other -> other
      in case Map.lookup (patternExpressionKey expression) knownTypes of
          Just annotation -> Typed rebuilt annotation
          Nothing -> rebuilt

    patternExpressionKey = show . stripAnnotations
    stripAnnotations expression = case expression of
      Typed inner _ -> stripAnnotations inner
      LevelConstrained _ inner -> stripAnnotations inner
      RecFieldAccess projection base ->
        RecFieldAccess projection (stripAnnotations base)
      other -> other

toStageRExpr :: Environment -> HashMap Name SemanticWitness -> Expr -> ElabExpr
toStageRExpr env wmap expr = case expr of
  Typed e ty ->
    case e of
      Id methodName
        | Just witness <- structureMemberValueWitness methodName ty ->
            EAnn (EEvidenceMember witness ty) ty
      -- App inside Typed: propagate concrete return type directly into ECall retTy
      -- so that the monomorphizer can use it for morphism dispatch and type resolution.
      -- Also enrich obligation type args by resolving type variables against actual
      -- arg types and the known return type.
      App f args ->
        let headR = toStageRCallHead f
            (argRs, argLayout) = toStageRArgs env wmap args
            -- A witness selected for another call to the same method is not
            -- valid evidence here. Keep call-site intent and resolve semantic
            -- obligations from this call's argument and return types.
            callKind0 = callKindForExpr env
              (lexicalWitnessFor wmap f args ty) f args ty
            -- Enrich obligation type args: resolve type variables using concrete arg/return types
            callKind = enrichCallKindTypeArgs env callKind0 args ty
            callOrigin = rootOrigin SourceInteractive
            callId = mkSemanticId CallSiteIdentity Nothing SourceInteractive (show expr) 0
        in ECall callId callOrigin callKind headR argRs argLayout ty
      OverrideApp f overrides args ->
        toStageROverride ty f overrides args
      RecFieldAccess fa base ->
        let resolved = resolveStageRProjection env fa base
        in EAnn (EProject resolved (toStageRExpr env wmap base) ty) ty
      HandleWith computation installations ->
        EAnn (EHandleWith (toStageRExpr env wmap computation)
          [toStageRHandlerInstallation env wmap index installation |
            (index, installation) <- zip [0..] installations] ty) ty
      SubtypeCoerce e fromTy toTy ->
        EAnn (ECoerce (toStageRExpr env wmap e) fromTy toTy) ty
      IfThenElse c t f -> EAnn (EIf (toStageRExpr env wmap c) (toStageRExpr env wmap t) (toStageRExpr env wmap f) ty) ty
      CaseOf pats bodyExpr _ -> EAnn (ECase [ElabAlt [] (toStageRExpr env wmap bodyExpr)] ty) ty
      ExpandedCase checks bodyExpr _ -> EAnn (ECase
        [ElabAlt (toStageRPatternChecks env wmap checks)
          (toStageRExpr env wmap bodyExpr)] ty) ty
      NTuple fields -> EAnn (toStageRTuple env wmap fields ty) ty
      ConTuple tag args -> EAnn (toStageRConstructor env wmap tag args ty) ty
      _ -> EAnn (toStageRExpr env wmap e) ty
  Id n -> case Map.lookup n wmap of
    Just witness@LexicalEvidenceWitness{} -> EEvidenceMember witness UNDEFINED
    _ -> case lexicalWitnessByName wmap n of
      Just witness -> EEvidenceMember witness UNDEFINED
      Nothing -> EGlobal (globalRef n)
  Lit (LList es) -> EList (Prelude.map (toStageRExpr env wmap) es)
  Lit (LVec es) -> EVector (Prelude.map (toStageRExpr env wmap) es)
  Lit (LNTuple fields) -> toStageRTuple env wmap fields UNDEFINED
  Lit l -> ELit l
  Binding v -> EBinding v (toStageRExpr env wmap (val v))
  Function lam ->
    let binders = Prelude.map toStageRBinder (params lam)
        bodyR = toStageRExpr env wmap (body lam)
    in ELam binders bodyR (lamType lam)
  Action lam ->
    let binders = Prelude.map toStageRBinder (params lam)
        bodyR = toStageRExpr env wmap (body lam)
    in EAction binders bodyR (lamType lam)
  LetIn binds bodyExpr ->
    ELet [ (toStageRBinder v, toStageRExpr env wmap rhs) | (v, rhs) <- binds ] (toStageRExpr env wmap bodyExpr)
  ExistentialPack witnesses payload resultTy ->
    let hidden = existentialStageBinders env resultTy
        payloadR = toStageRExpr env wmap payload
        payloadBinders = payloadStageBinders (existentialPayloadType env resultTy) payloadR
        layout = mkTelescopeLayout (hidden ++ payloadBinders)
    in EExistentialPack witnesses hidden payloadBinders payloadR layout resultTy
  Unpack package witnessName payloadName bodyExpr ->
    let packageTy = case package of Typed _ ty -> ty; _ -> UNDEFINED
        hidden0 = existentialStageBinders env packageTy
        hidden = case hidden0 of
          [] -> []
          first:rest -> first { elabBinderName = witnessName } : rest
        payloadBinder = elabFieldBinder (toStageRField 0 (Just payloadName)
          (existentialPayloadType env packageTy) (EMarker UndefinedMarker))
        layout = mkTelescopeLayout (hidden ++ [payloadBinder])
    in EExistentialUnpack hidden payloadBinder
         (toStageRExpr env wmap package) (toStageRExpr env wmap bodyExpr) layout UNDEFINED
  App f args ->
    let headR = toStageRCallHead f
        (argRs, argLayout) = toStageRArgs env wmap args
        retTy = UNDEFINED
        callKind = callKindForExpr env
          (lexicalWitnessFor wmap f args UNDEFINED) f args UNDEFINED
        callOrigin = rootOrigin SourceInteractive
        callId = mkSemanticId CallSiteIdentity Nothing SourceInteractive (show expr) 0
    in ECall callId callOrigin callKind headR argRs argLayout retTy
  RecFieldAccess fa e ->
    EProject (resolveStageRProjection env fa e) (toStageRExpr env wmap e) UNDEFINED
  CaseOf pats bodyExpr _ -> ECase [ElabAlt [] (toStageRExpr env wmap bodyExpr)] UNDEFINED
  ExpandedCase checks bodyExpr _ -> ECase
    [ElabAlt (toStageRPatternChecks env wmap checks)
      (toStageRExpr env wmap bodyExpr)] UNDEFINED
  PatternMatches cases ->
    let toAlt (Typed e _) = toAlt e
        toAlt (ExpandedCase checks bodyExpr _) =
          ElabAlt (toStageRPatternChecks env wmap checks)
            (toStageRExpr env wmap bodyExpr)
        toAlt other = ElabAlt [] (toStageRExpr env wmap other)
    in ECase (Prelude.map toAlt cases) UNDEFINED
  IfThenElse c t f -> EIf (toStageRExpr env wmap c) (toStageRExpr env wmap t) (toStageRExpr env wmap f) UNDEFINED
  PatternGuard check e -> EPatternGuard check (toStageRExpr env wmap e)
  ArrayLit es -> EArray (Prelude.map (toStageRExpr env wmap) es) UNDEFINED
  NTuple fields -> toStageRTuple env wmap fields UNDEFINED
  ConTuple tag es -> toStageRConstructor env wmap tag es UNDEFINED
  Statements es -> ESequence (Prelude.map (toStageRExpr env wmap) es)
  UnaryOp op e -> EUnary op (toStageRExpr env wmap e) UNDEFINED
  BinaryOp op l r -> EBinary op (toStageRExpr env wmap l) (toStageRExpr env wmap r) UNDEFINED
  ReprCast e ty -> EReprCast (toStageRExpr env wmap e) ty UNDEFINED
  SubtypeCoerce e fromTy toTy ->
    ECoerce (toStageRExpr env wmap e) fromTy toTy
  LevelConstrained _ ty -> EType ty
  RecordConstruct n fields ->
    ERecordConstruct n (Prelude.map (\(fn, e) -> (fn, toStageRExpr env wmap e)) fields) UNDEFINED
  RecordUpdate base fields ->
    ERecordUpdate (toStageRExpr env wmap base)
      (Prelude.map (\(fn, e) -> (fn, toStageRExpr env wmap e)) fields) UNDEFINED
  RecordPattern n fields ->
    ERecordPattern n (Prelude.map (\(fn, e) -> (fn, toStageRExpr env wmap e)) fields)
  HandleWith e handlers ->
    EHandleWith (toStageRExpr env wmap e)
      [toStageRHandlerInstallation env wmap index installation |
        (index, installation) <- zip [0..] handlers] UNDEFINED
  ActionBlock stmts -> EActionBlock (Prelude.map toActionStmt stmts) UNDEFINED
  TargetSwitch branches ->
    ETargetSwitch (Prelude.map (\(target, e) -> (target, toStageRExpr env wmap e)) branches) UNDEFINED
  OverrideApp f overrides args ->
    toStageROverride UNDEFINED f overrides args
  ERROR msg -> EError msg
  UNDEFINED -> EMarker UndefinedMarker
  Intrinsic -> EMarker IntrinsicMarker
  Derive -> EMarker DeriveMarker
  -- Type-level forms remain Surface types by design: Stage-R carries them as
  -- checked type syntax, never as executable expressions to rediscover later.
  U _ -> EType expr
  Meta _ -> EType expr
  RowEmpty -> EType expr
  RowExtend _ _ _ -> EType expr
  Sigma _ _ _ -> EType expr
  Telescope _ -> EType expr
  Implicit _ -> EType expr
  NamedRef _ _ -> EType expr
  PropEq _ _ -> EType expr
  Implies _ _ -> EType expr
  Pi _ _ _ -> EType expr
  RecordType _ _ -> EType expr
  EffType _ _ -> EType expr
  -- Declaration forms are retained only for diagnostics/tooling. They cannot
  -- participate in runtime lowering from a function body.
  Constructors _ -> EDeclaration expr
  Structure _ _ -> EDeclaration expr
  DeclBlock _ -> EDeclaration expr
  SumType _ -> EDeclaration expr
  Instance _ _ _ _ _ -> EDeclaration expr
  Law _ _ -> EDeclaration expr
  Value _ _ -> EDeclaration expr
  Primitive _ -> EDeclaration expr
  Repr _ _ _ _ _ -> EDeclaration expr
  ModuleDecl _ -> EDeclaration expr
  Import _ _ _ -> EDeclaration expr
  Open _ -> EDeclaration expr
  Export _ _ -> EDeclaration expr
  PrivateDecl _ -> EDeclaration expr
  OpaqueTy _ _ -> EDeclaration expr
  TargetBlock _ _ -> EDeclaration expr
  EffectDecl _ _ _ _ -> EDeclaration expr
  HandlerDecl _ _ _ _ _ -> EDeclaration expr
  HandlerReturn _ _ -> EDeclaration expr
  HandlerFinally _ -> EDeclaration expr
  ClassDecl _ _ -> EDeclaration expr
  FixityDecl _ _ _ -> EDeclaration expr
  ExternFunc _ _ _ _ -> EDeclaration expr
  where
    globalRef n =
      let source = maybe SourceInteractive lamSrcInfo (lookupLambda n env)
          did = mkSemanticId DeclarationIdentity Nothing source n 0
      in ElabRef did n (rootOrigin source)
    lexicalWitnessFor witnesses callee args retTy = do
      methodName <- calleeExprHead callee
      let candidates = lexicalWitnessesByName witnesses methodName
          desired = case enrichCallKindTypeArgs env
              (callKindForExpr env Nothing callee args UNDEFINED) args retTy of
            SemanticCall obligation -> Just obligation
            _ -> Nothing
          exact = case desired of
            Just obligation -> Prelude.filter (matches obligation) candidates
            Nothing -> []
      case exact of
        [witness] -> Just witness
        _ -> case candidates of
          [witness] -> Just witness
          _ -> Nothing
    lexicalWitnessByName witnesses methodName =
      case lexicalWitnessesByName witnesses methodName of
        [witness] -> Just witness
        _ -> Nothing
    lexicalWitnessesByName witnesses methodName = nub
      [ witness
      | witness@LexicalEvidenceWitness{} <- Map.elems witnesses
      , witnessMethod witness == methodName
      ]
    matches obligation witness =
      witnessStructure witness == oblClass obligation
        && witnessTag witness == oblTag obligation
        && Prelude.map semanticTypeKey (witnessTypeArgs witness)
            == oblTypeArgs obligation
    -- A structure member used as a value must carry the same exact evidence
    -- identity as an applied call. The expected Pi type closes the structure
    -- parameters; the selected target can then materialize an ordinary
    -- first-class closure without leaving a generic method name in RuntimeCore.
    structureMemberValueWitness methodName expectedTy =
      case compatibleCandidates of
        [(structureName, concreteTypes)] ->
          case resolveEvidence structureName concreteTypes Nothing env of
            EvidenceResolved evidenceMatch
              | methodName `Prelude.elem`
                  evidenceMethods (matchedEvidence evidenceMatch) ->
                  let declaration = matchedEvidence evidenceMatch
                      selectedTypes = instantiateEvidenceTypeArgs evidenceMatch
                      providerTypes = evidenceProviderTypeNames evidenceMatch
                      key = mkInstanceKey methodName providerTypes Nothing
                  in Just (InstanceWitness methodName
                      (evidenceDeclId declaration) key selectedTypes Nothing)
            _ -> Nothing
        _ -> Nothing
      where
        compatibleCandidates = Maybe.mapMaybe compatible
          (structureMethodRootCandidates env methodName)
        compatible (structureName, structureLambda, signature) =
          let typeVariables = Prelude.map name (params structureLambda)
              declaredTy = structureMemberValueType signature
              bindings = Map.fromListWith keepConsistent
                (matchEvidenceTypeVariables typeVariables declaredTy expectedTy)
              concreteTypes = Prelude.map (`Map.lookup` bindings) typeVariables
              substitute ty = Map.foldlWithKey'
                (\current variable replacement ->
                  substTyVar variable replacement current) ty bindings
          in case sequence concreteTypes of
              Just resolved
                | structureMemberTypesCompatible
                    (substitute declaredTy) expectedTy ->
                    Just (structureName, resolved)
              _ -> Nothing
        keepConsistent replacement existing
          | replacement == existing = replacement
          | otherwise = existing

    structureMemberValueType signature =
      let (implicitParameters, explicitParameters) =
            span isImplicitVar (params signature)
          explicitType = Prelude.foldr
            (\parameter resultTy -> Pi
              (if name parameter == "" || name parameter == "_"
                then Nothing else Just (name parameter))
              (typ parameter) resultTy)
            (lamType signature) explicitParameters
      in Prelude.foldr
          (\parameter resultTy -> Pi (Just (name parameter))
            (U (LConst 0)) resultTy)
          explicitType implicitParameters

    structureMemberTypesCompatible left right =
      compatibleType (stripType left) (stripType right)
      where
        stripType (Typed _ annotation) = stripType annotation
        stripType (LevelConstrained _ inner) = stripType inner
        stripType inner = inner
        compatibleType expected actual = case (stripType expected, stripType actual) of
          (Pi expectedBinder expectedDomain expectedCodomain,
           Pi actualBinder actualDomain actualCodomain) ->
              compatibleType expectedDomain actualDomain
                && compatibleType (openBinder expectedBinder expectedCodomain)
                     (openBinder actualBinder actualCodomain)
          (ArrowType expectedDomain expectedCodomain,
           ArrowType actualDomain actualCodomain) ->
              compatibleType expectedDomain actualDomain
                && compatibleType expectedCodomain actualCodomain
          (Pi expectedBinder expectedDomain expectedCodomain,
           ArrowType actualDomain actualCodomain) ->
              compatibleType expectedDomain actualDomain
                && compatibleType (openBinder expectedBinder expectedCodomain)
                     actualCodomain
          (ArrowType expectedDomain expectedCodomain,
           Pi actualBinder actualDomain actualCodomain) ->
              compatibleType expectedDomain actualDomain
                && compatibleType expectedCodomain
                     (openBinder actualBinder actualCodomain)
          (App expectedHead expectedArgs, App actualHead actualArgs) ->
              Prelude.length expectedArgs == Prelude.length actualArgs
                && compatibleType expectedHead actualHead
                && Prelude.and (Prelude.zipWith compatibleType
                     expectedArgs actualArgs)
          (Telescope expectedFields, Telescope actualFields) ->
              Prelude.length expectedFields == Prelude.length actualFields
                && Prelude.and (Prelude.zipWith compatibleField
                     expectedFields actualFields)
          (RecordType expectedFields expectedOpen,
           RecordType actualFields actualOpen) ->
              expectedOpen == actualOpen
                && Prelude.length expectedFields == Prelude.length actualFields
                && Prelude.and (Prelude.zipWith compatibleRecordField
                     expectedFields actualFields)
          (EffType expectedRow expectedResult,
           EffType actualRow actualResult) ->
              compatibleType expectedRow actualRow
                && compatibleType expectedResult actualResult
          (Implicit expectedInner, Implicit actualInner) ->
              compatibleType expectedInner actualInner
          (NamedRef expectedInner expectedTag,
           NamedRef actualInner actualTag) ->
              expectedTag == actualTag
                && compatibleType expectedInner actualInner
          (expected, actual) -> expected == actual
        compatibleField (expectedName, expectedTy) (actualName, actualTy) =
          (expectedName == actualName || expectedName == Nothing
            || actualName == Nothing)
            && compatibleType expectedTy actualTy
        compatibleRecordField (expectedName, expectedTy)
                              (actualName, actualTy) =
          expectedName == actualName && compatibleType expectedTy actualTy
        openBinder Nothing bodyTy = bodyTy
        openBinder (Just binderName) bodyTy =
          substTyVar binderName (Id "#$structure_member") bodyTy

    -- Calls retain semantic-call intent and must not be rewritten into a
    -- zero-argument method value merely because their head is annotated.
    toStageRCallHead (Typed inner annotation) =
      EAnn (toStageRCallHead inner) annotation
    toStageRCallHead inner = toStageRExpr env wmap inner

    toStageROverride retTy f overrides args =
      let headR = toStageRCallHead f
          (argRs, argLayout) = toStageRArgs env wmap args
          methodName = calleeExprHead f
          baseKind = enrichCallKindTypeArgs env
            (callKindForExpr env
              (lexicalWitnessFor wmap f args retTy) f args UNDEFINED)
            args retTy
          taggedWitnesses =
            [ InstanceWitness method
                (witnessSemanticId method key typeNames)
                key (Prelude.map Id typeNames) (Just tag)
            | Just method <- [methodName]
            , (Nothing, Id tag) <- overrides
            , key <- sortOn id (Map.keys (instanceLambdas env))
            , (method ++ "\0") `isPrefixOf` key
            , ("\0@" ++ tag) `isSuffixOf` key
            , let typeNames = instanceKeyTypes method tag key
            ]
          requestedTags = nub
            [ tag | (Nothing, Id tag) <- overrides ]
          selectedKind = case (baseKind, requestedTags) of
            (SemanticCall obl, [tag]) -> SemanticCall (obl { oblTag = Just tag })
            _ -> baseKind
          callOrigin = rootOrigin SourceInteractive
          callId = mkSemanticId CallSiteIdentity Nothing SourceInteractive
            (show (OverrideApp f overrides args)) 0
      in case taggedWitnesses of
          [witness] -> ECall callId callOrigin (EvidenceCall witness)
            headR argRs argLayout retTy
          [] -> case requestedTags of
            [_] -> ECall callId callOrigin selectedKind headR argRs argLayout retTy
            _ -> EOverrideCall headR
              (Prelude.map (\(mn, e) -> (mn, toStageRExpr env wmap e)) overrides)
              argRs argLayout retTy
          _ -> EOverrideCall headR
            (Prelude.map (\(mn, e) -> (mn, toStageRExpr env wmap e)) overrides)
            argRs argLayout retTy
    instanceKeyTypes method tag key =
      let payload = Prelude.drop (Prelude.length method + 1) key
          suffixLength = Prelude.length tag + 2
          withoutTag = Prelude.take (Prelude.length payload - suffixLength) payload
      in splitNul withoutTag
    splitNul [] = []
    splitNul input =
      let (part, rest) = Prelude.break (== '\0') input
      in part : case rest of
          [] -> []
          (_:remaining) -> splitNul remaining
    toActionStmt (ActionBind n e) = EActionBind n (toStageRExpr env wmap e)
    toActionStmt (ActionLet n e) = EActionLet n (toStageRExpr env wmap e)
    toActionStmt (ActionExpr e) = EActionExpr (toStageRExpr env wmap e)

-- | Resolve lexical references and assign deterministic structural identities
-- after checking. Paths are local to the owning declaration, so target
-- selection and backend artifacts cannot perturb semantic identity.
scopeStageR :: Environment -> SemanticId -> ElabOrigin -> Bool
            -> HashMap Name ElabRef -> ElabExpr -> ElabExpr
scopeStageR env owner origin resolveBareValues initialLocals = go initialLocals []
  where
    source = EM.originSource origin
    pathName path = concatMap (('.' :) . show) path
    at path kind name = mkSemanticId kind (Just owner) source (name ++ pathName path) 0
    child path i = path ++ [i]
    globalValueType valueName = case Map.lookup valueName (topBindings env) of
      Just variable | typ variable /= UNDEFINED -> typ variable
      _ -> maybe UNDEFINED lamType (lookupLambda valueName env)
    globalValueCall path ref valueType =
      let valueName = elabRefName ref
          surfaceHead = Id valueName
          callKind0 = callKindForExpr env Nothing surfaceHead [] valueType
          callKind = enrichCallKindTypeArgs env callKind0 [] valueType
      in ECall (at path CallSiteIdentity ("value:" ++ valueName)) origin
           callKind (EGlobal ref) [] (mkTelescopeLayout []) valueType

    recoverStructureCall methodName arguments resultTy = do
      let checkedArguments = Prelude.map stageArgumentExpr arguments
      obligation <- obligationFromStructureMethod env methodName checkedArguments
      case enrichCallKindTypeArgs env (SemanticCall obligation)
             checkedArguments resultTy of
        SemanticCall enriched -> Just (SemanticCall enriched)
        _ -> Nothing

    stageArgumentExpr argument =
      let binder = elabArgBinder argument
          binderTy = elabBinderType binder
          argumentTy = if binderTy == UNDEFINED
            then stageValueType (elabArgExpr argument)
            else binderTy
      in Typed (Id (elabBinderName binder)) argumentTy

    stageValueType value = case value of
      EAnn _ ty -> ty
      ELit literal -> Maybe.maybe UNDEFINED Id (litTypeName literal)
      EProject _ _ ty -> ty
      EIf _ _ _ ty -> ty
      ECase _ ty -> ty
      ECall _ _ _ _ _ _ ty -> ty
      EArray _ ty -> ty
      ETuple _ _ ty -> ty
      EConstructor _ _ _ ty -> ty
      EExistentialPack _ _ _ _ _ ty -> ty
      EExistentialUnpack _ _ _ _ _ ty -> ty
      EUnary _ _ ty -> ty
      EBinary _ _ _ ty -> ty
      EReprCast _ _ ty -> ty
      ECoerce _ _ ty -> ty
      ERecordConstruct _ _ ty -> ty
      ERecordUpdate _ _ ty -> ty
      EHandleWith _ _ ty -> ty
      EActionBlock _ ty -> ty
      ETargetSwitch _ ty -> ty
      EOverrideCall _ _ _ _ ty -> ty
      _ -> UNDEFINED

    effectQualifierName value = case value of
      EGlobal ref -> Just (elabRefName ref)
      EVar ref -> Just (elabRefName ref)
      EAnn inner _ -> effectQualifierName inner
      _ -> Nothing

    go locals path expression = case expression of
      EVar ref -> EVar ref
      EGlobal ref -> case Map.lookup (elabRefName ref) locals of
        Just local -> EVar local
        Nothing
          | resolveBareValues && isGlobalValue env (elabRefName ref) ->
              globalValueCall path ref (globalValueType (elabRefName ref))
          | otherwise -> EGlobal ref
      EEvidenceMember witness ty -> EEvidenceMember witness ty
      ELit lit -> ELit lit
      EType ty -> EType ty
      EAnn e ty ->
        let scoped = go locals (child path 0) e
        in case scoped of
          EGlobal ref
            | Just operationValue <- stageREffectOperationValue env
                Nothing (elabRefName ref) ty ->
                EAnn (go locals (child path 0) operationValue) ty
          EProject (operationName, _) receiver _
            | Just label <- effectQualifierName receiver
            , Just operationValue <- stageREffectOperationValue env
                (Just label) operationName ty ->
                EAnn (go locals (child path 0) operationValue) ty
          EGlobal ref | isGlobalValue env (elabRefName ref) -> globalValueCall path ref ty
          _ -> EAnn scoped ty
      ELam binders bodyExpr retTy ->
        let (binders', locals') = scopedBinders locals path binders
        in ELam binders' (go locals' (child path (Prelude.length binders + 1)) bodyExpr) retTy
      EAction binders bodyExpr retTy ->
        let (binders', locals') = scopedBinders locals path binders
        in EAction binders' (go locals' (child path (Prelude.length binders + 1)) bodyExpr) retTy
      ELet binds bodyExpr ->
        let (binds', bodyLocals) = scopedLets locals path 0 binds
        in ELet binds' (go bodyLocals (child path (Prelude.length binds + 1)) bodyExpr)
      EProject field e ty -> EProject field (go locals (child path 0) e) ty
      EIf c t f ty -> EIf (go locals (child path 0) c) (go locals (child path 1) t)
                              (go locals (child path 2) f) ty
      ECase alts ty -> ECase [ElabAlt
          [go locals (child (child path i) j) e | (j, e) <- zip [0..] (elabAltChecks alt)]
          (go locals (child (child path i) (Prelude.length (elabAltChecks alt))) (elabAltBody alt))
        | (i, alt) <- zip [0..] alts] ty
      EPatternGuard check e -> EPatternGuard check (go locals (child path 0) e)
      ECall _ _ kind f args _ ty ->
        let args' = scopeArgs locals (child path 1) args
            f' = go locals (child path 0) f
            kind'
              | isLexicalHead f' = DirectCall
              | DirectCall <- kind
              , Just methodName <- globalStageHead f'
              , Just recovered <- recoverStructureCall methodName args' ty =
                  recovered
              | otherwise = kind
        in ECall (at path CallSiteIdentity "call") origin kind'
             f' args'
             (mkTelescopeLayout (Prelude.map elabArgBinder args')) ty
      EArray es ty -> EArray (goList locals path es) ty
      EList es -> EList (goList locals path es)
      EVector es -> EVector (goList locals path es)
      ETuple fields _ ty ->
        let fields' = scopeFields locals path fields
        in ETuple fields' (mkTelescopeLayout (Prelude.map elabFieldBinder fields')) ty
      EConstructor tag fields _ ty ->
        let fields' = scopeFields locals path fields
        in EConstructor tag fields' (mkTelescopeLayout (Prelude.map elabFieldBinder fields')) ty
      EExistentialPack witnesses hidden originalPayloadBinders payload _ ty ->
        let (hidden', hiddenLocals) = scopedBinders locals path hidden
            payload' = go hiddenLocals (child path (Prelude.length hidden)) payload
            payloadTy = case originalPayloadBinders of
              [binder] -> elabBinderType binder
              _ -> UNDEFINED
            payloadBinders = payloadStageBinders payloadTy payload'
        in EExistentialPack witnesses hidden' payloadBinders payload'
             (mkTelescopeLayout (hidden' ++ payloadBinders)) ty
      EExistentialUnpack hidden payloadBinder package bodyExpr _ ty ->
        let package' = go locals (child path 0) package
            (hidden', hiddenLocals) = scopedBinders locals (child path 1) hidden
            (payloadBinders, bodyLocals) = scopedBinders hiddenLocals
                (child path (Prelude.length hidden + 1)) [payloadBinder]
            payloadBinder' = case payloadBinders of
              [binder] -> binder
              _ -> payloadBinder
            body' = go bodyLocals (child path (Prelude.length hidden + 2)) bodyExpr
        in EExistentialUnpack hidden' payloadBinder' package' body'
             (mkTelescopeLayout (hidden' ++ [payloadBinder'])) ty
      ESequence es -> ESequence (goList locals path es)
      EBinding v e -> EBinding v (go locals (child path 0) e)
      EUnary op e ty -> EUnary op (go locals (child path 0) e) ty
      EBinary op l r ty -> EBinary op (go locals (child path 0) l) (go locals (child path 1) r) ty
      EReprCast e target ty -> EReprCast (go locals (child path 0) e) target ty
      ECoerce e fromTy toTy -> ECoerce (go locals (child path 0) e) fromTy toTy
      ERecordConstruct n fields ty -> ERecordConstruct n (goFields locals path fields) ty
      ERecordUpdate e fields ty -> ERecordUpdate (go locals (child path 0) e)
          (goFields locals (child path 1) fields) ty
      ERecordPattern n fields -> ERecordPattern n (goFields locals path fields)
      EHandleWith e handlers ty -> EHandleWith
        (go locals (child path 0) e)
        [installation { elabHandlerValue = go locals (child path (index + 1))
            (elabHandlerValue installation) } |
          (index, installation) <- zip [0..] handlers]
        ty
      EActionBlock stmts ty -> EActionBlock
          [goStmt locals (child path i) stmt | (i, stmt) <- zip [0..] stmts] ty
      ETargetSwitch branches ty -> ETargetSwitch
          [(target, go locals (child path i) e) | (i, (target, e)) <- zip [0..] branches] ty
      EOverrideCall f overrides args _ ty ->
        let args' = scopeArgs locals (child path (Prelude.length overrides + 1)) args
        in EOverrideCall
             (go locals (child path 0) f)
             [(mn, go locals (child path (i + 1)) e) | (i, (mn, e)) <- zip [0..] overrides]
             args' (mkTelescopeLayout (Prelude.map elabArgBinder args')) ty
      EError msg -> EError msg
      EDeclaration e -> EDeclaration e
      EMarker marker -> EMarker marker

    goList locals path es = [go locals (child path i) e | (i, e) <- zip [0..] es]
    goFields locals path fields =
      [(n, go locals (child path i) e) | (i, (n, e)) <- zip [0..] fields]
    scopeFields locals path fields =
      [ let binder = elabFieldBinder field
            bid = at (child path i) BinderIdentity (elabBinderName binder)
            binder' = binder { elabBinderId = bid, elabBinderOrigin = childOrigin origin owner }
        in ElabField binder' (go locals (child path i) (elabFieldValue field))
      | (i, field) <- zip [0..] fields
      ]
    scopeArgs locals path args =
      [ let binder = elabArgBinder arg
            bid = at (child path i) BinderIdentity (elabBinderName binder)
            binder' = binder { elabBinderId = bid, elabBinderOrigin = childOrigin origin owner }
        in arg
          { elabArgExpr = go locals (child path i) (elabArgExpr arg)
          , elabArgBinder = binder'
          }
      | (i, arg) <- zip [0..] args
      ]
    goStmt locals path (EActionBind n e) = EActionBind n (go locals path e)
    goStmt locals path (EActionLet n e) = EActionLet n (go locals path e)
    goStmt locals path (EActionExpr e) = EActionExpr (go locals path e)

    isLexicalHead (EVar _) = True
    isLexicalHead (EAnn inner _) = isLexicalHead inner
    isLexicalHead _ = False

    globalStageHead (EGlobal ref) = Just (elabRefName ref)
    globalStageHead (EAnn inner _) = globalStageHead inner
    globalStageHead _ = Nothing

    scopedBinders locals path binders = Prelude.foldl add ([], locals) (zip [0..] binders)
      where
        add (done, current) (i, binder) =
          let bid = at (child path i) BinderIdentity (elabBinderName binder)
              binder' = binder { elabBinderId = bid, elabBinderOrigin = childOrigin origin owner }
              ref = ElabRef bid (elabBinderName binder) (elabBinderOrigin binder')
          in (done ++ [binder'], Map.insert (elabBinderName binder) ref current)

    scopedLets locals path index [] = ([], locals)
    scopedLets locals path index ((binder, rhs) : rest) =
      let rhs' = go locals (child path index) rhs
          bid = at (child path index) BinderIdentity (elabBinderName binder)
          binder' = binder { elabBinderId = bid, elabBinderOrigin = childOrigin origin owner }
          ref = ElabRef bid (elabBinderName binder) (elabBinderOrigin binder')
          locals' = Map.insert (elabBinderName binder) ref locals
          (rest', finalLocals) = scopedLets locals' path (index + 1) rest
      in ((binder', rhs') : rest', finalLocals)

-- | Close globally resolvable structure calls over explicit evidence. Lexical
-- evidence was already selected while constructing Stage-R and always wins.
-- Missing or ambiguous global evidence remains a 'SemanticCall' so the
-- compilation-plan preflight can report it as a structured diagnostic before
-- target lowering.
resolveStageREvidence :: Environment -> ElabExpr -> ElabExpr
resolveStageREvidence env = resolveStageREvidenceFrom env Map.empty

resolveStageRLambdaEvidence :: Environment -> ElabLambda -> ElabLambda
resolveStageRLambdaEvidence env lam = completeStageRLambdaTypes resolved
  where
    resolved = lam
      { elabLamBody = resolveStageREvidenceFrom env initialLocals (elabLamBody lam) }
    initialLocals = Map.fromList
      [ (elabBinderName binder, elabBinderType binder)
      | binder <- elabLamBinders lam
      ]

-- | Re-close all executable declarations against one complete environment.
-- This operation is deliberately idempotent: module caches may contain valid
-- Stage-R, while generated defaults may still contain symbolic projections or
-- semantic obligations. Both paths converge on the same closed representation.
closeStageREnvironment :: Environment -> Environment
closeStageREnvironment env = env
  { topLambdasR = Map.map close (topLambdasR env)
  , instanceLambdasR = Map.map close
      (instanceLambdasR env)
  }
  where
    -- Type completion only propagates types already established by checking;
    -- evidence resolution must run afterwards so a use never observes a
    -- declaration-order-dependent UNDEFINED argument or result type.
    close = resolveStageRLambdaEvidence env . completeStageRLambdaTypes

resolveStageREvidenceFrom :: Environment -> HashMap Name Expr -> ElabExpr -> ElabExpr
resolveStageREvidenceFrom env initialLocals = go initialLocals
  where
    go locals expression = case expression of
      EVar ref -> EVar ref
      EGlobal ref -> EGlobal ref
      EEvidenceMember witness ty -> EEvidenceMember witness ty
      ELit literal -> ELit literal
      EType ty -> EType ty
      EAnn inner ty -> EAnn (go locals inner) ty
      ELam binders bodyExpr retTy ->
        ELam binders (go (extend binders locals) bodyExpr) retTy
      EAction binders bodyExpr retTy ->
        EAction binders (go (extend binders locals) bodyExpr) retTy
      ELet bindings bodyExpr ->
        let (bindings', bodyLocals) = goBindings locals bindings
        in ELet bindings' (go bodyLocals bodyExpr)
      EProject field value ty ->
        let value' = go locals value
            resolved = resolveStageRProjectionForType env field
              (stageExprType locals value')
        in EProject resolved value' ty
      EIf condition trueBranch falseBranch ty ->
        EIf (go locals condition) (go locals trueBranch)
          (go locals falseBranch) ty
      ECase alternatives ty -> ECase (Prelude.map (goAlternative locals) alternatives) ty
      EPatternGuard check value -> EPatternGuard check (go locals value)
      ECall callId origin kind headExpr arguments layout retTy ->
        let headExpr' = go locals headExpr
            arguments' = Prelude.map (goArgument locals) arguments
            kind' = case kind of
              SemanticCall obligation -> resolveCall locals obligation arguments' retTy
              EvidenceFailureCall failure -> resolveCall locals
                (evidenceFailureObligation failure) arguments' retTy
              _ -> kind
            (headExpr'', arguments'', retTy') = closeCheckedCall
              kind' headExpr' arguments' retTy
        in ECall callId origin kind' headExpr'' arguments'' layout retTy'
      EArray values ty -> EArray (Prelude.map (go locals) values) ty
      EList values -> EList (Prelude.map (go locals) values)
      EVector values -> EVector (Prelude.map (go locals) values)
      ETuple fields layout ty -> ETuple (Prelude.map (goField locals) fields) layout ty
      EConstructor tag fields layout ty ->
        EConstructor tag (Prelude.map (goField locals) fields) layout ty
      EExistentialPack witnesses hidden payloadBinders payload layout ty ->
        EExistentialPack witnesses hidden payloadBinders
          (go (extend hidden locals) payload) layout ty
      EExistentialUnpack hidden payloadBinder package bodyExpr layout ty ->
        let bodyLocals = extend (hidden ++ [payloadBinder]) locals
        in EExistentialUnpack hidden payloadBinder (go locals package)
             (go bodyLocals bodyExpr) layout ty
      ESequence values -> ESequence (Prelude.map (go locals) values)
      EBinding variable value -> EBinding variable (go locals value)
      EUnary operator value ty -> EUnary operator (go locals value) ty
      EBinary operator left right ty ->
        EBinary operator (go locals left) (go locals right) ty
      EReprCast value targetTy ty -> EReprCast (go locals value) targetTy ty
      ECoerce value fromTy toTy -> ECoerce (go locals value) fromTy toTy
      ERecordConstruct name fields ty ->
        ERecordConstruct name [(field, go locals value) | (field, value) <- fields] ty
      ERecordUpdate value fields ty -> ERecordUpdate (go locals value)
        [(field, go locals fieldValue) | (field, fieldValue) <- fields] ty
      ERecordPattern name fields -> ERecordPattern name
        [(field, go locals value) | (field, value) <- fields]
      EHandleWith value handlers ty ->
        EHandleWith (go locals value)
          [installation { elabHandlerValue = go locals
              (elabHandlerValue installation) } | installation <- handlers] ty
      EActionBlock statements ty ->
        EActionBlock (Prelude.map (goStatement locals) statements) ty
      ETargetSwitch branches ty ->
        ETargetSwitch [(target, go locals value) | (target, value) <- branches] ty
      EOverrideCall headExpr overrides arguments layout ty ->
        EOverrideCall (go locals headExpr)
          [(tag, go locals value) | (tag, value) <- overrides]
          (Prelude.map (goArgument locals) arguments) layout ty
      EError message -> EError message
      EDeclaration declaration -> EDeclaration declaration
      EMarker marker -> EMarker marker

    goAlternative locals alternative = alternative
      { elabAltChecks = Prelude.map (go locals) (elabAltChecks alternative)
      , elabAltBody = go locals (elabAltBody alternative)
      }
    goField locals field = field
      { elabFieldValue = go locals (elabFieldValue field) }
    goArgument locals argument = argument
      { elabArgExpr = go locals (elabArgExpr argument) }
    goStatement locals statement = case statement of
      EActionBind name value -> EActionBind name (go locals value)
      EActionLet name value -> EActionLet name (go locals value)
      EActionExpr value -> EActionExpr (go locals value)

    goBindings locals [] = ([], locals)
    goBindings locals ((binder, value):rest) =
      let value' = go locals value
          locals' = extend [binder] locals
          (rest', finalLocals) = goBindings locals' rest
      in ((binder, value') : rest', finalLocals)

    extend binders locals = Prelude.foldl
      (\current binder -> Map.insert (elabBinderName binder)
        (elabBinderType binder) current)
      locals binders

    resolveCall locals obligation arguments retTy =
      let requestedTypes = obligationEvidenceTypes locals obligation arguments retTy
      in if Prelude.any hasOpenEvidenceType requestedTypes
         then SemanticCall obligation
         else
           case resolveEvidence (oblClass obligation) requestedTypes
                  (oblTag obligation) env of
             EvidenceResolved evidenceMatch
               | oblMethod obligation `Prelude.elem`
                   evidenceMethods (matchedEvidence evidenceMatch) ->
                   let declaration = matchedEvidence evidenceMatch
                       typeTerms = instantiateEvidenceTypeArgs evidenceMatch
                       providerTypes = evidenceProviderTypeNames evidenceMatch
                       methodName = oblMethod obligation
                       key = mkInstanceKey methodName providerTypes (oblTag obligation)
                   in EvidenceCall (InstanceWitness methodName
                       (evidenceDeclId declaration) key typeTerms (oblTag obligation))
               | otherwise -> EvidenceFailureCall (EvidenceFailure
                   EvidenceMethodMissing obligation requestedTypes
                   [evidenceHeadText (matchedEvidence evidenceMatch)])
             EvidenceMissing -> EvidenceFailureCall (EvidenceFailure
               EvidenceNotFound obligation requestedTypes [])
             EvidenceAmbiguous candidates -> EvidenceFailureCall (EvidenceFailure
               EvidenceResolutionAmbiguous obligation requestedTypes
               (Prelude.map (evidenceHeadText . matchedEvidence) candidates))

    -- A selected evidence witness fixes the complete method telescope, not
    -- only its provider key. Reconstruct that checked signature from the
    -- owning structure and the witness's concrete type arguments so generic
    -- method annotations cannot escape into executable Stage-R.
    closeCheckedCall kind headExpr arguments retTy =
      case checkedFunctionType kind headExpr of
        Nothing -> (headExpr, arguments, retTy)
        Just functionType ->
          let (argumentTypes, resultType) = applyFunctionType
                functionType arguments
              arguments' = Prelude.zipWith closeArgument
                argumentTypes arguments ++ Prelude.drop
                  (Prelude.length argumentTypes) arguments
              headExpr' = closeHeadAnnotation functionType headExpr
          in (headExpr', arguments', preferClosed retTy resultType)

    checkedFunctionType (EvidenceCall witness) _ = evidenceMethodType witness
    checkedFunctionType _ headExpr = do
      functionName <- globalHeadName headExpr
      declaration <- lookupLambda functionName env
      let signature = case lamType declaration of
            Function nested -> nested
            _ -> declaration
          explicitParameters = Prelude.filter (not . isImplicitVar)
            (params signature)
      pure (Prelude.foldr
        (\parameter codomain -> Pi (binderName (name parameter))
          (typ parameter) codomain)
        (lamType signature) explicitParameters)

    evidenceMethodType witness = case matchingOwners of
      [(_, structureLambda, signature)] ->
        let typeVariables = Prelude.map name (params structureLambda)
            substitutions = Prelude.zip typeVariables
              (witnessTypeArgs witness)
            substitute ty = Prelude.foldl
              (\current (typeVariable, concreteType) ->
                substTyVar typeVariable concreteType current)
              ty substitutions
            resultType = substitute (lamType signature)
        in Just (Prelude.foldr
            (\parameter codomain -> Pi (binderName (name parameter))
              (substitute (typ parameter)) codomain)
            resultType (params signature))
      _ -> Nothing
      where
        matchingOwners =
          [ owner
          | owner@(structureName, _, _) <-
              structureMethodOwners env (witnessMethod witness)
          , witnessSelects structureName witness
          ]

    witnessSelects structureName witness@LexicalEvidenceWitness{} =
      structureName `Prelude.elem` getAllParents (witnessStructure witness) env
    witnessSelects structureName witness@InstanceWitness{} =
      case resolveEvidence structureName (witnessTypeArgs witness)
             (witnessTag witness) env of
        EvidenceResolved evidenceMatch ->
          let selectedKey = mkInstanceKey (witnessMethod witness)
                (evidenceProviderTypeNames evidenceMatch) (witnessTag witness)
          in evidenceDeclId (matchedEvidence evidenceMatch) == witnessId witness
              || selectedKey == witnessKey witness
        _ -> False
    witnessSelects _ HandlerWitness{} = False

    applyFunctionType functionType arguments = goType functionType arguments []
      where
        goType (Pi binder domain codomain) (argument:rest) domains =
          let codomain' = case binder >>= const (stageArgumentTerm argument) of
                Just acceptedTerm -> substituteDependentTail binder acceptedTerm codomain
                Nothing -> codomain
          in goType codomain' rest (domains ++ [domain])
        goType resultType _ domains = (domains, resultType)

    stageArgumentTerm argument = stageTerm (elabArgExpr argument)

    stageTerm expression = case expression of
      EVar ref -> Just (Id (elabRefName ref))
      EGlobal ref -> Just (Id (elabRefName ref))
      ELit literal -> Just (Lit literal)
      EAnn value _ -> stageTerm value
      EConstructor tag fields _ _ ->
        ConTuple tag <$> traverse (stageTerm . elabFieldValue) fields
      ETuple fields _ _ -> NTuple <$> traverse
        (\field -> case stageTerm (elabFieldValue field) of
          Just term -> Just
            (Just (elabBinderName (elabFieldBinder field)), term)
          Nothing -> Nothing) fields
      ECall _ _ _ callee callArguments _ _ -> App
        <$> stageTerm callee
        <*> traverse (stageTerm . elabArgExpr) callArguments
      ECoerce value sourceType targetType ->
        (\term -> SubtypeCoerce term sourceType targetType) <$> stageTerm value
      _ -> Nothing

    closeArgument expectedType argument = argument
      { elabArgBinder = (elabArgBinder argument)
          { elabBinderType = preferClosed
              (elabBinderType (elabArgBinder argument)) expectedType
          }
      }

    closeHeadAnnotation functionType expression = case expression of
      EAnn inner _ -> EAnn (closeHeadAnnotation functionType inner) functionType
      EEvidenceMember witness _ -> EEvidenceMember witness functionType
      _ -> expression

    preferClosed current replacement
      | Prelude.null (residualTypeProblems "type" replacement)
      , not (Prelude.null (residualTypeProblems "type" current)) = replacement
      | otherwise = current

    binderName "" = Nothing
    binderName "_" = Nothing
    binderName parameterName = Just parameterName

    hasOpenEvidenceType ty = case ty of
      Id typeName -> isLowercaseTypeVar typeName
      Meta _ -> True
      UNDEFINED -> True
      Typed _ annotation -> hasOpenEvidenceType annotation
      LevelConstrained _ inner -> hasOpenEvidenceType inner
      App function arguments -> hasOpenEvidenceType function
        || Prelude.any hasOpenEvidenceType arguments
      Pi binder domain codomain -> hasOpenEvidenceType domain
        || maybeOpenBinder binder codomain
      Sigma binder domain codomain -> hasOpenEvidenceType domain
        || maybeOpenBinder binder codomain
      Telescope fields -> Prelude.any (hasOpenEvidenceType . snd) fields
      RecordType fields _ -> Prelude.any (hasOpenEvidenceType . snd) fields
      EffType row resultTy -> hasOpenEvidenceType row
        || hasOpenEvidenceType resultTy
      Implicit inner -> hasOpenEvidenceType inner
      NamedRef inner _ -> hasOpenEvidenceType inner
      _ -> False
      where
        maybeOpenBinder binder bodyTy = case binder of
          Just binderName -> hasOpenEvidenceType
            (substTyVar binderName (Id "ClosedBinder") bodyTy)
          Nothing -> hasOpenEvidenceType bodyTy

    obligationEvidenceTypes locals obligation arguments retTy =
      case lookupType (oblClass obligation) env of
        Just (Structure structureLambda _) ->
          let typeVariables = Prelude.map name (params structureLambda)
              fallback = Map.fromList
                (zip typeVariables (Prelude.map Id (oblTypeArgs obligation)))
              inferred = case structureMethodSignatures structureLambda
                                      (oblMethod obligation) of
                [signature] ->
                  let runtimeBindings = Map.fromListWith keepConsistent $
                        Prelude.concat
                          [ matchEvidenceTypeVariables typeVariables (typ parameter)
                              (argumentType locals argument)
                          | (parameter, argument) <- zip
                              (Prelude.filter (not . isImplicitVar) (params signature))
                              arguments
                          ] ++ matchEvidenceTypeVariables typeVariables
                            (lamType signature) retTy
                      checkedBindings = Maybe.fromMaybe Map.empty
                        (structureMethodArgumentBindings structureLambda signature
                          (oblExprArgs obligation))
                  in Map.union runtimeBindings checkedBindings
                _ -> Map.empty
              substitutions = Map.union inferred fallback
          in [Maybe.fromMaybe (Id variable) (Map.lookup variable substitutions)
             | variable <- typeVariables]
        _ -> Prelude.map Id (oblTypeArgs obligation)

    argumentType locals argument =
      let expressionTy = stageExprType locals (elabArgExpr argument)
          binderTy = elabBinderType (elabArgBinder argument)
      in if expressionTy == UNDEFINED then binderTy else expressionTy

    stageExprType locals expression = case expression of
      EAnn inner ty -> preferConcreteInner ty (stageExprType locals inner)
      EVar ref -> Maybe.fromMaybe UNDEFINED (Map.lookup (elabRefName ref) locals)
      EGlobal ref -> case lookupConstructor (elabRefName ref) env of
        Just (constructor, _) -> lamType constructor
        Nothing -> maybe UNDEFINED lamType (lookupLambda (elabRefName ref) env)
      ELit literal -> case literal of
        LInt _ -> Id "Int"
        LFloat _ -> Id "Float64"
        LChar _ -> Id "Char"
        LString _ -> Id "String"
        LInt8 _ -> Id "Int8"
        LInt16 _ -> Id "Int16"
        LInt32 _ -> Id "Int32"
        LInt64 _ -> Id "Int64"
        LWord8 _ -> Id "UInt8"
        LWord16 _ -> Id "UInt16"
        LWord32 _ -> Id "UInt32"
        LWord64 _ -> Id "UInt64"
        _ -> UNDEFINED
      EProject _ _ ty -> ty
      EIf _ _ _ ty -> ty
      ECase _ ty -> ty
      ECall _ _ kind headExpr arguments _ ty ->
        preferConcreteInner ty (callResultType locals kind headExpr arguments)
      EArray _ ty -> ty
      ETuple _ _ ty -> ty
      EConstructor _ _ _ ty -> ty
      EExistentialPack _ _ _ _ _ ty -> ty
      EExistentialUnpack _ _ _ _ _ ty -> ty
      EBinding variable _ -> typ variable
      EUnary _ _ ty -> ty
      EBinary _ _ _ ty -> ty
      EReprCast _ _ ty -> ty
      ECoerce _ _ toTy -> toTy
      ERecordConstruct _ _ ty -> ty
      ERecordUpdate _ _ ty -> ty
      EHandleWith _ _ ty -> ty
      EActionBlock _ ty -> ty
      ETargetSwitch _ ty -> ty
      EOverrideCall _ _ _ _ ty -> ty
      _ -> UNDEFINED

    callResultType locals callKind headExpr arguments = case callKind of
      EvidenceCall witness ->
        let methodName = witnessMethod witness
            concreteTypes = witnessTypeArgs witness
        in case structureMethodOwners env methodName of
            [(_, structureLambda, signature)] ->
              let typeVariables = Prelude.map name (params structureLambda)
              in Prelude.foldl
                   (\resultTy (typeVariable, concreteTy) ->
                     substTyVar typeVariable concreteTy resultTy)
                   (lamType signature) (zip typeVariables concreteTypes)
            _ -> directCallResult locals headExpr arguments
      _ -> directCallResult locals headExpr arguments

    directCallResult locals headExpr arguments = case globalHeadName headExpr of
      Nothing -> UNDEFINED
      Just functionName -> case lookupLambda functionName env of
        Nothing -> UNDEFINED
        Just declaration ->
          let signature = case lamType declaration of
                Function nested -> nested
                _ -> declaration
              typeVariables =
                [ name parameter
                | parameter <- params declaration
                , isImplicitVar parameter
                ]
              valueParameters = Prelude.filter (not . isImplicitVar) (params signature)
              substitutions = Map.fromListWith keepConsistent $
                Prelude.concat
                  [ matchEvidenceTypeVariables typeVariables (typ parameter)
                      (argumentType locals argument)
                  | (parameter, argument) <- zip valueParameters arguments
                  ]
          in Prelude.foldl
               (\resultTy (typeVariable, concreteTy) ->
                 substTyVar typeVariable concreteTy resultTy)
               (lamType signature) (Map.toList substitutions)

    globalHeadName headExpr = case headExpr of
      EGlobal ref -> Just (elabRefName ref)
      EAnn inner _ -> globalHeadName inner
      _ -> Nothing

    preferConcreteInner annotation innerType = case annotation of
      Id (first:_)
        | first >= 'a' && first <= 'z' && innerType /= UNDEFINED -> innerType
      UNDEFINED -> innerType
      _ -> annotation

    keepConsistent replacement existing
      | replacement == existing = replacement
      | otherwise = existing

toStageRLambda :: Environment -> HashMap Name SemanticWitness -> (Name, Lambda) -> Maybe (Name, ElabLambda)
toStageRLambda env wmap (n, lam) =
  let source = lamSrcInfo lam
      origin = rootOrigin source
      declId = mkSemanticId DeclarationIdentity Nothing source n 0
      binderOrigin = childOrigin origin declId
      explicitBinders = [ElabBinder (mkSemanticId BinderIdentity (Just declId) source (name v) i)
                    (name v) (typ v) (binderInfoFromVar v) binderOrigin
                | (i, v) <- zip [0..] (params lam)]
      evidence = Maybe.mapMaybe (mkEvidence declId binderOrigin source) (zip [0..] (lamRequires lam))
      evidenceBinders = Prelude.map elabEvidenceBinder evidence
      binders = evidenceBinders ++ explicitBinders
      localWitnesses = Map.fromList
        [ (elabBinderName evidenceBinder ++ "\0" ++ methodName,
            LexicalEvidenceWitness methodName
              (witnessSemanticId methodName (elabBinderName evidenceBinder) typeArgs)
              (elabBinderName evidenceBinder) (elabBinderId evidenceBinder)
              (oblClass obligation) evidenceTypes (oblTag obligation) memberIndex)
        | evidenceItem <- evidence
        , let evidenceBinder = elabEvidenceBinder evidenceItem
        , let obligation = elabEvidenceObligation evidenceItem
        , let evidenceTypes = case requirementParts (elabEvidenceType evidenceItem) of
                Just (_, _, types) -> types
                Nothing -> []
        , let typeArgs = Prelude.map semanticTypeKey evidenceTypes
        , (memberIndex, methodName) <- zip [0..] (elabEvidenceMembers evidenceItem)
        ]
      localRefs = Map.fromList
        [(elabBinderName b, ElabRef (elabBinderId b) (elabBinderName b) (elabBinderOrigin b))
        | b <- binders]
      scopedBody = scopeStageR env declId origin
        (Map.member n (topBindings env)) localRefs
        (toStageRExpr env (Map.union localWitnesses wmap) (body lam))
      completed = completeStageRLambdaTypes
        (ElabLambda declId n binders evidence scopedBody (lamType lam) lam origin)
  in Just (n, resolveStageRLambdaEvidence env completed)
  where
    mkEvidence declId binderOrigin source (index, requirement) = do
      (structureName, tag, typeArgs) <- requirementParts requirement
      let memberNames = structureMemberNames structureName env
          evidenceName = "evidence_" ++ show index ++ "_" ++ structureName
          binderId = mkSemanticId BinderIdentity (Just declId) source evidenceName index
          binderInfo = EM.BinderInfo EM.Implicit EM.Runtime EM.Unrestricted EM.EvidenceRole
          binder = ElabBinder binderId evidenceName requirement binderInfo binderOrigin
          typeNames = Prelude.map semanticTypeKey typeArgs
          obligation = StructureObligation
            { oblMethod = "<evidence>"
            , oblId = obligationSemanticId "<evidence>" structureName tag typeNames
            , oblClass = structureName
            , oblTag = tag
            , oblTypeArgs = typeNames
            , oblExprArgs = []
            , oblOrigin = OriginTopLevelImplicit n
            }
      pure (ElabEvidence binder requirement obligation memberNames)

    requirementParts (NamedRef (App (Id structureName) args) tag) =
      Just (structureName, Just tag, args)
    requirementParts (NamedRef (Id structureName) tag) =
      Just (structureName, Just tag, [])
    requirementParts (App (Id structureName) args) =
      Just (structureName, Nothing, args)
    requirementParts (Id structureName) = Just (structureName, Nothing, [])
    requirementParts _ = Nothing

    structureMemberNames structureName compilerEnv =
      case lookupType structureName compilerEnv of
        Just (Structure structureLam _) -> case body structureLam of
          DeclBlock members ->
            [lamName member | Function member <- members]
              ++ [name value | Value value _ <- members]
          _ -> []
        _ -> []

buildTCEnvFromEnvironment :: Environment -> TCEnv
buildTCEnvFromEnvironment env = emptyTCEnv { envCompiler = Just env }

-- | Resolve accumulated structure constraints.
-- Phase 1.3: true fixpoint loop — resolving constraint A may solve a meta that enables B.
-- Iterates until no progress is made (up to 100 iterations as safety bound).
-- In strict mode, unresolved constraints with concrete types become hard errors.
resolveConstraints :: TC ()
resolveConstraints = resolveLoop 100
  where
    resolveLoop 0 = warnRemaining  -- safety bound: emit remaining as warnings/errors
    resolveLoop n =
      tcGet `tcBind` \st ->
        let before = Prelude.length (constraints st)
        in if before == 0 then tcPure ()
           else resolveOnce `tcBind` \_ ->
             tcGet `tcBind` \st' ->
               let after = Prelude.length (constraints st')
               in if after < before then resolveLoop (n - 1) else warnRemaining

    warnRemaining =
      tcGet `tcBind` \st ->
        tcAsk `tcBind` \env ->
          tcMapM_ (warnOne env) (constraints st) `tcBind` \_ ->
            tcModify (\s -> s { constraints = [] })

    warnOne env (CStructure structName mTag tyArgs mMethod) =
      tcMapM applySubst tyArgs `tcBind` \resolvedArgs ->
        let typeNames = Prelude.map tyToName resolvedArgs
        in if Prelude.any (== "") typeNames
           -- Phase 1.3: In strict mode, even constraints with unresolved type args
           -- are reported. In relaxed mode, skip them (type info is incomplete).
           then tcGet `tcBind` \st ->
             if tcMode st == TCStrict
             then tcWarnOrFail (ConstraintUnsolved (CStructure structName mTag resolvedArgs mMethod))
             else tcPure ()
           else tcWarnOrFail (ConstraintUnsolved (CStructure structName mTag resolvedArgs mMethod))
    warnOne _ (CRowLack _ _) = tcPure ()
    warnOne _ (CEffect _) = tcPure ()  -- effect constraints are informational, not warnings

    resolveOnce =
      tcGet `tcBind` \st ->
        tcAsk `tcBind` \env ->
          let cs = constraints st
          in tcModify (\s -> s { constraints = [] }) `tcBind` \_ ->
             tcMapM_ (resolveOne env) cs

    resolveOne env (CStructure structName mTag tyArgs mMethod) =
      tcMapM applySubst tyArgs `tcBind` \resolvedArgs ->
        let typeNames = Prelude.map tyToName resolvedArgs
        in if Prelude.any (== "") typeNames
           then tcModify (\s -> s { constraints = CStructure structName mTag tyArgs mMethod : constraints s })
           else case envCompiler env of
             Nothing -> tcPure ()
             Just cenv ->
               case lookupType structName cenv of
                 Just (Structure structLam _) -> case body structLam of
                   DeclBlock exs ->
                     let funcNames = [lamName l | Function l <- exs]
                     in case resolveEvidence structName resolvedArgs mTag cenv of
                          EvidenceResolved evidenceMatch ->
                            let declaration = matchedEvidence evidenceMatch
                                selectedTypes = instantiateEvidenceTypeArgs evidenceMatch
                                providerTypes = evidenceProviderTypeNames evidenceMatch
                                witnessFor fn =
                                  let key = mkInstanceKey fn providerTypes mTag
                                  in InstanceWitness fn (evidenceDeclId declaration)
                                      key selectedTypes mTag
                                methodAvailable fn = fn `Prelude.elem` evidenceMethods declaration
                            in case mMethod of
                                Just methodName | methodAvailable methodName ->
                                  tcModify (\s -> s
                                    { witnessMap = Map.insert methodName
                                        (witnessFor methodName) (witnessMap s)
                                    })
                                Just methodName -> tcWarnOrFail (OtherError
                                  ("selected evidence " ++ evidenceHeadText declaration
                                    ++ " does not provide method " ++ methodName))
                                Nothing
                                  | Prelude.any methodAvailable funcNames -> tcPure ()
                                  | otherwise -> tcModify (\s -> s
                                      { constraints = CStructure structName mTag
                                          resolvedArgs mMethod : constraints s
                                      })
                          EvidenceAmbiguous candidates ->
                            tcWarnOrFail (AmbiguousEvidence structName mTag resolvedArgs
                              (Prelude.map
                                (evidenceHeadText . matchedEvidence) candidates))
                          EvidenceMissing -> tcModify (\s -> s
                            { constraints = CStructure structName mTag
                                resolvedArgs mMethod : constraints s
                            })
                   _ -> tcPure ()
                 _ -> tcPure ()
    -- T2.9: solve CRowLack by walking the row and checking field absence.
    -- Satisfied trivially by RowEmpty and by rigid nominal rows (Id).
    -- Fails if the field is present at the head. Recurses past other fields.
    -- Defers (re-queues) when the tail is still a metavariable.
    resolveOne _ (CRowLack l row) =
      applySubst row `tcBind` \row' ->
        case row' of
          RowEmpty -> tcPure ()
          RowExtend l' _ rest
            | l == l'   -> tcWarnOrFail (OtherError ("duplicate row field " ++ l))
            | otherwise -> tcModify (\s -> s { constraints = CRowLack l rest : constraints s })
          Meta _ ->
            tcModify (\s -> s { constraints = CRowLack l row' : constraints s })
          Id _ -> tcPure ()
          _ ->
            tcModify (\s -> s { constraints = CRowLack l row' : constraints s })
    -- Effect constraints are satisfied by default handlers at runtime.
    -- In the future, purity enforcement will make this stricter.
    resolveOne _ (CEffect _effName) = tcPure ()

-- | Convert a resolved Expr to a type name (for instance lookup)
tyToName :: Expr -> Name
tyToName (Id n) = n
tyToName (App (Id n) _) = n
tyToName _ = ""

-- `Self` is lexical class-type sugar. Resolve it before method checking so
-- field lookup, override comparison, and Stage-R all see the nominal class.
instantiateClassSelf :: Name -> Lambda -> Lambda
instantiateClassSelf className method = method
  { params =
      [ parameter { typ = substTyVar "Self" (Id className) (typ parameter) }
      | parameter <- params method
      ]
  , body = substTyVar "Self" (Id className) (body method)
  , lamType = substTyVar "Self" (Id className) (lamType method)
  , lamRequires = Prelude.map
      (substTyVar "Self" (Id className)) (lamRequires method)
  }

-- Effect declarations and handlers are validated before any target lowering.
-- These checks operate only on canonical effect identities and source terms;
-- native, managed, and JavaScript providers consume the same result.
checkEffectDeclaration :: Name -> [Var] -> [Expr] -> [Lambda] -> TC ()
checkEffectDeclaration effectName parameters requirements operations =
  tcWithContext ("effect " ++ effectName) $
    rejectDuplicateNames "TLC-EFFECT-0001" "effect operation"
      (Prelude.map lamName operations) `tcBind` \_ ->
    validateResumptionRequirements requirements `tcBind` \_ ->
    withNormalizedBindings parameters $
      tcMapM_ checkOperation operations `tcBind` \_ -> resolveConstraints
  where
    checkOperation operation =
      tcWithContext ("operation " ++ lamName operation) $
        rejectDuplicateNames "TLC-EFFECT-0001" "operation parameter"
          (Prelude.map name (params operation)) `tcBind` \_ ->
        (if lamType operation == UNDEFINED
         then tcWarnOrFail (EffectError "TLC-EFFECT-0001"
           ("effect operation '" ++ lamName operation
             ++ "' requires an explicit result type"))
         else tcPure ()) `tcBind` \_ ->
        inferLamType operation `tcBind` \_ -> tcPure ()

validateResumptionRequirements :: [Expr] -> TC ()
validateResumptionRequirements requirements =
  let resumptionRequirements = Prelude.filter isResumption requirements
      invalid = Prelude.filter (Maybe.isNothing . resumptionRequirementMode)
        resumptionRequirements
  in case invalid of
      requirement:_ -> tcWarnOrFail (EffectError "TLC-EFFECT-0004"
        ("unknown resumption qualifier " ++ showExprBrief requirement
          ++ "; expected Resumption(Abort), Resumption(Linear), "
          ++ "Resumption(Affine), or Resumption(Many)"))
      [] | Prelude.length resumptionRequirements > 1 ->
        tcWarnOrFail (EffectError "TLC-EFFECT-0004"
          "an effect may declare at most one Resumption requirement")
      [] -> tcPure ()
  where
    isResumption (App (Id "Resumption") _) = True
    isResumption _ = False
    resumptionRequirementMode (App (Id "Resumption") [Id "Abort"]) =
      Just ResumptionAbort
    resumptionRequirementMode (App (Id "Resumption") [Id "Linear"]) =
      Just ResumptionLinear
    resumptionRequirementMode (App (Id "Resumption") [Id "Affine"]) =
      Just ResumptionAffine
    resumptionRequirementMode (App (Id "Resumption") [Id "Many"]) =
      Just ResumptionMany
    resumptionRequirementMode _ = Nothing

checkHandlerDeclaration :: Name -> Expr -> Bool -> [Var] -> [Expr] -> TC ()
checkHandlerDeclaration handlerName effectType isDefault parameters members =
  tcWithContext ("handler " ++ handlerName) $
    tcAsk `tcBind` \tcEnv -> case envCompiler tcEnv of
      Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0003"
        ("cannot validate handler '" ++ handlerName
          ++ "' without the compiler effect environment"))
      Just compilerEnv -> case effectTypeApplication effectType of
        Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0003"
          ("handler '" ++ handlerName ++ "' names an invalid effect type "
            ++ showTy effectType))
        Just (effectName, effectArguments) ->
          case Map.lookup effectName (effectDecls compilerEnv) of
            Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0003"
              ("handler '" ++ handlerName ++ "' refers to unknown effect "
                ++ effectName))
            Just declaration ->
              validateHandlerAgainst compilerEnv effectName effectArguments declaration
  where
    validateHandlerAgainst compilerEnv effectName effectArguments declaration =
      let expectedArity = Prelude.length (effectParameters declaration)
          actualArity = Prelude.length effectArguments
          operationNames = Prelude.map lamName (effectOperations declaration)
          operationMembers =
            [ operation | Function operation <- members
            , lamName operation `Prelude.elem` operationNames
            ]
          implementedNames = Prelude.map lamName operationMembers
          missingNames = operationNames Data.List.\\ Data.List.nub implementedNames
          returns = [clause | clause@(HandlerReturn _ _) <- members]
          finalizers = [clause | clause@(HandlerFinally _) <- members]
          helpers =
            [ helper | helper <- members, isHandlerLocal operationNames helper ]
          effectMapping = Prelude.zip
            (Prelude.map name (effectParameters declaration)) effectArguments
          freeTypeNames = Set.toList $ Set.filter isLowercaseTypeVar $
            Set.unions (collectFreeTypeVarIds effectType
              : Prelude.map (collectFreeTypeVarIds . typ) parameters)
          freeTypeBindings = Prelude.map (\typeName -> (typeName, U (LConst 0)))
            freeTypeNames
          checkArity
            | expectedArity == actualArity = tcPure ()
            | otherwise = tcWarnOrFail (EffectError "TLC-EFFECT-0003"
                ("handler '" ++ handlerName ++ "' supplies " ++ show actualArity
                  ++ " effect argument(s) to " ++ effectName ++ ", expected "
                  ++ show expectedArity))
          checkMissing
            | Prelude.null missingNames = tcPure ()
            | otherwise = tcWarnOrFail (EffectError "TLC-EFFECT-0003"
                ("handler " ++ handlerName ++ " is missing operation(s): "
                  ++ intercalate ", " missingNames))
          checkReturnCount
            | Prelude.length returns <= 1 = tcPure ()
            | otherwise = tcWarnOrFail (EffectError "TLC-EFFECT-0005"
                ("handler " ++ handlerName ++ " declares return more than once"))
          checkFinalizerCount
            | Prelude.length finalizers <= 1 = tcPure ()
            | otherwise = tcWarnOrFail (EffectError "TLC-EFFECT-0005"
                ("handler " ++ handlerName ++ " declares finally more than once"))
          checkDefault =
            if not isDefault then tcPure () else
              let conflicts =
                    [ candidateName
                    | (candidateName, candidate) <- Map.toList
                        (effectHandlers compilerEnv)
                    , candidateName /= handlerName
                    , handlerIsDefault candidate
                    , sameEffectType effectType (handlerEffectType candidate)
                    ]
              in if Prelude.null conflicts then tcPure ()
                 else tcWarnOrFail (EffectError "TLC-EFFECT-0003"
                   ("multiple default handlers conflict for " ++ showTy effectType
                     ++ ": " ++ intercalate ", "
                       (Data.List.sortOn id (handlerName : conflicts))))
      in checkArity `tcBind` \_ ->
         rejectDuplicateNames "TLC-EFFECT-0003" "handler operation"
           implementedNames `tcBind` \_ ->
         checkMissing `tcBind` \_ ->
         checkReturnCount `tcBind` \_ ->
         checkFinalizerCount `tcBind` \_ ->
         checkDefault `tcBind` \_ ->
         withConcreteBindings freeTypeBindings $
         withNormalizedBindings parameters $
         withHandlerHelpers helpers $
           checkHandlerLifecycle returns finalizers `tcBind` \_ ->
           tcMapM_ (checkHandlerOperation effectMapping declaration)
             operationMembers `tcBind` \_ -> resolveConstraints

    checkHandlerLifecycle returns finalizers =
      checkReturns returns `tcBind` \_ -> checkFinalizers finalizers

    checkReturns [] = tcPure ()
    checkReturns [HandlerReturn binder value] =
      freshMeta `tcBind` \inputType ->
        let summary = summarizeResumeUse value
        in (if summaryHasResume summary
            then tcWarnOrFail (EffectError "TLC-EFFECT-0004"
              "resume is not available in a handler return clause")
            else tcPure ()) `tcBind` \_ ->
           tcLocal (insertValueBinding (name binder) inputType)
             (infer value `tcBind` \_ -> tcPure ())
    checkReturns _ = tcPure ()

    checkFinalizers [] = tcPure ()
    checkFinalizers [HandlerFinally value] =
      let summary = summarizeResumeUse value
      in (if summaryHasResume summary
          then tcWarnOrFail (EffectError "TLC-EFFECT-0005"
            "a handler finalizer cannot use resume")
          else tcPure ()) `tcBind` \_ ->
         infer value `tcBind` \computationType ->
           let (_, valueType) = splitComputationType computationType
           in tcTry (subtype valueType (Id "Unit")) `tcBind` \valid ->
             case valid of
               Just _ -> tcPure ()
               Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0005"
                 ("handler " ++ handlerName ++ " finalizer must return Unit, got "
                   ++ showTy valueType))
    checkFinalizers _ = tcPure ()

    checkHandlerOperation effectMapping declaration implementation =
      case [operation | operation <- effectOperations declaration,
                        lamName operation == lamName implementation] of
        [] -> tcWarnOrFail (EffectError "TLC-EFFECT-0003"
          ("handler " ++ handlerName ++ " implements unknown operation "
            ++ lamName implementation))
        operation:_ -> tcWithContext ("operation " ++ lamName implementation) $
          checkOperationBinders effectMapping operation implementation $ \mapping ->
            let expectedResult = substituteEffectTerms mapping (lamType operation)
                mode = effectResumptionMode declaration
                summary = summarizeResumeUse (body implementation)
            in validateResumeUse mode (lamName implementation) summary `tcBind` \_ ->
               freshMeta `tcBind` \handlerResult ->
                 let resumeType = Pi Nothing expectedResult handlerResult
                     inferBody = infer (body implementation) `tcBind` \_ -> tcPure ()
                 in case mode of
                      ResumptionAbort -> inferBody
                      _ -> tcLocal (insertValueBinding "resume" resumeType) inferBody

    checkOperationBinders initialMapping operation implementation continuation =
      let expectedImplicit = Prelude.takeWhile isImplicitVar (params operation)
          actualImplicit = Prelude.takeWhile isImplicitVar (params implementation)
          expectedParameters = params operation
          actualParameters = params implementation
      in if Prelude.length expectedImplicit /= Prelude.length actualImplicit
         then tcWarnOrFail (EffectError "TLC-EFFECT-0003"
           ("handler operation " ++ lamName implementation ++ " declares "
             ++ show (Prelude.length actualImplicit) ++ " type parameter(s), expected "
             ++ show (Prelude.length expectedImplicit)))
         else if Prelude.length expectedParameters /= Prelude.length actualParameters
         then tcWarnOrFail (EffectError "TLC-EFFECT-0003"
           ("handler operation " ++ lamName implementation ++ " accepts "
             ++ show (Prelude.length actualParameters) ++ " parameter(s), expected "
             ++ show (Prelude.length expectedParameters)))
         else go initialMapping expectedParameters actualParameters
      where
        go mapping [] [] = continuation mapping
        go mapping (expected:expectedRest) (actual:actualRest) =
          let expectedType = substituteEffectTerms mapping (unwrapImplicit (typ expected))
              actualAnnotation = unwrapImplicit (typ actual)
              nextMapping = if name expected == "" || name expected == "_"
                then mapping
                else (name expected, Id (name actual)) : mapping
              checkAnnotation
                | typ actual == UNDEFINED = tcPure ()
                | otherwise = normalizeTypeExpr actualAnnotation `tcBind` \actualType ->
                    tcTry (definitionallyEqual actualType expectedType) `tcBind` \matches ->
                      case matches of
                        Just _ -> tcPure ()
                        Nothing -> tcWarnOrFail (EffectError "TLC-EFFECT-0003"
                          ("handler operation " ++ lamName implementation
                            ++ " parameter '" ++ name actual ++ "' has type "
                            ++ showTy actualType ++ ", expected " ++ showTy expectedType))
          in normalizeTypeExpr expectedType `tcBind` \normalizedExpected ->
               checkAnnotation `tcBind` \_ ->
                 tcLocal (insertValueBinding (name actual) normalizedExpected)
                   (go nextMapping expectedRest actualRest)
        go _ _ _ = tcFail (EffectError "TLC-EFFECT-0003"
          "internal handler parameter arity mismatch")

    validateResumeArguments operationName expectedResult summary =
      tcMapM_ checkCall (resumeCallArguments summary)
      where
        checkCall [argument] =
          tcTry (check argument expectedResult) `tcBind` \accepted ->
            case accepted of
              Just _ -> tcPure ()
              Nothing -> infer argument `tcBind` \actualComputation ->
                let (_, actualType) = splitComputationType actualComputation
                in tcWarnOrFail (EffectError "TLC-EFFECT-0004"
                  ("resume in operation " ++ operationName
                    ++ " expects " ++ showTy expectedResult ++ ", got "
                    ++ showTy actualType))
        checkCall arguments = tcWarnOrFail (EffectError "TLC-EFFECT-0004"
          ("resume expects exactly one value, got "
            ++ show (Prelude.length arguments)))

    withHandlerHelpers helpers action = go helpers
      where
        go [] = action
        go (Function helper:rest)
          | Prelude.null (params helper) =
              infer (body helper) `tcBind` \computationType ->
                let (_, valueType) = splitComputationType computationType
                in tcLocal (insertValueBinding (lamName helper) valueType) (go rest)
          | otherwise = inferLambda helper `tcBind` \functionType ->
              tcLocal (insertValueBinding (lamName helper) functionType) (go rest)
        go (Value variable value:rest) =
          infer value `tcBind` \computationType ->
            let (_, valueType) = splitComputationType computationType
            in tcLocal (insertValueBinding (name variable) valueType) (go rest)
        go (_:rest) = go rest

    isHandlerLocal operationNames (Function helper) =
      lamName helper `Prelude.notElem` operationNames
    isHandlerLocal _ Value{} = True
    isHandlerLocal _ _ = False

    sameEffectType left right = strip left == strip right
      where
        strip (Typed value _) = strip value
        strip (LevelConstrained _ value) = strip value
        strip value = value

effectTypeApplication :: Expr -> Maybe (Name, [Expr])
effectTypeApplication (Id effectName) = Just (effectName, [])
effectTypeApplication (App (Id effectName) arguments) =
  Just (effectName, arguments)
effectTypeApplication (Typed value _) = effectTypeApplication value
effectTypeApplication (LevelConstrained _ value) = effectTypeApplication value
effectTypeApplication _ = Nothing

unwrapImplicit :: Expr -> Expr
unwrapImplicit (Implicit value) = value
unwrapImplicit value = value

substituteEffectTerms :: [(Name, Expr)] -> Expr -> Expr
substituteEffectTerms substitutions expression = Prelude.foldl
  (\current (binder, replacement) -> substTyVar binder replacement current)
  expression substitutions

withNormalizedBindings :: [Var] -> TC a -> TC a
withNormalizedBindings [] action = action
withNormalizedBindings (binding:rest) action =
  normalizeTypeExpr (unwrapImplicit (typ binding)) `tcBind` \bindingType ->
    tcLocal (insertValueBinding (name binding) bindingType)
      (withNormalizedBindings rest action)

withConcreteBindings :: [(Name, Expr)] -> TC a -> TC a
withConcreteBindings bindings action =
  tcLocal (\environment -> environment
    { varTypes = Prelude.foldl
        (\types' (bindingName, bindingType) ->
          Map.insert bindingName bindingType types')
        (varTypes environment) bindings
    , tyVarScope = Prelude.map fst bindings ++ tyVarScope environment
    }) action

insertValueBinding :: Name -> Expr -> TCEnv -> TCEnv
insertValueBinding bindingName bindingType environment
  | bindingName == "" || bindingName == "_" = environment
  | otherwise = environment
      { varTypes = Map.insert bindingName bindingType (varTypes environment) }

rejectDuplicateNames :: String -> String -> [Name] -> TC ()
rejectDuplicateNames diagnosticCode subject names =
  case Data.List.sortOn id (names Data.List.\\ Data.List.nub names) of
    [] -> tcPure ()
    duplicates -> tcWarnOrFail (EffectError diagnosticCode
      ("duplicate " ++ subject ++ " declaration(s): "
        ++ intercalate ", " (Data.List.nub duplicates)))

data ResumeUseSummary = ResumeUseSummary
  { minimumResumeUses :: !Int
  , maximumResumeUses :: !Int
  , resumeEscapesScope :: !Bool
  , resumeCallArguments :: [[Expr]]
  }

emptyResumeUse :: ResumeUseSummary
emptyResumeUse = ResumeUseSummary 0 0 False []

sequentialResumeUse :: [ResumeUseSummary] -> ResumeUseSummary
sequentialResumeUse = Prelude.foldl combine emptyResumeUse
  where
    combine left right = ResumeUseSummary
      (minimumResumeUses left + minimumResumeUses right)
      (maximumResumeUses left + maximumResumeUses right)
      (resumeEscapesScope left || resumeEscapesScope right)
      (resumeCallArguments left ++ resumeCallArguments right)

alternativeResumeUse :: [ResumeUseSummary] -> ResumeUseSummary
alternativeResumeUse [] = emptyResumeUse
alternativeResumeUse alternatives = ResumeUseSummary
  (Prelude.minimum (Prelude.map minimumResumeUses alternatives))
  (Prelude.maximum (Prelude.map maximumResumeUses alternatives))
  (Prelude.any resumeEscapesScope alternatives)
  (Prelude.concatMap resumeCallArguments alternatives)

summaryHasResume :: ResumeUseSummary -> Bool
summaryHasResume summary = maximumResumeUses summary > 0
  || resumeEscapesScope summary

summarizeResumeUse :: Expr -> ResumeUseSummary
summarizeResumeUse expression = case expression of
  App callee arguments | isResumeCallee callee ->
    let argumentUse = sequentialResumeUse (Prelude.map summarizeResumeUse arguments)
    in argumentUse
      { minimumResumeUses = minimumResumeUses argumentUse + 1
      , maximumResumeUses = maximumResumeUses argumentUse + 1
      , resumeCallArguments = arguments : resumeCallArguments argumentUse
      }
  App (Id sequencing) [value, Function continuation]
    | sequencing == "effectBind" || sequencing == "effectSeq" ->
        sequentialResumeUse
          [summarizeResumeUse value, summarizeResumeUse (body continuation)]
  App (Function lambda) arguments -> sequentialResumeUse
    (Prelude.map summarizeResumeUse arguments ++ [summarizeResumeUse (body lambda)])
  App callee arguments -> sequentialResumeUse
    (summarizeResumeUse callee : Prelude.map summarizeResumeUse arguments)
  Function lambda -> escapingFunctionUse (summarizeResumeUse (body lambda))
  Action lambda -> escapingFunctionUse (summarizeResumeUse (body lambda))
  PatternMatches alternatives -> alternativeResumeUse
    (Prelude.map summarizeResumeUse alternatives)
  CaseOf _ value _ -> summarizeResumeUse value
  ExpandedCase checks value _ -> sequentialResumeUse
    (Prelude.map summarizeResumeUse checks ++ [summarizeResumeUse value])
  IfThenElse condition whenTrue whenFalse -> sequentialResumeUse
    [summarizeResumeUse condition, alternativeResumeUse
      [summarizeResumeUse whenTrue, summarizeResumeUse whenFalse]]
  LetIn bindings value -> sequentialResumeUse
    (Prelude.map (summarizeResumeUse . snd) bindings ++ [summarizeResumeUse value])
  TargetSwitch alternatives -> alternativeResumeUse
    (Prelude.map (summarizeResumeUse . snd) alternatives)
  Typed value _ -> summarizeResumeUse value
  Statements values -> sequentialResumeUse (Prelude.map summarizeResumeUse values)
  ActionBlock statements -> sequentialResumeUse
    (Prelude.map summarizeActionResumeUse statements)
  NTuple fields -> sequentialResumeUse (Prelude.map (summarizeResumeUse . snd) fields)
  ConTuple _ values -> sequentialResumeUse (Prelude.map summarizeResumeUse values)
  Lit (LList values) -> sequentialResumeUse (Prelude.map summarizeResumeUse values)
  Lit (LVec values) -> sequentialResumeUse (Prelude.map summarizeResumeUse values)
  Lit (LNTuple fields) -> sequentialResumeUse
    (Prelude.map (summarizeResumeUse . snd) fields)
  ArrayLit values -> sequentialResumeUse (Prelude.map summarizeResumeUse values)
  RecFieldAccess _ value -> summarizeResumeUse value
  PatternGuard _ value -> summarizeResumeUse value
  UnaryOp _ value -> summarizeResumeUse value
  BinaryOp _ left right -> sequentialResumeUse
    [summarizeResumeUse left, summarizeResumeUse right]
  Binding variable -> summarizeResumeUse (val variable)
  Value _ value -> summarizeResumeUse value
  ReprCast value _ -> summarizeResumeUse value
  SubtypeCoerce value _ _ -> summarizeResumeUse value
  RecordConstruct _ fields -> sequentialResumeUse
    (Prelude.map (summarizeResumeUse . snd) fields)
  RecordUpdate value fields -> sequentialResumeUse
    (summarizeResumeUse value : Prelude.map (summarizeResumeUse . snd) fields)
  RecordPattern _ fields -> sequentialResumeUse
    (Prelude.map (summarizeResumeUse . snd) fields)
  HandleWith value handlers -> sequentialResumeUse
    (summarizeResumeUse value :
      Prelude.map (summarizeResumeUse . snd) handlers)
  OverrideApp callee overrides arguments -> sequentialResumeUse
    (summarizeResumeUse callee
      : Prelude.map (summarizeResumeUse . snd) overrides
      ++ Prelude.map summarizeResumeUse arguments)
  Unpack package _ _ value -> sequentialResumeUse
    [summarizeResumeUse package, summarizeResumeUse value]
  ExistentialPack witnesses payload _ -> sequentialResumeUse
    (Prelude.map summarizeResumeUse witnesses ++ [summarizeResumeUse payload])
  HandlerReturn _ value -> summarizeResumeUse value
  HandlerFinally value -> summarizeResumeUse value
  _ -> emptyResumeUse
  where
    isResumeCallee (Id "resume") = True
    isResumeCallee (Typed value _) = isResumeCallee value
    isResumeCallee (LevelConstrained _ value) = isResumeCallee value
    isResumeCallee _ = False
    escapingFunctionUse nested
      | summaryHasResume nested = nested
          { minimumResumeUses = 0
          , maximumResumeUses = 0
          , resumeEscapesScope = True
          }
      | otherwise = emptyResumeUse

summarizeActionResumeUse :: ActionStmt -> ResumeUseSummary
summarizeActionResumeUse (ActionBind _ value) = summarizeResumeUse value
summarizeActionResumeUse (ActionLet _ value) = summarizeResumeUse value
summarizeActionResumeUse (ActionExpr value) = summarizeResumeUse value

validateResumeUse :: ResumptionMode -> Name -> ResumeUseSummary -> TC ()
validateResumeUse mode operation summary
  | resumeEscapesScope summary = tcWarnOrFail (EffectError "TLC-EFFECT-0004"
      ("resume escapes the lexical scope of handler operation " ++ operation))
  | mode == ResumptionAbort && maximumResumeUses summary /= 0 =
      tcWarnOrFail (EffectError "TLC-EFFECT-0004"
        ("abortive operation " ++ operation ++ " cannot resume"))
  | mode == ResumptionLinear
      && (minimumResumeUses summary /= 1 || maximumResumeUses summary /= 1) =
      tcWarnOrFail (EffectError "TLC-EFFECT-0004"
        ("linear operation " ++ operation
          ++ " must resume exactly once on every control-flow path; observed "
          ++ show (minimumResumeUses summary) ++ ".."
          ++ show (maximumResumeUses summary)))
  | mode == ResumptionAffine && maximumResumeUses summary > 1 =
      tcWarnOrFail (EffectError "TLC-EFFECT-0004"
        ("affine operation " ++ operation ++ " may resume at most once; observed "
          ++ show (maximumResumeUses summary)))
  | otherwise = tcPure ()

ensurePureIntrinsicValue :: String -> Expr -> TC Expr
ensurePureIntrinsicValue owner declaredType =
  normalizeTypeExpr declaredType `tcBind` \normalizedType ->
    if isEffectComputationType normalizedType
      then tcWarnOrFail (EffectError "TLC-EFFECT-0002"
        (owner ++ " is an intrinsic value and therefore must be pure; "
          ++ "use an intrinsic function or action for Eff-typed retrieval"))
        `tcBind` \_ -> tcPure normalizedType
      else tcPure normalizedType
  where
    isEffectComputationType (EffType _ _) = True
    isEffectComputationType (Typed _ valueType) = isEffectComputationType valueType
    isEffectComputationType (LevelConstrained _ valueType) =
      isEffectComputationType valueType
    isEffectComputationType _ = False

-- | Check a top-level declaration
checkTopLevel :: Expr -> TC ()
checkTopLevel (Function lam) =
  let setSrcInfo env = case lamSrcInfo lam of
        SourceInteractive -> env
        si -> env { tcSourceInfo = Just si }
  in tcLocal setSrcInfo (inferLambda lam `tcBind` \_ ->
      dischargeRequiredConstraints (lamRequires lam) `tcBind` \_ -> resolveConstraints)

checkTopLevel (Value value Intrinsic) =
  ensurePureIntrinsicValue ("value '" ++ Surface.name value ++ "'") (typ value)
    `tcBind` \_ -> resolveConstraints

checkTopLevel (Value value UNDEFINED) =
  if typ value == UNDEFINED
    then tcWarnOrFail (OtherError
      ("Top-level value '" ++ Surface.name value
        ++ "' needs a type or an initializer"))
    else normalizeTypeExpr (typ value) `tcBind` \_ -> resolveConstraints

checkTopLevel (Value value valueBody) =
  let owner = "value " ++ Surface.name value
  in tcWithContext owner $
      (if typ value == UNDEFINED
        then infer valueBody `tcBind` \_ -> tcPure ()
        else normalizeTypeExpr (typ value) `tcBind` \expected ->
          check valueBody expected `tcBind` \_ -> tcPure ())
      `tcBind` \_ -> resolveConstraints

checkTopLevel (Instance structName _mTag targs impls _reqs) =
  tcAsk `tcBind` \env ->
    case envCompiler env of
      Nothing -> inferImpls impls
      Just cenv ->
        tcWithContext ("instance " ++ structName ++ "(" ++ intercalate "," (Prelude.map showExprBrief targs) ++ ")") $
          case lookupType structName cenv of
            Just (Structure structLam si) ->
              let sigFuncs = Maybe.mapMaybe structureMemberSignature
                    (case body structLam of DeclBlock exs -> exs; _ -> [])
                  typeVars = Prelude.map Surface.name (Prelude.filter isImplicitVar (params structLam))
                  -- Check superclass instances exist
                  checkParents = tcMapM_ (\parentExpr ->
                    let parentName = case parentExpr of
                          App (Id n) _ -> n
                          Id n -> n
                          _ -> ""
                        -- Substitute type args into parent's type args
                        parentTargs = case parentExpr of
                          App _ pargs -> Prelude.map (\pa -> substParentArg typeVars targs pa) pargs
                          _ -> targs
                        parentTargKeys = Prelude.map semanticTypeKey parentTargs
                        parentTargNames = Prelude.map showExprBrief parentTargs
                        -- Check if any method of the parent algebra has an instance for these types
                        hasParentInstance = case lookupType parentName cenv of
                          Just (Structure parentLam _) ->
                            let parentMethods = [lamName l | Function l <- case body parentLam of DeclBlock exs -> exs; _ -> []]
                            in Prelude.any (\mName ->
                                 Prelude.any (\typeKey -> hasInstanceKey mName typeKey cenv) parentTargKeys
                               ) parentMethods
                          _ -> True  -- can't check, assume ok
                    in if Prelude.null parentName || hasParentInstance
                       then tcPure ()
                       else tcWarn (OtherError $ "Missing superclass instance: " ++ parentName ++ "(" ++ intercalate "," parentTargNames ++ ") required by " ++ structName)
                    ) (structExtends si)
              in checkParents `tcBind` \_ ->
                 tcMapM_ (checkInstanceImpl cenv typeVars targs sigFuncs) impls
                 `tcBind` \_ -> resolveConstraints
            _ -> inferImpls impls  -- fallback for non-structure targets
  where
    inferImpls is = tcMapM_ (\impl -> infer impl `tcBind` \_ -> tcPure ()) is

    isImplicitVar (Var _ (Implicit _) _) = True
    isImplicitVar (Var _ tp _) = isUniverseLike tp

    isUniverseLike (U _) = True
    isUniverseLike (Id "Type") = True
    isUniverseLike (Id "Type1") = True
    isUniverseLike (Id "Type2") = True
    isUniverseLike _ = False

    -- Substitute parent type args using the algebra's type variable mapping
    substParentArg :: [Name] -> [Expr] -> Expr -> Expr
    substParentArg tvars targs' (Id n) =
      case Prelude.lookup n (Prelude.zip tvars targs') of
        Just t  -> t
        Nothing -> Id n
    substParentArg tvars targs' (App e as) = App (substParentArg tvars targs' e) (Prelude.map (substParentArg tvars targs') as)
    substParentArg _ _ e = e

    -- Check the exact structural provider key. Generic heads remain structural:
    -- Array(a) must not collapse to Array or accidentally match Array(Int).
    hasInstanceKey :: Name -> Name -> Environment -> Bool
    hasInstanceKey funcName typeKey cenv =
      let keyPrefix = mkInstanceKey funcName [typeKey] Nothing
          matches key = key == keyPrefix
            || (keyPrefix ++ "\0@") `isPrefixOf` key
      in Prelude.any matches (Map.keys (instanceLambdas cenv))

    checkInstanceImpl cenv typeVars targs' sigFuncs impl = case impl of
      Function implLam ->
        case [sf | sf <- sigFuncs, lamName sf == lamName implLam] of
          (sigLam:_) -> checkImplAgainstSig typeVars targs' implLam sigLam
          [] -> infer impl `tcBind` \_ -> tcPure ()  -- no matching sig, just infer
      Value value Intrinsic ->
        case [sf | sf <- sigFuncs, lamName sf == Surface.name value] of
          (sigLam:_) -> checkIntrinsicValueAgainstSig typeVars targs' value sigLam
          [] -> tcWarnOrFail (OtherError $
            "Intrinsic instance value '" ++ Surface.name value
              ++ "' has no matching member in the structure declaration")
      _ -> infer impl `tcBind` \_ -> tcPure ()  -- Intrinsic, Derive, etc.

    checkIntrinsicValueAgainstSig typeVars' targs' value sigLam =
      let paramMapping = Prelude.zip typeVars' targs'
          substSigTy ty = Prelude.foldl
            (\t (n, arg) -> substTyVar n arg t) ty paramMapping
          expectedType = substSigTy (lamType sigLam)
          owner = "instance value '" ++ Surface.name value ++ "'"
      in ensurePureIntrinsicValue owner expectedType `tcBind` \normalizedExpected ->
        if typ value == UNDEFINED
          then tcPure ()
          else normalizeTypeExpr (typ value) `tcBind` \normalizedDeclared ->
            tcTry (definitionallyEqual normalizedDeclared normalizedExpected)
              `tcBind` \matches -> case matches of
                Just _ -> tcPure ()
                Nothing -> tcWarnOrFail (OtherError $
                  owner ++ " type mismatch: expected "
                    ++ showTy normalizedExpected ++ " but got "
                    ++ showTy normalizedDeclared)

    checkImplAgainstSig typeVars' targs' implLam sigLam =
      -- Instantiate sig with concrete type args
      let paramMapping = Prelude.zip typeVars' targs'
          substSigTy ty = Prelude.foldl (\t (n, arg) -> substTyVar n arg t) ty paramMapping
          -- Only check return types when they are concrete (no remaining type vars)
          sigRetTy = substSigTy (lamType sigLam)
          hasTypeVars = hasUnsubstitutedVars typeVars' sigRetTy
      in if hasTypeVars
         -- When the algebra has type variables that aren't in targs (e.g. Functor has 'a','b'),
         -- just infer the implementation without checking against the signature
         then inferLambda implLam `tcBind` \_ -> tcPure ()
         else inferLambda implLam `tcBind` \implTy ->
           normalizeTypeExpr sigRetTy `tcBind` \expectedRetTy ->
             let implRetTy = stripPiReturn implTy
             in tcTry (unify implRetTy expectedRetTy) `tcBind` \result ->
               case result of
                 Just _  -> tcPure ()
                 Nothing -> tcWarnOrFail (OtherError $
                   "Instance method '" ++ lamName implLam ++ "' return type mismatch: expected "
                   ++ showTy expectedRetTy ++ " but got " ++ showTy implRetTy)

    stripPiReturn (Pi _ _ b) = stripPiReturn b
    stripPiReturn t = t

    -- Check if a type expression still contains unsubstituted type variables
    hasUnsubstitutedVars :: [Name] -> Expr -> Bool
    hasUnsubstitutedVars allTypeVars expr =
      let freeIds = collectFreeIds expr
      in Prelude.any (`Prelude.elem` freeIds) allTypeVars
       || Prelude.any isLowercaseFreeVar freeIds

    collectFreeIds :: Expr -> [Name]
    collectFreeIds (Id n) = [n]
    collectFreeIds (App e args) = collectFreeIds e ++ Prelude.concatMap collectFreeIds args
    collectFreeIds (Pi _ a b) = collectFreeIds a ++ collectFreeIds b
    collectFreeIds _ = []

    isLowercaseFreeVar :: Name -> Bool
    isLowercaseFreeVar [] = False
    isLowercaseFreeVar (c:_) = c >= 'a' && c <= 'z'

checkTopLevel (EffectDecl effectName parameters requirements operations) =
  checkEffectDeclaration effectName parameters requirements operations
checkTopLevel (HandlerDecl handlerName effectType isDefault parameters members) =
  checkHandlerDeclaration handlerName effectType isDefault parameters members

checkTopLevel (SumType lam) =
  tcWithContext ("type " ++ lamName lam) $
    case body lam of
      Constructors constrs ->
        tcMapM_ (\cLam ->
          tcMapM_ (\(Var _ tp _) ->
            tcTry (normalizeTypeExpr tp) `tcBind` \_ -> tcPure ()
          ) (params cLam)
        ) constrs
      existential@(Exists _ _) -> infer existential `tcBind` \_ -> tcPure ()
      _ -> tcPure ()

checkTopLevel (Structure lam si) =
  tcWithContext ("structure " ++ lamName lam) $
    case body lam of
      DeclBlock exs ->
        let structureBindings =
              [ (name v, case typ v of Implicit ty -> ty; ty -> ty)
              | v <- params lam
              ]
            lexicalStructures = nub (lamName lam
              : Prelude.map structRefName (structExtends si ++ structRequires si))
            extendStructure env = env
              { varTypes = Prelude.foldl
                  (\types' (n, ty) -> Map.insert n ty types')
                  (varTypes env) structureBindings
              , tyVarScope = Prelude.map fst structureBindings ++ tyVarScope env
              }
            dischargeLexical = tcModify (\st -> st
              { constraints = Prelude.filter (not . isLexicalConstraint lexicalStructures)
                  (constraints st)
              })
        in tcLocal extendStructure $
          tcMapM_ (\e -> case e of
            Function methodLam ->
              tcTry (inferLamType methodLam) `tcBind` \_ -> tcPure ()
            Value value _ ->
              tcTry (normalizeTypeExpr (typ value)) `tcBind` \_ -> tcPure ()
            Law lawLam proposition ->
              tcMapM (\(Var n ty _) ->
                  normalizeTypeExpr ty `tcBind` \normalized -> tcPure (n, normalized))
                (params lawLam) `tcBind` \lawBindings ->
                  tcLocal (\env -> env { varTypes = Prelude.foldl
                    (\types' (n, ty) -> Map.insert n ty types')
                    (varTypes env) lawBindings })
                    (checkProposition proposition) `tcBind` \_ -> dischargeLexical
            _ -> tcPure ()
          ) exs `tcBind` \_ -> resolveConstraints
      _ -> tcPure ()
  where
    structRefName (Id n) = n
    structRefName (App (Id n) _) = n
    structRefName (NamedRef (Id n) _) = n
    structRefName (NamedRef (App (Id n) _) _) = n
    structRefName _ = ""
    isLexicalConstraint names (CStructure structureName _ _ _) =
      structureName `Prelude.elem` names
    isLexicalConstraint _ _ = False
checkTopLevel (Primitive _) = tcPure ()
checkTopLevel (Repr userType storageType _ members maybeInvariant) =
  tcWithContext ("repr " ++ showTy userType ++ " as " ++ showTy storageType) $
    normalizeTypeExpr userType `tcBind` \_ ->
      normalizeTypeExpr storageType `tcBind` \_ ->
        tcMapM_ checkMember members `tcBind` \_ ->
          maybe (tcPure ()) checkInvariant maybeInvariant `tcBind` \_ ->
            resolveConstraints
  where
    checkMember (Function conversion) =
      tcWithContext (lamName conversion) $
        inferLambda conversion `tcBind` \_ -> tcPure ()
    checkMember other = tcWarnOrFail (OtherError
      ("invalid repr member: " ++ showExprBrief other))
    checkInvariant (Function invariantLam) =
      tcWithContext "invariant" $
        inferLambda invariantLam `tcBind` \invariantTy ->
          let resultTy = reprResultType invariantTy
          in unify resultTy (Id "Bool") `tcBind` \_ -> tcPure ()
    checkInvariant other = tcWarnOrFail (OtherError
      ("invalid repr invariant: " ++ showExprBrief other))
    reprResultType (Pi _ _ resultTy) = reprResultType resultTy
    reprResultType resultTy = resultTy
checkTopLevel Intrinsic = tcPure ()
checkTopLevel Derive = tcPure ()

-- Type check a class declaration
checkTopLevel (ClassDecl lam cinfo) =
  tcAsk `tcBind` \env ->
    case envCompiler env of
      Nothing -> tcPure ()
      Just cenv ->
        let className = lamName lam
        in tcWithContext ("class " ++ className) (
        tcMapM_ (\(Var _ tp _) ->
          tcTry (normalizeTypeExpr tp) `tcBind` \_ -> tcPure ()
          ) (params lam) `tcBind` \_ ->
        let methods = case body lam of
              DeclBlock exs -> [instantiateClassSelf className l | Function l <- exs]
              _ -> []
            selfTy = Id className
        in tcMapM_ (\methodLam ->
             let methodEnv envT = envT { varTypes =
                   case classParent cinfo of
                     Just (parentName, _) -> Map.insert "super" (Id parentName)
                         (Map.insert "self" selfTy (varTypes envT))
                     Nothing -> Map.insert "self" selfTy (varTypes envT) }
             in tcLocal methodEnv (
                  tcWithContext ("method '" ++ lamName methodLam ++ "'") (
                    inferLambda methodLam `tcBind` \_ -> tcPure ()
                  ))
             ) methods `tcBind` \_ ->
        (case classParent cinfo of
          Nothing -> tcPure ()
          Just (parentName, _) ->
            case lookupType parentName cenv of
              Just (ClassDecl parentLam _) ->
                let parentMethods = case body parentLam of
                      DeclBlock exs -> [l | Function l <- exs]
                      _ -> []
                    overrideNames = [n | (n, MOverride) <- classMethodMods cinfo]
                in tcMapM_ (\overrideName ->
                     case (findLam overrideName methods, findLam overrideName parentMethods) of
                       (Just child, Just parent) ->
                         inferLamType child `tcBind` \childTy ->
                            inferLamType (instantiateClassSelf parentName parent) `tcBind` \parentTy ->
                             let childOverrideTy = widenOverrideReceiver className parentName childTy
                             in tcTry (unify childOverrideTy parentTy) `tcBind` \result ->
                               case result of
                                 Just _ -> tcPure ()
                                 Nothing -> tcWarnOrFail (OtherError $
                                   "override '" ++ overrideName ++ "' in " ++ className
                                   ++ " has incompatible type with " ++ parentName)
                       _ -> tcPure ()
                   ) overrideNames
              _ -> tcPure ()
        ) `tcBind` \_ ->
        let implNames = [n | implementation <- classImplements cinfo
                           , n <- implementationName implementation]
            methodNames = [lamName l | l <- methods]
        in tcMapM_ (\algName ->
             case lookupType algName cenv of
               Just (Structure structLam structInf) ->
                 let reqFuncs = case body structLam of
                       DeclBlock exs -> [lamName l | Function l <- exs]
                       _ -> []
                     missing = Prelude.filter (`Prelude.notElem` methodNames) reqFuncs
                 in if Prelude.null missing || not (Prelude.null (structDerive structInf))
                    then tcPure ()
                    else tcWarnOrFail (OtherError $
                      "class " ++ className ++ " implements " ++ algName
                      ++ " but missing: " ++ intercalate ", " missing)
               _ -> tcPure ()
           ) implNames `tcBind` \_ ->
        resolveConstraints
        )
  where
    implementationName (Id name') = [name']
    implementationName (App (Id name') _) = [name']
    implementationName _ = []

-- Fixity declarations are non-semantic, no type checking needed
checkTopLevel (FixityDecl _ _ _) = tcPure ()

-- Module system nodes: no type checking needed
checkTopLevel (ModuleDecl _) = tcPure ()
checkTopLevel (Import _ _ _) = tcPure ()
checkTopLevel (Open _) = tcPure ()
checkTopLevel (Export _ _) = tcPure ()
checkTopLevel (PrivateDecl e) = checkTopLevel e

checkTopLevel expr = infer expr `tcBind` \_ -> resolveConstraints

-- | An overriding method's first explicit parameter is its receiver. Narrowing
-- that one parameter from Parent to Child is safe because dynamic dispatch only
-- selects the child implementation for an object carrying the child's tag.
-- Other parameters remain invariant and are still checked by unification.
widenOverrideReceiver :: Name -> Name -> Expr -> Expr
widenOverrideReceiver childName parentName (Pi binder receiver rest) =
    Pi binder (widen receiver) rest
  where
    widen (Id n) | n == childName = Id parentName
    widen (Typed e ty) = Typed (widen e) ty
    widen other = other
widenOverrideReceiver _ _ ty = ty

-- ============================================================================
-- Type Annotation Pass (Pass 3.1)
-- ============================================================================
-- After type checking (Pass 3), this pass fills in UNDEFINED types in Lambdas
-- by running inference and zonking the results. This gives downstream passes
-- (monomorphization, CLM conversion) access to concrete types without
-- re-inventing type inference.

-- | Post-type-check annotation pass: walks all topLambdas and instanceLambdas,
-- runs TC inference on each, and writes resolved types back into the Lambda.
-- Only re-infers lambdas that have UNDEFINED types (most have explicit annotations).
typeAnnotatePass :: IntState ()
typeAnnotatePass = do
    st <- get
    let env = currentEnvironment st
        tcEnv = buildTCEnvFromEnvironment env
        -- Annotate topLambdas (skip implicit-param dispatch templates —
        -- they are polymorphic and should stay that way)
        topLams' = Map.map (annotateLambdaTypes tcEnv) (topLambdas env)
        -- Annotate instanceLambdas
        instLams' = Map.map (annotateLambdaTypes tcEnv) (instanceLambdas env)
        -- Annotation refines the raw Surface view. It must never invalidate a
        -- previously checked Stage-R declaration: only a successful type-check
        -- of that declaration has the witness map needed to replace Stage-R.
        -- This matters for incremental clients, where re-annotating the
        -- accumulated environment used to rebuild older declarations with an
        -- empty evidence map before checking the new submission.
        env' = env
            { topLambdas = topLams'
            , instanceLambdas = instLams'
            }
    modify (\s -> s { currentEnvironment = env' })
    verboseLog "  Pass 3.1: type annotation complete"

-- | Annotate a single Lambda with inferred types where they are UNDEFINED.
-- Uses TCRelaxed so inference failures don't crash — we just keep the original.
annotateLambdaTypes :: TCEnv -> Lambda -> Lambda
annotateLambdaTypes tcEnv lam
    -- Skip intrinsic/derive bodies — nothing to infer
    | body lam == Intrinsic = lam
    | body lam == Derive = lam
    -- Skip if already fully annotated
    | not (needsAnnotation lam) = lam
    | otherwise =
        let tcSt = initTCState TCRelaxed
        in case runTC (inferAndZonkLambda lam) tcEnv tcSt of
            Left _ -> lam  -- inference failed, keep original
            Right (annotated, _) -> annotated

-- | Check if a Lambda has any UNDEFINED types that need filling in.
needsAnnotation :: Lambda -> Bool
needsAnnotation lam =
    lamType lam == UNDEFINED
    || Prelude.any (\v -> typ v == UNDEFINED && not (isImplicitVar v)) (params lam)

-- | Infer a Lambda's types and produce an annotated copy with resolved types.
inferAndZonkLambda :: Lambda -> TC Lambda
inferAndZonkLambda lam =
    inferLambda lam `tcBind` \funcTy ->
        zonk funcTy `tcBind` \zonkedTy ->
            let (paramTys, retTy) = decomposePi zonkedTy
                valueParams = Prelude.filter (not . isImplicitVar) (params lam)
                implParams = Prelude.filter isImplicitVar (params lam)
                annotatedParams = zipWithFallback annotateVar valueParams paramTys
                newLamType = if lamType lam == UNDEFINED then retTy else lamType lam
            in tcPure (lam { params = implParams ++ annotatedParams, lamType = newLamType })

-- | Decompose a Pi chain into parameter types and a return type.
-- Skips type-level Pi binders (those with universe domains).
decomposePi :: Expr -> ([Expr], Expr)
decomposePi (Pi Nothing a b) = let (ps, ret) = decomposePi b in (a:ps, ret)
decomposePi (Pi (Just _) dom b)
    | isUniverseLike dom = decomposePi b  -- skip type params (forall a:Type. ...)
    | otherwise = let (ps, ret) = decomposePi b in (dom:ps, ret)
decomposePi t = ([], t)

-- | Fill in a Var's type if it is UNDEFINED.
annotateVar :: Var -> Expr -> Var
annotateVar v inferredTy
    | typ v == UNDEFINED = v { typ = inferredTy }
    | otherwise = v  -- keep explicit annotation

-- | Like zipWith but keeps leftover vars unchanged when types are exhausted.
zipWithFallback :: (Var -> Expr -> Var) -> [Var] -> [Expr] -> [Var]
zipWithFallback f (v:vs) (t:ts) = f v t : zipWithFallback f vs ts
zipWithFallback _ vs [] = vs  -- more vars than types: keep originals
zipWithFallback _ [] _ = []   -- more types than vars: ignore extras

-- ============================================================================
-- Pretty Printing
-- ============================================================================

-- | Convert a TCError to a LogPayload for reporting.
-- Phase 5: extracts source info from WithSource wrapper when available.
mkTCLogPayload :: SourceInfo -> TCError -> LogPayload
mkTCLogPayload si err =
  let (si', err') = extractSourceInfo si err
  in case err' of
      AmbiguousEvidence{} -> mkDiagnostic "TLC-EVID-0002" stageTypeCheck
        SeverityError StaticDiagnostic si' "ambiguous implicit evidence"
        (showTCError err')
      _ | Just (code, body) <- effectDiagnostic err' ->
          mkDiagnostic code (StageId "effects") SeverityError StaticDiagnostic si'
            "effect checking failed" body
      _ -> mkLogPayload si' (showTCError err')
  where
    extractSourceInfo _defSi (WithSource si' inner) = (si', inner)
    extractSourceInfo defSi other = (defSi, other)
    effectDiagnostic (EffectError code body) = Just (code, body)
    effectDiagnostic (WithContext _ inner) = effectDiagnostic inner
    effectDiagnostic (WithSource _ inner) = effectDiagnostic inner
    effectDiagnostic _ = Nothing

-- | Pretty-print a type checker error.
-- Phase 4: uses zonkRemaining to show resolved types instead of raw metas.
showTCError :: TCError -> String
showTCError (Mismatch t1 t2) =
    let expectedText = showTyZonked t1
        actualText = showTyZonked t2
        hiddenDifference
          | expectedText == actualText && t1 /= t2 =
              "\n    Compiler detail: the displayed types have different internal forms: "
                ++ take 240 (show t1) ++ " versus " ++ take 240 (show t2)
          | otherwise = ""
        hint = mismatchHint t1 t2
    in case hint of
      "" -> "[TC] Type mismatch: expected " ++ expectedText ++ " but got " ++ actualText
              ++ hiddenDifference
      _  -> "[TC] Type mismatch: expected " ++ expectedText ++ " but got " ++ actualText
             ++ hiddenDifference
             ++ "\n    " ++ hint
showTCError (OccursCheck v t) = "[TC] Infinite type: ?" ++ show v ++ " occurs in " ++ showTyZonked t
    ++ "\n    Hint: This usually means a recursive type needs an explicit annotation"
showTCError (UnboundVar n) = "[TC] Unbound variable: " ++ n
    ++ "\n    Hint: Check spelling or add a type annotation. Is '" ++ n ++ "' defined and in scope?"
showTCError (MissingField n) = "[TC] Missing record field: " ++ n
showTCError (ArityMismatch e a) = "[TC] Arity mismatch: expected " ++ show e ++ " arguments, got " ++ show a
showTCError (ConstraintUnsolved c) = "[TC] Unsolved constraint: " ++ showConstraint c ++ " — no matching instance found"
    ++ "\n    Hint: Add an instance declaration or a 'requires " ++ showConstraint c ++ "' clause"
showTCError (AmbiguousEvidence structureName mTag typeArgs candidates) =
    "[TC] Ambiguous evidence for " ++ structureName ++ "("
      ++ intercalate ", " (Prelude.map showTyZonked typeArgs) ++ ")"
      ++ maybe "" (" as " ++) mTag
      ++ "\n    Matching declarations: " ++ intercalate "; " candidates
      ++ "\n    Hint: Make one instance head strictly more specific, remove an overlap, or request a named instance explicitly"
showTCError (OtherError s) = "[TC] " ++ s
showTCError (EffectError _ s) = "[effect] " ++ s
showTCError (WithContext ctx inner) = showTCError inner ++ "\n    in " ++ ctx
showTCError (WithSource si inner) = showSourceLoc si ++ showTCError inner
showTCError (SubtypeMismatch t1 t2) = "[TC] Subtype mismatch: " ++ showTyZonked t1 ++ " is not a subtype of " ++ showTyZonked t2

-- | Generate a hint for type mismatches when patterns are recognizable.
-- Detects common cases and suggests fixes in plain language.
mismatchHint :: Expr -> Expr -> String
mismatchHint t1 t2
    -- Both sides are unresolved metas: the TC has no type info at all
    | isAllMetas t1 && isAllMetas t2 =
        "Hint: Both types are unknown — add type annotations to the function parameters and return type."
    -- One side is an unresolved meta, other is concrete
    | isAllMetas t1 =
        "Hint: Expected type is unknown — add a type annotation to the parameter or return type."
    | isAllMetas t2 =
        "Hint: Actual type could not be inferred — add a type annotation to the expression or parameter."
    -- Meta mixed with concrete (e.g. "expected _a -> Maybe(_b)" vs "Int")
    | hasMetas t1 || hasMetas t2 =
        "Hint: Type could not be fully inferred — add explicit type annotations to function parameters."
    | otherwise = ""
  where
    isAllMetas (Meta _) = True
    isAllMetas _ = False
    hasMetas (Meta _) = True
    hasMetas e = Prelude.any hasMetas (typeChildren e)

-- | Show a type with remaining metas replaced by readable names (Phase 4).
-- Uses "?" prefix to clearly indicate unresolved/unknown types.
-- A single meta becomes "?", multiple get "?1", "?2", etc.
showTyZonked :: Expr -> String
showTyZonked expr =
    let metas = nub (collectMetas expr)
        -- If there's only one unique meta, show as "?" (clean).
        -- Multiple distinct metas get "?1", "?2", etc. to show they differ.
        metaNames = case metas of
            [m] -> [(m, "?")]
            _   -> Prelude.zip metas (Prelude.map (\i -> "?" ++ show i) [(1::Int)..])
        nameMap = Map.fromList metaNames
        zonkReadable (Meta n) = case Map.lookup n nameMap of
            Just nm -> Id nm
            Nothing -> Id "?"
        zonkReadable e = mapTypeChildren zonkReadable e
    in showTy (zonkReadable expr)
  where
    collectMetas (Meta n) = [n]
    collectMetas e = Prelude.concatMap collectMetas (typeChildren e)

-- | Format source location for error messages (Phase 5).
showSourceLoc :: SourceInfo -> String
showSourceLoc (SourceInfo l c f _) = f ++ ":" ++ show l ++ ":" ++ show c ++ ": "
showSourceLoc SourceInteractive = ""

showConstraint :: Constraint -> String
showConstraint (CStructure n mTag tys _mMethod) = n ++ "(" ++ intercalate ", " (Prelude.map showTy tys) ++ ")" ++ maybe "" (" as " ++) mTag
showConstraint (CRowLack n _) = "row lacks " ++ n

-- | Pretty-print a type (Expr used as type)
showTy :: Expr -> String
showTy (Meta v) = "?" ++ show v
showTy (Id n) = n
showTy (App (Id "PropEq") [t, a, b]) = "PropEq(" ++ showTy t ++ ", " ++ showTy a ++ ", " ++ showTy b ++ ")"
showTy (App f args) = showTy f ++ "(" ++ intercalate ", " (Prelude.map showTy args) ++ ")"
showTy (Pi (Just n) (U (LConst 0)) t) = "forall " ++ n ++ ". " ++ showTy t
showTy (Pi Nothing a b) = showTyArg a ++ " -> " ++ showTy b
showTy (Pi (Just n) a b) = "(" ++ n ++ ":" ++ showTy a ++ ") -> " ++ showTy b
showTy (Sigma Nothing a b) = "(" ++ showTy a ++ ", " ++ showTy b ++ ")"
showTy (Sigma (Just n) a b) = "(" ++ n ++ ":" ++ showTy a ++ " * " ++ showTy b ++ ")"
showTy (Exists binders payload) = "exists "
  ++ concatMap (\v -> "(" ++ name v ++ ":" ++ showTy (typ v) ++ ")") binders
  ++ ". " ++ showTy payload
showTy (RecFieldAccess (fieldName, index) base) =
  showTy base ++ "." ++ if fieldName == "" then show index else fieldName
showTy (Telescope []) = "{}"
showTy (Telescope [(Nothing, fieldTy)]) = "{" ++ showTy fieldTy ++ "}"
showTy (Telescope [(Just n, fieldTy)]) = "{" ++ n ++ ":" ++ showTy fieldTy ++ "}"
showTy (Telescope fields) = intercalate " * " (Prelude.map showTelescopeField fields)
  where
    showTelescopeField (Nothing, fieldTy) = showTelescopeAtom fieldTy
    showTelescopeField (Just n, fieldTy) = "(" ++ n ++ ":" ++ showTy fieldTy ++ ")"
    showTelescopeAtom fieldTy@(Telescope _) = "(" ++ showTy fieldTy ++ ")"
    showTelescopeAtom fieldTy = showTy fieldTy
showTy (EffType r t) = "Eff {" ++ showRow r ++ "} " ++ showTy t
showTy (U (LConst 0)) = "Type"
showTy (U (LConst n)) = "Type" ++ show n
showTy (U l) = "U(" ++ showLevel l ++ ")"
showTy (Lit l) = show l
showTy (SubtypeCoerce e fromTy toTy) =
  "Coerce(" ++ showTy fromTy ++ " -> " ++ showTy toTy ++ ", " ++ showExprBrief e ++ ")"
showTy (LevelConstrained cs ty) = showTy ty ++ " where " ++ show cs
showTy e@(RowExtend _ _ _) = "{" ++ showRow e ++ "}"
showTy RowEmpty = "{}"
showTy _ = "?"

-- | Pretty-print a row
showRow :: Expr -> String
showRow RowEmpty = ""
showRow (RowExtend l t RowEmpty) = l ++ ":" ++ showTy t
showRow (RowExtend l t r) = l ++ ":" ++ showTy t ++ ", " ++ showRow r
showRow (Meta v) = ".." ++ "?" ++ show v
showRow (Id n) = ".." ++ n
showRow _ = "?"

showTyArg :: Expr -> String
showTyArg t@(Pi Nothing _ _) = "(" ++ showTy t ++ ")"
showTyArg t = showTy t

-- | Depth-limited show for expressions (for error messages).
-- Avoids generating the full string for deeply nested expressions.
showExprBrief :: Expr -> String
showExprBrief = go 3
  where
    go 0 _ = "..."
    go d (Id n) = n
    go d (Meta n) = "?" ++ show n
    go d (U (LConst 0)) = "Type"
    go d (U (LConst n)) = "Type" ++ show n
    go d (U l) = "Type(" ++ showLevel l ++ ")"
    go d (App f args) = go (d-1) f ++ "(" ++ intercalate ", " (Prelude.map (go (d-1)) args) ++ ")"
    go d (Pi Nothing a b) = go (d-1) a ++ " -> " ++ go (d-1) b
    go d (Pi (Just n) a b) = "(" ++ n ++ ":" ++ go (d-1) a ++ ") -> " ++ go (d-1) b
    go d (Sigma Nothing a b) = go (d-1) a ++ " * " ++ go (d-1) b
    go d (Sigma (Just n) a b) = "(" ++ n ++ ":" ++ go (d-1) a ++ ") * " ++ go (d-1) b
    go d (Exists binders payload) = "exists "
      ++ concatMap (\v -> "(" ++ name v ++ ":" ++ go (d-1) (typ v) ++ ")") binders
      ++ ". " ++ go (d-1) payload
    go d (RecFieldAccess (fieldName, index) base) =
      go (d-1) base ++ "." ++ if fieldName == "" then show index else fieldName
    go d (Unpack package witness payload bodyExpr) =
      "unpack " ++ go (d-1) package ++ " as (" ++ witness ++ ", " ++ payload
      ++ ") in " ++ go (d-1) bodyExpr
    go d (ExistentialPack _ payload resultTy) =
      "pack " ++ go (d-1) payload ++ " : " ++ go (d-1) resultTy
    go _ (Telescope []) = "{}"
    go d (Telescope [(Nothing, fieldTy)]) = "{" ++ go (d-1) fieldTy ++ "}"
    go d (Telescope [(Just n, fieldTy)]) = "{" ++ n ++ ":" ++ go (d-1) fieldTy ++ "}"
    go d (Telescope fields) = intercalate " * " (Prelude.map (goTelescopeField (d-1)) fields)
    go d (RowExtend n t r) = "{" ++ n ++ ":" ++ go (d-1) t ++ " | " ++ go (d-1) r ++ "}"
    go _ RowEmpty = "{}"
    go d (NTuple fields) = "{" ++ intercalate ", " (Prelude.map (goField (d-1)) fields) ++ "}"
    go d (Lit l) = show l
    go d (Function lam) = "function " ++ lamName lam ++ "(...)"
    go _ UNDEFINED = "_"
    go _ Intrinsic = "intrinsic"
    go _ Derive = "derive"
    go d (RecordType fs _) = "{" ++ intercalate ", " [n ++ ":" ++ go (d-1) t | (n,t) <- fs] ++ "}"
    go d (EffType r t) = "Eff " ++ go (d-1) r ++ " " ++ go (d-1) t
    go d (Implicit e) = "Implicit(" ++ go (d-1) e ++ ")"
    go d (ConTuple (ConsTag n _) args) = n ++ "(" ++ intercalate ", " (Prelude.map (go (d-1)) args) ++ ")"
    go d (ArrayLit es) = "[" ++ intercalate ", " (Prelude.map (go (d-1)) es) ++ "]"
    go _ e = let s = show e in if Prelude.length s > 60 then Prelude.take 57 s ++ "..." else s
    goField d (Nothing, e) = go d e
    goField d (Just n, e) = n ++ " = " ++ go d e
    goTelescopeField d (Nothing, fieldTy) = go d fieldTy
    goTelescopeField d (Just n, fieldTy) = "(" ++ n ++ ":" ++ go d fieldTy ++ ")"

-- | Find a lambda by name in a list
findLam :: Name -> [Lambda] -> Maybe Lambda
findLam n lams = case [l | l <- lams, lamName l == n] of { (l:_) -> Just l; [] -> Nothing }
