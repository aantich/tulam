{-# LANGUAGE DeriveGeneric #-}

-- | Canonical executable core shared by compiled targets.
--
-- A 'RuntimeCoreProgram' is an artifact value, not a projection of the mutable
-- module environment.  Every pass after Stage-R construction consumes and
-- returns one of these values.  This keeps reachability, effect lowering,
-- optimization, verification, and target lowering on the same program.
module Compiler.RuntimeCore
  ( RuntimeCoreProgram(..)
  , RuntimeSignature(..)
  , RuntimeCorePolicy(..)
  , RuntimeCoreProblemKind(..)
  , RuntimeCoreProblem(..)
  , closedRuntimeCorePolicy
  , validateRuntimeCore
  , runtimeCoreNodeCount
  , runtimeCoreReferences
  ) where

import CLM
import Compiler.TargetProvider
  ( SemanticTypeId(..)
  , literalEqualityOperationId
  , unProviderOperationId
  )
import ElabMetadata (ElabOrigin)
import Surface (Expr, Name, litTypeName)

import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import qualified Data.HashSet as Set
import Data.HashSet (HashSet)
import GHC.Generics (Generic)

-- | The runtime-visible part of a checked Stage-R function signature.
data RuntimeSignature = RuntimeSignature
  { runtimeParamTypes :: [Expr]
  , runtimeResultType :: Expr
  } deriving (Show, Eq, Generic)

-- | One closed program ready for a target provider.
--
-- Function bodies, signatures, origins, and entry points deliberately travel
-- together.  A backend must not recover any of them from Surface declarations
-- or the global compiler environment.
data RuntimeCoreProgram = RuntimeCoreProgram
  { runtimeEntryPoints :: [Name]
  , runtimeFunctions :: HashMap Name CLMLam
  , runtimeSignatures :: HashMap Name RuntimeSignature
  , runtimeOrigins :: HashMap Name ElabOrigin
  } deriving (Show, Eq, Generic)

-- | Target capabilities enforced at the last shared-core boundary.
data RuntimeCorePolicy = RuntimeCorePolicy
  { runtimeMaxRetainedFields :: Maybe Int
  , runtimeRequireSignatures :: Bool
  , runtimeRejectImplicitDispatch :: Bool
  , runtimeRejectUnloweredEffects :: Bool
  , runtimeRejectPrimitiveMarkers :: Bool
  , runtimeRejectOpaqueHandles :: Bool
  } deriving (Show, Eq, Generic)

-- | Closed compiled targets start from this policy and add representation
-- limits such as the current native 255-field object ABI.
closedRuntimeCorePolicy :: RuntimeCorePolicy
closedRuntimeCorePolicy = RuntimeCorePolicy
  { runtimeMaxRetainedFields = Nothing
  , runtimeRequireSignatures = True
  , runtimeRejectImplicitDispatch = True
  , runtimeRejectUnloweredEffects = True
  , runtimeRejectPrimitiveMarkers = True
  , runtimeRejectOpaqueHandles = True
  }

data RuntimeCoreProblemKind
  = RuntimeMissingEntryPoint
  | RuntimeCoreInvariant
  deriving (Show, Eq, Generic)

data RuntimeCoreProblem = RuntimeCoreProblem
  { runtimeProblemKind :: RuntimeCoreProblemKind
  , runtimeProblemOwner :: Name
  , runtimeProblemSummary :: String
  , runtimeProblemDetail :: String
  } deriving (Show, Eq, Generic)

validateRuntimeCore :: RuntimeCorePolicy -> RuntimeCoreProgram
                    -> [RuntimeCoreProblem]
validateRuntimeCore policy program = entryProblems ++ concatMap validateFunction functions
  where
    functions = Map.toList (runtimeFunctions program)
    entryProblems =
      [ RuntimeCoreProblem RuntimeMissingEntryPoint entry "missing entry point"
          "The selected entry point is not present in the closed runtime-core program."
      | entry <- runtimeEntryPoints program
      , not (Map.member entry (runtimeFunctions program))
      ]

    validateFunction (owner, lambda) = signatureProblems ++ scanLambda owner lambda
      where
        signatureProblems
          | not (runtimeRequireSignatures policy) = []
          | otherwise = case Map.lookup owner (runtimeSignatures program) of
              Nothing -> [problem owner "missing runtime signature"
                "Every executable core function must retain its checked Stage-R signature."]
              Just signature
                | length (runtimeParamTypes signature) /= length (lambdaParams lambda) ->
                    [problem owner "runtime signature arity mismatch"
                      ("signature has " ++ show (length (runtimeParamTypes signature))
                        ++ " parameter(s), but core lambda has "
                        ++ show (length (lambdaParams lambda)))]
                | otherwise -> []

    scanLambda owner (CLMLam _ body) = scan owner body
    scanLambda owner (CLMLamCases _ bodies) = concatMap (scan owner) bodies

    scan owner expression = localProblems expression ++ childProblems expression
      where
        localProblems expr = case expr of
          CLMIAP callee _ | runtimeRejectImplicitDispatch policy ->
            [problem owner "residual implicit dispatch"
              ("CLMIAP for " ++ implicitHead callee
                ++ " must be resolved before a compiled target receives runtime core.")]
          CLMEFFECT request _ | runtimeRejectUnloweredEffects policy ->
            [problem owner "unlowered effect request" (show request)]
          CLMREQUEST request _ _ | runtimeRejectUnloweredEffects policy ->
            [problem owner "reified effect request" (show request)]
          CLMRESUME _ | runtimeRejectUnloweredEffects policy ->
            [problem owner "residual resumption marker"
              "Effect lowering must eliminate CLMRESUME before target lowering."]
          CLMHANDLE _ handler | runtimeRejectUnloweredEffects policy ->
            [problem owner "residual effect handler" (clmHandlerName handler)]
          CLMPRIMCALL | runtimeRejectPrimitiveMarkers policy ->
            [problem owner "residual primitive marker"
              "A bare primitive marker has no executable target semantics."]
          CLMREF refId | runtimeRejectOpaqueHandles policy ->
            [problem owner "compile-time reference handle escaped"
              ("reference " ++ show refId)]
          CLMMUTARRAY arrayId | runtimeRejectOpaqueHandles policy ->
            [problem owner "compile-time mutable-array handle escaped"
              ("mutable array " ++ show arrayId)]
          CLMERR message _ ->
            [problem owner "error node escaped into runtime core" message]
          CLMTUPLE fields -> widthProblem owner "tuple" (length fields)
          CLMCON tag fields -> widthProblem owner ("constructor " ++ show tag) (length fields)
          CLMNEW className fields -> widthProblem owner ("class " ++ className) (length fields)
          _ -> []

        childProblems expr = case expr of
          CLMLAM lambda -> scanLambda owner lambda
          CLMBIND _ value -> scan owner value
          CLMAPP callee arguments -> scan owner callee ++ concatMap (scan owner) arguments
          CLMIAP callee arguments -> scan owner callee ++ concatMap (scan owner) arguments
          CLMPAP callee arguments -> scan owner callee ++ concatMap (scan owner) arguments
          CLMCON _ fields -> concatMap (scan owner) fields
          CLMTUPLE fields -> concatMap (scan owner . snd) fields
          CLMFieldAccess _ value -> scan owner value
          CLMCASE checks body -> concatMap scanCheck checks ++ scan owner body
          CLMPROG values -> concatMap (scan owner) values
          -- Type metadata is checked before RuntimeCore and is not an
          -- executable reference edge.
          CLMTYPED value _ -> scan owner value
          CLMARRAY values -> concatMap (scan owner) values
          CLMVECTOR values -> concatMap (scan owner) values
          CLMMCALL receiver _ arguments -> scan owner receiver ++ concatMap (scan owner) arguments
          CLMSCALL receiver _ arguments -> scan owner receiver ++ concatMap (scan owner) arguments
          CLMNEW _ arguments -> concatMap (scan owner) arguments
          CLMEFFECT _ arguments -> concatMap (scan owner) arguments
          CLMREQUEST _ arguments continuation ->
            concatMap (scan owner) arguments ++ scanLambda owner continuation
          CLMRESUME value -> scan owner value
          CLMHANDLE body handler -> scan owner body
            ++ concatMap (scan owner . snd) (clmHandlerLets handler)
            ++ concatMap (scan owner . snd) (clmHandlerOperations handler)
            ++ maybe [] (scan owner . snd) (clmHandlerReturn handler)
            ++ maybe [] (scan owner) (clmHandlerFinally handler)
          CLMENSURE body finalizer -> scan owner body ++ scan owner finalizer
          _ -> []

        scanCheck (CLMCheckTag _ value) = scan owner value
        scanCheck (CLMCheckLit _ value) = scan owner value

    implicitHead (CLMID name) = "'" ++ name ++ "'"
    implicitHead (CLMFieldAccess (name, _) _) = "field '" ++ name ++ "'"
    implicitHead callee = show callee

    widthProblem owner kind actual = case runtimeMaxRetainedFields policy of
      Just maximumFields | actual > maximumFields ->
        [problem owner "runtime object is too wide"
          (kind ++ " retains " ++ show actual ++ " fields; target limit is "
            ++ show maximumFields)]
      _ -> []

    problem owner summary detail =
      RuntimeCoreProblem RuntimeCoreInvariant owner summary detail

    lambdaParams (CLMLam variables _) = variables
    lambdaParams (CLMLamCases variables _) = variables

runtimeCoreNodeCount :: RuntimeCoreProgram -> Int
runtimeCoreNodeCount = sum . map lambdaSize . Map.elems . runtimeFunctions
  where
    lambdaSize (CLMLam _ body) = expressionSize body
    lambdaSize (CLMLamCases _ bodies) = sum (map expressionSize bodies)

    expressionSize expression = 1 + case expression of
      CLMLAM lambda -> lambdaSize lambda
      CLMBIND _ value -> expressionSize value
      CLMAPP callee arguments -> expressionSize callee + sum (map expressionSize arguments)
      CLMIAP callee arguments -> expressionSize callee + sum (map expressionSize arguments)
      CLMPAP callee arguments -> expressionSize callee + sum (map expressionSize arguments)
      CLMCON _ fields -> sum (map expressionSize fields)
      CLMTUPLE fields -> sum (map (expressionSize . snd) fields)
      CLMFieldAccess _ value -> expressionSize value
      CLMCASE checks body -> sum (map checkSize checks) + expressionSize body
      CLMPROG values -> sum (map expressionSize values)
      CLMTYPED value valueType -> expressionSize value + expressionSize valueType
      CLMARRAY values -> sum (map expressionSize values)
      CLMVECTOR values -> sum (map expressionSize values)
      CLMMCALL receiver _ arguments -> expressionSize receiver + sum (map expressionSize arguments)
      CLMSCALL receiver _ arguments -> expressionSize receiver + sum (map expressionSize arguments)
      CLMNEW _ arguments -> sum (map expressionSize arguments)
      CLMEFFECT _ arguments -> sum (map expressionSize arguments)
      CLMREQUEST _ arguments continuation -> sum (map expressionSize arguments) + lambdaSize continuation
      CLMRESUME value -> expressionSize value
      CLMHANDLE body handler -> expressionSize body
        + sum (map (expressionSize . snd) (clmHandlerLets handler))
        + sum (map (expressionSize . snd) (clmHandlerOperations handler))
        + maybe 0 (expressionSize . snd) (clmHandlerReturn handler)
        + maybe 0 expressionSize (clmHandlerFinally handler)
      CLMENSURE body finalizer -> expressionSize body + expressionSize finalizer
      _ -> 0

    checkSize (CLMCheckTag _ value) = 1 + expressionSize value
    checkSize (CLMCheckLit _ value) = 1 + expressionSize value

-- | All textual references retained by the closed core.  Intersecting this
-- set with a provider's declaration table gives the exact extern surface that
-- must be emitted after effects and optimization have introduced helpers.
runtimeCoreReferences :: RuntimeCoreProgram -> HashSet Name
runtimeCoreReferences = Set.unions . map lambdaReferences
  . Map.elems . runtimeFunctions
  where
    lambdaReferences (CLMLam variables body) =
      Set.difference (references body) (Set.fromList (map fst variables))
    lambdaReferences (CLMLamCases variables bodies) =
      Set.difference (Set.unions (map references bodies))
        (Set.fromList (map fst variables))

    references expression = case expression of
      CLMID name -> Set.singleton name
      CLMLAM lambda -> lambdaReferences lambda
      CLMBIND _ value -> references value
      CLMAPP callee arguments -> unionAll (callee : arguments)
      CLMIAP callee arguments -> unionAll (callee : arguments)
      CLMPAP callee arguments -> unionAll (callee : arguments)
      CLMCON _ fields -> unionAll fields
      CLMTUPLE fields -> unionAll (map snd fields)
      CLMFieldAccess _ value -> references value
      CLMCASE checks body -> Set.unions (references body : map checkReferences checks)
      CLMPROG values -> programReferences Set.empty values
      CLMTYPED value _ -> unionAll [value]
      CLMARRAY values -> unionAll values
      CLMVECTOR values -> unionAll values
      CLMMCALL receiver _ arguments -> unionAll (receiver : arguments)
      CLMSCALL receiver _ arguments -> unionAll (receiver : arguments)
      CLMNEW _ arguments -> unionAll arguments
      CLMEFFECT _ arguments -> unionAll arguments
      CLMREQUEST _ arguments continuation ->
        Set.union (unionAll arguments) (lambdaReferences continuation)
      CLMRESUME value -> references value
      CLMHANDLE body handler -> Set.unions
        [ references body
        , unionAll (map snd (clmHandlerLets handler))
        , unionAll (map snd (clmHandlerOperations handler))
        , maybe Set.empty (references . snd) (clmHandlerReturn handler)
        , maybe Set.empty references (clmHandlerFinally handler)
        ]
      CLMENSURE body finalizer -> unionAll [body, finalizer]
      _ -> Set.empty

    unionAll = Set.unions . map references
    programReferences _ [] = Set.empty
    programReferences bound (CLMBIND name value : rest) = Set.union
      (Set.difference (references value) bound)
      (programReferences (Set.insert name bound) rest)
    programReferences bound (value : rest) = Set.union
      (Set.difference (references value) bound)
      (programReferences bound rest)
    checkReferences (CLMCheckTag _ value) = references value
    checkReferences (CLMCheckLit literal value) = Set.insert
      (literalEqualityReference literal) (references value)

    literalEqualityReference literal = case litTypeName literal of
      Just typeName -> unProviderOperationId
        (literalEqualityOperationId (SemanticTypeId typeName))
      Nothing -> unProviderOperationId
        (literalEqualityOperationId (SemanticTypeId "<unknown>"))
