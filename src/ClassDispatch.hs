module ClassDispatch
    ( ClassDispatchPlan(..)
    , buildClassDispatchPlan
    , rewriteClassCalls
    , rewriteClassImplementation
    , methodImplementationName
    , methodDispatcherName
    ) where

import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import Data.List (sortOn)
import qualified Data.Set as Set

import CLM
import ClassNames
import Logs (SourceInfo(..))
import Monomorphize (monomorphizeLambdas)
import State (ClassMeta(..), Environment(..), MonomorphLevel(..))
import Surface
import ElabCore (ElabLambda)
import TypeCheck (toStageRLambda)

-- | Backend-ready class functions. Implementations retain their lexical owner,
-- while dispatchers select an implementation from the runtime class tag.
data ClassDispatchPlan = ClassDispatchPlan
    { cdpFunctions  :: HashMap Name CLMLam
    , cdpSignatures :: HashMap Name Lambda
    , cdpStageR     :: HashMap Name ElabLambda
    , cdpOwners     :: HashMap Name Name
    } deriving (Show, Eq)

buildClassDispatchPlan :: Name -> Environment -> ClassDispatchPlan
buildClassDispatchPlan targetName env =
    ClassDispatchPlan allFunctions allSignatures stageRImplementations implementationOwners
  where
    classes = sortOn (cmTag . snd) (Map.toList (classDecls env))
    entries =
        [ (className, cmTag cm, method, owner, lam)
        | (className, cm) <- classes
        , method <- Map.keys (cmMethods cm)
        , Just (owner, lam) <- [findMethodOwner env className method]
        ]

    methodNames = Set.toList $ Set.fromList
        [method | (_, _, method, _, _) <- entries]

    implementationSource = Map.fromList
        [ let fn = methodImplementationName owner method
          in (fn, lam { lamName = fn })
        | (_, _, method, owner, lam) <- entries
        ]

    dispatcherPairs = Map.fromList
        [ let relevant =
                    [ (className, tag, owner, lam)
                    | (className, tag, method', owner, lam) <- entries
                    , method' == method
                    ]
          in (methodDispatcherName method, makeDispatcher method relevant)
        | method <- methodNames
        ]
    dispatcherSigs = Map.fromList
        [ let (_, _, _, representative) = head
                    [ (className, tag, owner, lam)
                    | (className, tag, method', owner, lam) <- entries
                    , method' == method
                    ]
              fn = methodDispatcherName method
          in (fn, representative { lamName = fn })
        | method <- methodNames
        ]

    staticEntries =
        [ (staticMethodImplementationName className method, owner, lam)
        | (className, cm) <- classes
        , method <- Map.keys (cmStaticMethods cm)
        , Just (owner, lam) <- [findStaticMethodOwner env className method]
        ]
    staticSource = Map.fromList
        [(fn, lam { lamName = fn }) | (fn, _, lam) <- staticEntries]

    sourceFunctions = Map.union implementationSource staticSource
    (resolvedFunctions, _) = monomorphizeLambdas False MonoFull targetName env
        sourceFunctions Map.empty
    implementationSigs = Map.filterWithKey
        (\fn _ -> Map.member fn implementationSource) resolvedFunctions
    staticSigs = Map.filterWithKey
        (\fn _ -> Map.member fn staticSource) resolvedFunctions

    allFunctions = dispatcherPairs
    allSignatures = Map.unions [implementationSigs, dispatcherSigs, staticSigs]
    -- Class method bodies are nested declarations, so they are not members of
    -- topLambdasR.  Close them over Stage-R here, once, instead of making each
    -- backend fall back to Surface-to-core conversion.
    stageRImplementations = Map.fromList
        [ (functionName, stageRLambda)
        | (functionName, signature) <- Map.toList
            (Map.union implementationSigs staticSigs)
        , Just (_, stageRLambda) <- [toStageRLambda env Map.empty
            (functionName, signature)]
        ]
    implementationOwners = Map.fromList
        ( [ (methodImplementationName owner method, owner)
          | (_, _, method, owner, _) <- entries
          ]
       ++ [ (fn, owner) | (fn, owner, _) <- staticEntries ]
        )

makeDispatcher :: Name -> [(Name, Int, Name, Lambda)] -> CLMLam
makeDispatcher _ [] = CLMLam [] (CLMERR "empty class method dispatcher" SourceInteractive)
makeDispatcher method entries@((_, _, _, representative):_) =
    let vars = lambdaParamsToCLM representative
        selfName = case vars of
            ((n, _):_) -> n
            [] -> "self"
        callArgs = Prelude.map (CLMID . fst) vars
        oneCase (className, tag, owner, _) =
            CLMCASE [CLMCheckTag (ConsTag className tag) (CLMID selfName)]
                (CLMAPP (CLMID (methodImplementationName owner method)) callArgs)
    in CLMLamCases vars (Prelude.map oneCase entries)

-- Only the parameter list is needed to construct a dispatcher. Keeping this
-- local avoids making dispatch generation depend on a function body conversion.
lambdaParamsToCLM :: Lambda -> [CLMVar]
lambdaParamsToCLM lam =
    [(name v, CLMEMPTY) | v <- params lam, isRuntimeVar v]

findMethodOwner :: Environment -> Name -> Name -> Maybe (Name, Lambda)
findMethodOwner env className method = do
    cm <- Map.lookup className (classDecls env)
    case Map.lookup method (ownInstanceMethods env className) of
        Just lam -> Just (className, lam)
        Nothing -> cmParent cm >>= \parent -> findMethodOwner env parent method

findStaticMethodOwner :: Environment -> Name -> Name -> Maybe (Name, Lambda)
findStaticMethodOwner env className method = do
    cm <- Map.lookup className (classDecls env)
    case Map.lookup method (ownStaticMethods env className) of
        Just lam -> Just (className, lam)
        Nothing -> cmParent cm >>= \parent -> findStaticMethodOwner env parent method

ownInstanceMethods :: Environment -> Name -> HashMap Name Lambda
ownInstanceMethods env className =
    Map.filterWithKey (\n _ -> not (isStatic n)) (ownMethods env className)
  where
    isStatic n = case classInfo env className of
        Just ci -> Prelude.lookup n (classMethodMods ci) == Just MStatic
        Nothing -> False

ownStaticMethods :: Environment -> Name -> HashMap Name Lambda
ownStaticMethods env className =
    Map.filterWithKey (\n _ -> isStatic n) (ownMethods env className)
  where
    isStatic n = case classInfo env className of
        Just ci -> Prelude.lookup n (classMethodMods ci) == Just MStatic
        Nothing -> False

ownMethods :: Environment -> Name -> HashMap Name Lambda
ownMethods env className = case Map.lookup className (types env) of
    Just (ClassDecl lam _) -> case body lam of
        DeclBlock exprs -> Map.fromList [(lamName method, method) | Function method <- exprs]
        _ -> Map.empty
    _ -> Map.empty

classInfo :: Environment -> Name -> Maybe ClassInfo
classInfo env className = case Map.lookup className (types env) of
    Just (ClassDecl _ ci) -> Just ci
    _ -> Nothing

rewriteOwnedMethod :: Environment -> Set.Set Name -> Name -> CLMLam -> CLMLam
rewriteOwnedMethod env knownMethods owner = mapLam (rewriteExpr rewrite)
  where
    rewrite (CLMSCALL obj method args) =
        case parentMethodTarget env owner method of
            Just target -> CLMAPP (CLMID target) (obj : args)
            Nothing -> CLMERR ("no parent implementation for super." ++ method) SourceInteractive
    rewrite (CLMMCALL obj method args)
        | Set.member method knownMethods =
            CLMAPP (CLMID (methodDispatcherName method)) (obj : args)
    rewrite (CLMAPP callee args)
        | Just (method, CLMID "super") <- fieldCallee callee =
            case parentMethodTarget env owner method of
                Just target -> CLMAPP (CLMID target) (CLMID "self" : args)
                Nothing -> CLMERR ("no parent implementation for super." ++ method) SourceInteractive
        | Just (method, obj) <- fieldCallee callee
        , Set.member method knownMethods =
            CLMAPP (CLMID (methodDispatcherName method)) (obj : args)
    rewrite other = other

rewriteClassCalls :: ClassDispatchPlan -> CLMLam -> CLMLam
rewriteClassCalls plan = mapLam (rewriteExpr rewrite)
  where
    rewrite (CLMMCALL obj method args)
        | Map.member (methodDispatcherName method) (cdpFunctions plan) =
            CLMAPP (CLMID (methodDispatcherName method)) (obj : args)
    rewrite (CLMAPP callee args)
        | Just (method, obj) <- fieldCallee callee
        , Map.member (methodDispatcherName method) (cdpFunctions plan) =
            CLMAPP (CLMID (methodDispatcherName method)) (obj : args)
    rewrite other = other

-- | Rewrite a compiler-owned class implementation after its typed Stage-R
-- body has been lowered. Dynamic calls use portable dispatchers; super calls
-- resolve against the lexical owner recorded in the class plan.
rewriteClassImplementation :: Environment -> ClassDispatchPlan -> Name -> CLMLam -> CLMLam
rewriteClassImplementation env plan functionName implementation =
    case Map.lookup functionName (cdpOwners plan) of
        Just owner -> rewriteOwnedMethod env knownMethods owner implementation
        Nothing -> rewriteClassCalls plan implementation
  where
    knownMethods = Set.fromList
        [ method
        | method <- Set.toList allMethods
        , Map.member (methodDispatcherName method) (cdpFunctions plan)
        ]
    allMethods = Set.fromList
        [ method
        | classMeta <- Map.elems (classDecls env)
        , method <- Map.keys (cmMethods classMeta)
        ]

fieldCallee :: CLMExpr -> Maybe (Name, CLMExpr)
fieldCallee (CLMFieldAccess (method, _) obj) = Just (method, obj)
fieldCallee (CLMTYPED callee _) = fieldCallee callee
fieldCallee _ = Nothing

parentMethodTarget :: Environment -> Name -> Name -> Maybe Name
parentMethodTarget env owner method = do
    cm <- Map.lookup owner (classDecls env)
    parent <- cmParent cm
    (targetOwner, _) <- findMethodOwner env parent method
    pure (methodImplementationName targetOwner method)

mapLam :: (CLMExpr -> CLMExpr) -> CLMLam -> CLMLam
mapLam f (CLMLam vars expr) = CLMLam vars (f expr)
mapLam f (CLMLamCases vars cases) = CLMLamCases vars (Prelude.map f cases)

rewriteExpr :: (CLMExpr -> CLMExpr) -> CLMExpr -> CLMExpr
rewriteExpr f expr = f $ case expr of
    CLMLAM lam -> CLMLAM (mapLam (rewriteExpr f) lam)
    CLMBIND n e -> CLMBIND n (rewriteExpr f e)
    CLMAPP fn args -> CLMAPP (rewriteExpr f fn) (Prelude.map (rewriteExpr f) args)
    CLMIAP fn args -> CLMIAP (rewriteExpr f fn) (Prelude.map (rewriteExpr f) args)
    CLMPAP fn args -> CLMPAP (rewriteExpr f fn) (Prelude.map (rewriteExpr f) args)
    CLMCON tag fields -> CLMCON tag (Prelude.map (rewriteExpr f) fields)
    CLMTUPLE fields -> CLMTUPLE (Prelude.map (\(mn, ex) -> (mn, rewriteExpr f ex)) fields)
    CLMFieldAccess field obj -> CLMFieldAccess field (rewriteExpr f obj)
    CLMCASE checks bodyExpr -> CLMCASE (Prelude.map rewriteCheck checks) (rewriteExpr f bodyExpr)
    CLMPROG exprs -> CLMPROG (Prelude.map (rewriteExpr f) exprs)
    CLMTYPED e ty -> CLMTYPED (rewriteExpr f e) (rewriteExpr f ty)
    CLMARRAY exprs -> CLMARRAY (Prelude.map (rewriteExpr f) exprs)
    CLMVECTOR exprs -> CLMVECTOR (Prelude.map (rewriteExpr f) exprs)
    CLMMCALL obj method args -> CLMMCALL (rewriteExpr f obj) method (Prelude.map (rewriteExpr f) args)
    CLMSCALL obj method args -> CLMSCALL (rewriteExpr f obj) method (Prelude.map (rewriteExpr f) args)
    CLMNEW n args -> CLMNEW n (Prelude.map (rewriteExpr f) args)
    CLMEFFECT request args -> CLMEFFECT request (Prelude.map (rewriteExpr f) args)
    CLMREQUEST request args continuation -> CLMREQUEST request
        (Prelude.map (rewriteExpr f) args) (mapLam (rewriteExpr f) continuation)
    CLMRESUME value -> CLMRESUME (rewriteExpr f value)
    CLMHANDLE e handler -> CLMHANDLE (rewriteExpr f e)
        (rewriteHandler (rewriteExpr f) handler)
    CLMENSURE e finalizer -> CLMENSURE (rewriteExpr f e) (rewriteExpr f finalizer)
    other -> other
  where
    rewriteCheck (CLMCheckTag tag e) = CLMCheckTag tag (rewriteExpr f e)
    rewriteCheck (CLMCheckLit lit e) = CLMCheckLit lit (rewriteExpr f e)
    rewriteHandler transform handler = handler
      { clmHandlerLets = [(n, transform value) |
          (n, value) <- clmHandlerLets handler]
      , clmHandlerOperations = [(operation, transform value) |
          (operation, value) <- clmHandlerOperations handler]
      , clmHandlerReturn = fmap (\(n, value) -> (n, transform value))
          (clmHandlerReturn handler)
      , clmHandlerFinally = fmap transform (clmHandlerFinally handler)
      }
