module Evidence
  ( EvidenceMatch(..)
  , EvidenceResolution(..)
  , resolveEvidence
  , resolveEvidenceNames
  , matchingEvidence
  , instantiateEvidenceTypeArgs
  , evidenceKeyTypeNames
  , evidenceProviderTypeNames
  , evidenceHeadsOverlap
  , evidenceHeadsIncoherent
  , evidenceHeadText
  , matchEvidenceTypeVariables
  ) where

import qualified Data.HashMap.Strict as Map
import Data.HashMap.Strict (HashMap)
import Data.List (intercalate, nubBy, sortOn)

import State
import Surface
import Util.PrettyPrinting (ppr)

data EvidenceMatch = EvidenceMatch
  { matchedEvidence :: EvidenceDecl
  , evidenceSubstitution :: HashMap Name Expr
  -- The declaration head after projection through structure inheritance.
  -- This can differ from 'evidenceTypeArgs' for a multi-parameter parent.
  , evidenceMatchedHeadTypes :: [Expr]
  , evidenceProjectionDepth :: Int
  } deriving (Show, Eq)

data EvidenceResolution
  = EvidenceResolved EvidenceMatch
  | EvidenceMissing
  | EvidenceAmbiguous [EvidenceMatch]
  deriving (Show, Eq)

-- | Resolve one implicit global evidence obligation. Named alternatives are
-- considered only when the obligation names the same tag. Target evidence is
-- an implementation refinement of the selected canonical declaration, not a
-- competing semantic instance.
resolveEvidence :: Name -> [Expr] -> Maybe Name -> Environment
                -> EvidenceResolution
resolveEvidence structureName requestedTypes requestedTag env =
  case mostSpecific bestProjection of
    [selected] -> EvidenceResolved selected
    [] -> EvidenceMissing
    candidates -> EvidenceAmbiguous (sortMatches candidates)
  where
    matches = matchingEvidence structureName requestedTypes requestedTag env
    bestOrigin = case matches of
      [] -> []
      _ -> let best = minimum (Prelude.map (originRank . evidenceOrigin . matchedEvidence) matches)
           in Prelude.filter
                ((== best) . originRank . evidenceOrigin . matchedEvidence) matches
    bestProjection = case bestOrigin of
      [] -> []
      _ -> let best = minimum (Prelude.map evidenceProjectionDepth bestOrigin)
           in Prelude.filter ((== best) . evidenceProjectionDepth) bestOrigin

resolveEvidenceNames :: Name -> [Name] -> Maybe Name -> Environment
                     -> EvidenceResolution
resolveEvidenceNames structureName typeNames requestedTag =
  resolveEvidence structureName (Prelude.map Id typeNames) requestedTag

matchingEvidence :: Name -> [Expr] -> Maybe Name -> Environment
                 -> [EvidenceMatch]
matchingEvidence structureName requestedTypes requestedTag env =
  sortMatches $ deduplicate
    [ EvidenceMatch declaration substitution projectedTypes depth
    | declaration <- Prelude.concat (Map.elems (evidenceDecls env))
    , not (isTargetOrigin (evidenceOrigin declaration))
    , (projectedStructure, projectedTag, projectedTypes, depth) <-
        projectEvidenceHeads env declaration
    , projectedStructure == structureName
    , projectedTag == requestedTag
    , Just substitution <-
        [matchTypeLists projectedTypes requestedTypes]
    ]

-- | Project an instance declaration through the complete, parameterized
-- structure-inheritance graph. An instance of @Child(args)@ is usable as each
-- declared parent after substituting @args@ into the parent's application.
-- Tags are inherited until an edge explicitly selects another named parent.
-- Keeping every distinct projection makes incoherent diamonds observable.
projectEvidenceHeads :: Environment -> EvidenceDecl
                     -> [(Name, Maybe Name, [Expr], Int)]
projectEvidenceHeads env declaration =
  go [] (evidenceStructure declaration) (evidenceTag declaration)
    (evidenceTypeArgs declaration) 0
  where
    go visited structureName currentTag currentTypes depth
      | key `Prelude.elem` visited = []
      | otherwise = (structureName, currentTag, currentTypes, depth) :
          case lookupType structureName env of
            Just (Structure structureLambda structureInfo) ->
              let substitution = Map.fromList (Prelude.zip
                    (Prelude.map name (params structureLambda)) currentTypes)
              in Prelude.concat
                  [ let (parentRef, explicitTag) = splitNamedParent parentExpr
                        (parentName, parentTypes) = splitParentApplication parentRef
                        projectedTypes = Prelude.map
                          (applyTypeSubstitution substitution) parentTypes
                        projectedTag = case explicitTag of
                          Just tag -> Just tag
                          Nothing -> currentTag
                    in if Prelude.null parentName
                        then []
                        else go (key : visited) parentName projectedTag
                          projectedTypes (depth + 1)
                  | parentExpr <- structExtends structureInfo
                  ]
            _ -> []
      where
        key = (structureName, currentTag,
          Prelude.map semanticTypeKey currentTypes)

    splitNamedParent expression = case expression of
      NamedRef inner tag -> (inner, Just tag)
      other -> (other, Nothing)

    splitParentApplication expression = case expression of
      App (Id parentName) parentTypes -> (parentName, parentTypes)
      Id parentName -> (parentName, [])
      Typed inner _ -> splitParentApplication inner
      LevelConstrained _ inner -> splitParentApplication inner
      _ -> ("", [])

instantiateEvidenceTypeArgs :: EvidenceMatch -> [Expr]
instantiateEvidenceTypeArgs match =
  Prelude.map (applyTypeSubstitution (evidenceSubstitution match))
    (evidenceTypeArgs (matchedEvidence match))

-- Concrete type arguments remain attached to witnesses and diagnostics.
evidenceKeyTypeNames :: EvidenceMatch -> [Name]
evidenceKeyTypeNames = Prelude.map semanticTypeKey . instantiateEvidenceTypeArgs

-- Provider lookup is keyed by the selected declaration head. This preserves
-- both a reusable generic provider such as List(a) and a more specific one
-- such as List(Int), while resolution carries concrete arguments separately.
evidenceProviderTypeNames :: EvidenceMatch -> [Name]
evidenceProviderTypeNames = Prelude.map semanticTypeKey
  . evidenceTypeArgs . matchedEvidence

evidenceHeadsOverlap :: EvidenceDecl -> EvidenceDecl -> Bool
evidenceHeadsOverlap left right =
  evidenceStructure left == evidenceStructure right
    && evidenceTag left == evidenceTag right
    && sameResolutionTier (evidenceOrigin left) (evidenceOrigin right)
    && unifiableTypeLists
      (renamePatternVariables "#left:" (evidenceTypeArgs left))
      (renamePatternVariables "#right:" (evidenceTypeArgs right))

-- Comparable generic/specific heads are coherent: the more specific head wins.
-- Alpha-equivalent or incomparable overlapping heads are ambiguous.
evidenceHeadsIncoherent :: EvidenceDecl -> EvidenceDecl -> Bool
evidenceHeadsIncoherent left right =
  evidenceHeadsOverlap left right
    && not (strictlyMoreSpecific left right)
    && not (strictlyMoreSpecific right left)

evidenceHeadText :: EvidenceDecl -> String
evidenceHeadText declaration =
  evidenceStructure declaration ++ "("
    ++ intercalate ", " (Prelude.map renderEvidenceType (evidenceTypeArgs declaration)) ++ ")"
    ++ maybe "" (" as " ++) (evidenceTag declaration)

-- Diagnostic identities and structured payloads must never inherit terminal
-- styling from the interactive pretty-printer.
renderEvidenceType :: Expr -> String
renderEvidenceType expression = case stripType expression of
  Id name -> name
  App headExpr args -> renderEvidenceType headExpr ++ "("
    ++ intercalate ", " (Prelude.map renderEvidenceType args) ++ ")"
  U level -> "Type" ++ case level of
    LConst 0 -> ""
    LConst n -> show n
    _ -> "(" ++ show level ++ ")"
  Pi Nothing domain codomain -> renderEvidenceType domain ++ " -> "
    ++ renderEvidenceType codomain
  Pi (Just binder) domain codomain -> "(" ++ binder ++ ":"
    ++ renderEvidenceType domain ++ ") -> " ++ renderEvidenceType codomain
  Sigma Nothing domain codomain -> renderEvidenceType domain ++ " * "
    ++ renderEvidenceType codomain
  Sigma (Just binder) domain codomain -> "(" ++ binder ++ ":"
    ++ renderEvidenceType domain ++ ") * " ++ renderEvidenceType codomain
  Telescope fields -> "{" ++ intercalate ", "
    [maybe "" (++ ":") fieldName ++ renderEvidenceType fieldType
    | (fieldName, fieldType) <- fields] ++ "}"
  other -> show other

-- | Recover full type expressions for a structure's declared type variables
-- from a checked signature/actual-type pair. Consumers combine matches from
-- arguments and results before asking 'resolveEvidence'.
matchEvidenceTypeVariables :: [Name] -> Expr -> Expr -> [(Name, Expr)]
matchEvidenceTypeVariables typeVariables patternType actualType =
  case (stripType patternType, stripType actualType) of
    (Id variable, actual)
      | variable `Prelude.elem` typeVariables
      , actual /= UNDEFINED -> [(variable, actual)]
    (App patternHead patternArgs, App actualHead actualArgs) ->
      matchEvidenceTypeVariables typeVariables patternHead actualHead
        ++ Prelude.concat
          [matchEvidenceTypeVariables typeVariables expected actual
          | (expected, actual) <- zip patternArgs actualArgs]
    (Telescope patternFields, Telescope actualFields) -> Prelude.concat
      [matchEvidenceTypeVariables typeVariables expected actual
      | ((_, expected), (_, actual)) <- zip patternFields actualFields]
    (Pi _ patternDomain patternCodomain, Pi _ actualDomain actualCodomain) ->
      matchEvidenceTypeVariables typeVariables patternDomain actualDomain
        ++ matchEvidenceTypeVariables typeVariables patternCodomain actualCodomain
    (Sigma _ patternDomain patternCodomain, Sigma _ actualDomain actualCodomain) ->
      matchEvidenceTypeVariables typeVariables patternDomain actualDomain
        ++ matchEvidenceTypeVariables typeVariables patternCodomain actualCodomain
    (ArrowType patternDomain patternCodomain,
        ArrowType actualDomain actualCodomain) ->
      matchEvidenceTypeVariables typeVariables patternDomain actualDomain
        ++ matchEvidenceTypeVariables typeVariables patternCodomain actualCodomain
    (RecordType patternFields patternOpen, RecordType actualFields actualOpen)
      | patternOpen == actualOpen -> Prelude.concat
          [matchEvidenceTypeVariables typeVariables expected actual
          | ((_, expected), (_, actual)) <- zip patternFields actualFields]
    (EffType patternRow patternResult, EffType actualRow actualResult) ->
      matchEvidenceTypeVariables typeVariables patternRow actualRow
        ++ matchEvidenceTypeVariables typeVariables patternResult actualResult
    (Implicit patternInner, Implicit actualInner) ->
      matchEvidenceTypeVariables typeVariables patternInner actualInner
    (NamedRef patternInner patternTag, NamedRef actualInner actualTag)
      | patternTag == actualTag ->
          matchEvidenceTypeVariables typeVariables patternInner actualInner
    _ -> []

mostSpecific :: [EvidenceMatch] -> [EvidenceMatch]
mostSpecific matches =
  [ candidate
  | candidate <- matches
  , not (Prelude.any
      (\other -> evidenceDeclId (matchedEvidence other)
          /= evidenceDeclId (matchedEvidence candidate)
        && patternsStrictlyMoreSpecific (evidenceMatchedHeadTypes other)
             (evidenceMatchedHeadTypes candidate))
      matches)
  ]

patternsStrictlyMoreSpecific :: [Expr] -> [Expr] -> Bool
patternsStrictlyMoreSpecific specific general =
  patternsSubsume general specific && not (patternsSubsume specific general)

strictlyMoreSpecific :: EvidenceDecl -> EvidenceDecl -> Bool
strictlyMoreSpecific specific general =
  patternsSubsume (evidenceTypeArgs general) (evidenceTypeArgs specific)
    && not (patternsSubsume (evidenceTypeArgs specific)
             (evidenceTypeArgs general))

patternsSubsume :: [Expr] -> [Expr] -> Bool
patternsSubsume general specific =
  case matchTypeLists general (renamePatternVariables "#specific:" specific) of
    Just _ -> True
    Nothing -> False

matchTypeLists :: [Expr] -> [Expr] -> Maybe (HashMap Name Expr)
matchTypeLists patterns actuals
  | Prelude.length patterns /= Prelude.length actuals = Nothing
  | otherwise = matchPairs Map.empty (zip patterns actuals)
  where
    matchPairs substitution [] = Just substitution
    matchPairs substitution ((patternType, actualType):rest) = do
      next <- matchType substitution (stripType patternType) (stripType actualType)
      matchPairs next rest

matchType :: HashMap Name Expr -> Expr -> Expr -> Maybe (HashMap Name Expr)
matchType substitution patternType actualType = case patternType of
  Id variable | isPatternVariable variable ->
    case Map.lookup variable substitution of
      Just existing | stripType existing == stripType actualType -> Just substitution
                    | otherwise -> Nothing
      Nothing -> Just (Map.insert variable actualType substitution)
  Id expected -> case actualType of
    Id actual | expected == actual -> Just substitution
    _ -> Nothing
  App patternHead patternArgs -> case actualType of
    App actualHead actualArgs
      | Prelude.length patternArgs == Prelude.length actualArgs -> do
          withHead <- matchType substitution patternHead actualHead
          matchChildren withHead patternArgs actualArgs
    _ -> Nothing
  Telescope patternFields -> case actualType of
    Telescope actualFields
      | Prelude.length patternFields == Prelude.length actualFields
      , labelsCompatible patternFields actualFields ->
          matchChildren substitution (Prelude.map snd patternFields)
            (Prelude.map snd actualFields)
    _ -> Nothing
  Pi _ patternDomain patternCodomain -> case actualType of
    Pi _ actualDomain actualCodomain ->
      matchChildren substitution [patternDomain, patternCodomain]
        [actualDomain, actualCodomain]
    _ -> Nothing
  Sigma _ patternDomain patternCodomain -> case actualType of
    Sigma _ actualDomain actualCodomain ->
      matchChildren substitution [patternDomain, patternCodomain]
        [actualDomain, actualCodomain]
    _ -> Nothing
  ArrowType patternDomain patternCodomain -> case actualType of
    ArrowType actualDomain actualCodomain ->
      matchChildren substitution [patternDomain, patternCodomain]
        [actualDomain, actualCodomain]
    _ -> Nothing
  RecordType patternFields patternOpen -> case actualType of
    RecordType actualFields actualOpen
      | patternOpen == actualOpen
      , Prelude.map fst patternFields == Prelude.map fst actualFields ->
          matchChildren substitution
            (Prelude.map snd patternFields) (Prelude.map snd actualFields)
    _ -> Nothing
  EffType patternRow patternResult -> case actualType of
    EffType actualRow actualResult ->
      matchChildren substitution [patternRow, patternResult]
        [actualRow, actualResult]
    _ -> Nothing
  Implicit patternInner -> case actualType of
    Implicit actualInner -> matchType substitution patternInner actualInner
    _ -> Nothing
  NamedRef patternInner patternTag -> case actualType of
    NamedRef actualInner actualTag | patternTag == actualTag ->
      matchType substitution patternInner actualInner
    _ -> Nothing
  U patternLevel -> case actualType of
    U actualLevel | patternLevel == actualLevel -> Just substitution
    _ -> Nothing
  _ | stripType patternType == stripType actualType -> Just substitution
    | otherwise -> Nothing
  where
    matchChildren current [] [] = Just current
    matchChildren current (patternChild:patternRest) (actualChild:actualRest) = do
      next <- matchType current (stripType patternChild) (stripType actualChild)
      matchChildren next patternRest actualRest
    matchChildren _ _ _ = Nothing

    labelsCompatible patternFields actualFields = and
      [ actualLabel == Nothing || patternLabel == actualLabel
      | ((patternLabel, _), (actualLabel, _)) <- zip patternFields actualFields
      ]

applyTypeSubstitution :: HashMap Name Expr -> Expr -> Expr
applyTypeSubstitution substitution expression =
  Map.foldlWithKey'
    (\current variable replacement ->
      substituteTypeVariable variable replacement current)
    expression substitution

substituteTypeVariable :: Name -> Expr -> Expr -> Expr
substituteTypeVariable variable replacement = go
  where
    go expression = case expression of
      Id name | name == variable -> replacement
              | otherwise -> expression
      App headExpr arguments -> App (go headExpr) (Prelude.map go arguments)
      Telescope fields -> Telescope (goFields fields)
      Pi binder domain codomain -> Pi binder (go domain)
        (if binder == Just variable then codomain else go codomain)
      Sigma binder domain codomain -> Sigma binder (go domain)
        (if binder == Just variable then codomain else go codomain)
      ArrowType domain codomain -> ArrowType (go domain) (go codomain)
      RecordType fields isOpen -> RecordType
        [(label, go ty) | (label, ty) <- fields] isOpen
      RowExtend label fieldTy row -> RowExtend label (go fieldTy) (go row)
      EffType row result -> EffType (go row) (go result)
      Implicit inner -> Implicit (go inner)
      NamedRef inner tag -> NamedRef (go inner) tag
      Typed inner ty -> Typed (go inner) (go ty)
      LevelConstrained constraints inner -> LevelConstrained constraints (go inner)
      other -> other

    goFields [] = []
    goFields ((label, fieldTy):rest) =
      (label, go fieldTy) : case label of
        Just binder | binder == variable -> rest
        _ -> goFields rest

renamePatternVariables :: String -> [Expr] -> [Expr]
renamePatternVariables prefix = Prelude.map rename
  where
    rename expression = case expression of
      Id variable | isPatternVariable variable -> Id (prefix ++ variable)
      App headExpr arguments -> App (rename headExpr) (Prelude.map rename arguments)
      Telescope fields -> Telescope [(label, rename ty) | (label, ty) <- fields]
      Pi binder domain codomain -> Pi binder (rename domain) (rename codomain)
      Sigma binder domain codomain -> Sigma binder (rename domain) (rename codomain)
      ArrowType domain codomain -> ArrowType (rename domain) (rename codomain)
      RecordType fields isOpen -> RecordType
        [(label, rename ty) | (label, ty) <- fields] isOpen
      EffType row result -> EffType (rename row) (rename result)
      Implicit inner -> Implicit (rename inner)
      NamedRef inner tag -> NamedRef (rename inner) tag
      Typed inner ty -> Typed (rename inner) (rename ty)
      LevelConstrained constraints inner ->
        LevelConstrained constraints (rename inner)
      other -> other

unifiableTypeLists :: [Expr] -> [Expr] -> Bool
unifiableTypeLists left right
  | Prelude.length left /= Prelude.length right = False
  | otherwise = case unifyPairs Map.empty (zip left right) of
      Just _ -> True
      Nothing -> False
  where
    unifyPairs substitution [] = Just substitution
    unifyPairs substitution ((leftType, rightType):rest) = do
      next <- unifyType substitution leftType rightType
      unifyPairs next rest

unifyType :: HashMap Name Expr -> Expr -> Expr -> Maybe (HashMap Name Expr)
unifyType substitution left0 right0 =
  let left = applyUnifier substitution (stripType left0)
      right = applyUnifier substitution (stripType right0)
  in if left == right then Just substitution else case (left, right) of
    (Id variable, _) | isUnificationVariable variable ->
      bindUnificationVariable substitution variable right
    (_, Id variable) | isUnificationVariable variable ->
      bindUnificationVariable substitution variable left
    (App leftHead leftArgs, App rightHead rightArgs)
      | Prelude.length leftArgs == Prelude.length rightArgs -> do
          withHead <- unifyType substitution leftHead rightHead
          unifyMany withHead leftArgs rightArgs
    (Telescope leftFields, Telescope rightFields)
      | Prelude.length leftFields == Prelude.length rightFields
      , Prelude.map fst leftFields == Prelude.map fst rightFields ->
          unifyMany substitution (Prelude.map snd leftFields)
            (Prelude.map snd rightFields)
    (Pi _ leftDomain leftCodomain, Pi _ rightDomain rightCodomain) ->
      unifyMany substitution [leftDomain, leftCodomain]
        [rightDomain, rightCodomain]
    (Sigma _ leftDomain leftCodomain, Sigma _ rightDomain rightCodomain) ->
      unifyMany substitution [leftDomain, leftCodomain]
        [rightDomain, rightCodomain]
    (ArrowType leftDomain leftCodomain, ArrowType rightDomain rightCodomain) ->
      unifyMany substitution [leftDomain, leftCodomain]
        [rightDomain, rightCodomain]
    (RecordType leftFields leftOpen, RecordType rightFields rightOpen)
      | leftOpen == rightOpen
      , Prelude.map fst leftFields == Prelude.map fst rightFields ->
          unifyMany substitution (Prelude.map snd leftFields)
            (Prelude.map snd rightFields)
    (EffType leftRow leftResult, EffType rightRow rightResult) ->
      unifyMany substitution [leftRow, leftResult] [rightRow, rightResult]
    (Implicit leftInner, Implicit rightInner) ->
      unifyType substitution leftInner rightInner
    (NamedRef leftInner leftTag, NamedRef rightInner rightTag)
      | leftTag == rightTag -> unifyType substitution leftInner rightInner
    _ -> Nothing
  where
    unifyMany current [] [] = Just current
    unifyMany current (left:leftRest) (right:rightRest) = do
      next <- unifyType current left right
      unifyMany next leftRest rightRest
    unifyMany _ _ _ = Nothing

bindUnificationVariable :: HashMap Name Expr -> Name -> Expr
                        -> Maybe (HashMap Name Expr)
bindUnificationVariable substitution variable expression
  | occursIn variable expression = Nothing
  | otherwise = Just (Map.insert variable expression substitution)

applyUnifier :: HashMap Name Expr -> Expr -> Expr
applyUnifier substitution expression = case expression of
  Id variable | isUnificationVariable variable ->
    case Map.lookup variable substitution of
      Just replacement -> applyUnifier substitution replacement
      Nothing -> expression
  App headExpr arguments -> App (applyUnifier substitution headExpr)
    (Prelude.map (applyUnifier substitution) arguments)
  Telescope fields -> Telescope
    [(label, applyUnifier substitution ty) | (label, ty) <- fields]
  Pi binder domain codomain -> Pi binder (applyUnifier substitution domain)
    (applyUnifier substitution codomain)
  Sigma binder domain codomain -> Sigma binder (applyUnifier substitution domain)
    (applyUnifier substitution codomain)
  ArrowType domain codomain -> ArrowType (applyUnifier substitution domain)
    (applyUnifier substitution codomain)
  RecordType fields isOpen -> RecordType
    [(label, applyUnifier substitution ty) | (label, ty) <- fields] isOpen
  EffType row result -> EffType (applyUnifier substitution row)
    (applyUnifier substitution result)
  Implicit inner -> Implicit (applyUnifier substitution inner)
  NamedRef inner tag -> NamedRef (applyUnifier substitution inner) tag
  other -> other

occursIn :: Name -> Expr -> Bool
occursIn variable expression = case expression of
  Id name -> variable == name
  App headExpr arguments -> occursIn variable headExpr
    || Prelude.any (occursIn variable) arguments
  Telescope fields -> Prelude.any (occursIn variable . snd) fields
  Pi _ domain codomain -> occursIn variable domain || occursIn variable codomain
  Sigma _ domain codomain -> occursIn variable domain || occursIn variable codomain
  ArrowType domain codomain -> occursIn variable domain || occursIn variable codomain
  RecordType fields _ -> Prelude.any (occursIn variable . snd) fields
  EffType row result -> occursIn variable row || occursIn variable result
  Implicit inner -> occursIn variable inner
  NamedRef inner _ -> occursIn variable inner
  _ -> False

stripType :: Expr -> Expr
stripType expression = case expression of
  Typed _ ty -> stripType ty
  LevelConstrained _ inner -> stripType inner
  other -> other

isPatternVariable :: Name -> Bool
isPatternVariable [] = False
isPatternVariable (first:_) = first >= 'a' && first <= 'z'

isUnificationVariable :: Name -> Bool
isUnificationVariable name =
  Prelude.take 6 name == "#left:"
    || Prelude.take 7 name == "#right:"

originRank :: EvidenceOrigin -> Int
originRank CanonicalEvidence = 0
originRank DerivedEvidence = 1
originRank TargetEvidence{} = 2

sameResolutionTier :: EvidenceOrigin -> EvidenceOrigin -> Bool
sameResolutionTier CanonicalEvidence CanonicalEvidence = True
sameResolutionTier DerivedEvidence DerivedEvidence = True
sameResolutionTier (TargetEvidence left) (TargetEvidence right) = left == right
sameResolutionTier _ _ = False

isTargetOrigin :: EvidenceOrigin -> Bool
isTargetOrigin TargetEvidence{} = True
isTargetOrigin _ = False

deduplicate :: [EvidenceMatch] -> [EvidenceMatch]
deduplicate = nubBy
  (\left right -> evidenceDeclId (matchedEvidence left)
      == evidenceDeclId (matchedEvidence right)
    && evidenceMatchedHeadTypes left == evidenceMatchedHeadTypes right)

sortMatches :: [EvidenceMatch] -> [EvidenceMatch]
sortMatches = sortOn
  (\match -> (evidenceHeadText (matchedEvidence match),
      evidenceProjectionDepth match,
      show (evidenceMatchedHeadTypes match),
      show (evidenceDeclId (matchedEvidence match))))
