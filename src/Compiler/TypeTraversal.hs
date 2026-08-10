-- | Target-neutral traversal for the subset of 'Expr' that can occur in a
-- checked type. Keeping this here prevents the checker, Stage-R validator,
-- positivity kernel, and runtime verifier from growing subtly different
-- notions of a type expression.
module Compiler.TypeTraversal
  ( mapTypeChildren
  , foldMapTypeChildren
  , typeChildren
  , typeTree
  , residualTypeProblems
  ) where

import Data.List (isPrefixOf)
import Surface

mapTypeChildren :: (Expr -> Expr) -> Expr -> Expr
mapTypeChildren _ expression@(Meta _) = expression
mapTypeChildren _ expression@(Id _) = expression
mapTypeChildren _ expression@(U _) = expression
mapTypeChildren _ expression@(Lit _) = expression
mapTypeChildren _ expression@RowEmpty = expression
mapTypeChildren _ expression@UNDEFINED = expression
mapTypeChildren f (App callee arguments) = App (f callee) (map f arguments)
mapTypeChildren f (Pi binder domain codomain) = Pi binder (f domain) (f codomain)
mapTypeChildren f (Sigma binder domain codomain) = Sigma binder (f domain) (f codomain)
mapTypeChildren f (Telescope fields) =
  Telescope [(name, f fieldType) | (name, fieldType) <- fields]
mapTypeChildren f (Exists binders payload) =
  Exists [binder { typ = f (typ binder) } | binder <- binders] (f payload)
mapTypeChildren f (Unpack package witness payload bodyExpr) =
  Unpack (f package) witness payload (f bodyExpr)
mapTypeChildren f (ExistentialPack witnesses payload resultType) =
  ExistentialPack (map f witnesses) (f payload) (f resultType)
mapTypeChildren f (RowExtend label fieldType row) =
  RowExtend label (f fieldType) (f row)
mapTypeChildren f (EffType row resultType) = EffType (f row) (f resultType)
mapTypeChildren f (NTuple fields) =
  NTuple [(name, f fieldType) | (name, fieldType) <- fields]
mapTypeChildren f (ConTuple tag expressions) = ConTuple tag (map f expressions)
mapTypeChildren f (Typed expression annotation) = Typed (f expression) (f annotation)
mapTypeChildren f (ArrayLit expressions) = ArrayLit (map f expressions)
mapTypeChildren f (Implicit expression) = Implicit (f expression)
mapTypeChildren f (RecordType fields open) =
  RecordType [(name, f fieldType) | (name, fieldType) <- fields] open
mapTypeChildren f (SubtypeCoerce expression sourceType targetType) =
  SubtypeCoerce (f expression) (f sourceType) (f targetType)
mapTypeChildren f (LevelConstrained constraints expression) =
  LevelConstrained constraints (f expression)
mapTypeChildren _ expression = expression

foldMapTypeChildren :: Monoid m => (Expr -> m) -> Expr -> m
foldMapTypeChildren f = mconcat . map f . typeChildren

typeChildren :: Expr -> [Expr]
typeChildren (App callee arguments) = callee : arguments
typeChildren (Pi _ domain codomain) = [domain, codomain]
typeChildren (Sigma _ domain codomain) = [domain, codomain]
typeChildren (Telescope fields) = map snd fields
typeChildren (Exists binders payload) = map typ binders ++ [payload]
typeChildren (Unpack package _ _ bodyExpr) = [package, bodyExpr]
typeChildren (ExistentialPack witnesses payload resultType) =
  witnesses ++ [payload, resultType]
typeChildren (RowExtend _ fieldType row) = [fieldType, row]
typeChildren (EffType row resultType) = [row, resultType]
typeChildren (NTuple fields) = map snd fields
typeChildren (ConTuple _ expressions) = expressions
typeChildren (Typed expression annotation) = [expression, annotation]
typeChildren (ArrayLit expressions) = expressions
typeChildren (Implicit expression) = [expression]
typeChildren (RecordType fields _) = map snd fields
typeChildren (SubtypeCoerce expression sourceType targetType) =
  [expression, sourceType, targetType]
typeChildren (LevelConstrained _ expression) = [expression]
typeChildren _ = []

typeTree :: Expr -> [Expr]
typeTree expression = expression : concatMap typeTree (typeChildren expression)

-- | Problems which make a type unsuitable for a closed compiler artifact.
-- Rigid declaration-owned variables are ordinary 'Id' nodes; only checker
-- metas and their explicit escaped spelling are rejected here.
residualTypeProblems :: String -> Expr -> [String]
residualTypeProblems owner expression = concatMap problem (typeTree expression)
  where
    problem (Meta metaId) =
      [owner ++ " contains unresolved metavariable ?" ++ show metaId]
    problem (Id name)
      | "?t" `isPrefixOf` name =
          [owner ++ " contains escaped metavariable " ++ name]
    problem UNDEFINED = [owner ++ " contains an undefined type"]
    problem _ = []
