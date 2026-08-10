-- | Transitional helpers for the Surface-shaped lambdas used by artifact
-- planning. Checked planning lambdas may carry materialized evidence binders;
-- source-shaped declarations with the same `requires` metadata do not.
module Compiler.PlanningLambda
  ( planningEvidenceParameterCount
  , planningValueArgs
  , planningValueParams
  ) where

import Data.List (isPrefixOf)

import Surface

planningEvidenceParameterCount :: Lambda -> Int
planningEvidenceParameterCount lambda = Prelude.length
  (Prelude.takeWhile isEncodedEvidenceParameter
    (Prelude.zip (lamRequires lambda) runtimeParameters))
  where
    runtimeParameters = Prelude.filter (not . isImplicitVar) (params lambda)
    isEncodedEvidenceParameter (requirement, parameter) =
      "evidence_" `isPrefixOf` name parameter
        || stripType (typ parameter) == stripType requirement

planningValueParams :: Lambda -> [Var]
planningValueParams lambda = Prelude.drop
  (planningEvidenceParameterCount lambda)
  (Prelude.filter (not . isImplicitVar) (params lambda))

planningValueArgs :: Lambda -> [Expr] -> [Expr]
planningValueArgs lambda arguments
  | Prelude.length arguments ==
      Prelude.length valueParameters + evidenceParameterCount =
      Prelude.drop evidenceParameterCount arguments
  | otherwise = arguments
  where
    valueParameters = planningValueParams lambda
    evidenceParameterCount = planningEvidenceParameterCount lambda

stripType :: Expr -> Expr
stripType expression = case expression of
  Implicit inner -> stripType inner
  Typed _ annotation -> stripType annotation
  LevelConstrained _ inner -> stripType inner
  other -> other
