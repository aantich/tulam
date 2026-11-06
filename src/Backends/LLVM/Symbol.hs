-- | Native spelling only: semantic lookup must use the original artifact keys.
module Backends.LLVM.Symbol
  ( sanitizeName
  , nativeParameterName
  , nativeGeneratedPrefix
  , coalesceNativeDefinitions
  ) where

import Backends.LLVM.LIR (LFunction(..), LGlobal, globalName)
import Data.Char (ord)
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Numeric (showHex)

-- | Injective encoding into LLVM's unquoted identifier alphabet. '$' always
-- starts and ends a hexadecimal escape, including when it occurs in the input.
-- Ordinary ASCII names remain readable. Non-hex '$p$'/'$g$' domains below are
-- therefore disjoint from every encoded artifact name.
sanitizeName :: String -> String
sanitizeName "" = "$empty$"
sanitizeName name = concatMap encode name
  where
    encode c
      | c `elem` (['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ "_") = [c]
      | otherwise = "$" ++ showHex (ord c) "$"

nativeParameterName :: String -> String
nativeParameterName name = "$p$" ++ sanitizeName name

nativeGeneratedPrefix :: String -> String
nativeGeneratedPrefix name = sanitizeName name ++ "$g$"

-- | Shared generated definitions may be identical. Different definitions with
-- the same symbol are a compiler error, never an order-dependent choice.
coalesceNativeDefinitions
  :: [LFunction] -> [LGlobal] -> Either [String] ([LFunction], [LGlobal])
coalesceNativeDefinitions functions globals =
  let (functions', functionProblems) = coalesce lfuncName "function" functions
      (globals', globalProblems) = coalesce globalName "global" globals
      functionNames = Map.fromList [(lfuncName function, ()) | function <- functions']
      crossProblems =
        [ "native symbol '" ++ globalName global ++ "' is both a function and a global"
        | global <- globals', Map.member (globalName global) functionNames
        ]
      problems = functionProblems ++ globalProblems ++ crossProblems
  in if null problems then Right (functions', globals') else Left problems
  where
    coalesce key kind values =
      let (_, reversed, problems) = foldl' step (Map.empty, [], []) values
          step (seen, unique, errors) value = case Map.lookup (key value) seen of
            Nothing -> (Map.insert (key value) value seen, value:unique, errors)
            Just previous
              | previous == value -> (seen, unique, errors)
              | otherwise -> (seen, unique,
                  ("conflicting native " ++ kind ++ " definitions for '" ++ key value ++ "'") : errors)
      in (reverse reversed, reverse problems)
