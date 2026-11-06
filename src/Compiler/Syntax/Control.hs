-- Explicit operational controls; no semantic compiler state is stored here.
module Compiler.Syntax.Control
  ( SyntaxLimits(..), defaultSyntaxLimits, SyntaxControl, newSyntaxControl
  , SyntaxStop(..), WorkKind(..), checkpoint, withinDepth, controlLimits
  , SyntaxWork(..), readSyntaxWork
  ) where

import Data.IORef
import Control.Monad (when)
import Control.Exception (Exception, throwIO)
import Control.Concurrent (yield)

data SyntaxLimits = SyntaxLimits
  { syntaxByteLimit :: !Int, syntaxTokenLimit :: !Int, syntaxNodeLimit :: !Int
  , syntaxWorkLimit :: !Int, syntaxRecoveryLimit :: !Int, syntaxDepthLimit :: !Int
  } deriving (Show, Eq)
defaultSyntaxLimits :: SyntaxLimits
defaultSyntaxLimits = SyntaxLimits (64 * 1024 * 1024) 8000000 4000000 100000000 256 512

data SyntaxStop = SyntaxCancelled | SyntaxResourceLimit String Int
  deriving (Show, Eq)
instance Exception SyntaxStop

data WorkKind = ByteWork | TokenWork | NodeWork | GrammarWork | RecoveryWork
  deriving (Show, Eq)
data SyntaxWork = SyntaxWork
  { workBytes :: !Int, workTokens :: !Int, workNodes :: !Int
  , workSteps :: !Int, workRecoveries :: !Int
  } deriving (Show, Eq)
data SyntaxControl = SyntaxControl
  { controlLimits :: !SyntaxLimits
  , controlCancelled :: IO Bool
  , controlWork :: IORef SyntaxWork
  }

-- A fresh control belongs to one syntax request; cancellation may be shared.
newSyntaxControl :: SyntaxLimits -> IO Bool -> IO SyntaxControl
newSyntaxControl limits cancelled = SyntaxControl limits cancelled <$>
  newIORef (SyntaxWork 0 0 0 0 0)

readSyntaxWork :: SyntaxControl -> IO SyntaxWork
readSyntaxWork = readIORef . controlWork

checkpoint :: SyntaxControl -> WorkKind -> Int -> IO ()
checkpoint control kind amount = do
  when (amount < 0) (throwIO (SyntaxResourceLimit "negative work charge" amount))
  whenM (controlCancelled control) (throwIO SyntaxCancelled)
  work <- readIORef (controlWork control)
  let charged = case kind of
        ByteWork -> work { workBytes = workBytes work + amount }
        TokenWork -> work { workTokens = workTokens work + amount }
        NodeWork -> work { workNodes = workNodes work + amount }
        GrammarWork -> work { workSteps = workSteps work + amount }
        RecoveryWork -> work { workRecoveries = workRecoveries work + amount }
      limits = controlLimits control
      (label, count, limit) = case kind of
        ByteWork -> ("bytes", workBytes charged, syntaxByteLimit limits)
        TokenWork -> ("tokens", workTokens charged, syntaxTokenLimit limits)
        NodeWork -> ("nodes", workNodes charged, syntaxNodeLimit limits)
        GrammarWork -> ("work", workSteps charged, syntaxWorkLimit limits)
        RecoveryWork -> ("recovery", workRecoveries charged, syntaxRecoveryLimit limits)
  when (count > limit || count < 0) (throwIO (SyntaxResourceLimit label limit))
  writeIORef (controlWork control) charged
  when (amount >= 1024) yield

withinDepth :: SyntaxControl -> Int -> IO ()
withinDepth control depth = when (depth > syntaxDepthLimit (controlLimits control))
  (throwIO (SyntaxResourceLimit "nesting depth" (syntaxDepthLimit (controlLimits control))))

whenM :: IO Bool -> IO () -> IO ()
whenM predicate action = predicate >>= \yes -> when yes action
