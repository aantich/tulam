-- AWFY List benchmark — recursive linked-list manipulation
-- Ported from the SOM benchmarks (Stefan Marr)
module Main where

import GHC.Clock (getMonotonicTimeNSec)
import Data.IORef
import System.Environment (getArgs)

data Element = Nil | Cons !Int Element

makeList :: Int -> Element
makeList 0 = Nil
makeList n = Cons n (makeList (n - 1))

listLength :: Element -> Int
listLength Nil         = 0
listLength (Cons _ xs) = 1 + listLength xs

isShorterThan :: Element -> Element -> Bool
isShorterThan _        Nil        = False
isShorterThan Nil      (Cons _ _) = True
isShorterThan (Cons _ xs) (Cons _ ys) = isShorterThan xs ys

tailFn :: Element -> Element -> Element -> Element
tailFn x y z
  | isShorterThan y x =
      tailFn (tailFn (tl x) y z)
             (tailFn (tl y) z x)
             (tailFn (tl z) x y)
  | otherwise = z
  where
    tl Nil        = Nil
    tl (Cons _ r) = r

{-# NOINLINE benchmark #-}
benchmark :: Int -> Int
benchmark size =
  let x = makeList size
      y = makeList (size - 5)
      z = makeList (size - 9)
  in listLength (tailFn x y z)

verify :: Int -> Bool
verify r = r == 10

main :: IO ()
main = do
  args <- getArgs
  let numIters   = case args of { (n:_) -> read n; _ -> 10 }
      _innerIters = case args of { (_:i:_) -> read i; _ -> 1 }
  sizeRef <- newIORef (15 :: Int)
  totalUs <- runBench numIters sizeRef
  putStrLn $ "Total Runtime: " ++ show totalUs ++ "us"

runBench :: Int -> IORef Int -> IO Integer
runBench numIters sizeRef = go numIters 0
  where
    go 0 !acc = return acc
    go n !acc = do
      t0 <- getMonotonicTimeNSec
      size <- readIORef sizeRef
      let !result = benchmark size
      if not (verify result)
        then putStrLn "ERROR: verification failed"
        else return ()
      t1 <- getMonotonicTimeNSec
      let elapsed = fromIntegral (t1 - t0) `div` 1000
      go (n - 1) (acc + elapsed)
