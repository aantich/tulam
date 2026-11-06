{-# LANGUAGE OverloadedStrings #-}
-- Preserve the legacy parser result before evaluating a replacement grammar.
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Encoding as TE
import Data.Aeson
import Control.Exception (evaluate)
import Control.Monad (forM)
import Parser (parseWholeFile)
import State (runIntStateResult,emptyIntState)
import Compiler.Source.Snapshot (hashContent)
import System.Environment (getArgs)
import Data.List (sort)

main :: IO ()
main = do
  arguments <- getArgs
  (fileList,output) <- case arguments of
    [files,path] -> pure (files,path)
    _ -> fail "usage: syntax-freeze FILE_LIST BASELINE_JSON"
  paths <- sort . lines <$> readFile fileList
  rows <- forM paths $ \path -> do
    bytes <- B.readFile path
    (status,detail) <- case TE.decodeUtf8' bytes of
      Left problem -> pure ("decode-error",show problem)
      Right source -> do
        (parsed,_) <- runIntStateResult (parseWholeFile source path) emptyIntState
        let rendered = either show show parsed
        _ <- evaluate (length rendered)
        pure (either (const "rejected") (const "accepted") parsed,rendered)
    pure $ object ["path" .= path,"hash" .= show (hashContent bytes)
      ,"result" .= (status::String),"detail" .= detail]
  BL.writeFile output (encode rows)
  putStrLn (show (length rows) ++ " legacy module-parser results frozen")
