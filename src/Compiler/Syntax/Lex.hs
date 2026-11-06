{-# LANGUAGE BangPatterns #-}
-- Lossless byte lexer. Spelling remains in the immutable snapshot.
module Compiler.Syntax.Lex (lexSnapshot, isOperatorCharacter, reservedWords) where

import Compiler.Syntax.Internal
import Compiler.Syntax.Control
import Compiler.Source.Snapshot
import Control.Exception (try, throwIO)
import Control.Monad (when)
import Data.Bits ((.&.), shiftL, (.|.))
import Data.Char (chr, ord, isAlphaNum, isLetter, isSpace, isControl, isDigit, isHexDigit)
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Numeric (readHex)

reservedWords :: [String]
reservedWords = words "abstract action algebra as bridge class default derive deriving effect else exists export extends extern final fn forall function handle handler hiding if implements import in infix infixl infixr instance intrinsic invariant law let match module morphism opaque open override primitive private repr requires sealed static structure super target then trait type unpack value where ∀ ∃"

-- Retain the current operator alphabet during parity migration. Identifier
-- recognition precedes operators for the alphabetic characters in this list.
isOperatorCharacter :: Char -> Bool
isOperatorCharacter c = c `elem`
  (":!#$%&*+./<=>?@\\^|-~" ++ "•§≠∑®†ø©˙∆˚¬…æ≈ç√∫≤≥÷¿˘¯˜◊∏ˇ‰Œ±·°‡›‹€" ++
   "∘∧∨⊕×⊗∈∉⊂⊃⊆⊇∪∩⊥⊤≡≅≃⟹⊸▷◁⊞⊟⊠⟨⟩↦⇒⇐⇔←→↔≫⋙⋘")

lexSnapshot :: SyntaxControl -> DocumentSnapshot -> IO (Either SyntaxStop TokenStream)
lexSnapshot control snapshot = try $ do
  when (B.length bytes > syntaxByteLimit (controlLimits control)) $
    checkpoint control ByteWork (B.length bytes)
  go 0 0 [] []
  where
    bytes = snapshotBytes snapshot
    size = B.length bytes
    domain = domainOf snapshot
    spelling start end = T.unpack (TE.decodeUtf8 (B.take (end-start) (B.drop start bytes)))
    starts offset text = B.isPrefixOf (TE.encodeUtf8 (T.pack text)) (B.drop offset bytes)
    token ordinal kind start end = SyntaxToken (TokenId (domain, ordinal)) kind (ByteRange start end) Physical
    issue start end code kind message = SyntaxDiagnostic code
      (DocumentSpan (snapshotDocumentId snapshot) (snapshotRevision snapshot) (ByteRange start end))
      [] kind message NoRecovery Nothing
    scan predicate = loop (0 :: Int)
      where
        loop !count !offset = do
          when (count `mod` 1024 == 0) (checkpoint control GrammarWork (if count == 0 then 1 else 1024))
          case scalar bytes offset of
            Just (c, width) | predicate c -> loop (count + 1) (offset + width)
            _ -> pure offset
    go !offset !ordinal reversed diagnostics = do
      checkpoint control TokenWork 1
      if offset == size then pure $ TokenStream snapshot
        (V.fromList (reverse (token ordinal EndOfFile size size : reversed))) (reverse diagnostics)
      else do
        (kind, end, problems) <- lexOne offset
        checkpoint control ByteWork (end - offset)
        mapM_ (const (checkpoint control RecoveryWork 1)) problems
        go end (ordinal+1) (token ordinal kind offset end : reversed) (reverse problems ++ diagnostics)
    lexOne offset = case scalar bytes offset of
      Nothing -> pure (InvalidToken, offset+1,
        [issue offset (offset+1) "TLC-SOURCE-0013" InvalidToken "malformed UTF-8 source byte"])
      Just (c, width)
        | isSpace c -> do end <- scan isSpace offset; pure (Whitespace, end, [])
        | starts offset "//" -> do
            end <- scan (\x -> x /= '\n' && x /= '\r') (offset+2)
            pure (if starts offset "///" then DocumentationComment else LineComment, end, [])
        | starts offset "/*" -> block offset (offset+2) 0
        | c == '∀' || c == '∃' -> pure (Keyword [c], offset+width, [])
        | isLetter c || c == '_' -> do
            end0 <- scan (\x -> isAlphaNum x || x `elem` "_'") (offset+width)
            let end = if starts end0 "#" then end0+1 else end0
                name = spelling offset end
            pure (if name `elem` reservedWords then Keyword name else Identifier, end, [])
        | isDigit c && c <= '9' -> number offset
        | c == '"' || c == '\'' -> quoted offset c (offset+width) 0 Nothing
        | c `elem` "(){}[],;" -> pure (Symbol [c], offset+width, [])
        | isOperatorCharacter c -> do
            end <- scan isOperatorCharacter offset
            let text = spelling offset end
            pure (if text `elem` ["=", ".", "..", ":", "->", "=>", "|", "?", "<:", "===", "==>", "<-"]
              then Symbol text else Operator, end, [])
        | otherwise -> pure (InvalidToken, offset+width,
            [issue offset (offset+width) "TLC-LEX-0001" InvalidToken "unexpected source character"])
    block start initial _ = do
      work <- readSyntaxWork control
      let remaining = syntaxRecoveryLimit (controlLimits control) - workRecoveries work
          loop !offset !count !errorCount problems = do
            when (count `mod` 1024 == 0) (checkpoint control GrammarWork (if count == 0 then 1 else 1024))
            if offset >= size then pure (InvalidToken, size, reverse problems ++
              [issue start size "TLC-LEX-0001" InvalidToken "unterminated block comment"])
            else if starts offset "*/" then pure (BlockComment, offset+2, reverse problems)
            else case scalar bytes offset of
              Nothing -> do
                when (errorCount >= remaining) (throwIO
                  (SyntaxResourceLimit "recovery" (syntaxRecoveryLimit (controlLimits control))))
                loop (offset+1) (count+1) (errorCount+1)
                  (issue offset (offset+1) "TLC-SOURCE-0013" InvalidToken "malformed UTF-8 in comment":problems)
              Just (_, width) -> loop (offset+width) (count+1) errorCount problems
      loop initial 0 0 []
    number start = do
      let decimal x = x >= '0' && x <= '9'
      if starts start "0x" || starts start "0X" || starts start "0o" || starts start "0O" then do
        let hexadecimal = starts start "0x" || starts start "0X"
        end <- scan (if hexadecimal then isHexDigit else (\x -> x >= '0' && x <= '7')) (start+2)
        pure (if end == start+2 then InvalidToken else IntegerLiteral, end,
          [issue start end "TLC-LEX-0001" InvalidToken "numeric base prefix requires digits" | end == start+2])
      else do
        wholeEnd <- scan decimal start
        fractionEnd <- if starts wholeEnd "." && maybe False (decimal . fst) (scalar bytes (wholeEnd+1))
          then scan decimal (wholeEnd+1) else pure wholeEnd
        let hasExponent = starts fractionEnd "e" || starts fractionEnd "E"
        end <- if hasExponent then do
          let begin = fractionEnd+1
              digitsStart = if starts begin "+" || starts begin "-" then begin+1 else begin
          scan decimal digitsStart
          else pure fractionEnd
        let missingExponent = hasExponent && (end == fractionEnd+1 ||
              (end == fractionEnd+2 && (starts (fractionEnd+1) "+" || starts (fractionEnd+1) "-")))
        pure (if missingExponent then InvalidToken else if end > wholeEnd then FloatingLiteral else IntegerLiteral, end,
          [issue start end "TLC-LEX-0001" InvalidToken "floating exponent requires digits" | missingExponent])
    quoted start delimiter !offset !characters problem = do
      when (characters `mod` 1024 == 0) (checkpoint control GrammarWork (if characters == 0 then 1 else 1024))
      let finish end failure =
            let finalProblem = case failure of
                  Just message -> Just message
                  Nothing | delimiter == '\'' && characters /= 1 -> Just "character literal requires exactly one Unicode scalar"
                  Nothing -> Nothing
                kind = if delimiter == '\'' then CharacterLiteral else StringLiteral
            in pure (if finalProblem == Nothing then kind else InvalidToken, end,
                 maybe [] (\message -> [issue start end "TLC-LEX-0001" kind message]) finalProblem)
      if offset >= size then finish size (Just "unterminated literal")
      else case scalar bytes offset of
        Nothing -> pure (InvalidToken, offset+1,
          [issue offset (offset+1) "TLC-SOURCE-0013" InvalidToken "malformed UTF-8 in literal"])
        Just (c, width)
          | c == delimiter -> finish (offset+width) problem
          | c == '\n' || c == '\r' -> finish offset (Just "literal line break")
          | c == '\\' -> do
              (end, failure) <- escape (offset+1)
              quoted start delimiter end (characters+1) (firstProblem problem failure)
          | isControl c -> quoted start delimiter (offset+width) (characters+1) (Just "unescaped control character")
          | otherwise -> quoted start delimiter (offset+width) (characters+1) problem
    escape offset = case scalar bytes offset of
      Nothing -> pure (min size (offset+1), Just "incomplete escape")
      Just (c, width)
        | c `elem` "\\\"'0nrt" -> pure (offset+width, Nothing)
        | c == 'u' && starts (offset+width) "{" -> do
            let begin = offset+width+1
            end <- scan isHexDigit begin
            let digits = spelling begin end
                closed = starts end "}"
                valid = not (null digits) && length digits <= 6 && closed &&
                  case readHex digits of
                    [(value, "")] -> value <= (0x10ffff :: Int) && not (value >= 0xd800 && value <= 0xdfff)
                    _ -> False
            pure (if closed then end+1 else end, if valid then Nothing else Just "invalid Unicode scalar escape")
        | otherwise -> pure (offset+width, Just "unknown literal escape")

firstProblem :: Maybe a -> Maybe a -> Maybe a
firstProblem (Just x) _ = Just x
firstProblem Nothing y = y

-- A validated scalar and its physical UTF-8 width; malformed bytes consume one
-- byte in the caller, so every byte remains represented even on invalid input.
scalar :: B.ByteString -> Int -> Maybe (Char, Int)
scalar bytes offset
  | offset >= B.length bytes = Nothing
  | first < 0x80 = Just (chr first, 1)
  | first >= 0xc2 && first <= 0xdf = decode 2 0x1f 0x80
  | first >= 0xe0 && first <= 0xef = decode 3 0x0f 0x800
  | first >= 0xf0 && first <= 0xf4 = decode 4 0x07 0x10000
  | otherwise = Nothing
  where
    first = fromIntegral (B.index bytes offset) :: Int
    decode width mask minimumValue
      | offset+width > B.length bytes = Nothing
      | otherwise =
          let rest = [fromIntegral (B.index bytes (offset+i)) :: Int | i <- [1..width-1]]
              value = foldl (\acc next -> (acc `shiftL` 6) .|. (next .&. 0x3f)) (first .&. mask) rest
          in if all (\b -> b >= 0x80 && b <= 0xbf) rest && value >= minimumValue && value <= 0x10ffff &&
                not (value >= 0xd800 && value <= 0xdfff)
             then Just (chr value, width) else Nothing
