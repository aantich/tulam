{-# LANGUAGE OverloadedStrings #-}
module Lexer where

-- import Text.Parsec.String (Parser)
-- import Text.Parsec.Language (emptyDef)
import Text.Parsec.Prim (many)
import Text.Parsec

import Text.Parsec.Token as Tok

import State

import Data.Char (chr, isControl, ord)
import Data.Text as L
import Numeric (readHex)

-- our parser's user state - remember that parser is ParsecT s u m a
-- and Parsec is ParsecT s u Identity, so we are making u = ParserState
data ParserState = ParserState {
    -- count :: Int,
    parserLog :: [String],
    -- when we are parsing a function, store current arity here - needed for error messages while parsing, e.g. with pattern match mismatch etc.
    currentArity :: !Int,
    currentLambdaName :: Text
} deriving Show

initialParserState = ParserState {
    -- count = 0,
    parserLog = [],
    currentArity = 0,
    currentLambdaName = ""
} 

setCurrentLambdaName :: Text -> Parser ()
setCurrentLambdaName a = modifyState (\s -> s {currentLambdaName = a})
getCurrentLambdaName :: Parser Text
getCurrentLambdaName = getState >>= pure . currentLambdaName

setCurrentArity :: Int -> Parser ()
setCurrentArity a = modifyState (\s -> s {currentArity = a})
getCurrentArity :: Parser Int
getCurrentArity = getState >>= pure . currentArity

addParserLog :: String -> ParserState -> ParserState
addParserLog s ps = ps { parserLog = s : (parserLog ps) }

type Parser = ParsecT Text ParserState IntState
type LanguageDefIS st = Tok.GenLanguageDef Text st IntState
type TokenParserIS st = Tok.GenTokenParser Text st IntState

emptyDef   :: LanguageDefIS st
emptyDef    = Tok.LanguageDef
            { commentStart   = "/*"
            , commentEnd     = "*/"
            , commentLine    = "//"
            , nestedComments = False
            , identStart     = letter <|> char '_'
            , identLetter    = alphaNum <|> oneOf "_'#"
            , opStart        = opLetter emptyDef
            , opLetter       = oneOf (":!#$%&*+./<=>?@\\^|-~"
                                  ++ "•§≠∑®†ø©˙∆˚¬…æ≈ç√∫≤≥÷¿˘¯˜◊∏ˇ‰Œ±·°‡›‹€"  -- original unicode
                                  ++ "∘∧∨⊕×⊗∈∉⊂⊃⊆⊇∪∩⊥⊤≡≅≃⟹⊸▷◁⊞⊟⊠⟨⟩↦⇒⇐⇔←→↔"  -- math/logic/category operators
                                  ++ "≫⋙⋘") -- categorical unicode: ≫ (bind/seq), ⋙⋘ (category compose)
            , reservedOpNames= []
            , reservedNames  = []
            , caseSensitive  = True
            }


lexer :: TokenParserIS ParserState
lexer = Tok.makeTokenParser style
    where
    ops = [";","=",",",".","..",":", "->", "=>", "|", "?", "<:", "===", "==>", "<-"]
    names = ["type","function","if","then","else","in","action","structure","instance",
            "let", "where", "∃", "∀", "exists", "forall", "record",
            "algebra", "trait", "morphism", "bridge", "law", "extends", "requires",
            "value", "primitive", "intrinsic",
            "repr", "invariant", "as", "default",
            "match", "fn",
            "module", "import", "open", "export", "private", "opaque", "hiding",
            "target", "extern",
            "effect", "handler", "handle",
            "derive", "deriving",
            "class", "abstract", "sealed", "implements", "override", "final", "static", "super",
            "infixl", "infixr", "infix",
            "unpack"]
    style = emptyDef {
                Tok.commentStart   = "/*"
                , Tok.commentEnd     = "*/"
                , Tok.commentLine = "//"
                , Tok.reservedOpNames = ops
                , Tok.reservedNames = names
                }

integer    = Tok.natural lexer -- ATTN!!! changed here because integer screws up '-' and '+' binary operators!!! Now it's unclear what to do with '-' unary.
float      = Tok.float lexer
braces     = Tok.braces lexer
parens     = Tok.parens lexer
angles     = Tok.angles lexer -- added to parse vectors <1,2,3>
brackets   = Tok.brackets lexer
commaSep   = Tok.commaSep lexer
semiSep    = Tok.semiSep lexer
identifier = Tok.identifier lexer
whitespace = Tok.whiteSpace lexer
reserved   = Tok.reserved lexer
reservedOp = Tok.reservedOp lexer
stringLit  = Tok.lexeme lexer $ between (char '"') (char '"')
    (many (literalCharacter '"'))
charLit    = Tok.lexeme lexer $ between (char '\'') (char '\'')
    (literalCharacter '\'')
symbol     = Tok.symbol lexer
operator   = Tok.operator lexer

-- | Tulam has one closed escape grammar for Char and String. In particular,
-- Unicode escapes denote scalar values rather than arbitrary 21-bit integers.
literalCharacter :: Char -> Parser Char
literalCharacter delimiter = escapedCharacter <|> rawCharacter
  where
    rawCharacter = satisfy $ \c ->
      c /= delimiter && c /= '\\' && c /= '\n' && c /= '\r'
        && not (isControl c) && isUnicodeScalar (ord c)

escapedCharacter :: Parser Char
escapedCharacter = char '\\' *> choice
    [ char '\\' *> pure '\\'
    , char '"' *> pure '"'
    , char '\'' *> pure '\''
    , char '0' *> pure '\0'
    , char 'n' *> pure '\n'
    , char 'r' *> pure '\r'
    , char 't' *> pure '\t'
    , unicodeScalarEscape
    ] <?> "Tulam escape (\\\\, \", \\', \\0, \\n, \\r, \\t, or \\u{HEX})"

unicodeScalarEscape :: Parser Char
unicodeScalarEscape = do
    _ <- char 'u'
    _ <- char '{'
    digits <- many1 hexDigit
    _ <- char '}'
    if Prelude.length digits > 6
      then fail "Unicode scalar escape has more than six hexadecimal digits"
      else case readHex digits of
        [(codePoint, "")]
          | isUnicodeScalar codePoint -> pure (chr codePoint)
          | otherwise -> fail "Unicode scalar escape is outside the scalar range"
        _ -> fail "malformed Unicode scalar escape"

isUnicodeScalar :: Int -> Bool
isUnicodeScalar codePoint =
    codePoint >= 0 && codePoint <= 0x10FFFF
      && not (codePoint >= 0xD800 && codePoint <= 0xDFFF)
