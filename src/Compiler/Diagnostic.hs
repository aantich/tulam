{-# LANGUAGE RecordWildCards #-}

module Compiler.Diagnostic
  ( Diagnostic(..)
  , DiagnosticSeverity(..)
  , DiagnosticCategory(..)
  , SourceLabel(..)
  , FixApplicability(..)
  , FixIt(..)
  , DiagnosticDetail(..)
  , MessageFormat(..)
  , ColorMode(..)
  , RemarkLevel(..)
  , RenderOptions(..)
  , CompilerEvent(..)
  , EventKind(..)
  , defaultRenderOptions
  , mkDiagnostic
  , mkLegacyDiagnostic
  , withSeverity
  , withCode
  , withStage
  , addNote
  , addHelp
  , addLabel
  , addFix
  , addRelated
  , withTarget
  , renderDiagnostic
  , renderSARIF
  , renderCompilerEvent
  , diagnosticExplanations
  , explainDiagnosticCode
  , validateDiagnosticRegistry
  , jsonEscape
  ) where

import Compiler.Source
import Compiler.Stage
import Data.Char (isDigit, isUpper, ord)
import Data.List (intercalate, nub)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)

data DiagnosticSeverity
  = SeverityError | SeverityWarning | SeverityAdvice | SeverityNote
  | SeverityRemark | SeverityDebug | SeverityTrace
  deriving (Show, Eq, Ord, Enum, Bounded)

data DiagnosticCategory
  = SyntaxDiagnostic | StaticDiagnostic | SafetyDiagnostic
  | OptimizationDiagnostic | TargetDiagnostic | RuntimeDiagnostic
  | ToolchainDiagnostic | InternalDiagnostic | GeneralDiagnostic
  deriving (Show, Eq, Ord)

data SourceLabel = SourceLabel
  { labelSpan :: SourceSpan
  , labelText :: String
  } deriving (Show, Eq)

data FixApplicability = MachineApplicable | MaybeApplicable | ManualFix
  deriving (Show, Eq, Ord)

data FixIt = FixIt
  { fixSpan :: SourceSpan
  , fixReplacement :: String
  , fixDescription :: String
  , fixApplicability :: FixApplicability
  } deriving (Show, Eq)

-- | Structured payload stored by the existing logger. The first four fields
-- retain the old selector API while the rest form the compiler-wide contract.
data Diagnostic = Diagnostic
  { linePos :: !Int
  , colPos :: !Int
  , filename :: FilePath
  , message :: String
  , diagnosticCode :: String
  , diagnosticSeverity :: DiagnosticSeverity
  , diagnosticStage :: StageId
  , diagnosticCategory :: DiagnosticCategory
  , diagnosticTitle :: String
  , diagnosticPrimary :: Maybe SourceSpan
  , diagnosticLabels :: [SourceLabel]
  , diagnosticNotes :: [String]
  , diagnosticHelp :: [String]
  , diagnosticFixes :: [FixIt]
  , diagnosticRelated :: [Diagnostic]
  , diagnosticTarget :: Maybe String
  , diagnosticLegacy :: Bool
  } deriving (Show, Eq)

data DiagnosticDetail = DetailConcise | DetailNormal | DetailDetailed | DetailExplain
  deriving (Show, Eq, Ord)

data MessageFormat = FormatHuman | FormatShort | FormatJSONLines | FormatSARIF
  deriving (Show, Eq, Ord)

data ColorMode = ColorAuto | ColorAlways | ColorNever
  deriving (Show, Eq, Ord)

data RemarkLevel = RemarksOff | RemarksSummary | RemarksOptimization | RemarksMissed | RemarksAll
  deriving (Show, Eq, Ord)

data RenderOptions = RenderOptions
  { renderDetail :: DiagnosticDetail
  , renderFormat :: MessageFormat
  , renderColor :: Bool
  , renderContextLines :: Int
  , renderMaxRelated :: Int
  } deriving (Show, Eq)

defaultRenderOptions :: RenderOptions
defaultRenderOptions = RenderOptions DetailNormal FormatHuman True 1 8

data EventKind = EventProgress | EventPassStarted | EventPassFinished
  | EventArtifact | EventSummary | EventCache | EventTargetDecision
  deriving (Show, Eq, Ord)

data CompilerEvent = CompilerEvent
  { eventKind :: EventKind
  , eventStage :: StageId
  , eventName :: String
  , eventMessage :: String
  , eventDurationSeconds :: Maybe Double
  , eventFields :: [(String, String)]
  } deriving (Show, Eq)

mkDiagnostic :: String -> StageId -> DiagnosticSeverity -> DiagnosticCategory
             -> SourceInfo -> String -> String -> Diagnostic
mkDiagnostic code stage severity category si title body =
  let (ln, col, file) = case si of
        SourceInfo l c f _ -> (l, c, if null f then "<interactive>" else f)
        SourceInteractive -> (0, 0, "<interactive>")
  in Diagnostic ln col file body code severity stage category title
       (sourceInfoSpan si) [] [] [] [] [] Nothing False

-- | Transitional constructor. Prefixes emitted by existing passes are mapped
-- to stable stages and codes; producers can then migrate independently.
mkLegacyDiagnostic :: SourceInfo -> String -> Diagnostic
mkLegacyDiagnostic si body =
  let (stage, code, category) = classifyLegacy body
      title = legacyTitle body
  in (mkDiagnostic code stage SeverityError category si title body)
       { diagnosticLegacy = True }

withSeverity :: DiagnosticSeverity -> Diagnostic -> Diagnostic
withSeverity severity d = d { diagnosticSeverity = severity }

withCode :: String -> Diagnostic -> Diagnostic
withCode code d = d { diagnosticCode = code, diagnosticLegacy = False }

withStage :: StageId -> Diagnostic -> Diagnostic
withStage stage d = d { diagnosticStage = stage, diagnosticLegacy = False }

addNote :: String -> Diagnostic -> Diagnostic
addNote note d = d { diagnosticNotes = diagnosticNotes d ++ [note] }

addHelp :: String -> Diagnostic -> Diagnostic
addHelp help d = d { diagnosticHelp = diagnosticHelp d ++ [help] }

addLabel :: SourceSpan -> String -> Diagnostic -> Diagnostic
addLabel span' label d = d { diagnosticLabels = diagnosticLabels d ++ [SourceLabel span' label] }

addFix :: FixIt -> Diagnostic -> Diagnostic
addFix fix d = d { diagnosticFixes = diagnosticFixes d ++ [fix] }

addRelated :: Diagnostic -> Diagnostic -> Diagnostic
addRelated related d = d { diagnosticRelated = diagnosticRelated d ++ [related] }

withTarget :: String -> Diagnostic -> Diagnostic
withTarget target d = d { diagnosticTarget = Just target }

renderDiagnostic :: RenderOptions -> Maybe Text -> Diagnostic -> String
renderDiagnostic opts source d = case renderFormat opts of
  FormatHuman -> renderHuman opts source d
  FormatShort -> renderShort d
  FormatJSONLines -> renderJSON d
  FormatSARIF -> renderSARIF [d]

renderCompilerEvent :: RenderOptions -> CompilerEvent -> String
renderCompilerEvent opts CompilerEvent{..} = case renderFormat opts of
  FormatJSONLines -> "{" ++ intercalate ","
    [ field "kind" "event", field "event" (eventKindName eventKind)
    , field "stage" (unStageId eventStage), field "name" eventName
    , field "message" eventMessage
    , maybeRawField "durationSeconds" (show <$> eventDurationSeconds)
    , objectField "fields" eventFields ] ++ "}"
  FormatSARIF -> ""
  _ -> let timing = maybe "" (\s -> " (" ++ showMillis s ++ ")") eventDurationSeconds
           header = colorize opts "36" ("[" ++ unStageId eventStage ++ "]")
             ++ " " ++ eventMessage ++ timing
           details
             | renderDetail opts < DetailDetailed = []
             | otherwise = ("event", eventKindName eventKind)
                 : ("name", eventName) : eventFields
       in intercalate "\n" (header : ["  " ++ key ++ ": " ++ value | (key, value) <- details])

renderHuman :: RenderOptions -> Maybe Text -> Diagnostic -> String
renderHuman opts source d
  | renderDetail opts == DetailConcise = concise
  | otherwise = intercalate "\n" $
  [header]
  ++ sourceBlock
  ++ bodyLines
  ++ normalLines
  ++ detailedLines
  ++ explainLines
  ++ relatedLines
  where
    sev = severityName (diagnosticSeverity d)
    sevColor = severityColor (diagnosticSeverity d)
    location = diagnosticLocation d
    header = location ++ colorize opts sevColor sev
      ++ colorize opts "2" ("[" ++ diagnosticCode d ++ "]")
      ++ " " ++ diagnosticTitle d
      ++ colorize opts "34" (" (" ++ unStageId (diagnosticStage d) ++ ")")
    concise = location ++ colorize opts sevColor sev
      ++ colorize opts "2" ("[" ++ diagnosticCode d ++ "]")
      ++ " " ++ diagnosticTitle d
      ++ if null (message d) || message d == diagnosticTitle d
           then "" else ": " ++ oneLine (message d)
    sourceBlock = case (renderDetail opts, source, diagnosticPrimary d) of
      (DetailConcise, _, _) -> []
      (_, Just src, Just span') -> renderSource opts src span'
      _ -> []
    bodyLines = if null (message d) || message d == diagnosticTitle d
      then [] else map ("  " ++) (lines (message d))
    normalLines = map ("  help: " ++) (take 1 (diagnosticHelp d))
    detailedLines
      | renderDetail opts < DetailDetailed = []
      | otherwise = map renderLabel (diagnosticLabels d)
          ++ map ("  note: " ++) (diagnosticNotes d)
          ++ map ("  help: " ++) (drop 1 (diagnosticHelp d))
          ++ map renderFix (diagnosticFixes d)
          ++ maybe [] (\t -> ["  target: " ++ t]) (diagnosticTarget d)
    explainLines
      | renderDetail opts < DetailExplain = []
      | otherwise = maybe [] (map ("  explanation: " ++) . lines)
          (explainDiagnosticCode (diagnosticCode d))
    relatedLines = concatMap (map ("  related: " ++) . lines . renderShort)
      (take (renderMaxRelated opts) (diagnosticRelated d))

renderShort :: Diagnostic -> String
renderShort d = diagnosticLocation d ++ severityName (diagnosticSeverity d)
  ++ "[" ++ diagnosticCode d ++ "] " ++ diagnosticTitle d
  ++ if null (message d) || message d == diagnosticTitle d then "" else ": " ++ oneLine (message d)

renderSource :: RenderOptions -> Text -> SourceSpan -> [String]
renderSource opts src SourceSpan{..} =
  let allLines = T.lines src
      SourcePosition startLine startCol = spanStart
      SourcePosition endLine endCol = spanEnd
      wanted = max 1 startLine
      fromLine = max 1 (wanted - renderContextLines opts)
      toLine = min (length allLines) (max wanted endLine + renderContextLines opts)
      width = length (show toLine)
      shown = [ pad width (show n) ++ " | " ++ T.unpack (allLines !! (n - 1))
              | n <- [fromLine..toLine], n > 0, n <= length allLines ]
      caretWidth = if endLine == startLine then max 1 (endCol - startCol) else 1
      caret = replicate width ' ' ++ " | " ++ replicate (max 0 (startCol - 1)) ' '
                ++ colorize opts "32;1" (replicate caretWidth '^')
  in (replicate width ' ' ++ " |") : shown ++ [caret]

renderFix :: FixIt -> String
renderFix FixIt{..} = "  fix: " ++ fixDescription ++ " at "
  ++ renderSpanLocation fixSpan ++ " -> " ++ show fixReplacement

renderLabel :: SourceLabel -> String
renderLabel SourceLabel{..} = "  label: " ++ renderSpanLocation labelSpan ++ ": " ++ labelText

renderSpanLocation :: SourceSpan -> String
renderSpanLocation SourceSpan{..} =
  let SourcePosition line column = spanStart
  in spanFile ++ ":" ++ show line ++ ":" ++ show column

diagnosticLocation :: Diagnostic -> String
diagnosticLocation d
  | linePos d > 0 = filename d ++ ":" ++ show (linePos d) ++ ":" ++ show (colPos d) ++ ": "
  | filename d /= "<interactive>" && not (null (filename d)) = filename d ++ ": "
  | otherwise = ""

severityName :: DiagnosticSeverity -> String
severityName SeverityError = "error"
severityName SeverityWarning = "warning"
severityName SeverityAdvice = "advice"
severityName SeverityNote = "note"
severityName SeverityRemark = "remark"
severityName SeverityDebug = "debug"
severityName SeverityTrace = "trace"

severityColor :: DiagnosticSeverity -> String
severityColor SeverityError = "31;1"
severityColor SeverityWarning = "33;1"
severityColor SeverityAdvice = "36;1"
severityColor SeverityNote = "34;1"
severityColor SeverityRemark = "32;1"
severityColor SeverityDebug = "37;1"
severityColor SeverityTrace = "90"

colorize :: RenderOptions -> String -> String -> String
colorize opts code value
  | renderColor opts = "\ESC[" ++ code ++ "m" ++ value ++ "\ESC[0m"
  | otherwise = value

renderJSON :: Diagnostic -> String
renderJSON d = "{" ++ intercalate ","
  [ field "kind" "diagnostic", field "code" (diagnosticCode d)
  , field "severity" (severityName (diagnosticSeverity d))
  , field "stage" (unStageId (diagnosticStage d))
  , field "title" (diagnosticTitle d), field "message" (message d)
  , field "category" (categoryName (diagnosticCategory d))
  , field "file" (filename d), numberField "line" (linePos d), numberField "column" (colPos d)
  , rawField "primary" (maybe "null" renderSpanJSON (diagnosticPrimary d))
  , rawArrayField "labels" (map renderLabelJSON (diagnosticLabels d))
  , arrayField "notes" (diagnosticNotes d), arrayField "help" (diagnosticHelp d)
  , rawArrayField "fixes" (map renderFixJSON (diagnosticFixes d))
  , rawArrayField "related" (map renderJSON (diagnosticRelated d))
  , maybeField "target" (diagnosticTarget d)
  , boolField "legacy" (diagnosticLegacy d)
  ] ++ "}"

renderSARIFResult :: Diagnostic -> String
renderSARIFResult d = "{" ++ intercalate ","
  [ field "ruleId" (diagnosticCode d)
  , field "level" (sarifLevel (diagnosticSeverity d))
  , "\"message\":{" ++ field "text" (diagnosticTitle d ++ ": " ++ oneLine (message d)) ++ "}"
  , "\"locations\":[{\"physicalLocation\":{\"artifactLocation\":{" ++ field "uri" (filename d)
      ++ "},\"region\":{" ++ numberField "startLine" (max 1 (linePos d)) ++ ","
      ++ numberField "startColumn" (max 1 (colPos d)) ++ "}}}]"
  , "\"properties\":{" ++ field "stage" (unStageId (diagnosticStage d)) ++ ","
      ++ field "category" (categoryName (diagnosticCategory d))
      ++ maybe "" (\target -> "," ++ field "target" target) (diagnosticTarget d) ++ "}"
  , "\"fixes\":[" ++ intercalate "," (map renderSARIFFix (diagnosticFixes d)) ++ "]"
  ] ++ "}"

-- | Complete SARIF 2.1.0 document. Batch sinks aggregate all diagnostics in a
-- flush so machine consumers never receive a stream of partial SARIF objects.
renderSARIF :: [Diagnostic] -> String
renderSARIF diagnostics =
  "{\"version\":\"2.1.0\",\"$schema\":\"https://json.schemastore.org/sarif-2.1.0.json\","
    ++ "\"runs\":[{\"tool\":{\"driver\":{\"name\":\"tulam\",\"rules\":["
    ++ intercalate "," (map renderRule (nub (map diagnosticCode diagnostics)))
    ++ "]}},\"results\":[" ++ intercalate "," (map renderSARIFResult diagnostics) ++ "]}]}"

sarifLevel :: DiagnosticSeverity -> String
sarifLevel SeverityError = "error"
sarifLevel SeverityWarning = "warning"
sarifLevel _ = "note"

renderRule :: String -> String
renderRule code = "{" ++ intercalate ","
  [ field "id" code
  , "\"shortDescription\":{" ++ field "text" code ++ "}"
  , "\"fullDescription\":{" ++ field "text" (maybe code id (explainDiagnosticCode code)) ++ "}"
  ] ++ "}"

renderSARIFFix :: FixIt -> String
renderSARIFFix FixIt{..} = "{\"description\":{" ++ field "text" fixDescription
  ++ "},\"artifactChanges\":[{\"artifactLocation\":{" ++ field "uri" (spanFile fixSpan)
  ++ "},\"replacements\":[{\"deletedRegion\":" ++ renderRegionJSON fixSpan
  ++ ",\"insertedContent\":{" ++ field "text" fixReplacement ++ "}}]}]}"

renderSpanJSON :: SourceSpan -> String
renderSpanJSON span' = "{" ++ field "file" (spanFile span') ++ ","
  ++ rawField "start" (renderPositionJSON (spanStart span')) ++ ","
  ++ rawField "end" (renderPositionJSON (spanEnd span')) ++ "}"

renderRegionJSON :: SourceSpan -> String
renderRegionJSON SourceSpan{..} = "{" ++ intercalate ","
  [ numberField "startLine" (sourcePosLine spanStart)
  , numberField "startColumn" (sourcePosColumn spanStart)
  , numberField "endLine" (sourcePosLine spanEnd)
  , numberField "endColumn" (sourcePosColumn spanEnd) ] ++ "}"

renderPositionJSON :: SourcePosition -> String
renderPositionJSON SourcePosition{..} = "{" ++ numberField "line" sourcePosLine
  ++ "," ++ numberField "column" sourcePosColumn ++ "}"

renderLabelJSON :: SourceLabel -> String
renderLabelJSON SourceLabel{..} = "{" ++ field "message" labelText ++ ","
  ++ rawField "span" (renderSpanJSON labelSpan) ++ "}"

renderFixJSON :: FixIt -> String
renderFixJSON FixIt{..} = "{" ++ intercalate ","
  [ field "description" fixDescription, field "replacement" fixReplacement
  , field "applicability" (applicabilityName fixApplicability)
  , rawField "span" (renderSpanJSON fixSpan) ] ++ "}"

field :: String -> String -> String
field key value = "\"" ++ jsonEscape key ++ "\":\"" ++ jsonEscape value ++ "\""

numberField :: String -> Int -> String
numberField key value = "\"" ++ jsonEscape key ++ "\":" ++ show value

boolField :: String -> Bool -> String
boolField key value = "\"" ++ jsonEscape key ++ "\":" ++ if value then "true" else "false"

rawField :: String -> String -> String
rawField key value = "\"" ++ jsonEscape key ++ "\":" ++ value

maybeField :: String -> Maybe String -> String
maybeField key = maybe (rawField key "null") (field key)

maybeRawField :: String -> Maybe String -> String
maybeRawField key = maybe (rawField key "null") (rawField key)

arrayField :: String -> [String] -> String
arrayField key values = "\"" ++ jsonEscape key ++ "\":["
  ++ intercalate "," ["\"" ++ jsonEscape value ++ "\"" | value <- values] ++ "]"

rawArrayField :: String -> [String] -> String
rawArrayField key values = "\"" ++ jsonEscape key ++ "\":[" ++ intercalate "," values ++ "]"

objectField :: String -> [(String, String)] -> String
objectField key values = rawField key ("{" ++ intercalate "," [field k v | (k, v) <- values] ++ "}")

categoryName :: DiagnosticCategory -> String
categoryName = map lower . dropSuffix "Diagnostic" . show
  where
    lower c | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
            | otherwise = c
    dropSuffix suffix value = reverse (drop (length suffix) (reverse value))

applicabilityName :: FixApplicability -> String
applicabilityName MachineApplicable = "machine-applicable"
applicabilityName MaybeApplicable = "maybe-applicable"
applicabilityName ManualFix = "manual"

jsonEscape :: String -> String
jsonEscape = concatMap escape
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '\b' = "\\b"
    escape '\f' = "\\f"
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape '\t' = "\\t"
    escape c | ord c < 0x20 = "\\u" ++ zeroPad 4 (showHex (ord c) "")
             | otherwise = [c]

    zeroPad width value =
      replicate (max 0 (width - length value)) '0' ++ value

eventKindName :: EventKind -> String
eventKindName event = case drop 5 (show event) of
  [] -> "event"
  first:rest -> lower first : concatMap kebab rest
  where
    kebab c | c >= 'A' && c <= 'Z' = ['-', lower c]
            | otherwise = [c]
    lower c | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
            | otherwise = c

showMillis :: Double -> String
showMillis seconds = show (round (seconds * 1000) :: Int) ++ " ms"

oneLine :: String -> String
oneLine = unwords . words

pad :: Int -> String -> String
pad width value = replicate (max 0 (width - length value)) ' ' ++ value

legacyTitle :: String -> String
legacyTitle body = case filter (not . null) (lines body) of
  [] -> "compiler diagnostic"
  first:_ -> take 100 (dropPrefix first)
  where
    dropPrefix ('[':xs) = case dropWhile (/= ']') xs of
      ']':' ':rest -> rest
      _ -> '[':xs
    dropPrefix xs = xs

classifyLegacy :: String -> (StageId, String, DiagnosticCategory)
classifyLegacy body
  | tagged "TC" || tagged "Type" = (stageTypeCheck, "TLC-TYPE-0001", StaticDiagnostic)
  | tagged "Env" = (stageEnvironment, "TLC-ENV-0001", StaticDiagnostic)
  | tagged "sealed" || tagged "coverage" || tagged "positivity" || tagged "termination" =
      (stageSafety, "TLC-SAFE-0001", SafetyDiagnostic)
  | tagged "CLM" = (stageCLM, "TLC-CLM-0001", StaticDiagnostic)
  | tagged "mono" = (stageMonomorphization, "TLC-MONO-0001", StaticDiagnostic)
  | otherwise = (stageInternal, "TLC-LEGACY-0001", GeneralDiagnostic)
  where tagged tag = ("[" ++ tag ++ "]") `prefixOf` body
        prefixOf prefix value = take (length prefix) value == prefix

diagnosticExplanations :: [(String, String)]
diagnosticExplanations =
  [ ("TLC-CLI-0001", "The command line or shell command is malformed. The diagnostic help lists the accepted form.")
  , ("TLC-PROJECT-0001", "No project manifest was found at the requested path or in any parent directory.")
  , ("TLC-PROJECT-0002", "Compiler resources could not be located. Configure TULAM_HOME to identify the installation prefix.")
  , ("TLC-PROJECT-0003", "The project manifest is not syntactically valid Tulam.")
  , ("TLC-PROJECT-0004", "The normalized project value does not satisfy the compiler-shipped Tulam.Build.V1 schema.")
  , ("TLC-PROJECT-0005", "The project manifest does not have the required isolated Project module shape.")
  , ("TLC-PROJECT-0006", "A project manifest attempted an effect, intrinsic, target operation, or another forbidden build-time capability.")
  , ("TLC-PROJECT-0007", "Restricted project-manifest evaluation failed or exceeded its deterministic resource budget.")
  , ("TLC-PROJECT-0008", "The manifest's project value cannot be decoded as the versioned project schema.")
  , ("TLC-PROJECT-0009", "Project data violates a schema invariant such as uniqueness, path containment, or product shape.")
  , ("TLC-PROJECT-0010", "The requested product or profile is not declared by this project.")
  , ("TLC-PROJECT-0011", "A declared local or pinned dependency could not be acquired or opened.")
  , ("TLC-PROJECT-0012", "A pinned dependency does not identify one exact immutable Git commit.")
  , ("TLC-PROJECT-0013", "The lockfile is missing, stale, malformed, or inconsistent with the resolved dependency graph.")
  , ("TLC-PROJECT-0014", "A product source root is missing, unreadable, or outside its owning project.")
  , ("TLC-PROJECT-0015", "A source file's declared module does not match its source-root-relative path.")
  , ("TLC-PROJECT-0016", "Two project or dependency source files declare the same canonical module name.")
  , ("TLC-PROJECT-0017", "A module imports a missing module or a module from an undeclared direct dependency.")
  , ("TLC-PROJECT-0018", "The project dependency or source-module graph contains a cycle.")
  , ("TLC-PROJECT-0019", "The selected product entry module or entry definition does not exist.")
  , ("TLC-PROJECT-0020", "The selected project target profile is not available in this compiler build.")
  , ("TLC-PROJECT-0021", "Standalone serialized Library artifacts require Phase 14; Library products can already be checked and consumed from source.")
  , ("TLC-SOURCE-0001", "The same logical document identity was planned or acquired more than once.")
  , ("TLC-SOURCE-0002", "A planned source document was not present in the acquired immutable input set.")
  , ("TLC-SOURCE-0003", "An acquired source document was not declared by the normalized project input plan.")
  , ("TLC-SOURCE-0004", "A requested document root was not present in the published source world.")
  , ("TLC-SOURCE-0005", "The acquired document revision did not match the revision selected by the input plan.")
  , ("TLC-SOURCE-0006", "The acquired document role did not match its planned project, dependency, library, provider, manifest, lock, or interactive role.")
  , ("TLC-SOURCE-0007", "More than one logical document claimed the same package-relative source identity.")
  , ("TLC-SOURCE-0008", "The same imported checked-interface identity appeared more than once.")
  , ("TLC-SOURCE-0009", "A document revision was negative or otherwise invalid for immutable publication.")
  , ("TLC-SOURCE-0010", "An imported interface envelope had an invalid format version, compiler ABI, package identity, or interface identity.")
  , ("TLC-SOURCE-0011", "A source provider could not acquire a stable exact byte snapshot for a planned document.")
  , ("TLC-SOURCE-0012", "The normalized input plan assigned more than one manifest snapshot to the same package identity.")
  , ("TLC-SOURCE-0013", "A source snapshot retained malformed UTF-8 bytes and could not cross the syntax decoding boundary.")
  , ("TLC-PARSE-0001", "The parser could not construct a surface-language term. Check the highlighted token and the expected grammar forms.")
  , ("TLC-LEX-0001", "A source character, comment, numeric literal, or character/string escape violates the lexical grammar.")
  , ("TLC-SYNTAX-0001", "A lossless syntax tree violates its revision, token coverage, identity, child-role, or strict-syntax invariant.")
  , ("TLC-SYNTAX-0002", "Syntax construction exceeded an explicit byte, token, node, work, recovery, or nesting budget.")
  , ("TLC-PIPE-0001", "Compilation was stopped because an earlier strict front-end stage reported an error.")
  , ("TLC-DRIVER-0002", "The configured diagnostic limit was reached. Increase it or use zero for an unlimited report.")
  , ("TLC-ENV-0001", "Environment construction found an invalid, missing, duplicate, or incoherent declaration relationship.")
  , ("TLC-ENV-0002", "An interactive expression could not be installed as a persistent top-level binding.")
  , ("TLC-TYPE-0001", "Static checking found an incompatibility between inferred and required program types.")
  , ("TLC-EVID-0001", "No coherent implicit evidence declaration satisfies a typed semantic obligation.")
  , ("TLC-EVID-0002", "Multiple equally specific implicit evidence declarations satisfy the same typed semantic obligation.")
  , ("TLC-EVID-0003", "Selected implicit evidence does not provide the method required by the typed semantic obligation.")
  , ("TLC-REPR-0001", "A representation declaration is missing one of its required conversion functions.")
  , ("TLC-REPR-0002", "The same semantic/storage representation edge was declared more than once.")
  , ("TLC-REPR-0003", "More than one representation was marked as the default in the same selection context.")
  , ("TLC-REPR-0004", "A representation conversion function does not match the declared semantic and storage endpoint types.")
  , ("TLC-REPR-0005", "A representation invariant does not accept the storage type and return Bool.")
  , ("TLC-REFLECT-0001", "Typed semantic reflection cannot expose the requested declaration because it is unknown, private, or opaque at this boundary.")
  , ("TLC-REFLECT-0002", "A compile-time type-code computation or DataCode transformation is malformed or does not match its declaration.")
  , ("TLC-DERIVE-0001", "An algebra-owned derive recipe rejected the target declaration or the declaration is not structurally eligible.")
  , ("TLC-DERIVE-0002", "Derivation could not resolve, infer, or validate a required evidence obligation.")
  , ("TLC-DERIVE-0003", "A derivation capability or structural-plan operation is malformed or survived compile-time recipe execution.")
  , ("TLC-EFFECT-0001", "An effect operation could not be resolved to one stable qualified declaration identity.")
  , ("TLC-EFFECT-0002", "An effect row is malformed, ambiguous, or loses a required residual effect.")
  , ("TLC-EFFECT-0003", "A handler does not implement its effect contract completely and with matching operation types.")
  , ("TLC-EFFECT-0004", "A scoped resumption violates its declared multiplicity, type, or lifetime.")
  , ("TLC-EFFECT-0005", "A handler return or finalization clause violates the lifecycle contract.")
  , ("TLC-EFFECT-0006", "An effect remains unhandled at a boundary whose type is observationally pure.")
  , ("TLC-SAFE-0001", "A structural safety pass rejected the declaration under its configured policy.")
  , ("TLC-ELAB-0001", "Typed elaboration could not produce a closed Stage-R program satisfying compiler invariants.")
  , ("TLC-MONO-0001", "Semantic dispatch could not be resolved into closed target-ready calls.")
  , ("TLC-CLM-0001", "CLM lowering encountered a node or residual dispatch that the selected target cannot execute.")
  , ("TLC-OPT-0001", "An optimization was applied; detailed output reports affected functions and size change.")
  , ("TLC-OPT-0002", "An enabled optimization found no eligible expression in the current module.")
  , ("TLC-OPT-0003", "Aggregate optimization statistics for the current module.")
  , ("TLC-TARGET-0001", "No registered target/backend satisfies the requested target name or capabilities.")
  , ("TLC-TARGET-0002", "Target planning found no reachable concrete function to compile for the requested entry point.")
  , ("TLC-TARGET-0003", "A reachable intrinsic declaration has no implementation provider for the selected target.")
  , ("TLC-TARGET-0004", "A target provider declaration failed representation, operation, or ABI validation.")
  , ("TLC-OWN-0001", "Typed native ownership planning or verification found an inconsistent lifetime, layout, or resource path.")
  , ("TLC-OWN-0002", "Native LIR ownership materialization found an unbalanced retain, release, projection, or mutable edge.")
  , ("TLC-LLVM-0001", "The native backend could not lower the requested program to LLVM.")
  , ("TLC-TOOL-0001", "An external compiler or linker failed. Detailed mode includes its exit status and output.")
  , ("TLC-RUN-0001", "A compiled program failed during execution. Source and call-stack details are shown when available.")
  , ("TLC-DEBUG-0001", "An implementation-level debug record requested through the explicit debug control.")
  , ("TLC-INTERNAL-0001", "A compiler invariant failed. This is a compiler defect rather than a source-program error.")
  , ("TLC-LEGACY-0001", "This message comes from a producer awaiting a more specific diagnostic code; stage and source provenance remain structured.")
  ]

explainDiagnosticCode :: String -> Maybe String
explainDiagnosticCode code = lookup code diagnosticExplanations

validateDiagnosticRegistry :: [String]
validateDiagnosticRegistry =
  ["duplicate diagnostic code: " ++ code | code <- nub codes, count code codes > 1]
    ++ ["invalid diagnostic code: " ++ code | code <- codes, not (validCode code)]
    ++ ["empty diagnostic explanation: " ++ code
       | (code, explanation) <- diagnosticExplanations, null explanation]
  where
    codes = map fst diagnosticExplanations
    count x = length . filter (== x)
    validCode code = case splitOn '-' code of
      ["TLC", area, number] -> not (null area) && all isUpper area
        && length number == 4 && all isDigit number
      _ -> False
    splitOn _ [] = [[]]
    splitOn delimiter (c:cs)
      | c == delimiter = [] : splitOn delimiter cs
      | otherwise = case splitOn delimiter cs of
          [] -> [[c]]
          first:rest -> (c:first) : rest
