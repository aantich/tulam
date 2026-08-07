#!/usr/bin/env runghc

{-# LANGUAGE RecordWildCards #-}

-- | Render authoritative Markdown documentation as pages in the tulam website.
--
-- The renderer is deliberately independent of the compiler. Pandoc owns
-- Markdown parsing and general syntax highlighting; this script owns the site
-- template, navigation, link policy, output naming, and Tulam syntax support.

module Main (main) where

import           Control.Exception  (bracket)
import           Control.Monad      (forM, forM_, unless, when)
import           Data.Char          (isAlphaNum, isLower, isSpace, isUpper,
                                     toLower)
import           Data.List          (dropWhileEnd, find, isPrefixOf, nub)
import           Data.Maybe         (fromMaybe)
import           System.Directory   (canonicalizePath, createDirectoryIfMissing,
                                     doesDirectoryExist, doesFileExist,
                                     findExecutable, getCurrentDirectory,
                                     getTemporaryDirectory, removeFile)
import           System.Environment (getArgs)
import           System.Exit        (ExitCode (..), exitFailure, exitSuccess)
import           System.FilePath    ((</>), isAbsolute, makeRelative, normalise,
                                     dropDrive, joinPath, replaceExtension,
                                     splitDirectories, takeBaseName,
                                     takeDirectory, takeDrive, takeFileName)
import           System.IO          (Handle, hClose, hPutStr, openTempFile,
                                     stderr)
import           System.Process     (readProcessWithExitCode)

data Options = Options
  { optOutputFile      :: Maybe FilePath
  , optOutputDirectory :: Maybe FilePath
  , optSiteDirectory   :: FilePath
  , optSourceUrlPrefix :: String
  , optTitleSuffix     :: String
  , optInputs          :: [FilePath]
  }

defaultOptions :: Options
defaultOptions = Options
  { optOutputFile = Nothing
  , optOutputDirectory = Nothing
  , optSiteDirectory = "docs"
  , optSourceUrlPrefix = "https://github.com/aantich/tulam/blob/main/"
  , optTitleSuffix = " | tulam documentation"
  , optInputs = []
  }

data Page = Page
  { pageSource :: FilePath
  , pageOutput :: FilePath
  , pageTitle  :: String
  }

data GuideEntry
  = GuidePart String
  | GuideChapter String FilePath
  deriving (Show, Eq)

main :: IO ()
main = do
  args <- getArgs
  when (null args || "--help" `elem` args || "-h" `elem` args) $ do
    putStrLn usage
    exitSuccess

  options <- case parseOptions defaultOptions args of
    Left message -> dieUsage message
    Right value  -> pure value

  validateOptions options
  pandoc <- requireExecutable "pandoc"
  cwd <- getCurrentDirectory
  repositoryRoot <- findRepositoryRoot cwd
  let siteDirectory = resolvePath repositoryRoot (optSiteDirectory options)
  inputPaths <- mapM (resolveExistingFile cwd) (optInputs options)
  pages <- buildPages cwd siteDirectory options inputPaths
  when (length (nub (map pageOutput pages)) /= length pages) $
    die "two input documents resolve to the same output file"
  guideEntries <- loadGuideEntries inputPaths

  let syntaxDefinition = repositoryRoot </> "tools" </> "md-to-html" </> "tulam.xml"
  syntaxExists <- doesFileExist syntaxDefinition
  unless syntaxExists $
    die $ "Tulam syntax definition not found: " ++ syntaxDefinition

  createDirectoryIfMissing True siteDirectory
  forM_ (zip [0 :: Int ..] pages) $ \(index, page) -> do
    let previousPage = if index > 0 then Just (pages !! (index - 1)) else Nothing
        nextPage = if index + 1 < length pages then Just (pages !! (index + 1)) else Nothing
        filterSource = linkFilter repositoryRoot options page pages
        guideNavigation = renderGuideNavigation guideEntries pages page
    withTemporaryFile "tulam-doc-template.html"
        (pageTemplate guideNavigation) $ \templatePath ->
      withTemporaryFile "tulam-doc-links.lua" filterSource $ \filterPath ->
        renderPage pandoc repositoryRoot siteDirectory syntaxDefinition
          templatePath filterPath options page previousPage nextPage

  putStrLn $ "Rendered " ++ show (length pages) ++ " document(s):"
  forM_ pages $ \Page{..} ->
    putStrLn $ "  " ++ makeRelative cwd pageSource ++ " -> "
      ++ makeRelative cwd pageOutput

usage :: String
usage = unlines
  [ "Render Markdown documentation as tulam website HTML."
  , ""
  , "Usage:"
  , "  runghc tools/md-to-html.hs [OPTIONS] INPUT.md [INPUT.md ...]"
  , ""
  , "Options:"
  , "  --output FILE             Output for one input file"
  , "  --output-dir DIRECTORY    Output directory for one or more inputs"
  , "  --site-dir DIRECTORY      Website root containing style.css"
  , "                            (default: docs)"
  , "  --source-url-prefix URL   Base URL for links to authoritative sources"
  , "  --title-suffix TEXT       Browser-title suffix"
  , "                            (default: ' | tulam documentation')"
  , "  -h, --help                Show this help"
  , ""
  , "Examples:"
  , "  runghc tools/md-to-html.hs --output docs/language-reference.html \\" 
  , "    doc/LanguageReference.md"
  , "  runghc tools/md-to-html.hs --output-dir docs/guide doc/guide/*.md"
  ]

parseOptions :: Options -> [String] -> Either String Options
parseOptions options [] = Right options
parseOptions options ("--output" : value : rest) =
  parseOptions options { optOutputFile = Just value } rest
parseOptions options ("--output-dir" : value : rest) =
  parseOptions options { optOutputDirectory = Just value } rest
parseOptions options ("--site-dir" : value : rest) =
  parseOptions options { optSiteDirectory = value } rest
parseOptions options ("--source-url-prefix" : value : rest) =
  parseOptions options { optSourceUrlPrefix = ensureTrailingSlash value } rest
parseOptions options ("--title-suffix" : value : rest) =
  parseOptions options { optTitleSuffix = value } rest
parseOptions _ [flag]
  | "--" `isPrefixOf` flag = Left $ "missing value for " ++ flag
parseOptions options (argument : rest)
  | "--" `isPrefixOf` argument = Left $ "unknown option: " ++ argument
  | otherwise =
      parseOptions options { optInputs = optInputs options ++ [argument] } rest

validateOptions :: Options -> IO ()
validateOptions Options{..} = do
  when (null optInputs) $ dieUsage "at least one Markdown input is required"
  when (optOutputFile /= Nothing && optOutputDirectory /= Nothing) $
    dieUsage "--output and --output-dir cannot be used together"
  when (optOutputFile /= Nothing && length optInputs /= 1) $
    dieUsage "--output requires exactly one input file"

buildPages :: FilePath -> FilePath -> Options -> [FilePath] -> IO [Page]
buildPages cwd siteDirectory Options{..} sources =
  forM sources $ \source -> do
    title <- readDocumentTitle source
    let output = case (optOutputFile, optOutputDirectory) of
          (Just path, _) -> resolvePath cwd path
          (_, Just directory) ->
            resolvePath cwd directory </> outputFileName source
          _ -> siteDirectory </> outputFileName source
    pure Page
      { pageSource = source
      , pageOutput = normalise output
      , pageTitle = title
      }

outputFileName :: FilePath -> FilePath
outputFileName source = replaceExtension (slugify (takeBaseName source)) "html"

slugify :: String -> String
slugify = trimHyphens . collapseHyphens . go Nothing
  where
    go _ [] = []
    go previous (character : rest)
      | isAlphaNum character =
          let separator = case previous of
                Just p | isLower p && isUpper character -> "-"
                _ -> ""
          in separator ++ [toLower character] ++ go (Just character) rest
      | otherwise = '-' : go previous rest

    collapseHyphens [] = []
    collapseHyphens ('-' : '-' : rest) = collapseHyphens ('-' : rest)
    collapseHyphens (character : rest) = character : collapseHyphens rest

    trimHyphens = dropWhileEnd (== '-') . dropWhile (== '-')

readDocumentTitle :: FilePath -> IO String
readDocumentTitle path = do
  content <- readFile path
  pure $ fromMaybe (takeBaseName path) (firstHeading (lines content))
  where
    firstHeading [] = Nothing
    firstHeading (line : rest) = case stripPrefix "# " line of
      Just title | not (all isSpace title) -> Just (trim title)
      _ -> firstHeading rest

loadGuideEntries :: [FilePath] -> IO [GuideEntry]
loadGuideEntries inputs = case find ((== "SUMMARY.md") . takeFileName) inputs of
  Nothing -> pure []
  Just summary -> parseGuideEntries . lines <$> readFile summary

parseGuideEntries :: [String] -> [GuideEntry]
parseGuideEntries = go False
  where
    go _ [] = []
    go inSection (line : rest)
      | "## Part " `isPrefixOf` line =
          GuidePart (drop 3 line) : go True rest
      | line == "## Appendices" =
          GuidePart "Appendices" : go True rest
      | "## " `isPrefixOf` line = go False rest
      | inSection
      , Just chapter <- parseGuideChapter line = chapter : go True rest
      | otherwise = go inSection rest

parseGuideChapter :: String -> Maybe GuideEntry
parseGuideChapter line = do
  heading <- stripPrefix "### " line
  case break (== '[') heading of
    (prefix, '[' : linked) -> do
      let (label, afterLabel) = break (== ']') linked
      targetStart <- stripPrefix "](" afterLabel
      let (target, _) = break (== ')') targetStart
      if null target
        then Nothing
        else Just $ GuideChapter (trim (prefix ++ label)) target
    _ -> case break (== '`') heading of
      (title, '`' : targetStart) ->
        let target = takeWhile (/= '`') targetStart
            cleanTitle = trim $ dropWhileEnd
              (\character -> isSpace character || character == '—') title
        in if null target
          then Nothing
          else Just $ GuideChapter cleanTitle target
      _ -> Nothing
renderGuideNavigation :: [GuideEntry] -> [Page] -> Page -> String
renderGuideNavigation [] _ _ = ""
renderGuideNavigation entries pages current = unlines $
  [ "<div class=\"docs-sidebar-title\">Guide contents</div>"
  , "<nav class=\"docs-guide-nav\" aria-label=\"Guide contents\">"
  , renderContentsLink
  ]
  ++ concatMap renderEntry entries
  ++ ["</nav>"]
  where
    summaryPage = find ((== "SUMMARY.md") . takeFileName . pageSource) pages
    currentFile = takeFileName (pageSource current)
    renderContentsLink = case summaryPage of
      Nothing -> ""
      Just page -> renderAvailableLink
        (currentFile == "SUMMARY.md") "Guide overview" page

    renderEntry (GuidePart title) =
      ["<div class=\"docs-guide-part\">" ++ escapeHtml title ++ "</div>"]
    renderEntry (GuideChapter title sourceFile) =
      ["<div class=\"docs-guide-chapter"
        ++ (if isCurrent then " current\">" else "\">")
        ++ (case availablePage of
          Just page -> renderAvailableLink isCurrent title page
          Nothing -> "<span class=\"planned\">" ++ escapeHtml title ++ "</span>")
        ++ (if isCurrent && currentFile /= "SUMMARY.md"
          then "<div class=\"docs-current-page-toc\">$toc$</div>"
          else "")
        ++ "</div>"]
      where
        availablePage = find ((== sourceFile) . takeFileName . pageSource) pages
        isCurrent = currentFile == sourceFile

    renderAvailableLink active title page =
      "<a" ++ (if active then " aria-current=\"page\"" else "")
      ++ " href=\"" ++ escapeHtml (urlPath (makeRelativePath
          (takeDirectory (pageOutput current)) (pageOutput page))) ++ "\">"
      ++ escapeHtml title ++ "</a>"

escapeHtml :: String -> String
escapeHtml = concatMap escape
  where
    escape '&' = "&amp;"
    escape '<' = "&lt;"
    escape '>' = "&gt;"
    escape '"' = "&quot;"
    escape '\'' = "&#39;"
    escape character = [character]

renderPage
  :: FilePath
  -> FilePath
  -> FilePath
  -> FilePath
  -> FilePath
  -> FilePath
  -> Options
  -> Page
  -> Maybe Page
  -> Maybe Page
  -> IO ()
renderPage pandoc repositoryRoot siteDirectory syntaxDefinition templatePath
    filterPath options currentPage previousPage nextPage = do
  let currentOutput = pageOutput currentPage
      currentSource = pageSource currentPage
      currentTitle = pageTitle currentPage
  createDirectoryIfMissing True (takeDirectory currentOutput)

  let relativeAsset asset = urlPath $
        makeRelativePath (takeDirectory currentOutput) (siteDirectory </> asset)
      relativePage page = urlPath $
        makeRelativePath (takeDirectory currentOutput) (pageOutput page)
      sourceUrl = optSourceUrlPrefix options
        ++ urlPath (makeRelative repositoryRoot currentSource)
      metadata =
        [ ("pagetitle", currentTitle ++ optTitleSuffix options)
        , ("document-title", currentTitle)
        , ("home-url", relativeAsset "index.html")
        , ("logo-url", relativeAsset "logo.svg")
        , ("reference-url", relativeAsset "language-reference.html")
        , ("site-stylesheet", relativeAsset "style.css")
        , ("document-stylesheet", relativeAsset "document.css")
        , ("source-url", sourceUrl)
        ]
        ++ maybe [] (\page ->
          [ ("previous-url", relativePage page)
          , ("previous-title", pageTitle page)
          ]) previousPage
        ++ maybe [] (\page ->
          [ ("next-url", relativePage page)
          , ("next-title", pageTitle page)
          ]) nextPage
      arguments =
        [ "--from=gfm+smart"
        , "--to=html5"
        , "--standalone"
        , "--wrap=none"
        , "--toc"
        , "--toc-depth=3"
        , "--template=" ++ templatePath
        , "--lua-filter=" ++ filterPath
        , "--syntax-definition=" ++ syntaxDefinition
        , "--syntax-highlighting=breezedark"
        , "--email-obfuscation=none"
        , "--output=" ++ currentOutput
        ]
        ++ concatMap (\(key, value) -> ["--metadata=" ++ key ++ ":" ++ value]) metadata
        ++ [currentSource]

  (exitCode, standardOutput, standardError) <-
    readProcessWithExitCode pandoc arguments ""
  unless (null standardOutput) $ putStr standardOutput
  unless (null standardError) $ hPutStr stderr standardError
  case exitCode of
    ExitSuccess -> pure ()
    ExitFailure code ->
      die $ "pandoc failed for " ++ currentSource ++ " (exit " ++ show code ++ ")"

linkFilter :: FilePath -> Options -> Page -> [Page] -> String
linkFilter repositoryRoot options currentPage pages = unlines $
  [ "local generated = {" ]
  ++ map generatedEntry pages
  ++ [ "}"
     , ""
     , "local source_root = " ++ luaString (optSourceUrlPrefix options)
     , "local source_directory = " ++ luaString sourceDirectory
     , ""
     , "local function is_external(target)"
     , "  return target:match('^%a[%w+.-]*:') ~= nil"
     , "      or target:match('^//') ~= nil"
     , "      or target:match('^#') ~= nil"
     , "      or target:match('^/') ~= nil"
     , "end"
     , ""
     , "local function normalize(path)"
     , "  local parts = {}"
     , "  for part in path:gmatch('[^/]+') do"
     , "    if part == '..' then"
     , "      if #parts > 0 then table.remove(parts) end"
     , "    elseif part ~= '.' and part ~= '' then"
     , "      table.insert(parts, part)"
     , "    end"
     , "  end"
     , "  return table.concat(parts, '/')"
     , "end"
     , ""
     , "function Link(link)"
     , "  local target = link.target"
     , "  if is_external(target) then return link end"
     , ""
     , "  local path, fragment = target:match('^([^#]*)(#.*)$')"
     , "  if path == nil then path, fragment = target, '' end"
     , "  local replacement = generated[path] or generated[path:gsub('^%./', '')]"
     , "  if replacement ~= nil then"
     , "    link.target = replacement .. fragment"
     , "  elseif path:match('%.html$') or path:match('^downloads/') then"
     , "    return link"
     , "  else"
     , "    link.target = source_root .. normalize(source_directory .. '/' .. path) .. fragment"
     , "  end"
     , "  return link"
     , "end"
     ]
  where
    currentSourceDirectory = takeDirectory (pageSource currentPage)
    currentOutputDirectory = takeDirectory (pageOutput currentPage)
    sourceDirectory = urlPath $
      makeRelative repositoryRoot currentSourceDirectory
    generatedEntry page =
      let sourceLink = urlPath $
            makeRelative currentSourceDirectory (pageSource page)
          outputLink = urlPath $
            makeRelative currentOutputDirectory (pageOutput page)
      in "  [" ++ luaString sourceLink ++ "] = " ++ luaString outputLink ++ ","

pageTemplate :: String -> String
pageTemplate guideNavigation = unlines $
  [ "<!DOCTYPE html>"
  , "<html lang=\"en\">"
  , "<head>"
  , "  <meta charset=\"utf-8\">"
  , "  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
  , "  <meta name=\"generator\" content=\"tulam md-to-html\">"
  , "  <title>$pagetitle$</title>"
  , "  <link rel=\"icon\" href=\"$logo-url$\" type=\"image/svg+xml\">"
  , "  <link rel=\"preconnect\" href=\"https://fonts.googleapis.com\">"
  , "  <link rel=\"preconnect\" href=\"https://fonts.gstatic.com\" crossorigin>"
  , "  <link href=\"https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&amp;family=JetBrains+Mono:wght@400;500;600;700&amp;display=swap\" rel=\"stylesheet\">"
  , "  <link rel=\"stylesheet\" href=\"$site-stylesheet$\">"
  , "  <link rel=\"stylesheet\" href=\"$document-stylesheet$\">"
  , "$if(highlighting-css)$"
  , "  <style>$highlighting-css$</style>"
  , "$endif$"
  , "</head>"
  , "<body class=\"docs-page\">"
  , "<nav class=\"docs-nav\">"
  , "  <div class=\"inner\">"
  , "    <a href=\"$home-url$\" class=\"logo\"><span>(</span>tulam<span>)</span></a>"
  , "    <div class=\"links\">"
  , "      <a href=\"$home-url$\">Home</a>"
  , "      <a href=\"$reference-url$\">Language Reference</a>"
  , "      <a href=\"$source-url$\">Markdown source</a>"
  , "    </div>"
  , "  </div>"
  , "</nav>"
  , ""
  , "<button class=\"docs-toc-toggle\" type=\"button\" aria-expanded=\"false\" aria-controls=\"docs-sidebar\">Contents</button>"
  , "<div class=\"docs-shell\">"
  , "  <aside class=\"docs-sidebar\" id=\"docs-sidebar\">"
  ]
  ++ sidebarContents
  ++
  [ "  </aside>"
  , "  <main class=\"docs-main\" id=\"main-content\">"
  , "    <div class=\"docs-source-note\">Authoritative source: <a href=\"$source-url$\">$document-title$</a></div>"
  , "$body$"
  , "    <nav class=\"docs-chapter-nav\" aria-label=\"Chapter navigation\">"
  , "$if(previous-url)$"
  , "      <a class=\"previous\" href=\"$previous-url$\"><span>Previous</span><strong>$previous-title$</strong></a>"
  , "$else$"
  , "      <span></span>"
  , "$endif$"
  , "$if(next-url)$"
  , "      <a class=\"next\" href=\"$next-url$\"><span>Next</span><strong>$next-title$</strong></a>"
  , "$endif$"
  , "    </nav>"
  , "  </main>"
  , "</div>"
  , ""
  , "<footer class=\"docs-footer\">"
  , "  <p><strong>tulam</strong> documentation is generated from authoritative Markdown sources.</p>"
  , "</footer>"
  , "<script>"
  , "(() => {"
  , "  const toggle = document.querySelector('.docs-toc-toggle');"
  , "  const sidebar = document.querySelector('.docs-sidebar');"
  , "  if (toggle && sidebar) {"
  , "    toggle.addEventListener('click', () => {"
  , "      const open = sidebar.classList.toggle('open');"
  , "      toggle.setAttribute('aria-expanded', String(open));"
  , "    });"
  , "    sidebar.addEventListener('click', event => {"
  , "      if (event.target.closest('a')) {"
  , "        sidebar.classList.remove('open');"
  , "        toggle.setAttribute('aria-expanded', 'false');"
  , "      }"
  , "    });"
  , "  }"
  , ""
  , "  document.querySelectorAll('.docs-main pre').forEach(pre => {"
  , "    const button = document.createElement('button');"
  , "    button.className = 'docs-copy-code';"
  , "    button.type = 'button';"
  , "    button.textContent = 'Copy';"
  , "    button.addEventListener('click', async () => {"
  , "      const code = pre.querySelector('code');"
  , "      if (!code || !navigator.clipboard) return;"
  , "      await navigator.clipboard.writeText(code.textContent);"
  , "      button.textContent = 'Copied';"
  , "      window.setTimeout(() => { button.textContent = 'Copy'; }, 1400);"
  , "    });"
  , "    pre.appendChild(button);"
  , "  });"
  , "})();"
  , "</script>"
  , "</body>"
  , "</html>"
  ]
  where
    sidebarContents
      | null guideNavigation =
          [ "    <div class=\"docs-sidebar-title\">On this page</div>"
          , "$if(toc)$"
          , "$toc$"
          , "$endif$"
          ]
      | otherwise = lines guideNavigation

findRepositoryRoot :: FilePath -> IO FilePath
findRepositoryRoot start = do
  absoluteStart <- canonicalizePath start
  search absoluteStart
  where
    search directory = do
      hasPackage <- doesFileExist (directory </> "package.yaml")
      hasDocs <- doesDirectoryExist (directory </> "docs")
      if hasPackage && hasDocs
        then pure directory
        else do
          let parent = takeDirectory directory
          if parent == directory
            then die "could not find the tulam repository root"
            else search parent

resolveExistingFile :: FilePath -> FilePath -> IO FilePath
resolveExistingFile base path = do
  let resolved = resolvePath base path
  exists <- doesFileExist resolved
  unless exists $ die $ "input file not found: " ++ path
  canonicalizePath resolved

resolvePath :: FilePath -> FilePath -> FilePath
resolvePath base path
  | isAbsolute path = normalise path
  | otherwise = normalise (base </> path)

-- System.FilePath.makeRelative leaves an absolute target unchanged when it is
-- outside the base directory. Website pages in subdirectories need ordinary
-- parent segments instead (for example ../style.css).
makeRelativePath :: FilePath -> FilePath -> FilePath
makeRelativePath base target
  | takeDrive normalizedBase /= takeDrive normalizedTarget = normalizedTarget
  | otherwise =
      let (baseRest, targetRest) = dropCommon
            (splitDirectories (dropDrive normalizedBase))
            (splitDirectories (dropDrive normalizedTarget))
          parts = replicate (length baseRest) ".." ++ targetRest
      in if null parts then "." else joinPath parts
  where
    normalizedBase = normalise base
    normalizedTarget = normalise target

    dropCommon (left : lefts) (right : rights)
      | left == right = dropCommon lefts rights
    dropCommon left right = (left, right)

requireExecutable :: String -> IO FilePath
requireExecutable name = do
  executable <- findExecutable name
  case executable of
    Just path -> pure path
    Nothing -> die $ name ++ " is required but was not found on PATH"

withTemporaryFile :: String -> String -> (FilePath -> IO a) -> IO a
withTemporaryFile name content action = bracket create cleanup (action . fst)
  where
    create = do
      temporaryDirectory <- getTemporaryDirectory
      (path, handle) <- openTempFile temporaryDirectory name
      writeAndClose handle content
      pure (path, handle)
    cleanup (path, _) = do
      exists <- doesFileExist path
      when exists (removeFile path)

writeAndClose :: Handle -> String -> IO ()
writeAndClose handle content = hPutStr handle content >> hClose handle

urlPath :: FilePath -> String
urlPath = map $ \character -> if character == '\\' then '/' else character

luaString :: String -> String
luaString value = '"' : concatMap escape value ++ "\""
  where
    escape '"'  = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape character = [character]

ensureTrailingSlash :: String -> String
ensureTrailingSlash value
  | null value = value
  | last value == '/' = value
  | otherwise = value ++ "/"

stripPrefix :: String -> String -> Maybe String
stripPrefix prefix value
  | prefix `isPrefixOf` value = Just (drop (length prefix) value)
  | otherwise = Nothing

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

dieUsage :: String -> IO a
dieUsage message = do
  hPutStr stderr $ "md-to-html: " ++ message ++ "\n\n" ++ usage
  exitFailure

die :: String -> IO a
die message = do
  hPutStr stderr $ "md-to-html: " ++ message ++ "\n"
  exitFailure
