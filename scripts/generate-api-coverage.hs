{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Generate API coverage inventory YAMLs from module export lists.
--
-- Usage:
--   runghc scripts/generate-api-coverage.hs generate <version>   # print YAML skeleton
--   runghc scripts/generate-api-coverage.hs write                # write all 6 YAMLs
--   runghc scripts/generate-api-coverage.hs check                # CI drift check
--   runghc scripts/generate-api-coverage.hs list                 # list versions
--
-- Versions: es7, es8, es9, os1, os2, os3
--
-- The generator parses the export list of each version's @Client.hs@,
-- @Requests.hs@ and version side modules (@OpenSearch3.Search@ and
-- @OpenSearch3.Index@, which hold request builders outside Client.hs and
-- Requests.hs), skips @module Reexport@ (which re-exports
-- "Database.Bloodhound.Common"), skips uppercase-initial type exports, and
-- emits one YAML entry per remaining (function) export. Client wins over
-- Requests, Requests over side modules. The @doc_url@ and
-- @note@ fields start as @TODO@ and are hand-curated afterwards. The
-- @tested@ field is derived by grepping @tests/Test/@ for the identifier.
--
-- The @check@ mode verifies three invariants:
--   (1) every function export in source appears as a YAML key;
--   (2) every YAML key corresponds to a real function export;
--   (3) every YAML entry's @location:@ identifier is exported by the named
--       module.
-- It does /not/ diff @doc_url@\/@note@\/@tested@, which are human-curated.
module Main (main) where

import Control.Exception (SomeException, catch)
import Control.Monad (forM, forM_)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (isPrefixOf, isSuffixOf, sortOn, stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.Process (readProcessWithExitCode)

------------------------------------------------------------------------------
-- Versions
------------------------------------------------------------------------------

data Version = VES7 | VES8 | VES9 | VOS1 | VOS2 | VOS3
  deriving (Eq, Ord, Show, Enum, Bounded)

allVersions :: [Version]
allVersions = [minBound .. maxBound]

versionKey :: Version -> String
versionKey = \case
  VES7 -> "es7"
  VES8 -> "es8"
  VES9 -> "es9"
  VOS1 -> "os1"
  VOS2 -> "os2"
  VOS3 -> "os3"

versionModulePath :: Version -> String
versionModulePath = \case
  VES7 -> "ElasticSearch7"
  VES8 -> "ElasticSearch8"
  VES9 -> "ElasticSearch9"
  VOS1 -> "OpenSearch1"
  VOS2 -> "OpenSearch2"
  VOS3 -> "OpenSearch3"

versionLabel :: Version -> String
versionLabel = \case
  VES7 -> "Elasticsearch 7.17-specific endpoints (delta over Common)"
  VES8 -> "Elasticsearch 8.x-specific endpoints (delta over Common)"
  VES9 -> "Elasticsearch 9.x-specific endpoints (delta over Common)"
  VOS1 -> "OpenSearch 1.3-specific endpoints (delta over Common)"
  VOS2 -> "OpenSearch 2.x-specific endpoints (delta over Common)"
  VOS3 -> "OpenSearch 3.x-specific endpoints (delta over Common)"

versionYamlPath :: Version -> String
versionYamlPath v = "openspec/api-coverage/status/" ++ versionKey v ++ ".yaml"

versionClientPath :: Version -> String
versionClientPath v =
  "src/Database/Bloodhound/" ++ versionModulePath v ++ "/Client.hs"

versionRequestsPath :: Version -> String
versionRequestsPath v =
  "src/Database/Bloodhound/" ++ versionModulePath v ++ "/Requests.hs"

versionFullModule :: Version -> String -> String
versionFullModule v sub =
  "Database.Bloodhound." ++ versionModulePath v ++ "." ++ sub

-- | Version-specific side modules whose exported functions count as that
-- version's endpoints: request builders living outside Client.hs and
-- Requests.hs. Client wins over Requests, Requests over side modules.
versionSideModules :: Version -> [String]
versionSideModules VOS3 = ["Search", "Index"]
versionSideModules _ = []

versionSideModulePath :: Version -> String -> String
versionSideModulePath v sub =
  "src/Database/Bloodhound/" ++ versionModulePath v ++ "/" ++ sub ++ ".hs"

------------------------------------------------------------------------------
-- Parsing export lists
------------------------------------------------------------------------------

-- | A single parsed export item.
data Export
  = -- | @module Reexport@ (any @module Foo@)
    ExpReexport
  | -- | lowercase-initial identifier
    ExpFunction String
  | -- | uppercase-initial identifier (type with or without @(..)@)
    ExpType
  deriving (Eq, Ord, Show)

-- | Parse the export list of a Haskell source file.
parseExports :: FilePath -> IO [Export]
parseExports path = do
  src <- T.unpack <$> TIO.readFile path
  case extractExportBody src of
    Nothing -> ioError (userError ("could not find export list in " ++ path))
    Just body -> pure (parseExportBlock body)

-- | Return the substring between the outer parens of @module X ( ... )@,
-- or 'Nothing' if the file has no explicit export list. The open paren may
-- be on the @module@ line itself or on a following line; the close paren
-- is matched with nesting.
extractExportBody :: String -> Maybe String
extractExportBody src =
  case breakStartsWithModule (lines src) of
    Nothing -> Nothing
    Just (modLine : rest) ->
      let mJoined :: Maybe String
          mJoined =
            case break (== '(') modLine of
              (_, '(' : afterOpen) -> Just (afterOpen ++ "\n" ++ unlines rest)
              _ -> findOpenParenJoined rest
       in case mJoined of
            Nothing -> Nothing
            Just s -> grabBalanced 1 s ""
    Just [] -> Nothing
  where
    -- Drop lines until one contains a '('; return the rest from that '('
    -- onward, joined together with newlines preserved.
    findOpenParenJoined :: [String] -> Maybe String
    findOpenParenJoined [] = Nothing
    findOpenParenJoined (l : ls) =
      case break (== '(') l of
        (_, '(' : afterOpen) -> Just (afterOpen ++ "\n" ++ unlines ls)
        _ -> findOpenParenJoined ls

breakStartsWithModule :: [String] -> Maybe [String]
breakStartsWithModule [] = Nothing
breakStartsWithModule ls@(l : ls')
  | "module " `isPrefixOf` dropWhile (== ' ') l = Just ls
  | otherwise = breakStartsWithModule ls'

-- | Greedy scan: read until the matching close paren at depth 0.
-- Strips line comments as it goes.
grabBalanced :: Int -> String -> String -> Maybe String
grabBalanced 0 rest acc = Just (reverse acc)
grabBalanced _ [] acc = Just (reverse acc) -- ran out; be lenient
grabBalanced depth (c : rest) acc
  | c == '(' = grabBalanced (depth + 1) rest (c : acc)
  | c == ')' =
      if depth == 1
        then Just (reverse acc)
        else grabBalanced (depth - 1) rest (c : acc)
  | c == '-' = case rest of
      ('-' : _) -> grabBalanced depth (dropWhile (/= '\n') rest) acc
      _ -> grabBalanced depth rest (c : acc)
  | otherwise = grabBalanced depth rest (c : acc)

find :: (a -> Bool) -> [a] -> Maybe a
find _ [] = Nothing
find p (x : xs)
  | p x = Just x
  | otherwise = find p xs

-- | Split the export body into items, then classify each.
parseExportBlock :: String -> [Export]
parseExportBlock body =
  let items = splitTopLevelCommas body
   in [e | raw <- items, let t = trim raw, not (null t), Just e <- [classify t]]

-- | Split on commas at paren-depth 0. (Line comments are already stripped
-- by 'grabBalanced', but be defensive: also strip @--@-to-EOL here.)
splitTopLevelCommas :: String -> [String]
splitTopLevelCommas = stripCommentsThenSplit (0 :: Int) []
  where
    stripCommentsThenSplit _ cur [] = [reverse cur]
    stripCommentsThenSplit depth cur ('-' : '-' : rest) =
      stripCommentsThenSplit depth cur (dropWhile (/= '\n') rest)
    stripCommentsThenSplit depth cur (c : rest)
      | c == '(' = stripCommentsThenSplit (depth + 1) (c : cur) rest
      | c == ')' = stripCommentsThenSplit (depth - 1) (c : cur) rest
      | c == ',' && depth == 0 = reverse cur : stripCommentsThenSplit 0 [] rest
      | otherwise = stripCommentsThenSplit depth (c : cur) rest

classify :: String -> Maybe Export
classify t =
  case words t of
    [] -> Nothing
    ("module" : _) -> Just ExpReexport
    (first : _) ->
      case first of
        (c : _) | isUpper c -> Just ExpType
        _
          | isOperatorIdent first -> Nothing
          | otherwise ->
              let ident = takeWhile isIdentChar first
               in if null ident then Nothing else Just (ExpFunction ident)

isOperatorIdent :: String -> Bool
isOperatorIdent [] = False
isOperatorIdent s@(c : _) =
  c `elem` opSyms && all (`elem` (opSyms ++ "_")) s
  where
    opSyms = "!#$%&*+./<=>?@\\^-|~:"

isIdentChar :: Char -> Bool
isIdentChar c =
  isAsciiLower c
    || isAsciiUpper c
    || isDigit c
    || c == '_'
    || c == '\''

isUpper :: Char -> Bool
isUpper = isAsciiUpper

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
  where
    isSpace c = c `elem` (" \t\n\r" :: String)

------------------------------------------------------------------------------
-- Per-version function exports
------------------------------------------------------------------------------

-- | @(function, module-it-is-exported-from)@ for one version's new (non
-- Common) exports. Client module wins over Requests, Requests over side
-- modules on duplicates.
versionFunctionExports :: Version -> IO [(String, String)]
versionFunctionExports v = do
  client <- parseExports (versionClientPath v)
  requests <- parseExports (versionRequestsPath v)
  sides <- mapM (\sub -> (,) sub <$> parseExports (versionSideModulePath v sub)) (versionSideModules v)
  let clientFns = [n | ExpFunction n <- client]
      requestFns = [n | ExpFunction n <- requests]
      sideFns = [(n, sub) | (sub, exs) <- sides, ExpFunction n <- exs]
      clientMod = versionFullModule v "Client"
      requestsMod = versionFullModule v "Requests"
      clientSet = S.fromList clientFns
      requestsSet = S.fromList requestFns
      requestsOnly = filter (\n -> not (n `S.member` clientSet)) requestFns
      sideOnly =
        [ (n, versionFullModule v sub)
        | (n, sub) <- sideFns,
          not (n `S.member` clientSet),
          not (n `S.member` requestsSet)
        ]
  pure
    ( [(n, clientMod) | n <- clientFns]
        ++ [(n, requestsMod) | n <- requestsOnly]
        ++ sideOnly
    )

------------------------------------------------------------------------------
-- Tested derivation (greps tests/)
------------------------------------------------------------------------------

-- | A function is considered "tested" if its identifier appears as a
-- word in any @tests/Test/**.hs@ file. Heuristic: misses qualified uses
-- only when the qualifier is constant and the bare name is unusual.
isTested :: String -> IO Bool
isTested fn = do
  result <-
    readProcessWithExitCode "rg" ["-l", "-w", "--", fn, "tests/Test/"] ""
      `catch` \(_e :: SomeException) -> pure (ExitFailure 1, "", "")
  let out = (\(_, o, _) -> o) result
  pure (not (all null (lines out)))

------------------------------------------------------------------------------
-- YAML emission
------------------------------------------------------------------------------

emitYaml :: Version -> String -> [(String, String, Bool)] -> String
emitYaml v now entries =
  unlines header ++ concatMap emitEntry (sortOn (\(n, _, _) -> n) entries)
  where
    header =
      [ "version: \"1.0\"",
        "last_updated: \"" ++ now ++ "\"",
        "",
        "# Coverage analysis for " ++ versionLabel v ++ ".",
        "# Auto-generated by scripts/generate-api-coverage.hs:",
        "#   - status / location / identifier are machine-derived from module exports;",
        "#   - tested is grepped from tests/Test/ (heuristic; may miss qualified uses);",
        "#   - doc_url / note / kind are hand-curated.",
        "# Run `runghc scripts/generate-api-coverage.hs check` to verify",
        "# the machine-derived fields against this file.",
        "",
        "endpoints:"
      ]
    emitEntry (name, mod_, tested) =
      concat
        [ "  " ++ name ++ ":\n",
          "    status: implemented\n",
          "    location: " ++ mod_ ++ ":" ++ name ++ "\n",
          "    tested: " ++ (if tested then "true" else "false") ++ "\n",
          "    doc_url: TODO\n",
          "    note: TODO\n"
        ]

------------------------------------------------------------------------------
-- CLI
------------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["list"] -> mapM_ (putStrLn . versionKey) allVersions
    ["generate", vk] -> withVersion vk $ \v -> do
      entries <- gatherEntries v
      now <- isoNow
      putStr (emitYaml v now entries)
    ["write"] -> do
      now <- isoNow
      mapM_ (writeOne now) allVersions
    ["check"] -> do
      failures <- concat <$> mapM checkOne allVersions
      if null failures
        then putStrLn "api-coverage: all YAMLs match module exports"
        else do
          forM_ failures $ \f -> putStrLn ("  - " ++ f)
          putStrLn ("api-coverage: " ++ show (length failures) ++ " mismatch(es)")
          exitFailure
    _ -> do
      putStrLn "usage: generate-api-coverage.hs [generate <ver>|write|check|list]"
      exitFailure

withVersion :: String -> (Version -> IO a) -> IO a
withVersion vk action =
  case [v | v <- allVersions, versionKey v == vk] of
    [v] -> action v
    _ -> putStrLn ("unknown version: " ++ vk) >> exitFailure

gatherEntries :: Version -> IO [(String, String, Bool)]
gatherEntries v = do
  fnMods <- versionFunctionExports v
  forM fnMods $ \(fn, mod_) -> do
    tested <- isTested fn
    pure (fn, mod_, tested)

writeOne :: String -> Version -> IO ()
writeOne now v = do
  entries <- gatherEntries v
  let path = versionYamlPath v
  writeFile path (emitYaml v now entries)
  putStrLn ("wrote " ++ path ++ " (" ++ show (length entries) ++ " endpoints)")

isoNow :: IO String
isoNow = do
  t <- getCurrentTime
  pure (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" t)

------------------------------------------------------------------------------
-- check mode
------------------------------------------------------------------------------

checkOne :: Version -> IO [String]
checkOne v = do
  let path = versionYamlPath v
  yamlExists <- doesFileExist path
  if not yamlExists
    then pure [versionKey v ++ ": missing file " ++ path]
    else do
      src <- readFile path
      fnMods <- versionFunctionExports v
      let srcNames = S.fromList (map fst fnMods)
          yamlKeys = S.fromList (parseYamlKeys src)
          modExports =
            M.fromListWith
              S.union
              [(mod_, S.singleton fn) | (fn, mod_) <- fnMods]
          missingFromYaml = S.toList (srcNames `S.difference` yamlKeys)
          phantomsInYaml = S.toList (yamlKeys `S.difference` srcNames)
          badLocations =
            [ loc
            | loc <- parseYamlLocations src,
              let (modPart, namePart) = splitLocation loc,
              badLocation modExports modPart namePart
            ]
      pure
        ( [versionKey v ++ ": source export not listed in YAML: " ++ n | n <- missingFromYaml]
            ++ [versionKey v ++ ": YAML key not exported by source: " ++ n | n <- phantomsInYaml]
            ++ [versionKey v ++ ": location does not match a real export: " ++ loc | loc <- badLocations]
        )

badLocation :: Map String (Set String) -> String -> String -> Bool
badLocation modExports modPart namePart =
  case M.lookup modPart modExports of
    Nothing -> True
    Just names -> not (namePart `S.member` names)

splitLocation :: String -> (String, String)
splitLocation loc =
  case break (== ':') loc of
    (mod_, ':' : name) -> (mod_, name)
    _ -> (loc, "")

-- | Top-level keys under @endpoints:@. Two-space indent, end with @:@.
parseYamlKeys :: String -> [String]
parseYamlKeys src = goLines (lines src)
  where
    goLines [] = []
    goLines (l : ls)
      | trim l == "endpoints:" = goKeys ls
      | otherwise = goLines ls
    -- Once inside the endpoints block, collect every 2-space-indent key.
    -- A 2-space-indent key looks like @  foo:@. Lines at deeper indent
    -- (4, 6, ...) are fields and are skipped. Lines at indent 0 end the
    -- block.
    goKeys [] = []
    goKeys (l : ls)
      | null (trim l) = goKeys ls -- blank line
      | "#" `isPrefixOf` trim l = goKeys ls -- comment
      | otherwise = case l of
          (c : _) | c /= ' ' -> [] -- indent 0 line ends the endpoints block
          (' ' : ' ' : x : _)
            | x /= ' ' ->
                let key = takeWhile (/= ':') (drop 2 l)
                 in if null key then goKeys ls else key : goKeys ls
          _ -> goKeys ls -- deeper indent (field of a previous key); skip

-- | Extract @location:@ values from the YAML (4-space indent).
parseYamlLocations :: String -> [String]
parseYamlLocations src =
  [ val
  | l <- lines src,
    Just rest <- [stripPrefixN 4 "location: " l],
    let val = trim rest,
    not (null val)
  ]
  where
    stripPrefixN n prefix s =
      let pre = replicate n ' '
       in if pre `isPrefixOf` s
            then stripPrefix (pre ++ prefix) s
            else Nothing
