{-# LANGUAGE OverloadedStrings #-}

-- | Corpus round-trip tests: real-world JavaScript files must re-render
-- byte-for-byte, both on their own and /detached/.
--
-- A plain round trip can hide lost whitespace, because the printer pads
-- each token out to its recorded source position. The detached variant
-- renders the parsed statements after an unrelated multi-line prefix (as a
-- code generator does when it splices a parsed file into its own output, e.g.
-- inside an IIFE), so the position cursor is already past every original
-- position and only the whitespace / comment annotations recovered by
-- 'Language.JavaScript.Parser.CommentScanner' can reproduce the layout. Any
-- annotation the scanner loses shows up as glued tokens (@varw=v@).
--
-- The vendored corpus lives in @test/fixtures/roundtrip-corpus@. To run the
-- same check over other files without vendoring them, point
-- @LJS_CORPUS@ at a colon-separated list of files or directories (searched
-- recursively for @*.js@ \/ @*.mjs@ \/ @*.cjs@); with @LJS_NODE_CHECK=1@ every
-- rendered output is additionally checked with @node --check@. See
-- @scripts/corpus-roundtrip.sh@.
module Integration.Language.Javascript.Parser.CorpusRoundTrip
  ( testCorpusRoundTrip
  ) where

import Control.Monad (filterM, forM_, unless)
import qualified Blaze.ByteString.Builder as Blaze
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.List as List
import Language.JavaScript.Parser (parseByteString, parseModuleByteString)
import qualified Language.JavaScript.Parser.AST as AST
import Language.JavaScript.Pretty.Printer (renderJS)
import qualified System.Directory as Dir
import qualified System.Environment as Env
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import qualified System.FilePath as FilePath
import qualified System.IO as IO
import qualified System.IO.Temp as Temp
import qualified System.Process as Process
import Test.Hspec

-- | Directory of the vendored corpus, relative to the package root.
fixtureDir :: FilePath
fixtureDir = "test" </> "fixtures" </> "roundtrip-corpus"

-- | Round-trip every vendored corpus file and every file named by
-- @LJS_CORPUS@.
testCorpusRoundTrip :: Spec
testCorpusRoundTrip = describe "Corpus round-trip:" $ do
  vendored <- runIO (findJsFiles fixtureDir)
  extra <- runIO extraCorpus
  nodeCheck <- runIO ((== Just "1") <$> Env.lookupEnv "LJS_NODE_CHECK")
  it "has a vendored corpus" $ length vendored `shouldSatisfy` (>= 10)
  forM_ (vendored ++ extra) $ \path ->
    it path $ checkFile nodeCheck path

-- | Files and directories listed in @LJS_CORPUS@ (colon-separated).
extraCorpus :: IO [FilePath]
extraCorpus = do
  roots <- maybe [] splitColons <$> Env.lookupEnv "LJS_CORPUS"
  concat <$> mapM findJsFiles roots
  where
    splitColons s = case break (== ':') s of
      (a, []) -> [a | not (null a)]
      (a, _ : rest) -> [a | not (null a)] ++ splitColons rest

-- | All JavaScript files under a path (the path itself if it is a file).
findJsFiles :: FilePath -> IO [FilePath]
findJsFiles root = do
  isFile <- Dir.doesFileExist root
  isDir <- Dir.doesDirectoryExist root
  if isFile
    then pure [root]
    else if isDir then walk root else pure []
  where
    walk dir = do
      entries <- map (dir </>) . List.sort <$> Dir.listDirectory dir
      dirs <- filterM Dir.doesDirectoryExist entries
      let files = filter isJs entries
      nested <- concat <$> mapM walk dirs
      pure (files ++ nested)
    isJs p = FilePath.takeExtension p `elem` [".js", ".mjs", ".cjs"]

-- | Parse with the module goal (what bundlers and code generators use),
-- falling back to the script goal.
parseEither :: BS.ByteString -> Either String (Bool, AST.JSAST)
parseEither src = case parseModuleByteString src of
  Right ast -> Right (True, ast)
  Left modErr -> case parseByteString src of
    Right ast -> Right (False, ast)
    Left scriptErr -> Left ("module: " ++ modErr ++ "\nscript: " ++ scriptErr)

render :: AST.JSAST -> BS.ByteString
render = LBS.toStrict . Blaze.toLazyByteString . renderJS

-- | The multi-line prefix the detached rendering is spliced after.
detachPrefix :: BS.ByteString
detachPrefix = BS8.intercalate "\n" (replicate 40 "var prefixLine = 0;")

-- | Render the statements of @src@ after 'detachPrefix'.
renderDetached :: Bool -> BS.ByteString -> Either String BS.ByteString
renderDetached isModule src = do
  pre <- parseByteString detachPrefix
  body <- (if isModule then parseModuleByteString else parseByteString) (BS8.cons '\n' src)
  case (pre, body) of
    (AST.JSAstProgram ps _, AST.JSAstProgram ss annot) ->
      Right (render (AST.JSAstProgram (ps ++ ss) annot))
    (AST.JSAstProgram ps _, AST.JSAstModule items annot) ->
      Right (render (AST.JSAstModule (map AST.JSModuleStatementListItem ps ++ items) annot))
    _ -> Left "unexpected AST shape"

-- | Standalone and detached round trips of one file, optionally validated
-- with @node --check@.
checkFile :: Bool -> FilePath -> Expectation
checkFile nodeCheck path = do
  src <- BS.readFile path
  case parseEither src of
    Left err -> expectationFailure ("parse failed: " ++ err)
    Right (isModule, ast) -> do
      let out = render ast
      expectSame "standalone" src out
      ext <- if nodeCheck then nodeExtFor isModule src else pure Nothing
      forM_ ext $ \e -> nodeCheckOk e out `shouldReturn` Right ()
      unless (hasHashbang src) $ case renderDetached isModule src of
        Left err -> expectationFailure ("detached parse failed: " ++ err)
        Right detached -> do
          expectSame "detached" (detachPrefix <> "\n" <> src) detached
          forM_ ext $ \e -> nodeCheckOk e detached `shouldReturn` Right ()
  where
    -- A hashbang is only valid at the very start of the input.
    hasHashbang = BS.isPrefixOf "#!"

-- | Byte-for-byte comparison reporting the first difference with context.
--
-- The one tolerated difference is the spelling of numeric literals: the AST
-- stores their values, not their source text, so @0xFF@ re-renders as
-- @0xff@ and @1.0@ as @1@ (followed, in a standalone render, by the spaces
-- the printer pads with to reach the next token's original column).
expectSame :: String -> BS.ByteString -> BS.ByteString -> Expectation
expectSame label expected actual =
  forM_ (firstDifference expected actual) $ \(at, at') ->
    expectationFailure (label ++ " round trip differs at byte " ++ show at
      ++ "\n  expected: " ++ show (window at expected)
      ++ "\n  actual:   " ++ show (window at' actual))
  where
    window at = BS.take 120 . BS.drop (max 0 (at - 40))

-- | Offsets (expected, actual) of the first difference that is not a
-- re-spelt numeric literal, if any.
firstDifference :: BS.ByteString -> BS.ByteString -> Maybe (Int, Int)
firstDifference e a = go 0 0
  where
    go i j
      | i + k >= BS.length e && j + k >= BS.length a = Nothing
      | otherwise = case numberAt (i + k - back) of
          Just le | Just la <- numberLenAt a (j + k - back) ->
            let ie = i + k - back + le
                ja = j + k - back + la
            in go ie (ja + padding (le - la) ie ja)
          _ -> Just (i + k, j + k)
      where
        k = commonPrefix (BS.drop i e) (BS.drop j a)
        back = min k (BS.length (BS8.takeWhileEnd isNumChar (BS.take (i + k) e)))
    -- A numeric literal starts here, not inside an identifier.
    numberAt s
      | s > 0 && isIdentChar (BS8.index e (s - 1)) = Nothing
      | otherwise = numberLenAt e s
    padding pad ie ja
      | pad > 0 && spaces a ja == spaces e ie + pad = pad
      | otherwise = 0
    spaces bs n = BS.length (BS8.takeWhile (== ' ') (BS.drop n bs))
    commonPrefix x y = length (takeWhile id (BS.zipWith (==) x y))
    isIdentChar c = isNumChar c || c == '$'

-- | Length of the numeric literal starting at an offset, if one does.
numberLenAt :: BS.ByteString -> Int -> Maybe Int
numberLenAt bs s = case BS8.unpack (BS.take 2 (BS.drop s bs)) of
  (c : rest) | isDigitC c || (c == '.' && take 1 rest /= [] && all isDigitC (take 1 rest)) ->
    Just (scan (isRadix (c : rest)) s - s)
  _ -> Nothing
  where
    isRadix ('0' : r : _) = r `elem` ("xXbBoO" :: String)
    isRadix _ = False
    scan radix i
      | i >= BS.length bs = i
      | isNumChar c = scan radix (i + 1)
      | (c == '+' || c == '-') && not radix && BS8.index bs (i - 1) `elem` ("eE" :: String) = scan radix (i + 1)
      | otherwise = i
      where
        c = BS8.index bs i
    isDigitC c = c >= '0' && c <= '9'

isNumChar :: Char -> Bool
isNumChar c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_' || c == '.'

-- | The file extension under which node accepts the original source
-- (@.mjs@ for the module goal, @.cjs@ for scripts), or 'Nothing' if it
-- rejects it either way — then the output cannot be held to it.
nodeExtFor :: Bool -> BS.ByteString -> IO (Maybe String)
nodeExtFor isModule src = firstOk (if isModule then [".mjs", ".cjs"] else [".cjs", ".mjs"])
  where
    firstOk [] = pure Nothing
    firstOk (e : es) = do
      r <- nodeCheckOk e src
      either (const (firstOk es)) (const (pure (Just e))) r

-- | Run @node --check@ on the given source saved with extension @ext@.
nodeCheckOk :: String -> BS.ByteString -> IO (Either String ())
nodeCheckOk ext out =
  Temp.withSystemTempFile ("ljs-corpus" ++ ext) $ \tmp h -> do
    BS.hPut h out
    IO.hClose h
    (code, _, err) <- Process.readProcessWithExitCode "node" ["--check", tmp] ""
    pure (if code == ExitSuccess then Right () else Left err)
