-- | One rejected expression per file under @test/errors@, compiled
-- out-of-process and its diagnostic compared against @test/golden@.
--
-- They read GHC's rendering of the errors, so they only mean anything on the
-- compiler in @tested-with@, and are behind the @golden@ flag. Refresh with
-- @cabal test cronic-golden --test-options=--accept@.
module Main (main) where

import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (void)
import Data.ByteString.Lazy qualified as BL
import Data.List (isPrefixOf, sort)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import System.Directory
  ( doesDirectoryExist
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (isExtensionOf, replaceExtension, takeFileName, (</>))
import System.IO (hClose, hPutStr, openTempFile)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit

main :: IO ()
main = do
  setLocaleEncoding utf8
  goldens <- errorGoldens
  defaultMain goldens

errorGoldens :: IO TestTree
errorGoldens = either broken goldens <$> setup
  where
    dir = "test/errors"

    setup =
      doesDirectoryExist dir >>= \case
        False -> pure (Left (dir <> " not found. Run the test suite from the project root"))
        True -> do
          files <- sort . filter ("hs" `isExtensionOf`) <$> listDirectory dir
          fmap (\ghc -> (ghc, files)) <$> resolveGhc

    goldens (ghc, files) =
      testGroup
        "error goldens"
        [ goldenVsString
            name
            ("test/golden" </> replaceExtension name "golden")
            (encodeUtf8 <$> compileError ghc (dir </> name))
        | name <- files
        ]

    -- A rejected expression can itself hold non-ASCII, which a Char8 pack
    -- would truncate.
    encodeUtf8 = BL.fromStrict . TE.encodeUtf8 . T.pack

    -- One loud failure rather than fourteen confusing ones.
    broken why = testGroup "error goldens" [testCase "setup" (assertFailure why)]

-- | How to run GHC over a rejected expression.
--
-- Locally, a bare @ghc@ finds the library through the package environment file
-- cabal writes for the project. @CRONIC_GHC@ overrides it.
data GhcCmd = GhcCmd FilePath [String]

-- | The first invocation that can actually see @Cronic@, or an explanation of
-- why there isn't one. @CRONIC_GHC@ is taken at its word, so an override that
-- cannot load the library surfaces as failing goldens.
resolveGhc :: IO (Either String GhcCmd)
resolveGhc =
  lookupEnv "CRONIC_GHC" >>= \case
    Just prog -> pure (Right (GhcCmd prog []))
    Nothing -> probeFor [GhcCmd "ghc" [], GhcCmd "cabal" ["-v0", "exec", "--", "ghc"]]
  where
    probeFor candidates = do
      tmp <- getTemporaryDirectory
      try (writeProbe tmp) >>= \case
        Left e -> pure (Left ("could not write the GHC probe: " <> show (e :: SomeException)))
        Right probe -> go tmp probe candidates `finally` ignoring (removeFile probe)

    writeProbe tmp =
      bracket (openTempFile tmp "cronic-golden-probe.hs") (hClose . snd) $
        \(probe, h) -> do
          hPutStr h (unlines ["module CronicGoldenProbe () where", "import Cronic ()"])
          pure probe

    ignoring act = void $ try @SomeException act

    go _ _ [] =
      pure . Left $
        "no GHC could load the cronic library. Tried a bare 'ghc' (which needs "
          <> "the package environment file cabal writes) and 'cabal exec -- ghc'. "
          <> "Set CRONIC_GHC to a command that has the library in scope."
    go tmp probe (c : cs) = do
      ok <- runsClean c ["-outputdir", tmp] probe
      if ok then pure (Right c) else go tmp probe cs

    runsClean cmd extra path =
      try @SomeException (ghcProcess cmd extra path) >>= \case
        Right (ExitSuccess, _, _) -> pure True
        _ -> pure False

ghcProcess :: GhcCmd -> [String] -> FilePath -> IO (ExitCode, String, String)
ghcProcess (GhcCmd prog pre) extra path =
  readProcessWithExitCode
    prog
    ( pre
        <> [ "-fno-code"
           , "-v0"
           , "-fdiagnostics-color=never"
           , "-fno-diagnostics-show-caret"
           ]
        <> extra
        <> [path]
    )
    ""

compileError :: GhcCmd -> FilePath -> IO String
compileError ghc path = do
  (code, _out, err) <- ghcProcess ghc [] path
  pure $ case code of
    ExitSuccess -> "expected " <> takeFileName path <> " to fail to compile, but it did not\n"
    _ -> map toAscii (unlines (dropPreamble (lines err)))
  where
    -- Drop anything the launcher printed before GHC's own diagnostic.
    dropPreamble = dropWhile (not . (path `isPrefixOf`))

-- | GHC renders its bullet and name quotes as Unicode or ASCII depending on
-- what the locale encoding takes. Fold to ASCII so the goldens do not care.
toAscii :: Char -> Char
toAscii '\x2022' = '*'
toAscii '\x2018' = '\''
toAscii '\x2019' = '\''
toAscii c = c
