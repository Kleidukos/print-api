module NoLibrary (spec) where

import Control.Exception (finally, try)
import System.Directory qualified as Directory
import System.Process.Typed qualified as Process
import Test.Tasty
import Test.Tasty.HUnit

import PrintApi.CLI.Cmd.Dump (LibraryNotFound (..))
import PrintApi.CLI.Cmd.Dump qualified as Dump
import Utils

spec :: TestTree
spec =
  testGroup
    "Package without a library"
    [ testCase
        "A package with only an executable gives LibraryNotFound (issue #41)"
        testExecutableOnlyPackage
    ]

-- | The exe-only fixture has an executable and no library, so cabal does
-- not register a unit for it. Before the fix, GHC stopped with
-- "cannot satisfy -package exe-only".
testExecutableOnlyPackage :: Assertion
testExecutableOnlyPackage = do
  originalDir <- Directory.getCurrentDirectory
  fixtureDir <- Directory.makeAbsolute "test/fixtures/exe-only"
  libdir <- getLibdir
  flip finally (Directory.setCurrentDirectory originalDir) $ do
    Directory.setCurrentDirectory fixtureDir
    buildExit <-
      Process.runProcess $
        Process.shell "cabal build --write-ghc-environment-files=always"
    assertExitSuccess "Build exe-only fixture" buildExit
    result <- try $ Dump.computePackageAPI False libdir [] "exe-only"
    case result of
      Left exception -> assertEqual "exception" (LibraryNotFound "exe-only") exception
      Right api -> assertFailure $ "Expected LibraryNotFound, but got an API:\n" <> api
