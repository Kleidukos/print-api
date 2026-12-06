module IgnoreList where

import Data.ByteString.Lazy (LazyByteString)
import Data.List.Extra qualified as List
import Data.Version (showVersion)
import Language.Haskell.Syntax.Module.Name (mkModuleName)
import System.Info (fullCompilerVersion, os)
import System.Process.Typed qualified as Process
import Test.Tasty
import Test.Tasty.Golden
import Utils
import qualified Data.ByteString.Lazy as ByteString
import qualified System.Directory as Directory 

import qualified System.IO as System
import Control.Exception (finally)

import qualified PrintApi.CLI.Cmd.Dump as Dump

diffCmd :: String -> String -> [String]
diffCmd ref new = ["diff", "-u", ref, new]

spec :: TestTree
spec = testGroup "Ignore list"
  [ goldenVsStringDiff
        "User-supplied ignore list"
        diffCmd
        expectedApiPath
        generateVectorAPIWithIgnoreList
  ]

expectedApiPath :: FilePath
expectedApiPath =
  "test/golden/vector-expected-api-" <> os <> "-" <> showVersion fullCompilerVersion <> ".txt"

generateVectorAPIWithIgnoreList :: IO LazyByteString
generateVectorAPIWithIgnoreList = do
  originalDir <- Directory.getCurrentDirectory
  fixtureDir <- Directory.makeAbsolute "test/fixtures/vector-0.13.1.0"
  ignoreListPath <- Directory.makeAbsolute "test/golden/vector-ignore-list.txt"
  actualApiPath <- Directory.makeAbsolute "test/golden/vector-actual-api.txt"
  libdir <- getLibdir
  flip finally (Directory.setCurrentDirectory originalDir) $ do
    Directory.setCurrentDirectory fixtureDir
    let buildVector = Process.shell "cabal build -j --write-ghc-environment-files=always --ghc-options=-haddock"
    assertExitSuccess "Build vector" =<< Process.runProcess buildVector
    modules <- lines <$> System.readFile ignoreListPath
    let ignoredModules = List.map mkModuleName modules
    actualAPI <- Dump.computePackageAPI False libdir ignoredModules "vector"
    System.writeFile actualApiPath actualAPI
    ByteString.readFile actualApiPath
