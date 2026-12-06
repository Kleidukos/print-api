{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use mapMaybe" #-}
{-# HLINT ignore "Functor law" #-}

-- |
--  Module      : PrintApi.CLI.Cmd.Dump
--  Copyright   : © Hécate, 2024
--  License     : MIT
--  Maintainer  : hecate@glitchbra.in
--  Visibility  : Public
--
--  The processing of package information
module PrintApi.CLI.Cmd.Dump
  ( run
  , computePackageAPI
  , LibraryNotFound (..)
  ) where

import Control.Exception (Exception (..), handle, throwIO)
import Control.Monad.IO.Class
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.List qualified as List
import Data.List.Extra qualified as List
import Data.Maybe
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE
import GHC
  ( Module
  , ModuleInfo
  , getModuleInfo
  , getNamePprCtx
  , lookupName
  , lookupQualifiedModule
  , modInfoExports
  , modInfoIface
  , moduleName
  , parseDynamicFlags
  , runGhc
  , setProgramDynFlags
  )
import GHC.Core.Class (classMinimalDef)
import GHC.Core.InstEnv (ClsInst, instEnvElts, instanceHead)
import GHC.Data.FastString (fsLit)
import GHC.Driver.DynFlags (PackageArg (..))
import GHC.Driver.Env (hscEPS, hsc_units)
import GHC.Driver.Monad (Ghc, getSession, getSessionDynFlags)
import GHC.Driver.Ppr (showSDocForUser)
import GHC.Hs.Doc (Docs (..), WithHsDocIdentifiers (..))
import GHC.Hs.DocString (HsDocStringChunk (..), docStringChunks)
import GHC.Plugins (ModIface_ (mi_docs), PkgQual (..), tyConClass_maybe)
import GHC.Types.Name (NamedThing (..), nameOccName, stableNameCmp)
import GHC.Types.SrcLoc (Located, noLoc, unLoc)
import GHC.Types.TyThing (TyThing (..), tyThingParent_maybe)
import GHC.Types.TyThing.Ppr (pprTyThing)
import GHC.Unit.External (eps_inst_env)
import GHC.Unit.Info (PackageName (..), UnitInfo, unitExposedModules, unitId, unitPackageName)
import GHC.Unit.Module (ModuleName, mkModuleName)
import GHC.Unit.State (explicitUnits, lookupPackageName, lookupUnit, lookupUnitId)
import GHC.Unit.Types (UnitId)
import GHC.Utils.Logger (HasLogger (..))
import GHC.Utils.Outputable
  ( Depth (..)
  , IsDoc (..)
  , IsLine (..)
  , IsOutput (..)
  , Outputable (..)
  , SDoc
  , hang
  , nest
  , withUserStyle
  )
import System.Exit (exitFailure)
import System.IO qualified as System
import System.OsPath (OsPath)
import System.OsPath qualified as OsPath
import Prelude hiding ((<>))

import GHC.Compat as Compat
import PrintApi.IgnoredDeclarations

run
  :: FilePath
  -> Maybe OsPath
  -> Bool
  -> String
  -> IO ()
run root mIgnoreList usePublicOnly packageName = handle reportLibraryNotFound $ do
  case mIgnoreList of
    Nothing -> do
      rendered <- computePackageAPI usePublicOnly root [] packageName
      liftIO $ putStrLn rendered
    Just ignoreListPath -> do
      userIgnoredModules <- do
        ignoreListFilePath <- liftIO $ OsPath.decodeFS ignoreListPath
        modules <- lines <$> liftIO (System.readFile ignoreListFilePath)
        pure $ List.map mkModuleName modules
      rendered <- computePackageAPI usePublicOnly root userIgnoredModules packageName
      liftIO $ putStrLn rendered

-- | GHC does not know a library with the given package name.
newtype LibraryNotFound = LibraryNotFound String
  deriving stock (Eq, Show)

instance Exception LibraryNotFound where
  displayException (LibraryNotFound packageName) =
    List.intercalate
      "\n"
      [ "print-api: no library found for the package '" <> packageName <> "'."
      , "Possible causes:"
      , "  * The package has no library. A package that contains only executables has no API."
      , "  * The package is not built. Run `cabal build --write-ghc-environment-files=alwaysu, then run print-api in the directory of the package."
      , "  * The package name is not correct."
      ]

-- | Print the message without a call stack, then stop with an error code.
reportLibraryNotFound :: LibraryNotFound -> IO a
reportLibraryNotFound exception = do
  System.hPutStrLn System.stderr (displayException exception)
  exitFailure

computePackageAPI
  :: Bool
  -> FilePath
  -> [ModuleName]
  -> String
  -> IO String
computePackageAPI usePublicOnly root userIgnoredModules packageName = runGhc (Just root) $ do
  let baseFlags =
        [ "-dppr-cols=1000"
        , "-fprint-explicit-runtime-reps"
        , "-fprint-explicit-foralls"
        ]
      applyFlags :: [String] -> Ghc ()
      applyFlags flags = do
        dflags <- getSessionDynFlags
        logger <- getLogger
        (dflags', _fileish_args, _dynamicFlagWarnings) <-
          GHC.parseDynamicFlags logger dflags (map noLoc flags :: [Located String])
        _ <- setProgramDynFlags dflags'
        pure ()
      wantedName = PackageName $ fsLit packageName

  -- GHC stops with "cannot satisfy -package" when no unit has the package
  -- name. Thus the first step is to load the package databases without the
  -- `-package` flag, and to make sure that the package is there.
  applyFlags baseFlags
  knownUnits <- hsc_units <$> getSession
  case lookupPackageName knownUnits wantedName of
    Nothing -> liftIO $ throwIO $ LibraryNotFound packageName
    Just _ -> pure ()

  applyFlags ["-package=" ++ packageName]
  dflags <- getSessionDynFlags
  unit_state <- hsc_units <$> getSession
  let
    -- The package databases can hold several units with the same package
    -- name (for example the local build and other versions in the cabal
    -- store). 'lookupPackageName' returns an arbitrary one of them, and
    -- `-package=NAME` exposes the newest one, which is not always the
    -- local build. The GHC env file exposes the local build by
    -- its unit id, so units exposed by id come first.
    explicitUnitInfos =
      [ (arg, info)
      | (unit, arg) <- explicitUnits unit_state
      , Just info <- [lookupUnit unit_state unit]
      , unitPackageName info == wantedName
      ]
    isExposedById = \case
      (Just (UnitIdArg _), _) -> True
      _ -> False
    (exposedById, exposedByName) = List.partition isExposedById explicitUnitInfos
    exposedUnitInfos = map snd (exposedById ++ exposedByName)
  unitInfo <- case exposedUnitInfos of
    info : _ -> pure info
    [] -> do
      unitId <- case lookupPackageName unit_state wantedName of
        Just unitId -> pure unitId
        Nothing -> fail "failed to find package"
      case lookupUnitId unit_state unitId of
        Just info -> pure info
        Nothing -> fail "unknown package"

  decls_doc <- reportUnitDecls usePublicOnly userIgnoredModules unitInfo
  insts_doc <- reportInstances

  name_ppr_ctx <- GHC.getNamePprCtx
  pure $ List.trim $ showSDocForUser dflags unit_state name_ppr_ctx (vcat [decls_doc, insts_doc])

reportUnitDecls :: Bool -> [ModuleName] -> UnitInfo -> Ghc SDoc
reportUnitDecls usePublicOnly userIgnoredModules unitInfo = do
  let exposed :: [ModuleName]
      exposed = map fst (unitExposedModules unitInfo)
  vcat <$> mapM (reportModuleDecls usePublicOnly userIgnoredModules $ unitId unitInfo) exposed

reportModuleDecls :: Bool -> [ModuleName] -> UnitId -> ModuleName -> Ghc SDoc
reportModuleDecls usePublicOnly userIgnoredModules unitId moduleName
  | moduleName `elem` (userIgnoredModules ++ ignoredModules) = do
      pure $ vcat [modHeader moduleName, text "-- ignored", text ""]
  | otherwise = do
      modl <- GHC.lookupQualifiedModule (OtherPkg unitId) moduleName
      mb_mod_info <- GHC.getModuleInfo modl
      mod_info <- case mb_mod_info of
        Nothing -> fail "Failed to find module"
        Just mod_info -> pure mod_info
      let mDocs =
            mod_info
              & modInfoIface
              & Maybe.fromJust
              & mi_docs
      case mDocs of
        Nothing -> pure empty
        Just docs -> do
          if usePublicOnly
            then
              if isVisible docs
                then extractModuleDeclarations modl mod_info
                else pure empty
            else extractModuleDeclarations modl mod_info

extractModuleDeclarations :: Module -> ModuleInfo -> Ghc SDoc
extractModuleDeclarations modl mod_info = do
  name_ppr_ctx <- Compat.mkNamePprCtxForModule modl mod_info
  let names = modInfoExports mod_info
  -- A name may appear several times in the export list (e.g. a pattern synonym
  -- exported both standalone and bundled with its type), which would otherwise
  -- render the same declaration twice. See issue #44.
  let sorted_names = List.sortOn nameOccName $ List.nubOrdBy stableNameCmp names
  things <-
    sorted_names
      & mapM lookupName
      <&> catMaybes
      <&> filter
        ( \e -> case tyThingParent_maybe e of
            Just parent
              | isExported mod_info (getOccName parent) -> False
            _ -> True
        )
  let contents =
        vcat $
          [ pprTyThing ss thing $$ extras
          | let ss = mkShowSub mod_info
          , thing <- things
          , let extras =
                  case thing of
                    ATyCon tycon
                      | Just cls <- tyConClass_maybe tycon ->
                          nest
                            2
                            (text "{-# MINIMAL" <+> ppr (classMinimalDef cls) <+> text "#-}")
                    _ -> empty
          ]
  pure $ withUserStyle name_ppr_ctx AllTheWay $ hang (modHeader (moduleName modl)) 2 contents <> text ""

reportInstances :: Ghc SDoc
reportInstances = do
  hsc_env <- getSession
  eps <- liftIO $ hscEPS hsc_env
  let instances = eps_inst_env eps
  pure
    $ vcat
    $ [ text ""
      , text ""
      , text "-- Instances:"
      ]
      ++ [ ppr inst
         | inst <- List.sortBy compareInstances (instEnvElts instances)
         , not $ ignoredInstance inst
         ]

compareInstances :: ClsInst -> ClsInst -> Ordering
compareInstances inst1 inst2 =
  mconcat
    [ stableNameCmp (getName cls1) (getName cls2)
    ]
  where
    (_, cls1, _tys1) = instanceHead inst1
    (_, cls2, _tys2) = instanceHead inst2

modHeader :: ModuleName -> SDoc
modHeader moduleName =
  vcat
    [ text ""
    , text "module" <+> ppr moduleName <+> text "where"
    , text ""
    ]

isVisible :: Docs -> Bool
isVisible moduleDocs =
  let mModuleHeader = moduleDocs.docs_mod_hdr
   in case mModuleHeader of
        Nothing -> False
        Just hsDoc ->
          let chunks = unLoc <$> docStringChunks hsDoc.hsDocString
              fields' = fmap (\(HsDocStringChunk bs) -> TE.decodeUtf8 bs) chunks
              fields =
                fields'
                  & filter (not . Text.null)
                  & fmap parseField
                  & Maybe.catMaybes
           in List.elem ("visibility", "public") fields

parseField :: Text -> Maybe (Text, Text)
parseField source =
  let pairs = source & Text.splitOn ":"
   in case pairs of
        (x : y : _) -> Just (transformField x, transformField y)
        _ -> Nothing

transformField :: Text -> Text
transformField = Text.toLower . Text.strip
