{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StaticPointers #-}

-- | Hooks of the @hswlroots@ package.
--
-- wlroots includes @xdg-shell-protocol.h@ and @wlr-layer-shell-unstable-v1-protocol.h@
-- from its own headers and expects the user to provide them. This generates them with
-- @wayland-scanner@ from the XML of @wayland-protocols@ and @wlr-protocols@, before the
-- library is built. It also makes the client side of @keyboard-shortcuts-inhibit@,
-- which the library speaks to the compositor it runs under (see
-- "Wlroots.ShortcutsInhibit").
--
-- The output goes to the library's autogen directory under @dist-newstyle@, which
-- Cabal already puts on the C include path.
module SetupHooks (setupHooks) where

import Control.Monad (filterM, when)
import Control.Monad.IO.Class (liftIO)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Distribution.Simple.LocalBuildInfo (interpretSymbolicPathLBI)
import Distribution.Simple.SetupHooks
  ( BuildHooks (..),
    Component (..),
    Dict (..),
    Location (..),
    PreBuildComponentInputs (..),
    RulesM,
    SetupHooks (..),
    TargetInfo (..),
    addRuleMonitors,
    autogenComponentModulesDir,
    cSources,
    componentBuildDir,
    libBuildInfo,
    mkCommand,
    monitorFileHashed,
    noBuildHooks,
    noSetupHooks,
    registerRule_,
    rules,
    staticRule,
  )
import Distribution.Utils.Path (getSymbolicPath, makeRelativePathEx)
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    findExecutable,
    listDirectory,
    makeAbsolute,
    removeFile,
    removePathForcibly,
  )
import System.FilePath (dropExtension, normalise, takeDirectory, takeExtension)
import qualified System.FilePath as FP
import System.Process (readProcess, readProcessWithExitCode)

setupHooks :: SetupHooks
setupHooks =
  noSetupHooks
    { buildHooks =
        noBuildHooks
          { preBuildComponentRules = Just (rules (static ()) protocolRules)
          }
    }

-- | Argument of the generation. Cabal re-runs the rule whenever this value differs
-- from the one of the previous build, e.g. after an upgrade of wayland-scanner or
-- of wayland-protocols.
type ScanInput =
  ( FilePath, -- wayland-scanner
    String, -- version of wayland-scanner
    [(FilePath, String, FilePath)], -- the XML of each protocol, the mode of wayland-scanner, and the file made of it
    FilePath, -- output directory
    FilePath, -- build directory of the component
    [FilePath] -- C sources of the component
  )

-- | The generated headers.
headerFiles :: [FilePath]
headerFiles =
  [ "xdg-shell-protocol.h",
    "wlr-layer-shell-unstable-v1-protocol.h",
    "keyboard-shortcuts-inhibit-unstable-v1-client-protocol.h",
    "keyboard-shortcuts-inhibit-unstable-v1-protocol.c"
  ]

-- | The generated Haskell module. Cabal runs a pre-build rule only if one of its
-- outputs is demanded, and a header alone is not: this autogen module is.
versionModule :: FilePath
versionModule = "Wlroots/Generated.hs"

protocolRules :: PreBuildComponentInputs -> RulesM ()
protocolRules PreBuildComponentInputs {localBuildInfo = lbi, targetInfo = target} =
  case targetComponent target of
    -- Only the library compiles C code against the header.
    CLib lib -> do
      let clbi = targetCLBI target
          autogenDir = autogenComponentModulesDir lbi clbi
      scanner <- liftIO findScanner
      -- wayland-scanner prints its version on the standard error
      version <- liftIO (takeWhile (/= '\n') . (\(_, out, err) -> out ++ err) <$> readProcessWithExitCode scanner ["--version"] "")
      xmls <- liftIO findXmls
      let input :: ScanInput
          input =
            ( scanner,
              version,
              xmls,
              interpretSymbolicPathLBI lbi autogenDir,
              interpretSymbolicPathLBI lbi (componentBuildDir lbi clbi),
              map getSymbolicPath (cSources (libBuildInfo lib))
            )
          output = Location autogenDir . makeRelativePathEx
      -- cabal-install skips the build, including these rules, while no monitored
      -- file changes. Watch the files which the headers come from, by their
      -- contents. A wayland-scanner, wayland-protocols or wlr-protocols at another
      -- path is not noticed by this, as the old files do not change: after switching
      -- to one, remove the build directory of this package (or run `cabal clean`).
      addRuleMonitors (monitorFileHashed scanner : [monitorFileHashed xml | (xml, _, _) <- xmls])
      registerRule_ "protocols" $
        staticRule
          (mkCommand (static Dict) (static generate) input)
          []
          (output versionModule :| map output headerFiles)
    _ -> pure ()

-- | @wayland-scanner@ in @PATH@.
findScanner :: IO FilePath
findScanner =
  findExecutable "wayland-scanner" >>= maybe (fail "wayland-scanner not found in PATH") makeAbsolute

-- | The XML of the protocols, in the data directories of @wayland-protocols@
-- (@xdg_shell@) and @wlr-protocols@ (the layer shell), which @pkg-config@ knows, each
-- with the header which is made of it.
findXmls :: IO [(FilePath, String, FilePath)]
findXmls =
  sequence
    [ find "wayland-protocols" ("stable" FP.</> "xdg-shell" FP.</> "xdg-shell.xml") "server-header" "xdg-shell-protocol.h",
      find "wlr-protocols" ("unstable" FP.</> "wlr-layer-shell-unstable-v1.xml") "server-header" "wlr-layer-shell-unstable-v1-protocol.h",
      find "wayland-protocols" ("unstable" FP.</> "keyboard-shortcuts-inhibit" FP.</> "keyboard-shortcuts-inhibit-unstable-v1.xml") "client-header" "keyboard-shortcuts-inhibit-unstable-v1-client-protocol.h",
      find "wayland-protocols" ("unstable" FP.</> "keyboard-shortcuts-inhibit" FP.</> "keyboard-shortcuts-inhibit-unstable-v1.xml") "private-code" "keyboard-shortcuts-inhibit-unstable-v1-protocol.c"
    ]
  where
    find package relative mode header = do
      dir <- takeWhile (/= '\n') <$> readProcess "pkg-config" ["--variable=pkgdatadir", package] ""
      let xml = normalise (dir FP.</> relative)
      found <- doesFileExist xml
      if found then pure (xml, mode, header) else fail (relative ++ " not found: " ++ xml)

generate :: ScanInput -> IO ()
generate (scanner, version, xmls, outDir, buildDir, cSourcePaths) = do
  -- Remove old outputs so that a failed run cannot leave stale files behind.
  mapM_ (removePathForcibly . (outDir FP.</>)) (versionModule : headerFiles)
  -- Cabal only compares a C source with its object file, not with the headers it
  -- includes, so drop the objects to have them compiled against the new header.
  removeObjects buildDir cSourcePaths
  createDirectoryIfMissing True (takeDirectory (outDir FP.</> versionModule))
  mapM_ (\(xml, mode, header) -> readProcess scanner [mode, xml, outDir FP.</> header] "") xmls
  writeFile (outDir FP.</> versionModule) $
    unlines
      [ "module Wlroots.Generated (waylandScannerVersion) where",
        "",
        "-- | Output of @wayland-scanner --version@ which generated the protocol headers.",
        "waylandScannerVersion :: String",
        "waylandScannerVersion = " ++ show version
      ]

-- | Recursively remove the object files built from the given C sources.
removeObjects :: FilePath -> [FilePath] -> IO ()
removeObjects dir sources = do
  exists <- doesDirectoryExist dir
  when exists $ do
    entries <- map (dir FP.</>) <$> listDirectory dir
    mapM_ (`removeObjects` sources) =<< filterM doesDirectoryExist entries
    mapM_ removeFile . filter isObject =<< filterM doesFileExist entries
  where
    isObject path =
      takeExtension path `elem` [".o", ".dyn_o", ".p_o", ".p_dyn_o"]
        && any (\src -> normalise (dropExtension src) `isSuffixOf` dropExtension path) sources
