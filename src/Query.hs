module Query (
  Selection(..), QueryMode(..), queryMode, runQuery, whatRequiresSource
  ) where

import Control.Concurrent.Extra (once)
import Control.Monad (forM_, unless, when)
import Data.Either (partitionEithers)
import Data.List.Extra (partition, word1)
import Data.Maybe (isNothing)
import SimpleCmd (error', warning)

import Arch
import Dnf
import Release
import Types

data Selection = Selection
  { allReleases :: Maybe AllReleases
  , minorReleases :: Bool
  , requestedArchs :: [Arch]
  }

data QueryMode = ShowRelease | Repoquery | WhatRequiresSource
  deriving (Eq, Show)

queryMode :: [DnfOption] -> [String] -> Either String (QueryMode,[DnfOption])
queryMode [] [] = Right (ShowRelease,[])
queryMode opts _ =
  case partition (== DnfFlag "whatrequires-source") opts of
    ([],_) -> Right (Repoquery,opts)
    ([_],rest) -> Right (WhatRequiresSource,rest)
    _ -> Left "more than one --whatrequires-source option"

runQuery :: Options -> Selection -> [DnfOption] -> [String] -> IO ()
runQuery options selection flags positional = do
  let (args,releases) = partitionEithers $ map eitherRelease positional
      group = allReleases selection
      archs = requestedArchs selection
      system = sysArch options
  (mode,opts) <- either error' return $ queryMode flags args
  when (null releases && isNothing group) $ do
    unless (null archs) $ error' "--basearch only works with a specified release"
    when (verbosity options == Verbose || debug options) $ warning "(using system repos)"
  (active,targets) <- selectReleases group (minorReleases selection) releases
  let prepare Nothing = return $ const (return [])
      prepare (Just rel) = do
        plan <- resolveRelease options active rel
        cacheRepos system (repositories options . plan)
      defaults = if mode == WhatRequiresSource then [Source,system] else [system]
      selected = if null archs then defaults else archs
      separate = showTime options && length targets == 1 && length archs <= 1
  case mode of
    ShowRelease -> forM_ targets $ \target -> do
      repos <- prepare target
      forM_ selected $ \arch -> repos arch >>= showTimestamps options putStrLn
    _ -> do
      dnf <- discoverDnf options
      forM_ targets $ \target -> do
        repos <- prepare target
        let command = dnfArgs dnf options target
            display queryOpts packages arch = do
              rs <- repos arch
              when (showTime options) $ showTimestamps options warning rs
              runDnf dnf options (separate && not (null rs)) (command rs queryOpts packages)
            provides arch packages = do
              rs <- repos arch
              captureDnf dnf options (command rs (DnfFlag "provides" : opts) packages)
        if mode == WhatRequiresSource
          then do
            requires <- whatRequiresSource system provides args
            unless (null requires) $ mapM_ (display (opts ++ requires) []) selected
          else mapM_ (display opts args) selected

-- Source and system repos are also used by the final whatrequires queries.
cacheRepos :: Arch -> (Arch -> IO [Repo]) -> IO (Arch -> IO [Repo])
cacheRepos system load = do
  source <- once (load Source)
  binary <- once (load system)
  return $ \arch ->
    if arch == Source then source
    else if arch == system then binary
    else load arch

whatRequiresSource :: Arch -> (Arch -> [String] -> IO [String]) -> [String] -> IO [DnfOption]
whatRequiresSource system provides packages = do
  subpackages <- names <$> provides Source packages
  if null subpackages then return [] else do
    capabilities <- names <$> provides system subpackages
    return $ map (DnfOption "whatrequires") capabilities
  where
    names = filter (not . null) . map (fst . word1)
