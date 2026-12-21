module Dnf (
  Dnf(..), DnfOption(..), discoverDnf, dnfArgs, queryFormatAllowed,
  runDnf, captureDnf
  ) where

import Control.Monad (unless, when)
import qualified Data.ByteString.Lazy.Char8 as B
import Data.Char (isSpace)
import Data.List.Extra (lower)
import Data.Maybe (fromMaybe, isJust)
import Safe (lastMay)
import SimpleCmd (warning)
import System.Directory (doesFileExist, findExecutable)
import System.Exit (exitFailure, ExitCode(ExitSuccess))
import System.FilePath (takeBaseName, (<.>))
import System.Process.Typed (proc, readProcess)

import Types
import URL (FileDir(Dir), renderUrl)

data Dnf = Dnf
  { executable :: FilePath
  , isDnf5 :: Bool
  , subscriptionManager :: Bool
  }

discoverDnf :: Options -> IO Dnf
discoverDnf options = do
  dnf5 <- if useDnf4 options then return Nothing else findExecutable "dnf5"
  rhsm <- doesFileExist "/etc/dnf/plugins/subscription-manager.conf"
  return $ Dnf (fromMaybe "/usr/bin/dnf-3" dnf5) (isJust dnf5) rhsm

data DnfOption =
  DnfFlag String | DnfOption String String
  deriving (Eq, Show)

renderOption :: DnfOption -> String
renderOption (DnfFlag o) = '-' : '-' : o
renderOption (DnfOption o v) = '-' : '-' : o ++ '=' : v

noQueryFormatOptions :: [String]
noQueryFormatOptions =
  [
    -- from dnf5 repoquery.cpp pkg_attrs_options
    "conflicts",
    "depends",
    "enhances",
    "obsoletes",
    "provides",
    "recommends",
    "requires",
    "requires-pre",
    "suggests",
    "supplements",
    -- others conflicting with '--qf'
    "info",
    "list",
    "location",
    "source",
    "sourcerpm",
    "queryformat",
    "changelogs"
  ]

queryFormatAllowed :: [DnfOption] -> Bool
queryFormatAllowed = not . any ((`elem` noQueryFormatOptions) . name)
  where
    name (DnfFlag o) = o
    name (DnfOption o _) = o

dnfArgs :: Dnf -> Options -> Maybe Release -> [Repo] -> [DnfOption] -> [String] -> [String]
dnfArgs dnf options release repos opts args =
  "repoquery" :
  ["--quiet" | verbosity options /= Verbose || not (debug options)] ++
  ["--disableplugin=subscription-manager" | subscriptionManager dnf] ++
  ["--queryformat=" ++ defaultFormat | queryFormatAllowed opts] ++
  ["--setopt=module_platform_id=platform:" ++ platform | Just platform <- [release >>= modularPlatform]] ++
  concatMap renderRepoConfig repos ++ map render opts ++ args
  where
    defaultFormat = "%{name}-%{version}-%{release}.%{arch} (%{repoid})" ++ newline
    newline = if isDnf5 dnf then "\n" else ""
    render (DnfOption "queryformat" qf) =
      "--queryformat=" ++ expandQf qf ++
      case lastMay qf of
        Just c | not (isSpace c) -> newline
        _ -> ""
    render opt = renderOption opt

-- Keep large query results as bytes until a caller needs individual lines.
runDnf :: Dnf -> Options -> Bool -> [String] -> IO ()
runDnf dnf options separate args = do
  out <- execute dnf options args
  when (separate && not (B.null out)) $ warning ""
  B.putStr out

captureDnf :: Dnf -> Options -> [String] -> IO [String]
captureDnf dnf options args = map B.unpack . B.lines <$> execute dnf options args

execute :: Dnf -> Options -> [String] -> IO B.ByteString
execute dnf options args = do
  let program = executable dnf
  when (debug options) $
    warning $ unwords $ ('\n' : takeBaseName program) : map show args
  (ok, out, err) <- readProcess $ proc program args
  B.putStr err
  unless (ok == ExitSuccess) $ do
    B.putStr out
    exitFailure
  return out

expandQf :: String -> String
expandQf qf =
  case lower qf of
    "n" -> "%{name}"
    "nv" -> "%{name}-%{version}"
    "nvr" -> expandQf "nv" ++ "-%{release}"
    "nvra" -> expandQf "nvr" <.> "%{arch}"
    -- fixme? check order correct for epoch
    "envr" -> "%{epoch}:" ++ expandQf "nvr"
    "envra" -> "%{epoch}:" ++ expandQf "nvra"
    "default" -> "%{full_nevra}"
    "s" -> "%{source_name}"
    "srpm" -> "%{sourcerpm}"
    _ -> qf

renderRepoConfig :: Repo -> [String]
renderRepoConfig repo =
  let name = repoId repo
      url = repoUrl repo
  in ["--repofrompath=" ++ name ++ "," ++ renderUrl Dir url,
      "--repo=" ++ name,
      "--setopt=" ++ name ++ ".metadata_expire=6h",
      -- avoid failing silently for 404 etc
      "--setopt=" ++ name ++ ".skip_if_unavailable=0"]
