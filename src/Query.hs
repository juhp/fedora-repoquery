{-# LANGUAGE OverloadedStrings #-}

module Query (
  repoqueryCmd,
  queryFormatAllowed,
  DnfOption(..)
  ) where

import Control.Monad.Extra
import qualified Data.ByteString.Lazy.Char8 as B
import Data.Char (isSpace)
import Data.List.Extra
import Data.Maybe (fromMaybe, isJust, isNothing)
import Safe (lastMay)
import System.Directory (doesFileExist, findExecutable)
import System.Exit (exitFailure, ExitCode(ExitSuccess))
import System.FilePath (takeBaseName, (<.>))
import System.Process.Typed (proc, readProcess)

import Arch
import Common (warning)
import Release (getRelease)
import Types
import URL (FileDir(Dir), URL, renderUrl)

data DnfOption =
  DnfFlag String | DnfOption String String
  deriving Eq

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

repoqueryCmd :: Bool -> Bool -> Verbosity -> Bool -> Bool -> Bool -> Bool
             -> Maybe Release -> RepoSource -> Arch -> Arch -> Bool
             -> [DnfOption] -> [String] -> IO [String]
repoqueryCmd dnf4 debug verbose output multiple dynredir checkdate mrelease reposource sysarch arch testing opts args = do
    repoConfigs <-
      case mrelease of
        Nothing -> return []
        Just release -> getRelease debug dynredir True checkdate reposource release sysarch (Just arch) testing
    -- dnf5 writes repo update output to stdout
    -- https://github.com/rpm-software-management/dnf5/issues/1361
    -- but seems to cache better
    mdnf5 <- if dnf4 then return Nothing else findExecutable "dnf5"
    let queryformat =
          "%{name}-%{version}-%{release}.%{arch} (%{repoid})" ++
          if isJust mdnf5 then "\n" else ""
    -- LANG=C.utf8
    rhsm <- doesFileExist "/etc/dnf/plugins/subscription-manager.conf"
    let cmdargs = "repoquery" :
                  -- for dnf5 does not suppress repodata downloading
                  ["--quiet" | verbose /= Verbose || not debug] ++
                  -- https://bugzilla.redhat.com/show_bug.cgi?id=1876828
                  ["--disableplugin=subscription-manager" | rhsm] ++
                  ["--queryformat=" ++ queryformat | queryFormatAllowed opts] ++
                  ["--setopt=module_platform_id=platform:" ++ platform | Just release <- [mrelease], Just platform <- [modularPlatform release]] ++
                  concatMap renderRepoConfig repoConfigs ++
                  map (renderOption . tweakQfOpt (isJust mdnf5)) opts ++ args
    -- FIXME drop "/usr/bin/"?
    let dnf = fromMaybe "/usr/bin/dnf-3" mdnf5
    when debug $
      warning $ unwords $ ('\n' : takeBaseName dnf) : map show cmdargs
    -- We have to be careful here: this can be a very large output
    -- https://bugzilla.redhat.com/show_bug.cgi?id=2493905
    (ok, out, err) <- readProcess $ proc dnf cmdargs
    unless (B.null err) $ B.putStr err
    unless (B.null out) $ do
      unless (not checkdate || isNothing mrelease || multiple) $ warning ""
      when output $
        B.putStr out
    unless (ok == ExitSuccess) exitFailure
    return $ map B.unpack . B.lines $ out
  where
    tweakQfOpt dnf5 opt =
        case opt of
          DnfOption "queryformat" fv -> DnfOption "queryformat" (tweakQf fv)
          _ -> opt
      where
        -- dnf5 doesn't append \n to queryformat
        tweakQf fv =
          expandQf fv ++
          case lastMay fv of
            Just lc | dnf5 -> if isSpace lc then "" else "\n"
            _ -> ""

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

renderRepoConfig :: (String, URL) -> [String]
renderRepoConfig (name, url) =
  ["--repofrompath=" ++ name ++ "," ++ renderUrl Dir url,
   "--repo=" ++ name,
   "--setopt=" ++ name ++ ".metadata_expire=6h",
   -- avoid failing silently for 404 etc
   "--setopt=" ++ name ++ ".skip_if_unavailable=0"]
