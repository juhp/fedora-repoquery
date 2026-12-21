{-# LANGUAGE CPP #-}
{-# LANGUAGE ApplicativeDo #-}

-- SPDX-License-Identifier: GPL-3.0-or-later

module Main (main) where

#if !MIN_VERSION_simple_cmd_args(0,1,4)
import Control.Applicative (
  many,
#if !MIN_VERSION_simple_cmd_args(0,1,3)
  (<|>)
#endif
  )
#endif
import Data.Foldable (asum)
#if !MIN_VERSION_base(4,11,0)
import Data.Semigroup ((<>))
#endif
import Options.Applicative (flag', long, option, short, Mod, OptionFields,
#if !MIN_VERSION_simple_cmd_args(0,1,7)
    eitherReader
#endif
    )
import SimpleCmd ((+-+), cmd_)
import SimpleCmdArgs
import System.Environment (getArgs, withArgs)
import System.IO (BufferMode(NoBuffering), hSetBuffering, stdout)

import Arch
import Cache (cacheSize, cleanEmptyCaches)
import List (listVersionsCmd)
import Paths_fedora_repoquery (version)
import Dnf (DnfOption(..))
import Query
import Release (AllReleases(..), downloadServer)
import Types

data Command = Query [DnfOption] [String]
             | CacheSize | CacheEmpties | DnfHelp | ReleaseList

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  args <- getArgs
  if null args
    then withArgs ["--help"] main'
    else main'

main' :: IO ()
main' = do
  sysarch <- getSystemArch
  simpleCmdArgs (Just version) "fedora-repoquery tool for querying Fedora repos for packages."
    ("where RELEASE is {fN or N (fedora), 'rawhide', epelN, epel10.x, epel9-next, cN (centos stream), 'eln'}, with N the release version number." +-+
     "Queryformat supports abbrevs: n,nv,nvr,nvra,envra,default,s,srpm."
     +-+ "<https://github.com/juhp/fedora-repoquery#readme>") $
    commandParser sysarch

commandParser :: Arch -> Parser (IO ())
commandParser sysarch = do
  dnf4 <- switchWith '4' "dnf4" "Use dnf4 instead of dnf5 (if available)"
  level <- flagWith' Quiet 'q' "quiet" "Avoid output to stderr" <|>
           flagWith Normal Verbose 'v' "verbose" "Show stderr from dnf repoquery"
  redirect <- switchLongWith "dynamic" "Redirect each HTTP through mirror"
  time <- switchWith 'T' "time" "Show time-stamp of repos"
  koji <- switchWith 'K' "koji" "Use Koji buildroot"
  mirror <- (Mirror <$> strOptionWith 'm' "mirror" "URL" ("Fedora mirror [default: " ++ downloadServer ++ "]")) <|>
            flagLongWith' CloudFront "cf" "Use CloudFront cache" <|>
            flagWith DownloadFpo DlFpo 'd' "dl" "Use dl.fp.o"
  group <- optional (flagWith' AllFedora 'F' "all-fedora" "Query all current Fedora releases" <|>
                     flagWith' AllEPEL 'E' "all-epel" "Query all current EPEL releases" <|>
                     flagLongWith' AllReleases "all-releases" "Query all current releases" <|>
                     flagLongWith' AllCentos "all-centos" "Query all Centos Stream releases")
  minor <- switchLongWith "minor" "Query active epel minor releases"
  archs <- flagWith' [Source] 's' "source" "Query source repos" <|>
           flagWith' allArchs 'A' "all-archs" "Query all arch repos" <|>
           many (optionWith (eitherReader eitherArch) 'a' "basearch" "ARCH" ("Specify repo arch [default:" +-+ showArch sysarch ++ "]"))
  test <- switchWith 't' "testing" "Fedora updates-testing"
  dbg <- switchWith 'D' "debug" "Show some debug output"
  command <- flagWith' CacheSize 'z' "cache-size" "Show total dnf repo metadata cache disksize"
         <|> flagWith' CacheEmpties 'e' "cache-clean-empty" "Remove empty dnf caches"
         <|> flagLongWith' ReleaseList "list-releases" "List Fedora versions"
         <|> flagLongWith' DnfHelp "help-dnf" "Show dnf --help"
         <|> Query <$> many queryOptions <*> many (strArg "[RELEASE]... [REPOQUERY_OPTS]... [PKGSPECIFIER]...")
  pure (let source = if koji then Koji else Repos mirror
            options = Options {sysArch = sysarch, useDnf4 = dnf4, verbosity = level,
                               showTime = time, debug = dbg,
                               repoOpts = RepoOptions source redirect test}
        in runMain options (Selection group minor archs) command)

runMain :: Options -> Selection -> Command -> IO ()
runMain options selection command =
  case command of
    CacheSize -> cacheSize
    CacheEmpties -> cleanEmptyCaches
    ReleaseList -> listVersionsCmd
    DnfHelp -> cmd_ (if useDnf4 options then "dnf4" else "dnf") ["repoquery", "--help"]
    Query opts args -> runQuery options selection opts args

-- man 8 dnf-repoquery (dnf5-5.2.17.0-2.fc44)
-- https://github.com/rpm-software-management/dnf5/blob/main/doc/commands/repoquery.8.rst

strOption' :: Mod OptionFields String -> Parser String
strOption' = option noLeadingDash
  where
    noLeadingDash :: ReadM String
    noLeadingDash = eitherReader $ \s ->
      case s of
        ('-' : _) -> Left "Value cannot start with '-'"
        _         -> Right s

dnfFlag, dnfOption :: String -> Parser DnfOption
dnfFlag o = flag' (DnfFlag o) (long o)
dnfOption o = DnfOption o <$> strOption' (long o)
dnfFlag', dnfOption' :: Char -> String -> Parser DnfOption
dnfFlag' s l = flag' (DnfFlag l) (short s <> long l)
dnfOption' s l = DnfOption l <$> strOption' (short s <> long l)
dnfFlag'', dnfOption'':: String -> String -> Parser DnfOption
dnfFlag'' s l = flag' (DnfFlag l) (long s <> long l)
dnfOption'' s l = DnfOption l <$> strOption' (long s <> long l)

queryOptions :: Parser DnfOption
queryOptions =
  asum (map dnfOption ["advisories", "advisory-severities", "arch"])
  <|> asum (map dnfFlag ["available", "bugfix"])
  <|> asum (map dnfOption ["bzs", "cves"])
  <|> asum (map dnfFlag ["disable-modular-filtering", "duplicates", "enhancement", "exactdeps", "extras"])
  <|> dnfOption' 'f' "file"
  <|> dnfFlag "installed"
  <|> dnfOption "installed-from-repo"
  <|> dnfFlag "installonly"
  <|> dnfOption "latest-limit"
  <|> asum (map dnfFlag ["leaves", "newpackage"])
  <|> dnfOption "providers-of"
  <|> asum (map dnfFlag ["recent", "recursive", "security", "srpm", "unneeded", "upgrades", "userinstalled"])
  <|> dnfOption "whatconflicts"
  <|> dnfOption'' "wd" "whatdepends"
  <|> dnfOption "whatenhances"
  <|> dnfOption'' "wo" "whatobsoletes"
  <|> dnfOption'' "wp" "whatprovides"
  <|> dnfOption "whatrecommends"
  <|> dnfOption'' "wr" "whatrequires"
  <|> asum (map dnfOption ["whatsuggests", "whatsupplements"])
  <|> asum (map dnfFlag ["conflicts", "depends", "enhances", "files"])
  <|> dnfFlag' 'l' "list"
  <|> dnfFlag "obsoletes"
  <|> dnfFlag' 'p' "provides"
  <|> dnfFlag "recommends"
  <|> dnfFlag' 'r' "requires"
  <|> asum (map dnfFlag ["requires-pre", "sourcerpm", "suggests", "supplements", "location"])
  <|> dnfFlag' 'i' "info"
  <|> dnfFlag'' "changelog" "changelogs"
  <|> dnfFlag "querytags"
  <|> dnfOption'' "qf" "queryformat"
  <|> dnfFlag'' "wrsrc" "whatrequires-source"
