module Main (main) where

import Control.Monad (unless)
import Data.Either (rights)
import Data.List (sort)

import Arch
import BodhiRelease
import Dnf
import Query
import Release
import Types
import URL

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check label expected actual =
  unless (expected == actual) $
    fail $ label ++ " expected " ++ show expected ++ ", got " ++ show actual

main :: IO ()
main = do
  check "short package" (Left "cs") (eitherRelease "cs")
  check "default format" [False,False,True] $
    map (queryFormatAllowed . (:[]))
      [DnfOption "queryformat" "n",DnfFlag "requires-pre",DnfFlag "available"]
  check "release aliases"
    [OldCentos 7, Centos 9, Centos 10, ELN, Fedora 45, Rawhide, EPEL9Next, EpelMinor 10 3]
    (rights (map eitherRelease ["c7","c9s","10","11","45","Rawhide","epel9-next","epel10.3"]))
  let ordered = [OldCentos 8, Centos 9, EPEL 9, EPEL9Next, EpelMinor 10 2,
                 EpelMinor 10 3, EPEL 10, Fedora 45, ELN, Rawhide]
  check "release ordering" ordered (sort $ reverse ordered)
  check "module platforms" [Just "el8",Just "el9",Nothing,Just "f38",Nothing]
    (map modularPlatform [OldCentos 8,EPEL9Next,EPEL 10,Fedora 38,Fedora 39])
  check "redirect path" "https://mirror/pub/" $
    removeSubpath ["development","rawhide"] "https://mirror/pub/development/rawhide/"
  releaseTests
  repoTests
  queryTests

options :: Options
options = Options X86_64 False Normal False False (RepoOptions (Repos DownloadFpo) True False)

fedora :: BodhiRelease
fedora = BodhiRelease "45" "current" (Fedora 45) True False

rawhide :: BodhiRelease
rawhide = BodhiRelease "46" "pending" Rawhide False False

epel :: BodhiRelease
epel = BodhiRelease "10.3" "current" (EPEL 10) True False

releaseTests :: IO ()
releaseTests = do
  let active = [epel, rawhide, fedora, epel { releaseVersion = "10.2", releaseBranch = EpelMinor 10 2 }]
      version = fmap (fmap releaseVersion) . activeRelease active
  check "rawhide by number" (Right (Just "46")) $ version (Fedora 46)
  check "old Fedora" (Right Nothing) $ version (Fedora 40)
  check "unknown Fedora" (Left "unknown fedora release: 47") $ version (Fedora 47)
  check "rolling EPEL" (Right (Just "10.3")) $ version (EPEL 10)
  check "rolling EPEL after minor" (Right (Just "10.3"))
    (fmap releaseVersion <$> activeRelease (reverse active) (EPEL 10))
  check "pinned EPEL" (Right (Just "10.2")) $ version (EpelMinor 10 2)
  check "older minor" (Right Nothing) $ version (EpelMinor 10 1)
  check "unknown minor" (Left "unknown epel release: 10.4") $ version (EpelMinor 10 4)
  check "minor expansion" [EPEL 10,EpelMinor 10 2] $ mapMinors active (EPEL 10)
  check "other releases" [Fedora 45] $ mapMinors active (Fedora 45)
  (_,centos) <- selectReleases (Just AllCentos) False []
  check "CentOS selection" (map (Just . Centos) [10,9,8]) centos
  (_,system) <- selectReleases Nothing False []
  check "system repos" [Nothing] system

repoTests :: IO ()
repoTests = do
  let repos opts rel meta arch =
        let RepoPlan _ build = repoPlan opts rel meta arch
        in build (URL "https://mirror/")
      normal = repos options
      test = options { repoOpts = (repoOpts options) {testing = True} }
      koji = options { repoOpts = (repoOpts options) {repoSource = Koji} }
      urls = map (\r -> (repoId r, renderUrl Dir (repoUrl r)))
      timestamps rs = [renderUrl File (composeFile i) | Just i <- map composeInfo rs]
      f45 opts r = repos opts (Fedora 45) (Just r) X86_64
      pending = fedora {releaseState = "pending", releaseComposed = False}
  check "Fedora"
    [("f45","https://mirror/releases/45/Everything/x86_64/os/"),
     ("f45-updates","https://mirror/updates/45/Everything/x86_64/")] $
    urls (f45 options fedora)
  check "Fedora compose"
    ["https://mirror/releases/45/COMPOSE_ID","https://mirror/updates/45/Everything/state"] $
    timestamps (f45 options fedora)
  check "testing" ["f45","f45-updates","f45-updates-testing"] $ map repoId (f45 test fedora)
  check "pending" ["f45-development"] $ map repoId (f45 options pending)
  check "frozen" ["f45-development","f45-updates-testing"] $
    map repoId (f45 options fedora {releaseState = "frozen", releasePostBeta = True})
  check "current post-beta" ["f45-development","f45-updates"] $
    map repoId (f45 test fedora {releasePostBeta = True})
  check "Rawhide" [("fedora-rawhide","https://mirror/development/rawhide/Everything/x86_64/os/")] $
    urls (normal (Fedora 46) (Just rawhide) X86_64)
  check "source" [("f45-updates-source","https://mirror/updates/45/Everything/source/tree/")] $
    drop 1 $ urls (normal (Fedora 45) (Just fedora) Source)
  check "EPEL"
    [("epel10-aarch64","https://mirror/10.3/Everything/aarch64/"),
     ("epel10-testing-aarch64","https://mirror/testing/10.3/Everything/aarch64/")] $
    urls (repos test (EPEL 10) (Just epel) AARCH64)
  archived <- repositories options $ repoPlan options (EPEL 7) Nothing X86_64
  check "archived EPEL" [("epel7","https://archives.fedoraproject.org/pub/archive/epel/7/x86_64/")] $
    urls archived
  let stream = normal (Centos 10) Nothing X86_64
  check "CentOS" ["c10s-BaseOS","c10s-AppStream","c10s-CRB"] $ map repoId stream
  check "CentOS compose" ["https://mirror/metadata/composeinfo.json"] $ timestamps stream
  check "Koji" [("koji-f45-build","https://mirror/repos/f45-build/latest/x86_64/")] $
    urls (repos koji (Fedora 45) (Just fedora) X86_64)
  check "Koji EPEL" ["koji-epel10.3-build"] $
    map repoId (repos koji (EPEL 10) (Just epel) X86_64)
  secondary <- repositories options $ repoPlan options Rawhide Nothing S390X
  check "secondary" [("fedora-rawhide-s390x","https://download.fedoraproject.org/pub/fedora-secondary/development/rawhide/Everything/s390x/os/")] $
    urls secondary

queryTests :: IO ()
queryTests = do
  let wrsrc = DnfFlag "whatrequires-source"
      qf = DnfOption "queryformat" "n"
      args dnf5 = dnfArgs (Dnf "dnf" dnf5 False) options Nothing [] [qf] ["foo"]
  check "timestamps only" (Right (ShowRelease,[])) $ queryMode [] []
  check "ordinary query" (Right (Repoquery,[])) $ queryMode [] ["foo"]
  check "source query" (Right (WhatRequiresSource,[qf])) $ queryMode [wrsrc,qf] ["foo"]
  check "duplicate wrsrc" (Left "more than one --whatrequires-source option") $
    queryMode [wrsrc,wrsrc] []
  check "dnf5 explicit format" ["repoquery","--quiet","--queryformat=%{name}\n","foo"] $ args True
  check "dnf4 explicit format" ["repoquery","--quiet","--queryformat=%{name}","foo"] $ args False
  check "dnf repo options"
    ["repoquery","--quiet","--disableplugin=subscription-manager",
     "--setopt=module_platform_id=platform:el9","--repofrompath=epel9,https://mirror/",
     "--repo=epel9","--setopt=epel9.metadata_expire=6h","--setopt=epel9.skip_if_unavailable=0",
     "--provides","foo"] $
    dnfArgs (Dnf "dnf" True True) options (Just (EPEL 9))
      [Repo "epel9" (URL "https://mirror") Nothing] [DnfFlag "provides"] ["foo"]
  let provides Source ["foo"] = return ["foo-libs = 1.0"]
      provides X86_64 ["foo-libs"] = return ["foo-libs = 1.0","libfoo.so"]
      provides _ _ = fail "unexpected provides lookup"
  check "requires capabilities" (map (DnfOption "whatrequires") ["foo-libs","libfoo.so"])
    =<< whatRequiresSource X86_64 provides ["foo"]
  check "no subpackages" [] =<< whatRequiresSource X86_64
    (\arch _ -> if arch == Source then return [] else fail "unrestricted query") ["absent"]
  check "no capabilities" [] =<< whatRequiresSource X86_64
    (\arch _ -> return ["foo" | arch == Source]) ["foo"]
