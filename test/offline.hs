module Main (main) where

import Control.Monad (unless)
import Data.List (sort)

import Arch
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
    [r | Right r <- map eitherRelease ["c7","c9s","10","11","45","Rawhide","epel9-next","epel10.3"]]
  let ordered = [OldCentos 8, Centos 9, EPEL 9, EPEL9Next, EpelMinor 10 2,
                 EpelMinor 10 3, EPEL 10, Fedora 45, ELN, Rawhide]
  check "release ordering" ordered (sort $ reverse ordered)
  check "module platforms" [Just "el8",Just "el9",Nothing,Just "f38",Nothing]
    (map modularPlatform [OldCentos 8,EPEL9Next,EPEL 10,Fedora 38,Fedora 39])
  check "redirect path" "https://mirror/pub/" $
    removeSubpath ["development","rawhide"] "https://mirror/pub/development/rawhide/"
  let repo source release arch name =
        let (rid,(root,path)) = repoConfigArgs source X86_64 (Just arch) 46 release (name, URL "https://mirror/")
        in (rid,renderUrl Dir $ root +//+ path)
      normal = repo (RepoSource False DownloadFpo)
  check "Fedora" ("f45","https://mirror/Everything/x86_64/os/") $
    normal (Fedora 45) X86_64 "releases"
  check "Rawhide" ("fedora-rawhide","https://mirror/Everything/x86_64/os/") $
    normal (Fedora 46) X86_64 "development"
  check "source" ("f45-updates-source","https://mirror/Everything/source/tree/") $
    normal (Fedora 45) Source "updates"
  check "EPEL" ("epel10-testing-aarch64","https://mirror/Everything/aarch64/") $
    normal (EPEL 10) AARCH64 "epel-testing"
  check "CentOS" ("c10s-BaseOS","https://mirror/BaseOS/x86_64/os/") $
    normal (Centos 10) X86_64 "BaseOS"
  check "Koji" ("koji-f45-build","https://mirror/repos/f45-build/latest/x86_64/") $
    repo (RepoSource True DownloadFpo) (Fedora 45) X86_64 "koji"
