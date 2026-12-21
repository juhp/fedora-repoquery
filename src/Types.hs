module Types (
  Options(..),
  RepoOptions(..),
  Repo(..),
  ComposeInfo(..),
  Mirror(..),
  Natural,
  RepoSource(..),
  Verbosity(..),
  Release(..),
  eitherRelease,
  readRelease,
  elnVersion,
  modularPlatform
  ) where

import Data.Char (isDigit)
import Data.List.Extra (lower, stripPrefix, stripSuffix)
import Data.Ord (comparing)
import Text.Read (readMaybe)
import Numeric.Natural
import SimpleCmd (error', (+-+))

import Arch (Arch)
import URL (URL)

data Options = Options
  { sysArch :: Arch
  , useDnf4 :: Bool
  , verbosity :: Verbosity
  , showTime :: Bool
  , debug :: Bool
  , repoOpts :: RepoOptions
  }

data RepoOptions = RepoOptions
  { repoSource :: RepoSource
  , dynamic :: Bool
  , testing :: Bool
  }

data Repo = Repo
  { repoId :: String
  , repoUrl :: URL
  , composeInfo :: Maybe ComposeInfo
  }

data ComposeInfo = ComposeInfo
  { composeRoot :: URL
  , composeFile :: URL
  }

data Verbosity = Quiet | Normal | Verbose
  deriving Eq

data Mirror = DownloadFpo | DlFpo | CloudFront | Mirror String
  deriving Eq

data RepoSource = Koji | Repos Mirror
  deriving Eq

data Release = EpelMinor Natural Natural
             | EPEL Natural
             | EPEL9Next
             | OldCentos Natural
             | Centos Natural
             | Fedora Natural
             | ELN
             | Rawhide
  deriving Eq

-- Sort minor branches before their rolling major, and epel9-next after epel9.
instance Ord Release where
  compare = comparing releaseKey

releaseKey :: Release -> (Int, Natural, Int, Natural)
releaseKey (OldCentos n) = (0,n,0,0)
releaseKey (Centos n) = (1,n,0,0)
releaseKey (EpelMinor n m) = (2,n,0,m)
releaseKey (EPEL n) = (2,n,1,0)
releaseKey EPEL9Next = (2,9,2,0)
releaseKey (Fedora n) = (3,n,0,0)
releaseKey ELN = (4,0,0,0)
releaseKey Rawhide = (5,0,0,0)

-- FIXME determine via EPEL or Centos
elnVersion :: Natural
elnVersion = 11

-- A non-release positional argument is a package specifier.
eitherRelease :: String -> Either String Release
eitherRelease arg =
  case lower arg of
    "rawhide" -> Right Rawhide
    "eln" -> Right ELN
    "epel9-next" -> Right EPEL9Next
    s | Just v <- stripPrefix "epel" s -> epel v
      | Just n <- stripPrefix "centos" s >>= number -> Right (OldCentos n)
      | Just v <- stripPrefix "c" s, Just n <- stripSuffix "s" v >>= number ->
          if n < 8
          then error' $ "centos-stream" +-+ show n +-+ "does not exist"
          else Right (Centos n)
      | Just n <- stripPrefix "c" s >>= number -> Right (centos n)
      | Just n <- stripPrefix "f" s >>= number -> Right (Fedora n)
      | Just n <- number s -> Right $
          case compare n elnVersion of
            LT -> centos n
            EQ -> ELN
            GT -> Fedora n
      | otherwise -> Left arg
  where
    number :: String -> Maybe Natural
    number s | all isDigit s = readMaybe s
             | otherwise = Nothing

    centos n = if n < 8 then OldCentos n else Centos n

    epel v =
      case break (== '.') v of
        (major, "") | Just n <- number major -> Right (EPEL n)
        ([d], '.':_) | isDigit d -> error' $ "unknown release:" +-+ arg
        ([d,e], ".") | all isDigit [d,e] -> error' $ "bad release:" +-+ arg
        (major@['1',_], '.':minor)
          | Just n <- number major, Just m <- number minor -> Right (EpelMinor n m)
        _ -> Left arg

readRelease :: String -> Maybe Release
readRelease s =
  case eitherRelease s of
    Right r -> Just r
    Left _ -> Nothing

instance Show Release where
  show Rawhide = "rawhide"
  show (Fedora n) = "f" ++ show n
  show (EpelMinor n m) = "epel" ++ show n ++ "." ++ show m
  show (EPEL n) = (if n <= 6 then "el" else "epel") ++ show n
  show EPEL9Next = "epel9" ++ "-next"
  show ELN = "eln"
  show (Centos n) = 'c' : show n ++ "s"
  show (OldCentos n) = 'c' : show n

modularPlatform :: Release -> Maybe String
modularPlatform rel =
  case rel of
    Fedora n | n < 39 -> Just $ show rel
    EPEL n | n > 7 && n < 10 -> Just $ "el" ++ show n
    EPEL9Next -> Just "el9"
    Centos n | n> 7 && n < 10 -> Just $ "el" ++ show n
    OldCentos 8 -> Just "el8"
    _ -> Nothing
