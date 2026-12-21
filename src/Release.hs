{-# LANGUAGE OverloadedStrings #-}

module Release (
  AllReleases(..), selectReleases, resolveRelease, repositories,
  RepoPlan(..), repoPlan, showTimestamps, downloadServer
  ) where

import Control.Monad (forM_, when)
import Data.Bifunctor (first)
import Data.CaseInsensitive (CI)
import qualified Data.CaseInsensitive as CI
import Data.List.Extra hiding (group)
import Data.Maybe (isJust, mapMaybe)
import Data.Ord (Down(Down))
import qualified Data.Text as T
import Data.Time.Format (defaultTimeLocale, parseTimeM, rfc822DateFormat)
import Data.Time.LocalTime (utcToLocalZonedTime)
import Data.Version.Extra (readVersion, showVersion, Version(..))
import Network.Curl (curlHead, CurlOption(..))
import Network.HTTP.Directory (httpDirectory', noTrailingSlash)
import Safe (lastMay, tailSafe)
import SimpleCmd (error', warning, (+-+))

import Arch
import BodhiRelease
import Types
import URL

data AllReleases = AllFedora | AllEPEL | AllReleases | AllCentos

-- Keep one snapshot for both selection and subsequent per-release lookups.
selectReleases :: Maybe AllReleases -> Bool -> [Release]
               -> IO ([BodhiRelease], [Maybe Release])
selectReleases group minor releases = do
  when (minor && isJust group) $
    warning "ignoring: --minor with --all-{epel,fedora,releases}"
  case (group, releases) of
    (Just _, _ : _) -> error' "cannot specify releases and --all-{fedora,epel}"
    (Just AllCentos, _) -> return ([], map (Just . Centos) [10,9,8])
    (Just AllFedora, _) -> allActive activeBodhiFedoraReleases
    (Just AllEPEL, _) -> allActive activeBodhiEPELReleases
    (Just AllReleases, _) -> allActive activeBodhiReleases
    (Nothing, []) -> return ([], [Nothing])
    (Nothing, _) -> do
      active <- if any needsBodhi releases then activeBodhiReleases else return []
      let selected = if minor then concatMap (mapMinors active) releases else releases
      return (active, map Just selected)
  where
    allActive load = do
      active <- load
      return (active, map Just $ sortOn Down $ map releaseBranch active)
    needsBodhi (Fedora _) = True
    needsBodhi (EPEL _) = True
    needsBodhi (EpelMinor _ _) = True
    needsBodhi _ = False

-- Only the choice of server needs IO. The same root is used for all
-- repositories of an architecture, including updates and testing.
data Server = Fixed URL | FedoraServer [String] [String]
data RepoPlan = RepoPlan Server (URL -> [Repo])

resolveRelease :: Options -> [BodhiRelease] -> Release -> IO (Arch -> RepoPlan)
resolveRelease options active release = do
  metadata <- either error' return $ activeRelease active release
  case release of
    OldCentos n -> do
      vault <- getOldCentosURL n
      return $ \arch ->
        let RepoPlan _ build = repoPlan options release metadata arch
        in RepoPlan (Fixed vault) build
    _ -> return $ repoPlan options release metadata

repositories :: Options -> RepoPlan -> IO [Repo]
repositories options (RepoPlan server build) = do
  root <- case server of
    Fixed url -> return url
    FedoraServer top path -> getFedoraServer options top path
  let repos = build root
  when (debug options) $ mapM_ (print . renderUrl Dir . repoUrl) repos
  return repos

data FedoraRepo = Development | Releases | Updates | UpdatesTesting
  deriving Eq

fedoraRepos :: Bool -> Maybe BodhiRelease -> [FedoraRepo]
fedoraRepos test (Just r)
  | releaseState r `elem` ["pending","frozen"] =
      Development : [UpdatesTesting | test || releaseComposed r]
  | releaseState r == "current" && releasePostBeta r = [Development, Updates]
fedoraRepos test r =
  Releases : Updates : [UpdatesTesting | test || maybe False releasePostBeta r]

repoPlan :: Options -> Release -> Maybe BodhiRelease -> Arch -> RepoPlan
repoPlan options release metadata arch
  | source == Koji = kojiPlan target metadata
  | arch == I386 && not (supportsI386 release) =
      error' $ showArch I386 +-+ "not available for" +-+ show release
  | otherwise =
      case release of
        Fedora n -> fedoraPlan target metadata n
        Rawhide -> RepoPlan (FedoraServer fedoraTop ["development","rawhide"]) $ \root ->
          [repo "development" "fedora-rawhide" (root +//+ ["development","rawhide"])
                ["Everything",cpu,tree] composeId]
        EPEL n -> epelPlan n (show n)
        EpelMinor n m -> epelPlan n (show n ++ "." ++ show m)
        EPEL9Next -> RepoPlan (FedoraServer ["epel","next"] ["9"]) $ \root ->
          [repo "epelnext" name (root +//+ ["9"]) ["Everything",cpu] ["Everything","state"]]
        ELN -> RepoPlan (FedoraServer ["eln"] ["1"]) $ \root ->
          channels "CRB" composeId (root +//+ ["1"])
        Centos n -> RepoPlan (Fixed $ streamServer source n) $
          channels (if n >= 9 then "CRB" else "PowerTools")
                   (if n == 10 then ["metadata","composeinfo.json"] else composeId)
        OldCentos n -> RepoPlan (Fixed $ URL "https://vault.centos.org") $ \root ->
          if n >= 8 then channels "PowerTools" composeId root
          else [repo "os" name root ["os",cpu] composeId]
  where
    opts = repoOpts options
    target = Target options release arch
    source = repoSource opts
    name = show release
    cpu = showArch arch
    tree = if arch == Source then "tree" else "os"
    composeId = ["COMPOSE_ID"]

    repo = makeChannel target

    channels extra info root =
      [repo channel (name ++ "-" ++ channel) root (channel : cpu : ending)
            (if channel == "BaseOS" then info else [])
      | channel <- ["BaseOS","AppStream",extra]]
      where
        ending = case release of
          OldCentos n -> ["os" | n == 8]
          _ -> [tree]

    epelPlan n fallback =
      let ver = maybe fallback releaseVersion metadata
          everything = ["Everything" | n >= 8]
          path = everything ++ [cpu] ++ ["tree" | arch == Source]
          info = everything ++ ["state"]
      in RepoPlan (releaseServer metadata ["epel"] [ver]) $ \root ->
        repo "epel" name (root +//+ [ver]) path info :
        [repo "epel-testing" (name ++ "-testing") (root +//+ ["testing",ver]) path info | testing opts]

    fedoraTop = fedoraTree arch

data Target = Target Options Release Arch

archSuffix :: Target -> String
archSuffix (Target options _ arch)
  | arch == sysArch options = ""
  | otherwise = "-" ++ showArch arch

makeChannel :: Target -> String -> String -> URL -> [String] -> [String] -> Repo
makeChannel target@(Target options release arch) kind rid root path info
  | arch == RISCV64 =
      makeRepo (kind ++ "-" ++ show release ++ suffix)
        (root +//+ ["repos-dist",show release,"latest"]) [showArch arch] info
  | otherwise = makeRepo (rid ++ suffix ++ mirrorSuffix (repoSource $ repoOpts options)) root path info
  where
    suffix = archSuffix target

releaseServer :: Maybe BodhiRelease -> [String] -> [String] -> Server
releaseServer Nothing top _ = Fixed $ URL "https://archives.fedoraproject.org/pub/archive" +//+ top
releaseServer (Just _) top path = FedoraServer top path

fedoraTree :: Arch -> [String]
fedoraTree arch
  | arch `elem` [PPC64LE,S390X] = ["fedora-secondary"]
  | otherwise = ["fedora","linux"]

fedoraPlan :: Target -> Maybe BodhiRelease -> Natural -> RepoPlan
fedoraPlan target@(Target options release arch) metadata n =
  RepoPlan location $ \root -> map (build root) kinds
  where
    kinds = fedoraRepos (testing $ repoOpts options) metadata
    rawhide = fmap releaseBranch metadata == Just Rawhide
    version = if rawhide then "rawhide" else show n
    base = if Development `elem` kinds then "development" else "releases"
    riscv = arch == RISCV64 && isJust metadata
    location | riscv = Fixed (URL "http://fedora.riscv.rocks")
             | otherwise = releaseServer metadata (fedoraTree arch) [base,version]

    build root kind = makeChannel target label rid dir path info
      where
        (label,subdir) = case kind of
          Development -> ("development", [base,version])
          Releases -> ("releases", [base,version])
          Updates -> ("updates", ["updates",show n])
          UpdatesTesting -> ("updates-testing", ["updates","testing",show n])
        update = kind `elem` [Updates,UpdatesTesting]
        rid | rawhide = "fedora-rawhide"
            | kind == Releases = show release
            | otherwise = show release ++ "-" ++ label
        dir = if riscv && not update then root else root +//+ subdir
        ending | arch == Source = ["tree"]
               | update = []
               | otherwise = ["os"]
        path = "Everything" : showArch arch : ending
        info = if update then ["Everything" | n >= 28] ++ ["state"] else ["COMPOSE_ID"]

kojiPlan :: Target -> Maybe BodhiRelease -> RepoPlan
kojiPlan target@(Target _ release arch) metadata =
  RepoPlan (Fixed host) $ \root ->
    [makeRepo ("koji-" ++ branch ++ "-build" ++ archSuffix target)
      (root +//+ ["repos",tag,"latest"]) [showArch arch] ["repo.json"]]
  where
    host = case release of
      Centos n -> streamServer Koji n
      _ -> URL "https://kojipkgs.fedoraproject.org"
    branch = case (release,metadata) of
      (EPEL n,Just r) | n >= 10 ->
        case readVersion (releaseVersion r) of
          Version [_,m] [] -> show $ EpelMinor n (fromIntegral m)
          _ -> error' $ "invalid minor branch version:" +-+ releaseVersion r
      _ -> show release
    tag = if release == Rawhide then branch else branch ++ "-build"

makeRepo :: String -> URL -> [String] -> [String] -> Repo
makeRepo rid root path info =
  Repo rid (root +//+ path) $
    if null info then Nothing else Just (ComposeInfo root (root +//+ info))

mirrorSuffix :: RepoSource -> String
mirrorSuffix (Repos (Mirror serv)) =
  '-' : takeWhile (/= '/') (dropPrefix "http://" $ dropPrefix "https://" serv)
mirrorSuffix (Repos DlFpo) = "-dl.fpo"
mirrorSuffix (Repos CloudFront) = "-cf"
mirrorSuffix _ = ""

streamServer :: RepoSource -> Natural -> URL
streamServer Koji 10 = URL "https://odcs.stream.centos.org/stream-10"
streamServer Koji 9 = URL "https://odcs.stream.centos.org"
streamServer _ 8 = URL "http://vault.centos.org/8-stream/"
streamServer _ n
  | n `elem` [9,10] = URL $ "https://mirror.stream.centos.org/" ++ show n ++ "-stream/"
  | otherwise = error' $ "unknown centos-stream" +-+ show n

showTimestamps :: Options -> (String -> IO ()) -> [Repo] -> IO ()
showTimestamps options output repos =
  forM_ (mapMaybe composeInfo repos) $ \info -> do
    let url = renderUrl File $ composeFile info
    when (debug options) $ print url
    modified <- curlGetHeader Nothing "Last-Modified" url
    case modified of
      Nothing -> warning $ url +-+ "not found (Last-Modified)"
      Just timestamp -> do
        utc <- parseTimeM False defaultTimeLocale rfc822DateFormat timestamp
        date <- utcToLocalZonedTime utc
        output $ show date +-+ "<" ++ renderUrl Dir (composeRoot info) ++ ">"

getFedoraServer :: Options -> [String] -> [String] -> IO URL
getFedoraServer options top path =
  case repoSource (repoOpts options) of
    Koji -> return $ URL "https://kojipkgs.fedoraproject.org"
    Repos mirror -> case mirror of
      DownloadFpo -> do
        let url = URL downloadServer +//+ top ++ path
            rurl = renderUrl Dir url
        when (debug options) $ print rurl
        redir <-
          if dynamic (repoOpts options)
          then return Nothing
          else curlGetHeader (Just 3000) "Location" rurl
        when (debug options) $ print redir
        case redir of
          Nothing -> do
            when (debug options && not (dynamic (repoOpts options))) $
              warning $ "slow redirection for" +-+ rurl
            return (URL downloadServer +//+ top)
          Just actual -> do
            when (debug options) $ do
              warning rurl
              warning $ "redirected to" +-+ show actual
            let actualstr =
                  if "https://ftp.yzyu.jp/" `isPrefixOf` actual
                  then replace "https://" "http://" actual
                  else actual
            when (actual /= actualstr) $
              warning $ "replacing to" +-+ actualstr
            return (URL $ removeSubpath path actualstr)
      -- FIXME how to handle any path
      Mirror serv -> return (URL serv)
      DlFpo -> return (URL "https://dl.fedoraproject.org/pub" +//+ top)
      CloudFront -> return (URL "https://d2lzkl7pfhq30w.cloudfront.net/pub" +//+ top)

downloadServer :: String
downloadServer = "https://download.fedoraproject.org/pub"

-- FIXME check CurlCode(CurlOK) status
curlGetHeader :: Maybe Natural -> CI String -> String -> IO (Maybe String)
curlGetHeader mtimeout field url = do
  (_status,headers) <- curlHead url $ maybe [] ((:[]) . CurlConnectTimeoutMS . fromIntegral) mtimeout
  -- tail because curl leaves space before field value
  return $ tailSafe <$> lookup field (map (first CI.mk) headers)

supportsI386 :: Release -> Bool
supportsI386 (Fedora n) = n < 26
supportsI386 (EPEL n) = n < 7
supportsI386 (OldCentos n) = n < 8
supportsI386 _ = False

getOldCentosURL :: Natural -> IO URL
getOldCentosURL n = do
  let vault = "https://vault.centos.org"
  ls <- map (T.unpack . noTrailingSlash) <$> httpDirectory' vault
  let vers = filter (show n `isPrefixOf`) ls \\ ["8-stream", "4.0beta", "4.2beta"]
  case lastMay $ sort $ map readVersion vers of
    Nothing -> error' $ "unknown centos version" +-+ show n
    Just latest -> return $ URL vault +//+ [showVersion latest]
