{-# LANGUAGE OverloadedStrings #-}

module BodhiRelease (
  BodhiRelease (..),
  activeRelease,
  activeBodhiFedoraReleases,
  activeBodhiEPELReleases,
  activeBodhiReleases,
  mapMinors
  ) where

import Data.Aeson (Object)
import Data.List.Extra (find, nubOrdOn)
import Data.Maybe (mapMaybe)
import Data.Version.Extra (makeVersion, readVersion)
import Text.Read (readMaybe)
import Distribution.Fedora.BodhiReleases (getBodhiFedoraReleases,
                                          getBodhiEPELReleases,
                                          getBodhiReleases,
                                          lookupKey)

import Types (Release(..), Natural, elnVersion, readRelease)

data BodhiRelease =
  BodhiRelease {releaseVersion :: String, -- to handle "eln"
                releaseState ::  String,
                releaseBranch :: Release,
                releaseComposed :: Bool,
                releasePostBeta :: Bool}
  deriving Eq

-- A missing older version lives in the archives. Reject gaps and future
-- versions rather than silently trying an archive URL.
activeRelease :: [BodhiRelease] -> Release -> Either String (Maybe BodhiRelease)
activeRelease releases rel =
  case rel of
    Fedora n -> lookupMajor "fedora" n fedoraVersion
    EPEL n -> lookupMajor "epel" n rollingEPEL
    EpelMinor n m ->
      let ver = makeVersion [fromIntegral n, fromIntegral m]
          minors = filter ((== Just n) . epelMajor) releases
          version = readVersion . releaseVersion
      in case find ((== ver) . version) minors of
           Just r -> Right (Just r)
           Nothing | n < elnVersion && all ((> ver) . version) minors -> Right Nothing
                   | otherwise -> Left $ "unknown epel release: " ++ show n ++ "." ++ show m
    _ -> Right Nothing
  where
    lookupMajor family n getVersion =
      case [(v,r) | r <- releases, Just v <- [getVersion r]] of
        [] -> Left "failed to find active releases with Bodhi API"
        versions ->
          case lookup n versions of
            Just r -> Right (Just r)
            Nothing | all ((> n) . fst) versions -> Right Nothing
                    | otherwise -> Left $ "unknown " ++ family ++ " release: " ++ show n

    -- epel10.3 may precede epel10 in the response. Only the rolling
    -- branch supplies the directory version for a major-release query.
    rollingEPEL r =
      case releaseBranch r of
        EPEL n -> Just n
        _ -> Nothing

    fedoraVersion r =
      case releaseBranch r of
        Fedora _ -> readMaybe (releaseVersion r)
        Rawhide -> readMaybe (releaseVersion r)
        _ -> Nothing

epelMajor :: BodhiRelease -> Maybe Natural
epelMajor r =
  case releaseBranch r of
    EPEL n -> Just n
    EpelMinor n _ -> Just n
    _ -> Nothing

mapMinors :: [BodhiRelease] -> Release -> [Release]
mapMinors active (EPEL n) | n >= 10 =
  [releaseBranch r | r <- active, epelMajor r == Just n]
mapMinors _ rel = [rel]

activeBodhiReleases :: IO [BodhiRelease]
activeBodhiReleases =
  nubOrdOn releaseBranch . mapMaybe maybeRelease <$> getBodhiReleases

activeBodhiFedoraReleases :: IO [BodhiRelease]
activeBodhiFedoraReleases =
  nubOrdOn releaseBranch . mapMaybe maybeRelease <$> getBodhiFedoraReleases

activeBodhiEPELReleases :: IO [BodhiRelease]
activeBodhiEPELReleases =
  nubOrdOn releaseBranch . mapMaybe maybeRelease <$> getBodhiEPELReleases

maybeRelease :: Object -> Maybe BodhiRelease
maybeRelease obj = do
  version <- lookupKey "version" obj
  branch <- lookupKey "branch" obj >>= readRelease
  state <- lookupKey "state" obj
  composed <- lookupKey "composed_by_bodhi" obj
  let setting = lookupKey "setting_status" obj
  return $
    BodhiRelease version state branch composed $
    setting == Just ("post_beta" :: String)
