module Cache
  (cacheSize,
   cleanEmptyCaches)
where

import Control.Monad
import SimpleCmd
import System.Directory
import System.Environment.XDG.BaseDir (getUserCacheDir)
import System.FilePath
import System.FilePath.Glob

cacheDirs :: IO [FilePath]
cacheDirs = do
  dnf5cache <- getUserCacheDir "libdnf5"
  exists <- doesDirectoryExist dnf5cache
  olddirs <- glob "/var/tmp/dnf-*"
  return $
    (if exists then (dnf5cache :) else id) olddirs

cacheSize :: IO ()
cacheSize = do
  caches <- cacheDirs
  forM_ caches $ \cache ->
    cmd_ "du" ["-sh", cache]

-- FIXME offer deleting old repos
cleanEmptyCaches :: IO ()
cleanEmptyCaches = do
  caches <- cacheDirs
  forM_ caches $ \cache ->
    withCurrentDirectory cache $ do
      entries <- listDirectory "."
      mapM_ removeEmptyCache [r | r <- entries, '.' `notElem` r, '-' `elem` r]
  where
    removeEmptyCache r = do
      let repodata = r </> "repodata"
      exists <- doesDirectoryExist repodata
      files <- listDirectory (if exists then repodata else r)
      when (null files) $ do
        putStrLn $ "removing " ++ r
        when exists $ removeDirectory repodata
        removeDirectory r
