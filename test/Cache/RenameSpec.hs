{-

Copyright (C) 2013 Iustin Pop

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU Affero General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU Affero General Public License for more details.

You should have received a copy of the GNU Affero General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>.

-}


{-# LANGUAGE NoImplicitPrelude  #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings  #-}

module Cache.RenameSpec (spec) where

import qualified Data.ByteString    as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Set           as Set
import qualified Data.Text          as Text
import           System.Directory   (createDirectoryIfMissing,
                                     doesDirectoryExist, doesFileExist,
                                     listDirectory)
import           System.FilePath    (takeDirectory)
import           System.Posix.Files (createSymbolicLink, getFileStatus,
                                     modificationTimeHiRes, setFileTimesHiRes)
import           Test.QuickCheck    (Gen, arbitrary, chooseInt, elements,
                                     forAll, listOf1, oneof, suchThat, (===))

import           Cache
import           Cache.Rename
import           Pics               (cacheFileEndings, viewableEnding)
import           TestImport

-- | A file name: any characters but the separator and NUL.
genFileName :: Gen FilePath
genFileName = listOf1 (arbitrary `suchThat` (`notElem` ['/', '\0']))

-- | An old suffix (without its dash), and the current ending it becomes.
--
-- A size keeps the format the old versions built it in: a PNG
-- thumbnail up to the thumbnail size, a scaled JPEG above, whatever
-- format the previews of that size are built in today.
genOldSuffix :: Config -> Gen (String, String)
genOldSuffix config = oneof
  [ elements [ ("exif", exifCacheEnding), ("bexif", bExifCacheEnding)
             , ("embedded2", viewableEnding) ]
  , (\size -> (show size, oldFormat size)) <$> chooseInt (1, 999_999_999)
  ]
  where oldFormat size
          | size <= cfgThumbnailSize config = "thumb" ++ show size ++ ".png"
          | otherwise = "scaled" ++ show size ++ ".jpg"

-- | All the files under a directory, with their contents.
filesUnder :: FilePath -> IO [(FilePath, ByteString)]
filesUnder dir = do
  entries <- sort <$> listDirectory dir
  concat <$> forM entries (\name -> do
    let path = dir </> name
    isFile <- doesFileExist path
    if isFile
      then (\c -> [(path, c)]) <$> BS.readFile path
      else filesUnder path)

spec :: Spec
spec = parallel $ withConfig $ do
  describe "newCacheName" $ do
    it "gives the current ending to each old suffix" $ \config -> do
      let thumb = cfgThumbnailSize config
          big = thumb + 1000
      newCacheName config "a.jpg-exif" `shouldBe` Just "a.jpg.exif.json"
      newCacheName config "a.jpg-bexif" `shouldBe` Just "a.jpg.exif.bin"
      newCacheName config "a.nef-embedded2" `shouldBe` Just "a.nef.viewable.jpg"
      newCacheName config ("a.jpg-" ++ show thumb)
        `shouldBe` Just ("a.jpg.thumb" ++ show thumb ++ ".png")
      newCacheName config ("a.jpg-" ++ show big)
        `shouldBe` Just ("a.jpg.scaled" ++ show big ++ ".jpg")
    it "moves any size, configured or not" $ \config -> do
      let sizes = cfgAllImageSizes config
          unused = Set.findMax sizes + 1
      Set.member unused sizes `shouldBe` False
      newCacheName config ("a.jpg-" ++ show unused)
        `shouldBe` Just ("a.jpg.scaled" ++ show unused ++ ".jpg")
      newCacheName config "a.jpg-1" `shouldBe` Just "a.jpg.thumb1.png"
    it "replaces only the last suffix" $ \config -> do
      newCacheName config "IMG-1234-exif" `shouldBe` Just "IMG-1234.exif.json"
      newCacheName config "a-exif-bexif" `shouldBe` Just "a-exif.exif.bin"
    it "leaves other names alone" $ \config ->
      forM_ [ "a.nef-embedded", "a.jpg-0", "a.jpg-", "a.jpg-12a", "-exif"
            , "a.jpg-exif123456.tmp", "a.jpg", "a.jpg.exif.json"
            , "a.jpg-EXIF", "a.jpg-1234567890"
            ] $ \name -> (name, newCacheName config name) `shouldBe` (name, Nothing)
    it "renames any name with an old suffix" $ \config ->
      forAll genFileName $ \name -> forAll (genOldSuffix config) $ \(old, new) ->
        newCacheName config (name ++ "-" ++ old) === Just (name ++ "." ++ new)
    it "leaves the current names alone, so a second run renames nothing" $ \config ->
      forAll genFileName $ \name ->
        forAll (elements (cacheFileEndings config)) $ \ending ->
          newCacheName config (name ++ Text.unpack ending) === Nothing

  describe "renameCacheFiles" $ do
    let folder config = cfgCacheDir config </> "pics" </> "2020"
        -- The files with old names, and their new names.
        renamed config =
          [ (folder config </> "a.jpg-exif", folder config </> "a.jpg.exif.json")
          , (folder config </> "a.jpg-bexif", folder config </> "a.jpg.exif.bin")
          , (folder config </> "a.jpg-64", folder config </> "a.jpg.thumb64.png")
          , (folder config </> "a.jpg-1920", folder config </> "a.jpg.scaled1920.jpg")
          , (folder config </> "sub" </> "b.nef-embedded2",
             folder config </> "sub" </> "b.nef.viewable.jpg")
            -- In a directory whose name looks like an old one.
          , (folder config </> "trip-07" </> "d.jpg-exif",
             folder config </> "trip-07" </> "d.jpg.exif.json")
            -- The repository cache, at the root.
          , (cfgCacheDir config </> "repo-cache",
             cfgCacheDir config </> "repository.bin")
          ]
        -- Left as they are.
        kept config =
          [ folder config </> "a.nef-embedded"
          , folder config </> "a.jpg.scaled2560.jpg"
          , folder config </> "a.jpg-exif123456.tmp"
          , cfgCacheDir config </> "root-1024"
            -- Only the one at the root is the repository cache.
          , folder config </> "repo-cache"
          , cacheTempDir config </> "a.jpg-1920"
          ]
        -- Left as they are, as their new names are taken.
        taken config = (folder config </> "c.jpg-exif", folder config </> "c.jpg.exif.json")
        -- Outside of the cache directory.
        outside config = takeDirectory (cfgCacheDir config) </> "outside"
        write path = do
          createDirectoryIfMissing True (takeDirectory path)
          BS.writeFile path (BS8.pack path)
        populate config = do
          let (takenOld, takenNew) = taken config
          mapM_ (write . fst) (renamed config)
          mapM_ write (kept config ++ [takenOld, takenNew])
          -- Links aren't cache files, and links to directories aren't
          -- followed (at the root, and below).
          createSymbolicLink (folder config </> "a.jpg-64")
                             (folder config </> "link.jpg-64")
          write (outside config </> "x.jpg-1920")
          createSymbolicLink (outside config) (cfgCacheDir config </> "linked")
          createSymbolicLink (outside config) (folder config </> "linked-1920")
        events config dryRun = do
          logged <- newIORef []
          counts <- renameCacheFiles dryRun config (\e -> modifyIORef logged (e:))
          (,) counts . reverse <$> readIORef logged
    it "renames the files with old names, keeping their contents" $ \config -> do
      populate config
      (counts, logged) <- events config False
      counts `shouldBe` RenameCounts { rcRenamed = 7, rcExisting = 1, rcTooLong = 0, rcFailed = 0 }
      sort [ (old, new) | Renamed old new <- logged ] `shouldBe` sort (renamed config)
      [ (old, new) | TargetExists old new <- logged ] `shouldBe` [taken config]
      forM_ (renamed config) $ \(old, new) -> do
        doesFileExist old `shouldReturn` False
        BS.readFile new `shouldReturn` BS8.pack old
      forM_ (kept config ++ [fst (taken config), snd (taken config)]) $ \path ->
        BS.readFile path `shouldReturn` BS8.pack path
      -- The directories keep their names.
      doesDirectoryExist (folder config </> "trip-07") `shouldReturn` True
      listDirectory (outside config) `shouldReturn` ["x.jpg-1920"]
    it "keeps the modification times" $ \config -> do
      populate config
      let old = 1_000_000_000.123_456_789
      forM_ (renamed config) $ \(path, _) -> setFileTimesHiRes path old old
      _ <- events config False
      forM_ (renamed config) $ \(_, new) -> do
        mtime <- modificationTimeHiRes <$> getFileStatus new
        (new, mtime) `shouldBe` (new, old)
    it "changes nothing in a dry run, reporting the same" $ \config -> do
      populate config
      untouched <- filesUnder (cfgCacheDir config)
      (counts, logged) <- events config True
      filesUnder (cfgCacheDir config) `shouldReturn` untouched
      (real, realLogged) <- events config False
      (counts, logged) `shouldBe` (real, realLogged)
    it "renames nothing the second time" $ \config -> do
      populate config
      _ <- events config False
      events config False `shouldReturn`
        ( RenameCounts { rcRenamed = 0, rcExisting = 1, rcTooLong = 0, rcFailed = 0 }
        , [uncurry TargetExists (taken config)] )
    it "leaves a file whose new name is too long, and goes on" $ \config -> do
      -- 250 bytes: fits, but not with the new, longer ending.
      let long = folder config </> (replicate 245 'a' ++ "-1920")
          other = folder config </> "z.jpg-exif"
      mapM_ write [long, other]
      (counts, logged) <- events config False
      counts `shouldBe` RenameCounts { rcRenamed = 1, rcExisting = 0, rcTooLong = 1, rcFailed = 0 }
      [ path | NameTooLong path _ <- logged ] `shouldBe` [long]
      doesFileExist long `shouldReturn` True
      doesFileExist (folder config </> "z.jpg.exif.json") `shouldReturn` True
    it "handles a missing cache directory" $ \config -> do
      let missing = config { cfgCacheDir = cfgCacheDir config </> "missing" }
      (counts, logged) <- events missing False
      counts `shouldBe` RenameCounts { rcRenamed = 0, rcExisting = 0, rcTooLong = 0, rcFailed = 1 }
      [ path | ReadFailed path _ <- logged ] `shouldBe` [cfgCacheDir missing]
