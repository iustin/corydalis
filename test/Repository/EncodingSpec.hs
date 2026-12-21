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

{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module Repository.EncodingSpec (spec) where

import           Data.Default
import           Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map         as Map
import qualified Data.Set         as Set
import qualified Data.Store

import           Exif             (Exif (exifWarning), GroupExif (..))
import           Repository
import           Repository.Encoding
import           Repository.ValueIndex
import           TestImport
import           Utils.Timestamp (Timestamp (..))

-- | A repository with one folder holding a composite image and its
-- component, and its configuration.
sampleRepository :: Config -> (Config, Repository)
sampleRepository config =
  let -- Distinct times, including both ends of their range, so that
      -- the round trip shows if one is lost or swapped.
      file (name, m, c) = (simpleFile name) { fileMTime = Timestamp m
                                            , fileCTime = Timestamp c }
      image name files range =
        mkImage config name "test" Nothing Nothing (map file files) Nothing [] [] range MediaImage def
      -- With a warning, to check that the statistics of the warnings
      -- are encoded too.
      warned (name, m, c) =
        (file (name, m, c)) { fileExif = def { exifWarning = Set.singleton "bad" } }
      dirs = foldl' addImageToRepo Map.empty
               [ mkImage config "d_01" "test" Nothing Nothing
                   [warned ("d_01.jpg", 1_795_901_627_123_456_789, -1)] Nothing [] [] Nothing MediaImage def
               , image "d_01-02" [("d_01-02.jpg", minBound, maxBound)]
                   (Just (ImageRange "d_" 1 2 2))
               ]
      -- With a declared event, to check that it is encoded too.
      declared = Map.adjust (\d -> d { pdEvent = Tagged "/src/test/corydalis.yaml"
                                                    (Event WorkTripEvent "Trip" ["Ann"]) })
                            "test" dirs
                 -- And a day-to-day one, with errors in its other files.
                 <> Map.singleton "day" ((createTestPicDir "day")
                      { pdEvent = DayToDay "/src/day/corydalis.yaml"
                      , pdEventErrors = [ EventFileUnused "/out/day/corydalis.yaml"
                                        , EventFileIgnored "/out2/day/corydalis.yaml" "bad" ] })
  in ( config
     , setRepoExif (repoGlobalExif declared) . setRepoDirs declared $
         startupRepository { repoSerial = 5 } )

-- | Decodes a repository cache, keeping only whether it worked, and
-- what was decoded, shown (as 'Repository' has no 'Eq' instance).
decodeShown :: ByteString -> Maybe (Config, String)
decodeShown =
  either (const Nothing) (\(c, r) -> Just (c, show (fromStored r))) . decodeRepository

spec :: Spec
spec = parallel $ withConfig $ do
  describe "encodeRepository and decodeRepository" $ do
    it "decode what was encoded" $ \config -> do
      let (c, repo) = sampleRepository config
          roles = map imgRole . Map.elems . pdImages =<< Map.elems (repoDirs repo)
      -- The sample has the links, to check that they are encoded.
      roles `shouldMatchList` [ComponentOf ("d_01-02" :| []), CompositeOf (ImageRange "d_" 1 2 2) ["d_01"]]
      repoProblems repo `shouldBe` Map.fromList [(Nothing, 1), (Just "exif: bad", 1)]
      decodeShown (encodeRepository (c, repo)) `shouldBe` Just (c, show repo)
    it "build the folders by day again" $ \config -> do
      -- Names in the opposite order of the days.
      let folder (name, day) =
            (name, (createTestPicDir name) { pdDate = fromGregorian 2024 1 day })
          repo = setRepoDirs (Map.fromList (map folder [("a", 3), ("b", 2), ("c", 1)]))
                   startupRepository
          decoded = either (const Nothing) (Just . fromStored . snd)
                      (decodeRepository (encodeRepository (config, repo)))
      map pdName . Map.elems . repoDirsByDay <$> decoded `shouldBe` Just ["c", "b", "a"]
    it "build the index of values again" $ \config -> do
      -- With a value from each of its sources: a folder's name, its
      -- event, and the statistics.
      let exif = def { gExifCities = Map.singleton (Just (mkSym "Oslo")) 1 }
          repo = setRepoExif exif (snd (sampleRepository config))
          values = repoValueIndex repo
          decoded = either (const Nothing) (Just . fromStored . snd)
                      (decodeRepository (encodeRepository (config, repo)))
      map (\field -> null (valuesWithCounts (field values)))
          [viFolders, viEvents, viCities]
        `shouldBe` [False, False, False]
      repoValueIndex <$> decoded `shouldBe` Just values
    it "refuse another format version" $ \config -> do
      let encoded = encodeRepository (sampleRepository config)
      decodeShown (otherCacheVersion encoded) `shouldBe` Nothing
    it "refuse a cache from before format versions" $ \config ->
      decodeShown (Data.Store.encode (toStored <$> sampleRepository config))
        `shouldBe` Nothing
