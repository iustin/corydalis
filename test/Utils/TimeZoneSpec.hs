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
{-# LANGUAGE OverloadedStrings #-}

module Utils.TimeZoneSpec (spec) where

import           System.Directory (createDirectoryIfMissing)
import           System.FilePath  (takeDirectory)

import           TestImport
import           Utils.TimeZone

-- | A time zone directory with one zone's file (its content doesn't
-- matter to the check).
withZoneDir :: (FilePath -> IO a) -> IO a
withZoneDir action =
  withSystemTempDirectory "corydalis-tz" $ \tmp -> do
    let dir = tmp </> "zoneinfo"
        path = dir </> "Europe/Zurich"
    createDirectoryIfMissing True (takeDirectory path)
    writeFile path ("TZif" :: ByteString)
    action dir

-- | The warning for a TZ value, with the given zone directory.
warningFor :: Maybe String -> FilePath -> IO (Maybe Text)
warningFor tz dir = zoneWarning ZoneSources { zsTZ = tz, zsZoneDir = dir }

spec :: Spec
spec = parallel $ describe "Utils.TimeZone" $ do
  describe "zoneWarning" $ do
    it "accepts a zone with a file, with or without a colon" $ withZoneDir $ \dir -> do
      warningFor (Just "Europe/Zurich") dir `shouldReturn` Nothing
      warningFor (Just ":Europe/Zurich") dir `shouldReturn` Nothing
    it "warns about a zone without a file, naming it and the directory" $
      withZoneDir $ \dir -> do
        warning <- warningFor (Just "Europe/Zurichs") dir
        warning `shouldSatisfy` maybe False ("Europe/Zurichs" `isInfixOf`)
        warning `shouldSatisfy` maybe False (pack dir `isInfixOf`)
        -- Not even a directory of zones counts.
        warningFor (Just "Europe") dir >>= (`shouldSatisfy` isJust)
    it "accepts a rule without files" $ withZoneDir $ \dir ->
      warningFor (Just "CET-1CEST,M3.5.0,M10.5.0/3") dir `shouldReturn` Nothing
    it "accepts the local zone, and UTC" $ withZoneDir $ \dir -> do
      warningFor Nothing dir `shouldReturn` Nothing
      warningFor (Just "") dir `shouldReturn` Nothing
      warningFor (Just ":") dir `shouldReturn` Nothing
    it "checks a file's path" $ withZoneDir $ \dir -> do
      warningFor (Just (':' : dir </> "Europe/Zurich")) dir `shouldReturn` Nothing
      let missing = dir </> "Europe/Rome"
      warning <- warningFor (Just (':' : missing)) dir
      warning `shouldSatisfy` maybe False (pack missing `isInfixOf`)
  describe "isZoneRule" $ do
    it "accepts rules" $
      forM_ ["CET-1CEST,M3.5.0,M10.5.0/3", "UTC0", "EST5EDT", "<+03>-3", "JST-9", "UTC", "GMT"] $
        \rule -> (rule, isZoneRule rule) `shouldBe` (rule, True)
    it "refuses names and broken rules" $
      forM_ ["Europe/Zurich", "Europe", "CE-1", "CET", "CET-", "<+03", "<+03>", ""] $
        \rule -> (rule, isZoneRule rule) `shouldBe` (rule, False)
