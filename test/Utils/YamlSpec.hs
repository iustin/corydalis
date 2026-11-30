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

module Utils.YamlSpec (spec) where

import qualified Data.ByteString as BS
import           Data.Either     (fromLeft, isLeft)

import           TestImport
import           Utils.Yaml

spec :: Spec
spec = describe "loadYaml" $ do
  it "loads an event" $
    withSystemTempDirectory "corydalis-yaml" $ \dir -> do
      let path = dir </> "corydalis.yaml"
      BS.writeFile path "name: Trip\npeople: [Alice]\n"
      loadYaml path `shouldReturn` Right (DeclEvent GenericEvent (Just "Trip") ["Alice"])
  it "loads an event without a name, or with an empty one" $
    withSystemTempDirectory "corydalis-yaml" $ \dir -> do
      let path = dir </> "corydalis.yaml"
      BS.writeFile path "kind: birthday\n"
      loadYaml path `shouldReturn` Right (DeclEvent BirthdayEvent Nothing [])
      BS.writeFile path "name: '  '\nkind: work-trip\npeople: [Ann]\n"
      loadYaml path `shouldReturn` Right (DeclEvent WorkTripEvent Nothing ["Ann"])
  it "drops the spaces around the name and the people, and empty people" $
    withSystemTempDirectory "corydalis-yaml" $ \dir -> do
      let path = dir </> "corydalis.yaml"
      BS.writeFile path "name: '  Trip '\npeople: [' Ann ', '', '  ', Bob]\n"
      loadYaml path `shouldReturn` Right (DeclEvent GenericEvent (Just "Trip") ["Ann", "Bob"])
      BS.writeFile path "name:\n"
      loadYaml path `shouldReturn` Right (DeclEvent GenericEvent Nothing [])
  it "loads a day-to-day folder, however the kind is spelled" $
    withSystemTempDirectory "corydalis-yaml" $ \dir -> do
      let path = dir </> "corydalis.yaml"
      forM_ ["day-to-day", "Day to day", "day_to_day", "DAYTODAY"] $ \kind -> do
        BS.writeFile path ("kind: " <> kind <> "\n")
        loadYaml path `shouldReturn` Right DeclDayToDay
      BS.writeFile path "kind: day-to-day\nname: Ignored\npeople: [Ann]\n"
      loadYaml path `shouldReturn` Right DeclDayToDay
  it "returns the error for an unknown kind" $
    withSystemTempDirectory "corydalis-yaml" $ \dir -> do
      let path = dir </> "corydalis.yaml"
      BS.writeFile path "kind: holiday\n"
      (loadYaml path :: IO (Either String EventDecl)) >>= (`shouldSatisfy` isLeft)
  it "returns the error for an unknown key, even next to known ones" $
    withSystemTempDirectory "corydalis-yaml" $ \dir -> do
      let path = dir </> "corydalis.yaml"
      forM_ [ "type: day-to-day\n", "knd: birthday\n", "name: Trip\nperson: Ann\n"
            , "kind: generic\n1: x\n" ] $ \contents -> do
        BS.writeFile path contents
        (loadYaml path :: IO (Either String EventDecl)) >>= (`shouldSatisfy` isLeft)
  it "names the unknown keys in the error" $
    withSystemTempDirectory "corydalis-yaml" $ \dir -> do
      let path = dir </> "corydalis.yaml"
      BS.writeFile path "type: day-to-day\nperson: Ann\n"
      result <- loadYaml path :: IO (Either String EventDecl)
      let err = fromLeft "" result
      err `shouldContain` "type"
      err `shouldContain` "person"
  it "loads an empty map as an unnamed generic event" $
    withSystemTempDirectory "corydalis-yaml" $ \dir -> do
      let path = dir </> "corydalis.yaml"
      BS.writeFile path "{}\n"
      loadYaml path `shouldReturn` Right (DeclEvent GenericEvent Nothing [])
  it "returns the error for an invalid file" $
    withSystemTempDirectory "corydalis-yaml" $ \dir -> do
      let path = dir </> "corydalis.yaml"
      BS.writeFile path "name: [unclosed\n"
      (loadYaml path :: IO (Either String EventDecl)) >>= (`shouldSatisfy` isLeft)
  it "returns the error for a file that can't be read" $
    withSystemTempDirectory "corydalis-yaml" $ \dir ->
      (loadYaml (dir </> "missing") :: IO (Either String EventDecl))
        >>= (`shouldSatisfy` isLeft)
