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

module Repository.EquipmentSpec (spec) where

import           Data.Default         (def)
import qualified Data.Map.Strict      as Map

import           Exif
import           Repository
import           Repository.Equipment
import           TestImport

-- | The camera, its serial number and the lens of an image.
type Named = (Maybe SymbolizedItem, Maybe SymbolizedItem, LensInfo)

named :: Exif -> Named
named e = (exifCamera e, exifSerial e, exifLens e)

-- | What an image of the given folder names, once the folders are
-- filled in.
filledOf :: RepoDirs -> ShortText -> ImageName -> Named
filledOf dirs folder image =
  case Map.lookup image . pdImages =<< Map.lookup folder (fillEquipment dirs) of
    Just img -> named (imgExif img)
    Nothing  -> error "no such image"

-- | The lenses of the tests: two of one specification, the first one
-- also as another copy.
lensA, lensA', lensB :: LensInfo
lensA = zoomLens "Lens A" "1"
lensA' = zoomLens "Lens A" "2"
lensB = zoomLens "Lens B" "1"

zoomLens :: Text -> Text -> LensInfo
zoomLens name serial =
  LensInfo (mkSym name) (mkSym zoomSpec) (Just (Zoom 24 70))
           (Just (FixedAperture 2.8)) (Just (mkSym serial))

spec :: Spec
spec = parallel . withConfig $ do
  let movie = ("m.mov", movieExif)
      body1 = (Just (mkSym "Model X (#1)"), Just (mkSym "1"))
      body2 = (Just (mkSym "Model X (#2)"), Just (mkSym "2"))
      with (camera, serial) lens = (camera, serial, lens)
      -- What the movie's file says.
      unfilled = named movieExif
      picture name serial lens = (name, pictureExif "Model X" serial lens)
      dirsOf config = Map.fromList . map (\(name, files) -> (name, scannedFolder config name files))
  describe "fillEquipment" $ do
    it "takes a movie's camera and lens from the pictures of its folder" $ \config -> do
      let dirs = dirsOf config [("f", [picture "a.nef" "1" lensA, picture "b.nef" "1" lensA, movie])]
      filledOf dirs "f" "m" `shouldBe` with body1 lensA
    it "takes pictures of one serial number as one body, whatever their camera's name" $ \config -> do
      -- As in an image whose model and serial number are from different files.
      let mixed = (pictureExif "Model X" "1" lensA) { exifCamera = Just (mkSym "Model X") }
          fill files = filledOf (dirsOf config [("f", files)]) "f" "m"
      fill [("a.nef", mixed), movie] `shouldBe` with body1 lensA
      fill [("a.nef", mixed), picture "b.nef" "1" lensA, movie] `shouldBe` with body1 lensA
    it "prefers the folder's body and lens to the library's" $ \config -> do
      let dirs = dirsOf config [ ("f", [picture "a.nef" "2" lensB, movie])
                               , ("g", [picture "a.nef" "1" lensA])
                               , ("h", [picture "a.nef" "1" lensA]) ]
      filledOf dirs "f" "m" `shouldBe` with body2 lensB
    it "takes the only body and lens of the library if the folder has none" $ \config -> do
      let dirs = dirsOf config [ ("f", [("x.nef", pictureExif "Model Y" "9" lensB), movie])
                               , ("g", [picture "a.nef" "1" lensA]) ]
      filledOf dirs "f" "m" `shouldBe` with body1 lensA
    it "leaves a movie as it is if the library has several bodies and lenses" $ \config -> do
      let dirs = dirsOf config [ ("f", [movie])
                               , ("g", [picture "a.nef" "1" lensA])
                               , ("h", [picture "a.nef" "2" lensB]) ]
      filledOf dirs "f" "m" `shouldBe` unfilled
    it "leaves a movie as it is if its folder has several bodies and lenses" $ \config -> do
      let dirs = dirsOf config [("f", [picture "a.nef" "1" lensA, picture "b.nef" "2" lensB, movie])]
      filledOf dirs "f" "m" `shouldBe` unfilled
    it "takes the body that more than 95% of the library's pictures are from" $ \config -> do
      let pictures n = [ (show i <> ".nef", pictureExif "Model X" "1" lensA) | i <- [1 .. n :: Int] ]
          library n = [("g", pictures n), ("h", [picture "a.nef" "2" lensB])]
          fill files n = filledOf (dirsOf config (("f", files) : library n)) "f" "m"
      -- 20 of 21, then 19 of 20 pictures, which is 95%.
      fill [movie] 20 `shouldBe` with body1 lensA
      fill [movie] 19 `shouldBe` unfilled
      -- A folder of one body decides on its own.
      fill [picture "a.nef" "2" lensB, movie] 40 `shouldBe` with body2 lensB
      -- One of several bodies leaves the choice to the library, if it
      -- has the library's main one.
      fill [picture "a.nef" "1" lensA, picture "b.nef" "2" lensB, movie] 40
        `shouldBe` with body1 lensA
      fill [picture "a.nef" "2" lensB, picture "b.nef" "3" lensB, movie] 80
        `shouldBe` with (exifCamera movieExif, Nothing) lensB { liSerial = Nothing }
    it "prefers the lenses used on the movie's body" $ \config -> do
      let own = pictureExif "Model X" "1" (exifLens movieExif)
          dirs = dirsOf config [ ("f", [picture "a.nef" "2" lensB, ("m.mov", own)])
                               , ("g", [picture "a.nef" "1" lensA]) ]
      filledOf dirs "f" "m" `shouldBe` with body1 lensA
    it "fills in the camera and the lens each on its own" $ \config -> do
      let camera = dirsOf config [("f", [picture "a.nef" "1" lensA, picture "b.nef" "1" lensB, movie])]
          lens = dirsOf config [("f", [picture "a.nef" "1" lensA, picture "b.nef" "2" lensA, movie])]
      filledOf camera "f" "m" `shouldBe` with body1 (exifLens movieExif)
      -- Nothing says whose copy of the lens it is.
      filledOf lens "f" "m" `shouldBe` with (exifCamera movieExif, Nothing) lensA { liSerial = Nothing }
    it "fills in only the lens for a movie with a serial number, and only the camera for one with a lens name" $ \config -> do
      let own = pictureExif "Model X" "7" (exifLens movieExif)
          fill exif = filledOf (dirsOf config [("f", [picture "a.nef" "1" lensA, ("m.mov", exif)])]) "f" "m"
      fill own `shouldBe` (exifCamera own, exifSerial own, lensA { liSerial = Nothing })
      fill movieExif { exifLens = lensB } `shouldBe` with body1 lensB
    it "looks in the folder and in the library for each on its own" $ \config -> do
      let otherSpec = lensB { liSpec = mkSym "50mm f/1.4" }
          dirs = dirsOf config [ ("f", [picture "a.nef" "2" otherSpec, movie])
                               , ("g", [picture "a.nef" "1" lensA]) ]
      -- But not the serial number of the lens on another body.
      filledOf dirs "f" "m" `shouldBe` with body2 lensA { liSerial = Nothing }
    it "takes the serial number of the lens used on the movie's body" $ \config -> do
      let own = pictureExif "Model X" "2" (exifLens movieExif)
          dirs = dirsOf config [("f", [ picture "a.nef" "1" lensA, picture "b.nef" "2" lensA'
                                      , ("m.mov", own) ])]
      filledOf dirs "f" "m" `shouldBe` with body2 lensA'
    it "leaves out the serial number of a lens with several copies" $ \config -> do
      let dirs = dirsOf config [("f", [picture "a.nef" "1" lensA, picture "b.nef" "1" lensA', movie])]
      filledOf dirs "f" "m" `shouldBe` with body1 lensA { liSerial = Nothing }
    it "takes a lens's details from the pictures that have them" $ \config -> do
      let bare = lensA { liFL = Nothing, liAp = Nothing, liSerial = Nothing }
          dirs = dirsOf config [("f", [picture "a.nef" "1" lensA, picture "b.jpg" "1" bare, movie])]
      filledOf dirs "f" "m" `shouldBe` with body1 lensA
    it "keeps what the movie's file says of an unnamed lens" $ \config -> do
      let own = (exifLens movieExif) { liAp = Just (FixedAperture 3), liSerial = Just (mkSym "9") }
          dirs = dirsOf config [("f", [picture "a.nef" "1" lensA, ("m.mov", movieExif { exifLens = own })])]
      filledOf dirs "f" "m" `shouldBe`
        with body1 lensA { liAp = liAp own, liSerial = liSerial own }
    it "names a lens that the movie's file only has a placeholder for" $ \config -> do
      let placeholder = (exifLens movieExif) { liName = mkSym "Unknown (35)" }
          dirs = dirsOf config [("f", [picture "a.nef" "1" lensA, ("m.mov", movieExif { exifLens = placeholder })])]
      filledOf dirs "f" "m" `shouldBe` with body1 lensA
    it "takes nothing from another model, or a lens of another specification" $ \config -> do
      let otherSpec = lensA { liSpec = mkSym "50mm f/1.4" }
          dirs = dirsOf config [("f", [ ("a.nef", pictureExif "Model Y" "1" lensA)
                                      , picture "b.nef" "1" otherSpec, movie ])]
      filledOf dirs "f" "m" `shouldBe` with body1 (exifLens movieExif)
    it "keeps what a movie's file names" $ \config -> do
      let own = pictureExif "Model X" "7" lensB
          dirs = dirsOf config [("f", [picture "a.nef" "1" lensA, ("m.mov", own)])]
      filledOf dirs "f" "m" `shouldBe` named own
    it "fills in nothing for a movie without a camera model or a lens" $ \config -> do
      let noModel = movieExif { exifModel = Nothing, exifCamera = Nothing }
          noLens = movieExif { exifLens = unknownLens }
          -- A lens whose picture doesn't give a specification either.
          noSpec = lensA { liSpec = liSpec unknownLens }
          fill exif = filledOf (dirsOf config [("f", [picture "a.nef" "1" noSpec, ("m.mov", exif)])]) "f" "m"
      fill noModel `shouldBe` named noModel
      fill noLens `shouldBe` with body1 unknownLens
    it "only fills in movies" $ \config -> do
      let dirs = dirsOf config [("f", [picture "a.nef" "1" lensA, ("b.nef", movieExif)])]
      filledOf dirs "f" "b" `shouldBe` unfilled
    it "leaves the exif of the movie's file as it is" $ \config -> do
      let dirs = dirsOf config [("f", [picture "a.nef" "1" lensA, movie])]
          files = [ fileExif file | dir <- Map.elems (fillEquipment dirs)
                                  , img <- Map.elems (pdImages dir), Just file <- [imgMasterMov img] ]
      map named files `shouldBe` [unfilled]
    it "counts the movie with its camera and lens in the folder and the library" $ \config -> do
      let dirs = dirsOf config [("f", [movie, ("notes.txt", def)]), ("g", [picture "a.nef" "1" lensA])]
          filled = fillEquipment dirs
          cameras = Map.keys . gExifCameras
          lenses = Map.keys . gExifLenses
          folder = filled Map.! "f"
      -- Without it, the library has two cameras and two lenses.
      Map.size (gExifCameras (repoGlobalExif dirs)) `shouldBe` 2
      cameras (pdExif folder) `shouldBe` [fst body1]
      lenses (pdExif folder) `shouldBe` [Just (liName lensA)]
      Map.keys (sByCamera (pdStats folder)) `shouldBe` [mkSym "Model X (#1)"]
      Map.keys (sByLens (pdStats folder)) `shouldBe` [liName lensA]
      sUntracked (pdStats folder) `shouldBe` 1
      gExifCameras (repoGlobalExif filled) `shouldBe` Map.singleton (fst body1) 2
      gExifLenses (repoGlobalExif filled) `shouldBe` Map.singleton (Just (liName lensA)) 2
    it "changes nothing the second time" $ \config -> do
      let dirs = fillEquipment $
            dirsOf config [ ("f", [movie]), ("g", [picture "a.nef" "1" lensA, movie])
                          , ("h", [("a.nef", pictureExif "Model Y" "2" lensB)]) ]
      show (fillEquipment dirs) `shouldBe` show dirs
