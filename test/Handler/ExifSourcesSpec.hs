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

module Handler.ExifSourcesSpec (spec) where

import           Data.Default        (def)
import qualified Data.Map.Strict     as Map

import           Exif
import           Handler.ExifSources
import           Repository
import           Repository.Equipment (fillEquipment)
import           TestImport

-- | The role and name of each source.
roleNames :: [ExifSource] -> [(SourceRole, Text)]
roleNames = map (\s -> (srcRole s, srcName s))

-- | The roles and names of the sources a field was taken from.
takenFrom :: ImageExifSources -> ExifField -> [(SourceRole, Text)]
takenFrom ies field = roleNames [ s | (f, s) <- iesNotes ies, f == field ]

-- | The row of a field.
rowOf :: ImageExifSources -> ExifField -> FieldRow
rowOf ies field =
  case filter ((== field) . frField) (fieldRows ies) of
    row:_ -> row
    []    -> error $ "no row for " <> show field

spec :: Spec
spec = parallel $ do
  withConfig $ describe "imageExifSources" $ do
    it "merges each image's exif as the scan does" $ \config -> do
      let dir = mixedExifFolder config
          images = pdImages dir
      forM_ (Map.elems images) $ \img ->
        (imgName img, iesExif (imageExifSources images img)) `shouldBe` (imgName img, imgExif img)
    it "gives an image's files in the merge's order, and what it took from each" $ \config -> do
      let images = pdImages (mixedExifFolder config)
          ies = imageExifSources images (images Map.! "a")
      roleNames (iesSources ies) `shouldBe`
        [ (RoleRaw, "a.nef"), (RoleSidecar, "a.xmp")
        , (RoleProcessed, "a.jpeg"), (RoleProcessed, "a.jpg") ]
      map (takenFrom ies) [FieldCamera, FieldCity, FieldPeople, FieldKeywords, FieldTitle]
        `shouldBe` [ [(RoleRaw, "a.nef")], [(RoleRaw, "a.nef")], [(RoleSidecar, "a.xmp")]
                   , [(RoleProcessed, "a.jpeg"), (RoleProcessed, "a.jpg")], [] ]
      roleNames (sourcesOfFields ies [FieldPeople, FieldCity, FieldTitle])
        `shouldBe` [(RoleRaw, "a.nef"), (RoleSidecar, "a.xmp")]
    it "gives a movie's files" $ \config -> do
      let images = pdImages (mixedExifFolder config)
          ies = imageExifSources images (images Map.! "b")
      map srcRole (iesSources ies) `shouldBe` [RoleMasterMovie, RoleMovie]
    it "names the only component of a composite image that is there" $ \config -> do
      let images = pdImages $ compositeFolder config
                     [[("d_02.nef", 10)]] [[("d_01-03.jpg", 50)]]
      roleNames (iesSources (imageExifSources images (images Map.! "d_01-03")))
        `shouldBe` [(RoleProcessed, "d_01-03.jpg"), (RoleComponents, "d_02")]
    it "adds a composite image's components as one source, and what it took from them" $ \config -> do
      let images = pdImages (mixedExifFolder config)
          ies = imageExifSources images (images Map.! "d_01-02")
      roleNames (iesSources ies) `shouldBe`
        [(RoleProcessed, "d_01-02.jpg"), (RoleComponents, "d_01 to d_02")]
      -- The components are no file of the composite's.
      map (fmap fileName . srcFile) (iesSources ies) `shouldBe` [Just "d_01-02.jpg", Nothing]
      map (takenFrom ies) [FieldCamera, FieldCreateDate, FieldPeople]
        `shouldBe` [ [(RoleComponents, "d_01 to d_02")], [(RoleComponents, "d_01 to d_02")]
                   , [(RoleProcessed, "d_01-02.jpg")] ]
      -- A component has no component of its own.
      map srcRole (iesSources (imageExifSources images (images Map.! "d_01")))
        `shouldBe` [RoleRaw]
    it "names the components for the people and keywords they add" $ \config -> do
      let named = setFromList . map mkSym
          cache = Map.fromList
            [ ("d_01.nef", Right def)
            , ("d_02.nef", Right def { exifPeople = named ["Ann"] })
            , ("d_01-02.jpg", Right def { exifPeople = named ["Bob"] })
            ]
          images = pdImages $ compositeFolderWith cache config
                     [[("d_01.nef", 10), ("d_02.nef", 10)]] [[("d_01-02.jpg", 50)]]
          ies = imageExifSources images (images Map.! "d_01-02")
          row = rowOf ies FieldPeople
          text people = fieldText FieldPeople def { exifPeople = named people }
      iesExif ies `shouldBe` imgExif (images Map.! "d_01-02")
      -- Ann is on the second component, not on the first.
      takenFrom ies FieldPeople `shouldBe`
        [(RoleProcessed, "d_01-02.jpg"), (RoleComponents, "d_01 to d_02")]
      takenFrom ies FieldKeywords `shouldBe` []
      (frResult row, map snd (frCells row)) `shouldBe`
        (text ["Ann", "Bob"], [text ["Bob"], text ["Ann"]])
      rowGroup row `shouldBe` GroupDiffer
    it "names no file for a keyword that is a person of a component" $ \config -> do
      let named = setFromList . map mkSym
          withTags persons tags =
            Right def { exifPeople = named persons, exifKeywords = named tags }
          sourcesOf jpegTags = imageExifSources images (images Map.! "d_01-02")
            where images = pdImages $ compositeFolderWith (cache jpegTags) config
                             [[("d_01.nef", 10), ("d_02.nef", 10)]]
                             [[("d_01-02.jpg", 50)]]
          cache jpegTags = Map.fromList
            [ ("d_01.nef", withTags ["Ann"] ["sea"])
            , ("d_02.nef", withTags [] [])
            , ("d_01-02.jpg", withTags [] jpegTags)
            ]
          components = (RoleComponents, "d_01 to d_02")
      -- The file's only keyword is the person: the file gives none.
      fieldText FieldKeywords (iesExif (sourcesOf ["Ann"])) `shouldBe` Just "sea"
      takenFrom (sourcesOf ["Ann"]) FieldKeywords `shouldBe` [components]
      -- It gives its other keyword.
      takenFrom (sourcesOf ["Ann", "sun"]) FieldKeywords
        `shouldBe` [(RoleProcessed, "d_01-02.jpg"), components]

    it "tells what a movie's camera and lens were filled in with" $ \config -> do
      let lens = LensInfo (mkSym "Lens A") (mkSym zoomSpec) Nothing Nothing (Just (mkSym "7"))
          folder = scannedFolder config "f"
                     [("a.nef", pictureExif "Model X" "1" lens), ("m.mov", movieExif)]
          images = maybe Map.empty pdImages (Map.lookup "f" (fillEquipment (Map.singleton "f" folder)))
          ies = imageExifSources images (images Map.! "m")
          filledIn = [FieldCamera, FieldSerial, FieldLensName, FieldLensSerial]
          row = rowOf ies FieldSerial
      iesExif ies `shouldBe` imgExif (images Map.! "m")
      iesFilledIn ies `shouldBe` filledIn
      -- They come from none of its files, unlike the others.
      concatMap (takenFrom ies) filledIn `shouldBe` []
      takenFrom ies FieldModel `shouldBe` [(RoleMasterMovie, "m.mov")]
      (frResult row, map snd (frCells row)) `shouldBe` (Just "1", [Nothing])
      map (rowGroup . rowOf ies) [FieldSerial, FieldLensName, FieldModel]
        `shouldBe` [GroupFilledIn, GroupFilledIn, GroupSameInAll]
      iesFilledIn (imageExifSources images (images Map.! "a")) `shouldBe` []

  withConfig $ describe "rowGroup" $ do
    it "groups the fields by how they compare between the files" $ \config -> do
      let images = pdImages (mixedExifFolder config)
          ies = imageExifSources images (images Map.! "a")
          groupOf = rowGroup . rowOf ies
      map groupOf [ FieldCity, FieldCamera, FieldPeople, FieldOrientation
                  , FieldMimeType, FieldTitle ]
        `shouldBe` [ GroupDiffer, GroupDiffer, GroupMissingInSome, GroupSameInAll
                   , GroupNotMerged, GroupInNone ]
    it "counts a component's value only if the composite took it" $ \config -> do
      let images = pdImages (mixedExifFolder config)
          ies = imageExifSources images (images Map.! "d_01-02")
          groupOf = rowGroup . rowOf ies
      -- The composite has no camera, and takes the component's.
      groupOf FieldCamera `shouldBe` GroupMissingInSome
      -- It has its own people, and its components have none to add.
      groupOf FieldPeople `shouldBe` GroupSameInAll
      let component = ExifSource RoleComponents "c" Nothing def { exifISO = Just 100 }
          file = ExifSource RoleProcessed "f.jpg" Nothing def
          row from = FieldRow FieldISO (Just "100") from
                       [(file, Nothing), (component, Just "100")] False
      map (rowGroup . row) [[], [component]] `shouldBe` [GroupInNone, GroupMissingInSome]

  describe "the rows" $ do
    it "show the result and each source's value" $ do
      let raw = ExifSource RoleRaw "a.nef" Nothing def { exifCity = Just (mkSym "C1") }
          jpeg = ExifSource RoleProcessed "a.jpg" Nothing def { exifCity = Just (mkSym "C2") }
          ies = ImageExifSources [raw, jpeg] (srcExif raw) [(FieldCity, raw)] []
          row = rowOf ies FieldCity
      (frResult row, roleNames (frFrom row), map snd (frCells row))
        `shouldBe` (Just "C1", [(RoleRaw, "a.nef")], [Just "C1", Just "C2"])
    it "have no orientation for the components of a composite image" $ do
      -- Every exif has an orientation: the components' is no value
      -- that they give.
      let turned = def { exifOrientation = OrientationRightTop }
          jpeg = ExifSource RoleProcessed "d_01-02.jpg" Nothing turned
          components = ExifSource RoleComponents "d_01 to d_02" Nothing def
          ies = ImageExifSources [jpeg, components] turned [(FieldOrientation, jpeg)] []
          row = rowOf ies FieldOrientation
      map snd (frCells row) `shouldBe` [fieldText FieldOrientation turned, Nothing]
      rowGroup row `shouldBe` GroupSameInAll
    it "are one per field, in their order" $
      map frField (fieldRows (ImageExifSources [] def [] []))
        `shouldBe` [minBound .. maxBound]

  describe "fieldText" $ do
    it "has no value for a field the exif doesn't have" $
      [ field | field <- [minBound .. maxBound], isJust (fieldText field def) ]
        `shouldBe` [FieldOrientation]
    it "shows the values in words and units" $ do
      let lens = LensInfo (mkSym "Lens A") (liSpec unknownLens) (Just (Zoom 24 70))
                          (Just (VariableAperture 3.5 5.6)) Nothing
          e = def { exifPeople = setFromList [mkSym "Bob", mkSym "Alice"]
                  , exifRating = Just 0, exifLens = lens
                  , exifOrientation = OrientationRightTop
                  , exifFocalLength = Just 35, exifSSpeedDesc = Just (mkSym "1/250") }
      map (`fieldText` e) [ FieldPeople, FieldRating, FieldLensName, FieldLensSpec
                          , FieldLensFL, FieldLensAperture, FieldOrientation
                          , FieldFocalLength, FieldSSpeedDesc ]
        `shouldBe` [ Just "Alice, Bob", Just "unrated (0)", Just "Lens A", Nothing
                   , Just "24-70 mm", Just "3.5-5.6", Just "rotated 90° clockwise"
                   , Just "35.0 mm", Just "1/250 s" ]
      fieldText FieldRating def { exifRating = Just 1 } `shouldBe` Just "1 star"
    it "has a label of its own for each field" $ do
      let labels = map fieldLabel [minBound .. maxBound]
      length (ordNub labels) `shouldBe` length labels
