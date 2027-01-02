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

module Handler.PageKeysSpec (spec) where

import           Exif       (Exif (..))
import           Repository (Image)
import           TestImport

-- | Three folders, a day after another, each with two pictures of Ann.
addPictures :: YesodExample App ()
addPictures = do
  config <- ctxConfig . appContext <$> getTestYesod
  injectImages
    [ picture config folder name day
    | (folder, day) <- [("first", 1), ("middle", 2), ("last", 3)]
    , name <- ["one", "two"] ]
  where
    picture :: Config -> Text -> Text -> Int -> Image
    picture config folder name day = exifImage config folder name $ \e -> e
      { exifCreateDate = Just (exifDate 2024 7 day)
      , exifPeople = setFromList [ mkSym "Ann" ] }

-- | A search that finds the pictures.
byPerson :: [(Text, Text)]
byPerson = [("q", "person=Ann")]

-- | A search that can only find folders.
byEvent :: [(Text, Text)]
byEvent = [("q", "event=Party")]

-- | Checks that these keys, and no others, lead somewhere on the page.
keysAre :: [Text] -> YesodExample App ()
keysAre expected = do
  htmlCount "#page-keys a" (length expected)
  forM_ expected $ \key ->
    bodyContains $ "<a data-shortcut=\"" <> unpack key <> "\" href="

-- | Checks that a key leads to the address that ends as given.
leadsTo :: Text -> Text -> YesodExample App ()
leadsTo key address =
  htmlCount ("#page-keys a[data-shortcut=" <> key <> "][href$=" <> address <> "]") 1

-- | Checks that a key says that the search finds no pictures.
findsNone :: Text -> YesodExample App ()
findsNone key =
  htmlCount ("#page-keys span[data-shortcut=" <> key <> "][data-unavailable]") 1

spec :: Spec
spec = parallel $ withApp $ do
  describe "the keys of a search's pages" $ do
    it "lead from each view to the other ones, with the search" $ do
      addPictures
      login
      let viewer  = "v" `leadsTo` "/search/images/view?q=person%3DAnn"
          grid    = "b" `leadsTo` "/search/images/grid/0?q=person%3DAnn"
          list    = "l" `leadsTo` "/search/images/list?q=person%3DAnn"
          folders = "d" `leadsTo` "/search/folders/covers?q=person%3DAnn"
      checkRouteIsWithParams (BrowseImagesR 0) byPerson 200
      keysAre ["v", "l", "d"]
      viewer >> list >> folders
      checkRouteIsWithParams ListImagesR byPerson 200
      keysAre ["v", "b", "d"]
      viewer >> grid >> folders
      checkRouteIsWithParams BrowseFoldersR byPerson 200
      keysAre ["v", "b", "l"]
      viewer >> grid >> list
    it "lead to the view of the folders that was shown last" $ do
      addPictures
      login
      checkRoute ListFoldersR
      keysAre ["v", "b", "l"]
      checkRoute ListImagesR
      htmlCount "#page-keys a[data-shortcut=d][href*=/search/folders/list]" 1
    it "say so if the search can't find pictures" $ do
      addPictures
      login
      checkRouteIsWithParams BrowseFoldersR byEvent 200
      keysAre []
      mapM_ findsNone ["v", "b", "l"]
      -- Such an address can only be typed.
      checkRouteIsWithParams (BrowseImagesR 0) byEvent 200
      keysAre ["d"]
      mapM_ findsNone ["v", "l"]
      checkRouteIsWithParams ListImagesR byEvent 200
      keysAre ["d"]
      mapM_ findsNone ["v", "b"]
    it "are there also for the viewer that has nothing to show" $ do
      addPictures
      login
      checkRouteIsWithParams SearchViewR [("q", "person=Bob")] 200
      keysAre ["b", "l", "d"]
      "b" `leadsTo` "/search/images/grid/0?q=person%3DBob"
      checkRouteIsWithParams SearchViewR byEvent 200
      keysAre ["d"]
      mapM_ findsNone ["b", "l"]
  describe "the keys of a folder's page" $ do
    it "lead to its pictures, to its search and to its neighbours" $ do
      addPictures
      login
      checkRouteIsWithParams (FolderDetailsR "middle") byPerson 200
      keysAre ["v", "B", "L", "b", "l", "d", "u", "[", "]"]
      "v" `leadsTo` "/view/middle/one?q=person%3DAnn"
      "B" `leadsTo` "/folder/middle?q=person%3DAnn"
      "L" `leadsTo` "/folder/middle/list?q=person%3DAnn"
      "b" `leadsTo` "/search/images/grid/0?q=person%3DAnn"
      "l" `leadsTo` "/search/images/list?q=person%3DAnn"
      "d" `leadsTo` "/search/folders/covers?q=person%3DAnn"
      "u" `leadsTo` "/search/folders/covers?q=person%3DAnn"
      -- In the view that is shown.
      htmlCount "#page-keys a[href$=/folder/first/details?q=person%3DAnn]" 1
      htmlCount "#page-keys a[href$=/folder/last/details?q=person%3DAnn]" 1
    it "leave out the view that is shown, and a missing neighbour" $ do
      addPictures
      login
      checkRoute $ FolderR "first"
      keysAre ["v", "L", "b", "l", "d", "u", "]"]
      checkRoute $ FolderListR "last"
      keysAre ["v", "B", "b", "l", "d", "u", "["]
    it "say so if the search can't find pictures, but show the folder's" $ do
      addPictures
      login
      checkRouteIsWithParams (FolderR "middle") byEvent 200
      keysAre ["v", "L", "d", "u"]
      mapM_ findsNone ["b", "l"]
  describe "the keys of an image's page" $ do
    it "lead to the viewer, to its folder and to its search" $ do
      addPictures
      login
      checkRouteIsWithParams (ImageR "middle" "one") byPerson 200
      keysAre ["v", "B", "L", "b", "l", "d", "u"]
      "v" `leadsTo` "/view/middle/one?q=person%3DAnn"
      "B" `leadsTo` "/folder/middle?q=person%3DAnn"
      "L" `leadsTo` "/folder/middle/list?q=person%3DAnn"
      "b" `leadsTo` "/search/images/grid/0?q=person%3DAnn"
      "l" `leadsTo` "/search/images/list?q=person%3DAnn"
      "d" `leadsTo` "/search/folders/covers?q=person%3DAnn"
      "u" `leadsTo` "/folder/middle?q=person%3DAnn"
    it "go by the search for everything if the search finds no pictures" $ do
      addPictures
      login
      checkRouteIsWithParams (ImageR "middle" "one") byEvent 200
      keysAre ["v", "B", "L", "b", "l", "d", "u"]
      "b" `leadsTo` "/search/images/grid/0?q"
      "l" `leadsTo` "/search/images/list?q"
    it "flag the image" $ do
      addPictures
      login
      checkRoute $ ImageR "middle" "one"
      htmlCount "button[data-shortcut=a][data-flag=true]" 1
      htmlCount "button[data-shortcut=A][data-flag=false]" 1
  describe "the keys of the home page" $ do
    it "lead to all the pictures and folders" $ do
      addPictures
      login
      checkRoute HomeR
      keysAre ["v", "b", "l", "d"]
      "v" `leadsTo` "/search/images/view"
      "b" `leadsTo` "/search/images/grid/0"
      "l" `leadsTo` "/search/images/list"
      "d" `leadsTo` "/search/folders/covers"
    it "are on its buttons for a random image and for today" $ do
      addPictures
      login
      checkRoute HomeR
      htmlCount "#main a[data-shortcut=r][href*=/view/]" 1
      htmlAllContain "#main a[data-shortcut=r]" "random"
      htmlCount "#main a[data-shortcut=t][href*=?q=on%3A]" 1
      htmlAllContain "#main a[data-shortcut=t]" "On this date"
    it "leave out the buttons that an empty library doesn't have" $ do
      login
      checkRoute HomeR
      keysAre ["v", "b", "l", "d"]
      htmlCount "#main a.btn[data-shortcut]" 0
  describe "a page without keys of its own" $
    it "has only the key to the home page, in the navigation bar" $ do
      addPictures
      login
      checkRoute AboutR
      htmlCount "[data-shortcut]" 1
      htmlCount "#nav a[data-shortcut=h][href$=/]" 1
