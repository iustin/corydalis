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

module Handler.HomeSpec (spec) where

import           TestImport

import qualified Data.Set         as Set
import qualified Data.Text        as T
import           Data.Time        (addDays, dayOfWeek, getZonedTime, localDay,
                                   zonedTimeToLocalTime)
import           Network.Wai.Test (simpleBody)

import           Exif         (Exif (..))
import           Handler.Home (getHomeR)
import           Repository   (PicDir (..))

spec :: Spec
spec = parallel $ withApp $ do
  describe "Homepage" $ do
    it "asserts redirect on access to home for anonymous users" $
      checkRouteIs HomeR 303

    it "checks that login page works un-authenticated" $ do
      checkRoute $ AuthR LoginR
      htmlAnyContain "div#info" "Hello user!"

    it "checks that login page shows info message" $ do
      get $ AuthR LoginR
      htmlAnyContain "div#info" "Hello user!"

    it "asserts access to home for authenticated users" $ do
      login
      checkRoute HomeR

    it "loads the index and checks it looks right" $ do
      login
      checkRoute HomeR
      htmlAllContain "h1" "Corydalis"
      htmlAnyContain "div#main" "Years"
      htmlAnyContain "div#main" "Countries"
      htmlAnyContain "div#main" "Locations"
      htmlAnyContain "div#main" "People"
      htmlAnyContain "div#main" "Keywords"
    it "gives its search box an id other than the navigation bar's" $ do
      login
      checkRoute HomeR
      htmlCount "#entry" 1
      htmlCount "nav #entry" 1
      htmlCount "#main input#home-entry[name=q]" 1
      htmlCount "#main label[for=home-entry]" 1

    it "links the searches for today's date, week and month in every \
       \year, each with its days, and for today's day of the week" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "Cake" "1" id]
      login
      today <- liftIO $ localDay . zonedTimeToLocalTime <$> getZonedTime
      checkRoute HomeR
      let monthOf date = concat (lookup month monthSpellings >>= headMay)
            where (_, month, _) = toGregorian date
          dayOf date = monthOf date <> "-" <> tshow monthDay
            where (_, _, monthDay) = toGregorian date
          -- The week starts on its Monday, the first of the days of
          -- the week.
          monday = addDays (1 - toInteger (fromEnum (dayOfWeek today))) today
          week = dayOf monday <> ".." <> dayOf (addDays 6 monday)
      forM_ [ (dayOf today, "On this date")
            , (week, "In this week")
            , (monthOf today, "In this month") ] $ \(days, label) -> do
        let button = "a[href$=/search?q=on%3A" <> days <> "]"
        htmlCount button 1
        htmlAllContain button label
      htmlCount "a[href*=/search?q=on%3A]" 3
      htmlCount ("a[href$=/search?q=day%3A" <> tshow (dayOfWeek today) <> "]") 1
    it "links the values of its cards to their searches, which choose the page" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ exifImage config "Cake" "1" $ \e ->
            e { exifCountry = Just (mkSym "Spain")
              , exifPeople = Set.fromList [mkSym "Ann"] } ]
      login
      checkRoute HomeR
      htmlCount "a[href$=/search?q=country%3DSpain]" 1
      htmlCount "a[href$=/search?q=person%3DAnn]" 1
    it "lists the kinds of the declared events, and nothing for the other folders" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ exifImage config name "1" id | name <- ["Cake", "Plain"] ]
      changeFolder "Cake" $ \dir -> dir { pdEvent = declaredEvent BirthdayEvent }
      login
      checkRoute HomeR
      htmlAllContain "#events .card-header" "Events"
      htmlCount "a[href$=/search?q=kind%3Abirthday]" 1
      htmlCount "a[href*=?q=kind%3A]" 1
      -- Named as a set of events, not by the search's keyword.
      htmlAllContain "#events a[href*=?q=kind%3A]" "Birthdays"
    it "links the lists of the events and of their kinds from the events card" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "Cake" "1" id]
      changeFolder "Cake" $ \dir -> dir { pdEvent = declaredEvent minBound }
      login
      checkRoute HomeR
      htmlCount "#events a[href$=/list/events]" 1
      htmlCount "#events a[href$=/list/event-kinds]" 1
      htmlAnyContain "#events a" "All events"
      htmlAnyContain "#events a" "All event kinds"
    it "says when no folder declares an event, with nothing to list" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "Plain" "1" id]
      login
      checkRoute HomeR
      htmlAllContain "#events .card-body" "No folder declares an event"
      htmlCount "#events.border-warning" 1
      htmlCount "#events a" 0
  describe "About" $ do
    it "checks about page" $ do
      login
      checkRoute AboutR
      bodyContains "About Corydalis"
    it "thanks the libraries it no longer uses" $ do
      login
      checkRoute AboutR
      htmlAnyContain "h2" "Emeritus dependencies"
      htmlAnyContain "li" "jQuery"
      htmlAnyContain "li" "imagesLoaded"
    it "closes each link once" $ do
      login
      checkRoute AboutR
      withResponse $ \res -> do
        let body = decodeUtf8 . toStrict $ simpleBody res :: Text
        liftIO $ T.count "</a>" body `shouldBe` T.count "<a " body
  describe "Problems" $ do
    it "are linked for logged in users" $ do
      login
      checkRoute HomeR
      bodyContains "/list/problems"
    it "are not linked for anonymous users" $ do
      page <- anonymousPage [] getHomeR
      liftIO $ do
        page `shouldNotSatisfy` ("/list/problems" `isInfixOf`)
        page `shouldSatisfy` ("/list/cameras" `isInfixOf`)
  it "links the lists of the shapes, of the aspect ratios and of the roles" $ do
    login
    checkRoute HomeR
    bodyContains "/list/shapes\""
    bodyContains "/list/aspect-ratios\""
    bodyContains "/list/roles\""
  it "doesn't link the physical focal lengths, which are read from every picture" $ do
    login
    checkRoute HomeR
    bodyContains "/list/focal-length"
    bodyNotContains "/list/physical-focal-length"
