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

{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoCPP                 #-}
{-# LANGUAGE NoImplicitPrelude     #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE QuasiQuotes           #-}
{-# LANGUAGE RecordWildCards       #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TupleSections         #-}
{-# LANGUAGE TypeFamilies          #-}

module Handler.Folder
  ( getFolderR
  ) where

import           Exif
import           Handler.Utils
import           Handler.Widgets
import           Import
import           Indexer         (Symbol (TBirthday, TGenericEvent, TGetaway, TGrandVacation, TPerson, TWorkTrip),
                                  symbolName)
import           Repository
import           Repository.Build (folderHint, hintMinPics)

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Text.Short as TS

eventKindInfo :: EventKind -> (Text, Symbol)
eventKindInfo GenericEvent       = ("Event", TGenericEvent)
eventKindInfo BirthdayEvent      = ("Birthday", TBirthday)
eventKindInfo GetawayEvent       = ("Getaway", TGetaway)
eventKindInfo GrandVacationEvent = ("Grand vacation", TGrandVacation)
eventKindInfo WorkTripEvent      = ("Work trip", TWorkTrip)

-- | Says what a folder looks like, and why.
hintDescription :: EventHint -> Text
hintDescription SeveralDays  =
  "It looks like a getaway, as its pictures span more than two days."
hintDescription AWeekOrMore  =
  "It looks like a grand vacation, as its pictures span a week or more."
hintDescription ManyPictures =
  "It looks like an event, as it has at least " <> tshow hintMinPics <> " pictures."

-- | Shows what a folder's @corydalis.yaml@ says about its event, or,
-- without one, whether the folder looks like an event.
showFolderEvent :: (FilePath -> Text) -> EventCuration -> Maybe EventHint -> Widget
showFolderEvent _ Unreviewed Nothing =
  [whamlet|This folder is not associated with an event.|]
showFolderEvent _ Unreviewed (Just hint) =
  [whamlet|
    <div .mb-2>No event is declared for this folder.
    <div .text-muted>#{hintDescription hint}
  |]
showFolderEvent showPath (DayToDay path) _ =
  [whamlet|
    <div .mb-2>This folder is day-to-day, not an event.
    <div .text-muted>This is declared in #
      <span .monolight>#{quoteMarkup $ showPath $ TS.toString path}
      .
  |]
showFolderEvent showPath (Tagged path ev) _ = do
  let (kindLabel, kindSymbol) = eventKindInfo (eventKind ev)
      kindIcon = atomIcon kindSymbol
      eventNameText = TS.toText (eventName ev)
      people = eventPeople ev
  [whamlet|
    <div .mb-2>
      <span>
        <span>
          <span class="#{kindIcon}" aria-hidden=true>
        #{kindLabel}:
      <span>#{eventNameText}

    $if null people
      <div .text-muted>No people annotated for this event.
    $else
      $forall p <- people
        $with pText <- TS.toText p
          $with searchParams <- [(symbolName kindSymbol, pText)]
            <a .btn .btn-light .btn-sm .me-1 .mb-1 href="@?{(SearchR,searchParams)}">
              #{formatPerson True p}

    <div .text-muted>This event is declared in #
      <span .monolight>#{quoteMarkup $ showPath $ TS.toString path}
      .
  |]

getFolderR :: ShortText -> Handler Html
getFolderR name = do
  config <- getConfig
  (pics, dir) <- getPicsAndFolder name
  params <- getParams
  showPath <- getStoragePathRenderer
  let allpaths = map (showPath . TS.toString) $ pdMainPath dir:pdSecPaths dir
      thumbsize = cfgThumbnailSize config
  defaultLayout $ do
    let stats = pdStats dir
        people = sPeople stats
        daterange = sDateRange stats
        fc = folderClassFromStats stats
        images = map snd . Map.toList $ pdImages dir
        exifs = map imgExif images
        cameras = countItems . map (fmap deSymbolizeItem' . exifCamera) $ exifs
        lenses = countItems . map exifLens $ exifs
        event = pdEvent dir
        hint = folderHint dir
    setHtmlTitle $ "folder " <> TS.toText name
    $(widgetFile "folder")
