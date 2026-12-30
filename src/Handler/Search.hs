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
{-# LANGUAGE QuasiQuotes       #-}
{-# LANGUAGE TemplateHaskell   #-}


module Handler.Search ( getSearchFoldersByYearR
                      , getSearchFoldersNoYearR
                      , getSearchR
                      , getSearchHelpR
                      , getSearchCompleteR
                      , getSearchViewR
                      , getBestHandler
                      , searchExamples
                      ) where

import qualified Data.Map.Strict as Map
import           Text.Hamlet (hamletFile)

import           Handler.List (counted)
import           Handler.PageKeys
import           Handler.Utils
import           Handler.Widgets (noItemsFound)
import           Import
import           Indexer
import           Repository (imgName, imgParent, repoValueIndex)
import           SearchLanguage (maxSearchSize)
import           SearchLanguage.Completion (Offer (..), Suggestion (..),
                                            suggestions)
import           SearchLanguage.Fields (FieldHelp (..), FieldValues (..),
                                        fieldsHelp, isSymbols, isExtraWords)

-- | Dispatch for images.
handlerImages :: Route App
handlerImages = BrowseImagesR 0

-- | Computes the best handler, given a potential view mode, the route
-- showing folders (see 'getFoldersRoute') and what the search is
-- shown as (see 'atomShowsPictures').
getBestHandler :: Maybe ViewMode  -- ^ View mode, if already selected
               -> Route App       -- ^ Where folders are shown
               -> Bool            -- ^ Whether pictures (True) or folders are shown
               -> Route App       -- ^ Best handler
getBestHandler _ folders False                = folders
getBestHandler Nothing _ True                 = handlerImages
getBestHandler (Just ViewSingleImage) _ True  = SearchViewR
getBestHandler (Just ViewImagesList) _ True   = ListImagesR
getBestHandler (Just ViewImagesGrid) _ True   = handlerImages

getSearchViewR :: Handler Html
getSearchViewR = do
    (ctx, _, search_params, atom, search_string, _) <- searchContext
    images <- fst <$> liftIO (searchImages ctx atom)
    let findsPictures = atomFindsFiles atom
        shortcuts = do
          gridKey findsPictures search_params
          listKey findsPictures search_params
          foldersKey search_params
    case Map.minView images of
      Just (i, _) ->
        redirect (ViewR (imgParent i) (imgName i), search_params)
      Nothing     -> defaultLayout $ do
        setHtmlTitle "Searching images"
        [whamlet|
          <h1>Image search failed
          ^{noItemsFound search_string True}
          ^{pageKeys shortcuts}
         |]

getSearchFoldersByYearR :: Text -> Handler Html
getSearchFoldersByYearR year = do
  folders <- getFoldersRoute
  redirect (folders, valueSearchParams TYear (Just year))

getSearchFoldersNoYearR :: Handler Html
getSearchFoldersNoYearR = do
  folders <- getFoldersRoute
  redirect (folders, valueSearchParams TYear Nothing)

-- | Leads to the page of a search: its folders or its pictures, by
-- its terms (see 'atomShowsPictures'), of which the alternatives that
-- find nothing in the library don't count (see 'foundAlternatives').
-- So a plain word, which is searched in many fields, leads to the
-- folders when only fields about the folder as a whole have it. The
-- redirect carries the search as it was asked.
getSearchR :: Handler Html
getSearchR = do
  (_, _, params, atom, _, pics) <- searchContext
  viewMode <- getLastViewMode
  folders <- getFoldersRoute
  let pictures = atomShowsPictures (foundAlternatives pics atom)
      handler = getBestHandler viewMode folders pictures
  redirect (handler, params)

-- | The examples of the help of the search language: a search as it
-- is typed, and what it finds. The page runs each as a link.
searchExamples :: [(Text, Text)]
searchExamples =
  [ ( "rome 2018"
    , "What has both words. Each word is looked for in the fields \
      \that take a plain word, see the fields below." )
  , ( "italy or france"
    , "What has either word." )
  , ( "italy or france 2018"
    , "Either country, in that year: an \"or\" joins the two terms \
      \next to it first, and only then are the terms side by side \
      \put together." )
  , ( "(italy 2018) or (france 2019)"
    , "Parentheses group terms: one country in one year, or the other \
      \country in the other year." )
  , ( "rome -snow"
    , "What has the first word and not the second: a minus directly \
      \before a term, or the word \"not\", excludes it." )
  , ( "\"new york\""
    , "Double quotes make one text of several words, and of anything \
      \that would mean something else, such as \"or\"." )
  , ( "country:italy"
    , "A field, a colon and a text: the country contains the text, \
      \in capitals or not, and with or without the accents on its \
      \letters." )
  , ( "country=Italy"
    , "The country is exactly this, capitals and accents included." )
  , ( "country:italy,france"
    , "Any of the values, separated by commas without spaces." )
  , ( "rating>=4"
    , "Numbers are compared with < <= > >= and with != for any other \
      \number." )
  , ( "year:2015..2018"
    , "A range of numbers, both ends included. With one end only, \
      \2015.. is that year and later, and ..2018 that year and earlier." )
  , ( "date:2019-12-24..2020-01-06"
    , "The days from one date to another, both included. A date is a \
      \day (2019-12-24), a month (2019-12) or a year (2019), and \
      \stands for all its days: date>=2019-12 is December 2019 and \
      \later." )
  , ( "on:december-24..january-6"
    , "These days of every year, both included. A day of the year is \
      \written as december-24 and a month as december, or shorter as \
      \dec-24 and dec. A range may run over the end of the year." )
  , ( "no:person"
    , "What has no value of a field; has:person is what has one." )
  , ( "is:movie"
    , "What is of a type, a status or a kind of event, see below." )
  , ( "people:ann f<=2.8 -is:movie"
    , "All of these together: some fields have other names, which the \
      \fields below list." )
  ]

-- | The help of the search language: examples, and the fields as the
-- language reads them (see 'fieldsHelp'), without those that the
-- visitor can't search by. The technical fields ('fhTechnical') are
-- in a table of their own, after the others.
getSearchHelpR :: Handler Html
getSearchHelpR = do
  allowed <- getSymbolAccess
  let fields = filter (allowed . fhSymbol) fieldsHelp
      (technicalFields, mainFields) = partition fhTechnical fields
      plainWordFields = map fhName (filter fhPlainWord fields)
      neverLacking = map fhName (filter (not . fhCanLack) fields)
      example search = (SearchR, [(searchTextParam, search)])
  defaultLayout $ do
    setHtmlTitle "how to write a search"
    $(widgetFile "searchhelp")

-- | A table of fields for the help of the search language, with the
-- given id: one row for each field, with its names, the list of its
-- values and what kind its values are.
fieldsTable :: Text -> [FieldHelp] -> Widget
fieldsTable tableId fields =
  $(whamletFile "templates/searchhelpfields.hamlet")
  where
    valuesWord :: FieldValues -> Text
    valuesWord ValuesAreText         = "text"
    valuesWord ValuesAreNumbers      = "numbers"
    valuesWord ValuesAreFixed        = "its own words"
    valuesWord ValuesAreDates        = "dates"
    valuesWord ValuesAreCalendarDays = "days of the year"

-- | A suggestion as a row of the list that shows it.
data SuggestionRow = SuggestionRow
  { srField  :: !Text
  , srValue  :: !(Maybe (Text, Text, Text))
    -- ^ A value or a word, in three parts, of which the middle one is
    -- marked as what was typed. A word is whole in the first part,
    -- and so is a value in which the typed text can't be told.
  , srNote   :: !(Maybe Text)
  , srWrites :: !Text
    -- ^ The text of the search once the suggestion is picked.
  }

-- | The row of a suggestion. A field is shown with its colon and
-- with what a search by it is for; a word after its field; a value
-- after its field and with its count, which is of folders for an
-- event and of pictures for anything else.
suggestionRow :: Suggestion -> SuggestionRow
suggestionRow (Suggestion offer writes) = case offer of
  OfferField name purpose ->
    SuggestionRow (name <> ":") Nothing (Just purpose) writes
  OfferWord name word ->
    SuggestionRow (name <> ":") (Just (word, "", "")) Nothing writes
  OfferValue symbol parts number ->
    SuggestionRow (symbolName symbol) (Just parts)
      (Just (countNoun symbol number)) writes
  where
    countNoun TEvent number = counted number "folder" "folders"
    countNoun _ number      = counted number "picture" "pictures"

-- | The suggestions for a search that is being typed, as the piece
-- of a page that lists them (see 'partReply' and
-- "SearchLanguage.Completion"): the text of the search box up to where
-- the typing is comes as the search does, and a request without it
-- gets an empty list.
--
-- The list is for the script of the search box, which puts it under
-- the box and writes the text of a picked row into the box. It is a
-- piece of a page and not data, so that what a row shows is decided
-- here, where the search language is.
--
-- A visitor is offered only the fields that they can search by, and
-- the values of those (see 'getSymbolAccess').
getSearchCompleteR :: Handler Value
getSearchCompleteR = do
  typed <- fromMaybe "" <$> lookupGetParam searchTextParam
  allowed <- getSymbolAccess
  values <- repoValueIndex <$> getPics
  let rows = map suggestionRow (suggestions allowed values typed)
  partReply (toWidget $(hamletFile "templates/searchcomplete.hamlet")) []
