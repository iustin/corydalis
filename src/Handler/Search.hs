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
                      , getSearchViewR
                      , getBestHandler
                      , searchExamples
                      ) where

import qualified Data.Map.Strict as Map

import           Handler.Utils
import           Handler.Widgets (noItemsFound)
import           Import
import           Indexer
import           Repository (imgName, imgParent)
import           SearchLanguage (maxSearchSize)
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
    case Map.minView images of
      Just (i, _) ->
        redirect (ViewR (imgParent i) (imgName i), search_params)
      Nothing     -> defaultLayout $ do
        setHtmlTitle "Searching images"
        [whamlet|
          <h1>Image search failed
          ^{noItemsFound search_string True}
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
      \in capitals or not." )
  , ( "country=Italy"
    , "The country is exactly this, capitals included." )
  , ( "country:italy,france"
    , "Any of the values, separated by commas without spaces." )
  , ( "rating>=4"
    , "Numbers are compared with < <= > >= and with != for any other \
      \number." )
  , ( "year:2015..2018"
    , "A range of numbers, both ends included. With one end only, \
      \2015.. is that year and later, and ..2018 that year and earlier." )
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
-- visitor can't search by.
getSearchHelpR :: Handler Html
getSearchHelpR = do
  allowed <- getSymbolAccess
  let fields = filter (allowed . fhSymbol) fieldsHelp
      plainWordFields = map fhName (filter fhPlainWord fields)
      neverLacking = map fhName (filter (not . fhCanLack) fields)
      example search = (SearchR, [(searchTextParam, search)])
      valuesWord :: FieldValues -> Text
      valuesWord ValuesAreText    = "text"
      valuesWord ValuesAreNumbers = "numbers"
      valuesWord ValuesAreFixed   = "its own words"
  defaultLayout $ do
    setHtmlTitle "how to write a search"
    $(widgetFile "searchhelp")

