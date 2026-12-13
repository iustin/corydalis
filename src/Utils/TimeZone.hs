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

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}

-- | A check of the time zone the pages show times in.
--
-- The C library gives the zone: the one the @TZ@ variable names, else
-- the local one (@\/etc\/localtime@). It reads a name it doesn't find
-- among the system's time zone files as a POSIX rule (such as
-- @CET-1CEST,M3.5.0,M10.5.0\/3@), and one that isn't a rule either
-- (a misspelled name, or a name without the files) silently as UTC,
-- labelled with the start of the name (@Europe@ for a missing
-- @Europe\/Zurich@). 'zoneWarning' says so instead.
module Utils.TimeZone
  ( ZoneSources(..)
  , systemZoneSources
  , zoneWarning
  , isZoneRule
  ) where

import           Control.Monad      (mfilter)
import           Data.Char          (isAlpha, isDigit)
import           Data.List          (stripPrefix)
import           Data.Maybe         (fromMaybe)
import           Data.Text          (Text)
import qualified Data.Text          as Text
import           System.Directory   (doesFileExist)
import           System.Environment (lookupEnv)
import           System.FilePath    ((</>))

-- | Where the C library takes the time zone from.
data ZoneSources = ZoneSources
  { zsTZ      :: !(Maybe String)
    -- ^ The @TZ@ variable, if set.
  , zsZoneDir :: !FilePath
    -- ^ The system's time zone files (@TZDIR@ if set and not empty,
    -- else @\/usr\/share\/zoneinfo@).
  }

-- | This process's time zone sources.
systemZoneSources :: IO ZoneSources
systemZoneSources = do
  tz <- lookupEnv "TZ"
  dir <- fromMaybe "/usr/share/zoneinfo" . mfilter (not . null) <$> lookupEnv "TZDIR"
  return ZoneSources { zsTZ = tz, zsZoneDir = dir }

-- | Why the time zone that @TZ@ names can't be the one meant, if so: a
-- file's path (after a @:@) that isn't there, or a name that is neither
-- a file of the system's time zone files nor a rule (see
-- 'isZoneRule'). @TZ@ not set (the local zone), empty or only @:@
-- (UTC) is fine.
zoneWarning :: ZoneSources -> IO (Maybe Text)
zoneWarning ZoneSources{..} =
  case zsTZ of
    Nothing -> return Nothing
    Just tz ->
      case fromMaybe tz (stripPrefix ":" tz) of
        "" -> return Nothing
        name@('/':_) -> do
          present <- doesFileExist name
          return $ if present then Nothing else Just (missingFile name)
        name -> do
          present <- doesFileExist (zsZoneDir </> name)
          return $ if present || isZoneRule name then Nothing else Just (unknown name)
  where
    missingFile name =
      "The time zone file " <> Text.pack name <> " (the TZ variable) is \
      \missing, so the times are shown in UTC."
    unknown name =
      "The time zone " <> Text.pack name <> " (the TZ variable) is unknown: \
      \it is not in the system's time zone files (" <> Text.pack zsZoneDir <>
      "), nor a time zone rule, so the times are shown in UTC, labelled \
      \with the start of its name. Check the name (such as Europe/Zurich), \
      \and that the system's time zone data (e.g. the tzdata package) is \
      \installed."

-- | Whether a @TZ@ value is a POSIX rule, which the C library reads
-- without the system's time zone files: a zone's abbreviation (three
-- letters or more, or anything between @<@ and @>@), then its offset
-- from UTC (e.g. @UTC0@, @<+03>-3@, @CET-1CEST,M3.5.0,M10.5.0\/3@).
-- @UTC@ and @GMT@ alone count too: without an offset, the C library
-- reads them as UTC, as meant.
isZoneRule :: String -> Bool
isZoneRule rule
  | rule `elem` ["UTC", "GMT"] = True
  | otherwise = maybe False startsWithOffset (afterAbbreviation rule)
  where
    afterAbbreviation ('<':rest) =
      case break (== '>') rest of
        (_, '>':offset) -> Just offset
        _               -> Nothing
    afterAbbreviation text =
      case span isAlpha text of
        (abbreviation, offset) | length abbreviation >= 3 -> Just offset
        _                                                 -> Nothing
    startsWithOffset (sign:digit:_) | sign `elem` ("+-" :: String) = isDigit digit
    startsWithOffset (digit:_) = isDigit digit
    startsWithOffset [] = False
