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

{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE NumericUnderscores         #-}

-- | A compact file system timestamp.
--
-- 'POSIXTime' counts picoseconds in an 'Integer', so any time after
-- April 1970 is a bignum on the heap (48 bytes behind each field).
-- File system times come from @stat@ with nanosecond precision, which
-- fits a machine word: 'Timestamp' stores them as an 'Int64', which a
-- record holds with no extra heap object when its field is strict and
-- has an @UNPACK@ pragma.
--
-- Times are read from a file's status with 'statusMTime', 'statusCTime'
-- and 'statusLastTouch', compared as 'Timestamp's, and converted to
-- 'POSIXTime' (or, with 'zonedTimestamp', to a 'ZonedTime') only for
-- display.
module Utils.Timestamp
  ( Timestamp(..)
  , timestampFromPOSIX
  , timestampToPOSIX
  , zonedTimestamp
  , statusMTime
  , statusCTime
  , statusLastTouch
  ) where

import           Control.DeepSeq       (NFData)
import           Data.Data             (Data)
import           Data.Fixed            (Fixed (..))
import           Data.Int              (Int64)
import           Data.Store            (Store)
import           Data.Time.Clock       (nominalDiffTimeToSeconds,
                                        secondsToNominalDiffTime)
import           Data.Time.Clock.POSIX (POSIXTime, posixSecondsToUTCTime)
import           Data.Time.LocalTime   (ZonedTime, getTimeZone, utcToZonedTime)
import           GHC.Generics          (Generic)
import           System.Posix.Files    (FileStatus, modificationTimeHiRes,
                                        statusChangeTimeHiRes)

-- | Nanoseconds since the epoch (1970-01-01 00:00 UTC). This covers the
-- years 1677 to 2262; see 'timestampFromPOSIX' for times outside them.
newtype Timestamp = Timestamp Int64
  deriving (Eq, Ord, Show, Generic, Data, NFData, Store)

-- | Converts a 'POSIXTime', exactly for any time inside the range with
-- nanosecond precision, such as those from @stat@. Finer digits are
-- dropped (rounding towards the past). Times outside the range saturate
-- at its ends, so a time after it still compares as no earlier than
-- every time inside it, and a time before it as no later. A file's
-- times are only compared with those of the cache files made from it,
-- which are written now and so are inside the range; for them, the
-- answer is the same as with the exact times.
timestampFromPOSIX :: POSIXTime -> Timestamp
timestampFromPOSIX t =
  Timestamp . fromInteger $ max (toInteger (minBound :: Int64))
                                (min (toInteger (maxBound :: Int64)) ns)
  where MkFixed ps = nominalDiffTimeToSeconds t
        ns = ps `div` 1_000

-- | Converts back to a 'POSIXTime', exactly.
timestampToPOSIX :: Timestamp -> POSIXTime
timestampToPOSIX (Timestamp ns) =
  secondsToNominalDiffTime . MkFixed $ toInteger ns * 1_000

-- | A time in the system's time zone (the one the @TZ@ variable names,
-- else the local one), with the zone's offset at that time: summer
-- time for a time in summer, whatever the current date. The C library
-- reads the zone once; without @TZ@, it checks the local zone's file
-- for a change at each call.
zonedTimestamp :: Timestamp -> IO ZonedTime
zonedTimestamp ts = do
  let time = posixSecondsToUTCTime (timestampToPOSIX ts)
  zone <- getTimeZone time
  return (utcToZonedTime zone time)

-- | A file's modification time, from its status.
statusMTime :: FileStatus -> Timestamp
statusMTime = timestampFromPOSIX . modificationTimeHiRes

-- | A file's status change time, from its status.
statusCTime :: FileStatus -> Timestamp
statusCTime = timestampFromPOSIX . statusChangeTimeHiRes

-- | The last time a file was touched, the later of its modification and
-- status change times, from its status.
statusLastTouch :: FileStatus -> Timestamp
statusLastTouch st = statusMTime st `max` statusCTime st
