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

{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Utils.Parsing ( parseDecimal
                      , parseReal
                      , heldNumber
             ) where

import           Data.Char           (isDigit)
import qualified Data.Text           as Text
import qualified Data.Text.Read      as Text

import           Import.NoFoundation hiding (leftover)

-- | A whole number as a number of the type that is asked for, if
-- that type can hold it. The readers of whole numbers read an
-- 'Integer' and convert it with this: read as the type directly, a
-- number that is too large wraps around to another one.
heldNumber :: (Integral a) => Integer -> Either Text a
heldNumber number
  | toInteger held == number = Right held
  | otherwise =
      Left $ sformat ("The number " % int % " is out of range") number
  where held = fromInteger number

-- | Simpler Text to decimal parsing with error handling. A number
-- that its type can't hold is refused (see 'heldNumber').
parseDecimal :: (Integral a) => Text -> Either Text a
parseDecimal w =
  case Text.signed Text.decimal w :: Either String (Integer, Text) of
    Right (w', "") -> heldNumber w'
    Right (w', leftover) ->
      Left $ sformat ("Parsed " % int % " decimal but with leftover text '" %
                      stext % "'") w' leftover
    Left msg ->
      Left $ sformat ("Failed to parse integer from '" % stext % "': " %
                      string) w msg

-- | Simpler Text to real parsing with error handling. The number is
-- read exactly ('Text.rational', not 'Text.double', which can be off in
-- the last digits), so a number reads back as itself from how 'show'
-- writes it. A number that a 'Double' can't hold (read as an infinity,
-- or as no number at all) is refused, and so is one whose exponent
-- has more digits than an 'Int' is sure to hold: the library reads
-- the exponent as an 'Int', and one that is too large wraps around
-- (@1e18446744073709551617@ would be 10), or can't be computed at
-- all.
parseReal :: Text -> Either Text Double
parseReal w
  | Text.length exponentDigits > 18 = outOfRange
  | otherwise =
      case Text.signed Text.rational w of
        Right (w', "")
          | isInfinite w' || isNaN w' -> outOfRange
          | otherwise -> Right w'
        Right (w', leftover) ->
          Left $ sformat ("Parsed " % shortest %
                          " fractional but with leftover text '" %
                          stext % "'") w' leftover
        Left msg ->
          Left $ sformat ("Failed to parse fractional from '" % stext %
                          "': " % string) w msg
  where
    outOfRange =
      Left $ sformat ("The number '" % stext % "' is out of range") w
    -- The digits of the exponent that count, if the text has one:
    -- those that follow the first e, a sign and leading zeros.
    exponentDigits =
      Text.takeWhile isDigit . Text.dropWhile (== '0')
      . Text.dropWhile (`elem` ['+', '-']) . Text.drop 1
      . Text.dropWhile (`notElem` ['e', 'E']) $ w
