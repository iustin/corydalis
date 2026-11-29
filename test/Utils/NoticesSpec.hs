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

module Utils.NoticesSpec (spec) where

import           TestImport
import           Utils.Notices

spec :: Spec
spec = describe "noticesJson" $ do
  it "encodes no notices as an empty list" $
    noticesJson [] `shouldBe` "[]"
  it "encodes the notices in order, with their kinds" $
    noticesJson [ Notice NoticeWarning "first"
                , Notice NoticeSuccess "second"
                ] `shouldBe`
      "[{\"kind\":\"warning\",\"text\":\"first\"},\
      \{\"kind\":\"success\",\"text\":\"second\"}]"
  it "names the kinds as the page's scripts do" $
    map (\k -> noticesJson [Notice k ""]) [minBound..maxBound] `shouldBe`
      [ "[{\"kind\":\"" <> k <> "\",\"text\":\"\"}]"
      | k <- ["success", "info", "warning", "danger"] ]
  it "keeps the text as it is, for the scripts to show as text" $
    noticesJson [Notice NoticeInfo "<b>&</b>"] `shouldBe`
      "[{\"kind\":\"info\",\"text\":\"<b>&</b>\"}]"
