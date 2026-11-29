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
{-# LANGUAGE TypeFamilies          #-}

module Handler.Reload
  ( postReloadR
  ) where

import           Handler.Utils
import           Import

-- | Starts a rescan.
--
-- The page's script (see @js/rescan.ts@) asks for JSON: the reply holds
-- the notice to show, and the navigation bar's rescan button and status
-- link, to update them in place right away (see
-- 'liveRescanStatus'). Otherwise, as for a plain form without scripts,
-- the reply redirects back to the referring page, where the rescan
-- button shows the rescan.
postReloadR :: Handler TypedContent
postReloadR = do
  reloadPics
  selectRep $ do
    provideRep $ do
      setSameOriginUltDestReferer
      redirectUltDest HomeR :: Handler Html
    provideRep $ do
      status <- liveRescanStatus >>= liveUpdate
      return $ object [ "notice" .= Notice NoticeSuccess "Rescan triggered"
                      , "rescan-status" .= status
                      ]
