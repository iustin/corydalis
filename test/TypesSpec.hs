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
{-# LANGUAGE ViewPatterns      #-}

module TypesSpec (spec) where

import           TestImport

import           ClassyPrelude.Yesod
import qualified Control.Concurrent  as Conc
import           Data.Aeson
import           Data.Char           (isAsciiLower)
import           Data.Either         (isLeft)
import           Data.Maybe          (fromJust)
import qualified Data.Set
import           Data.Store
import qualified Data.YAML           as HSY
import qualified Data.Text           as Text
import           Data.Text.Arbitrary ()
import           Data.Time
import           Formatting
import           Test.QuickCheck
import           Text.Regex.TDFA     (matchTest)

alphaAndDigits :: Gen Char
alphaAndDigits = elements $ ['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9']

plainRegexInput :: Gen String
plainRegexInput = listOf1 alphaAndDigits

genRegex :: Gen Regex
genRegex = do
  str <- plainRegexInput
  case mkRegex (Text.pack str) of
    Nothing -> error $ "genRegex: mkRegex failed on input: " ++ str
    Just re -> return re

-- | Every keyword that a @corydalis.yaml@ may have for its kind: of
-- the kinds, now and before, and of a folder that is no event.
fileKeywords :: [Text]
fileKeywords =
  dayToDayKeyword
  : concatMap (\kind -> eventKindKeyword kind : kdOldKeywords (kindDef kind))
              [minBound .. maxBound]

-- | Reads a @corydalis.yaml@ as the scan does.
readDecl :: Text -> Either String EventDecl
readDecl = either (Left . show) Right . HSY.decode1Strict . encodeUtf8

spec :: Spec
spec = parallel $ do
  describe "checks view mode encoding/decoding" $ do
    forM_ [minBound .. maxBound :: ViewMode] $ \symbol ->
      it ("validates symbol " ++ show symbol) $ do
         let parsed = parseViewMode . decodeUtf8 . formatViewMode $ symbol
         parsed `shouldBe` Just symbol
    it "checks invalid value decoding" $ do
      parseViewMode "foobar" `shouldBe` Nothing
      parseViewMode "" `shouldBe` Nothing
    -- A value of older versions, which a browser may still hold.
    it "doesn't read the folders list as a view mode" $
      parseViewMode "folders-list" `shouldBe` Nothing
  describe "checks image sizes config parsing" $ withContext $ do
    it "checks duplicates between auto and on-demand" $ \ctx -> do
      let c = ctxConfig ctx
          common = cfgAutoImageSizes c  `intersect` cfgOnDemandSizes c
      common `shouldBe` Data.Set.empty
    it "builds the combined media extension set" $ \ctx -> do
      let c = ctxConfig ctx
          expected = Data.Set.unions
            [ cfgRawExtsSet c, cfgJpegExts c, cfgSidecarExts c, cfgMovieExts c ]
      cfgAllMediaExts c `shouldBe` expected
    it "uses the default image decoders if none are configured" $ \ctx ->
      cfgImageDecoders (ctxConfig ctx) `shouldBe` defaultImageDecoders
    it "uses the default movie demuxers if none are configured" $ \ctx ->
      cfgMovieDemuxers (ctxConfig ctx) `shouldBe` defaultMovieDemuxers
  describe "checks image decoders parsing" $ do
    let parse :: [(Text, Text)] -> Maybe (Map Text Text)
        parse = parseImageDecoders . mapFromList
    it "accepts the default decoders" $
      parseImageDecoders defaultImageDecoders `shouldBe` Just defaultImageDecoders
    it "lower-cases extensions and decoders" $
      parse [("JPG", "JPEG"), ("Heic", "heic")] `shouldBe`
        Just (mapFromList [("jpg", "jpeg"), ("heic", "heic")])
    it "accepts an empty map" $
      parse [] `shouldBe` Just mempty
    forM_ ["ps", "EPS", "pdf", "svg", "mvg", "msl", "text", "url"] $ \decoder ->
      it ("rejects the unsafe decoder " ++ show decoder) $
        parse [("jpg", decoder)] `shouldBe` Nothing
    forM_ ["", "jpeg:", "jpeg:/etc/passwd", "@x", "jp eg", "jpeg\n"] $ \decoder ->
      it ("rejects the invalid decoder " ++ show decoder) $
        parse [("jpg", decoder)] `shouldBe` Nothing
    forM_ ["", ".jpg", "a/b", "j:pg"] $ \ext ->
      it ("rejects the invalid extension " ++ show ext) $
        parse [(ext, "jpeg")] `shouldBe` Nothing
    it "rejects extensions duplicated when ignoring case" $
      parse [("jpg", "jpeg"), ("JPG", "png")] `shouldBe` Nothing
  describe "checks movie demuxers parsing" $ do
    let parse :: [(Text, Text)] -> Maybe (Map Text Text)
        parse = parseMovieDemuxers . mapFromList
    it "accepts the default demuxers" $
      parseMovieDemuxers defaultMovieDemuxers `shouldBe` Just defaultMovieDemuxers
    it "only uses safe demuxers by default" $
      all (`member` safeMovieDemuxers) (toList defaultMovieDemuxers) `shouldBe` True
    it "lower-cases extensions and demuxers" $
      parse [("MP4", "MOV"), ("Mkv", "matroska")] `shouldBe`
        Just (mapFromList [("mp4", "mov"), ("mkv", "matroska")])
    it "accepts an empty map" $
      parse [] `shouldBe` Just mempty
    forM_ ["hls", "concat", "lavfi", "image2", "tty", "sdp", "rtsp", "data"] $ \demuxer ->
      it ("rejects the demuxer " ++ show demuxer) $
        parse [("mp4", demuxer)] `shouldBe` Nothing
    forM_ ["", "mov:", "mov,mp4", "m ov", "mov\n"] $ \demuxer ->
      it ("rejects the invalid demuxer " ++ show demuxer) $
        parse [("mp4", demuxer)] `shouldBe` Nothing
    forM_ ["", ".mp4", "a/b", "m:p4"] $ \ext ->
      it ("rejects the invalid extension " ++ show ext) $
        parse [(ext, "mov")] `shouldBe` Nothing
    it "rejects extensions duplicated when ignoring case" $
      parse [("mp4", "mov"), ("MP4", "avi")] `shouldBe` Nothing
  describe "tests Regex data type" $ do
    prop "rejects invalid regexes" $ forAll (elements ['?', '+', '*']) $
      isNothing . mkRegex . Text.pack . (: [])
    prop "can build regexes from simple strings" $ forAll plainRegexInput $ \ str ->
      let txt = Text.pack str
          re = mkRegex txt
      in isJust re .&&. reString (fromJust re) === txt
    prop "regex show is the input string" $ forAll genRegex $ \re ->
      show re === show (reString re)
    prop "regex equality on the input string" $ forAll genRegex $ \re ->
      Just re === mkRegex (reString re)
    prop "store instance is correct" $ forAll genRegex $ \re ->
      Data.Store.decode (Data.Store.encode re) === Right re
    it "correctly builds a basic string" $ do
      let re = mkRegex "a.c"
      case re of
        Nothing -> expectationFailure "Can't build basic regex"
        Just (reRegex -> r) -> do
          matchTest r ("abc"::String) `shouldBe` True
          matchTest r ("bcd"::String) `shouldBe` False
  describe "tests JSDiffTime properties" $ do
    prop "JSON basic decoding" $ \n ->
      decodeStrictText (sformat int n) ===
        Just (JSDiffTime (secondsToNominalDiffTime . fromIntegral $ (n::Int)))
  describe "tests ImageStatus properties" $ do
    prop "PathPiece instance tests" $
      forAll (chooseEnum (minBound, maxBound)::Gen ImageStatus) $ \istatus ->
        fromPathPiece (toPathPiece istatus) === Just istatus
    prop "Storable instance tests" $
      forAll (chooseEnum (minBound, maxBound)::Gen ImageStatus) $ \istatus ->
        Data.Store.decode (Data.Store.encode istatus) === Right istatus
  describe "tests FolderClass properties" $ do
    prop "PathPiece instance tests" $
      forAll (chooseEnum (minBound, maxBound)::Gen FolderClass) $ \fclass ->
        fromPathPiece (toPathPiece fclass) === Just fclass
  describe "tests Progress properties" $ do
    it "check basic operation" $ do
      let pgzero = def::Progress
          pgone = pgzero { pgGoal = 1}
          pgdone = incDone pgone
      pgProgress pgzero `shouldBe` Nothing
      pgProgress pgone `shouldBe` Just 0
      pgProgress pgdone `shouldBe` Just 1
      pgTotal (incDone pgzero) `shouldBe` 1
      pgTotal (incErrors "a" "b" pgzero) `shouldBe` 1
      pgTotal (incNoop pgzero) `shouldBe` 1
      pgWork (incDone pgone) `shouldBe` 1
      pgWork (incNoop pgone) `shouldBe` 0
      pgWorkRemaining (incDone pgone) `shouldBe` 0
      pgWorkRemaining pgone `shouldBe` 1
      pgWorkProgress pgzero `shouldBe` Nothing
      pgWorkProgress pgone `shouldBe` Just 0
      pgWorkProgress pgdone `shouldBe` Just 1
      pgWorkProgress (incNoop pgzero) `shouldBe` Just 1
    it "caps the progress at the whole when the goal is exceeded" $ do
      -- Goals counted in advance can be exceeded.
      let over = (def::Progress) { pgGoal = 1, pgDone = 2, pgNoop = 1 }
      pgProgress over `shouldBe` Just 1
      pgWorkProgress over `shouldBe` Just 1
    prop "incError construction" $ \item err ->
      let pg = incErrors item err def
      in case pgErrors pg of
        [p] -> peItem p === item .&&. peError p === err
        _   -> counterexample "Unexpected error count" False
    it "evaluates the errors it is given" $ do
      evaluate (incErrors (error "item") "b" def) `shouldThrow` anyErrorCall
      evaluate (incErrors "a" (error "error") def) `shouldThrow` anyErrorCall
      evaluate (incProgress [ProgressError "a" "b", error "second"] 0 0 def)
        `shouldThrow` anyErrorCall
    it "adds the errors it is given to the previous ones" $ do
      -- In no particular order: none is defined for the errors.
      let pg = incErrors "c" "old" def
          items = sort . map peItem . pgErrors
      items (incProgress [ProgressError "a" "new", ProgressError "b" "new"] 0 0 pg)
        `shouldBe` ["a", "b", "c"]
    prop "arbitrary increases" $ \errs noop dones ->
      pgTotal (incProgress (map (uncurry ProgressError) errs) noop dones def)
        === (length errs + noop + dones)
  describe "tests ViewMode properties" $ do
    prop "parse/format equivalence" $
      forAll (chooseEnum (minBound, maxBound)::Gen ViewMode) $ \vm ->
        parseViewMode (decodeUtf8 $ formatViewMode vm) === Just vm
  describe "tests FolderView properties" $ do
    prop "parse/format equivalence" $
      forAll (chooseEnum (minBound, maxBound)::Gen FolderView) $ \view ->
        parseFolderView (decodeUtf8 $ formatFolderView view) === Just view
    prop "parses nothing else" $ \txt ->
      let known = map (decodeUtf8 . formatFolderView) [minBound .. maxBound]
      in txt `notElem` known ==> parseFolderView txt === Nothing
  describe "tests SymbolizedItem properties" $ do
    prop "to/from Text equivalence" $ \txt ->
      deSymbolizeItem (mkSymbolizedItem txt) === txt
    prop "to/from Text equivalence with Maybe" $ \mtxt ->
      maybeDesymbolizeItem (fmap mkSymbolizedItem mtxt) === mtxt
    it "checks symbolized equivalence" $ do
      let t1 = "abc"::Text
          t2 = "abc"::Text
          s1 = mkSymbolizedItem t1
          s2 = mkSymbolizedItem t2
      s1 `shouldBe` s2
    it "keeps names equal when threads interning names are killed" $ do
      -- Interning updates a global table; a thread killed half way
      -- through an update (as a cancelled scan is) must not leave it
      -- broken. With symbolize updating it unmasked, this crashed the
      -- test program, and could also leave names already interned no
      -- longer interning to themselves. The names stay alive, so that
      -- the table grows and resizes while the interning threads are
      -- killed. The delays only vary the moment of each kill: the
      -- result doesn't depend on them.
      let named prefix n = prefix <> Text.pack (show n)
          anchorNames = map (named "killed-anchor-") [1 .. 100 :: Int]
      anchors <- mapM (evaluate . mkSymbolizedItem) anchorNames
      kept <- newIORef []
      -- Each worker says when it has interned its first names, so that
      -- every kill lands while it still interns, and the test can't
      -- pass without having done the work. The workers are started from
      -- bracket's masked acquire, so they unmask themselves: masked,
      -- they couldn't be killed while interning.
      forM_ [1 .. 150 :: Int] $ \r -> do
        started <- newEmptyMVar
        bracket
          (Conc.forkIOWithUnmask $ \unmask ->
             unmask . forM_ [1 .. 3000 :: Int] $ \i -> do
               let name = named ("killed-" <> Text.pack (show r) <> "-") i
               sym <- evaluate (mkSymbolizedItem name)
               atomicModifyIORef' kept (\l -> ((name, sym):l, ()))
               when (i == 50) $ putMVar started ())
          Conc.killThread
          (const $ takeMVar started >> Conc.threadDelay (r * 37 `mod` 2000))
      keptSyms <- readIORef kept
      length keptSyms `shouldSatisfy` (>= 150 * 50)
      [ name | (name, sym) <- zip anchorNames anchors ++ keptSyms
             , mkSymbolizedItem name /= sym ] `shouldBe` []
  describe "tests Event NFData" $ do
    it "forces event fields" $ do
      let ev = Event GenericEvent "trip" []
      evaluate (rnf ev) `shouldReturn` ()
      evaluate (Event GenericEvent (error "name") [])
        `shouldThrow` anyErrorCall
      evaluate (rnf (ev { eventPeople = [error "person"] }))
        `shouldThrow` anyErrorCall
    it "forces what a folder's file says" $ do
      let ev = Event GenericEvent "trip" []
      evaluate (rnf Unreviewed) `shouldReturn` ()
      evaluate (rnf (DayToDay "c.yaml")) `shouldReturn` ()
      evaluate (rnf (DayToDay (error "path")))
        `shouldThrow` anyErrorCall
      evaluate (rnf (Tagged "c.yaml" ev)) `shouldReturn` ()
      evaluate (Tagged (error "path") ev)
        `shouldThrow` anyErrorCall
      evaluate (rnf (Tagged "c.yaml" ev { eventPeople = [error "person"] }))
        `shouldThrow` anyErrorCall
  describe "taggedEvent" $
    it "returns the declared event only" $ do
      let ev = Event BirthdayEvent "party" ["Ann"]
      taggedEvent (Tagged "c.yaml" ev) `shouldBe` Just ev
      taggedEvent Unreviewed `shouldBe` Nothing
      taggedEvent (DayToDay "c.yaml") `shouldBe` Nothing
  describe "curationFile" $
    it "gives the file a folder's curation comes from" $ do
      curationFile (Tagged "/p/c.yaml" (Event BirthdayEvent "party" [])) `shouldBe` Just "/p/c.yaml"
      curationFile (DayToDay "/q/c.yaml") `shouldBe` Just "/q/c.yaml"
      curationFile Unreviewed `shouldBe` Nothing
  describe "curationFromDecl" $ do
    it "keeps the file's path for a day-to-day folder" $
      curationFromDecl "folder" "/p/c.yaml" DeclDayToDay `shouldBe` DayToDay "/p/c.yaml"
    it "builds the declared event, named after the folder if unnamed" $ do
      curationFromDecl "folder" "/p/c.yaml" (DeclEvent BirthdayEvent (Just "Party") ["Ann"])
        `shouldBe` Tagged "/p/c.yaml" (Event BirthdayEvent "Party" ["Ann"])
      curationFromDecl "folder" "/p/c.yaml" (DeclEvent GetawayEvent Nothing [])
        `shouldBe` Tagged "/p/c.yaml" (Event GetawayEvent "folder" [])
  describe "kindPhrase" $
    it "names one event of each kind, with its article" $
      map kindPhrase [minBound .. maxBound]
        `shouldBe` [ "an occasion", "an anniversary", "a birthday", "a work trip"
                   , "a getaway", "a vacation" ]
  describe "the keywords of the kinds" $ do
    it "are spelled as the manual spells them" $
      map eventKindKeyword [minBound .. maxBound]
        `shouldBe` ["occasion", "anniversary", "birthday", "work-trip", "getaway", "vacation"]
    it "are lower-case words joined by single dashes" $
      forM_ (dayToDayKeyword : map eventKindKeyword [minBound .. maxBound]) $ \keyword ->
        (keyword, Text.splitOn "-" keyword) `shouldSatisfy`
          (all (\w -> not (Text.null w) && Text.all isAsciiLower w) . snd)
    it "are read the same whatever white space, dashes and underscores a text has" $
      forAll (genKeywordOrText fileKeywords) $ \spelled -> do
        let sameAs reader = (map reader (respelledKeyword spelled), reader spelled)
        sameAs readKindKeyword `shouldSatisfy` \(others, one) -> all (== one) others
        sameAs readFileKind `shouldSatisfy` \(others, one) -> all (== one) others
    it "name in a file the kind that they name in a search" $
      forAll (genKeywordOrText fileKeywords) $ \spelled ->
        forM_ (readKindKeyword spelled) $ \kind ->
          readFileKind spelled `shouldBe` Just kind
    it "each name their own kind, however they are spelled" $
      forAll (elements [minBound .. maxBound]) $ \kind ->
        forAll (genKeywordSpelling (eventKindKeyword kind)) $ \spelling ->
          readKindKeyword spelling `shouldBe` Just kind
    it "name a kind that kept its name as files and searches spelled it before" $ do
      readKindKeyword "work trip" `shouldBe` Just WorkTripEvent
      readKindKeyword "worktrip" `shouldBe` Just WorkTripEvent
    it "name no kind with a letter missing or added" $
      forAll (elements [minBound .. maxBound]) $ \kind ->
        forAll (genNearMiss (eventKindKeyword kind)) $ \spelling -> do
          readKindKeyword spelling `shouldBe` Nothing
          readFileKind spelling `shouldBe` Nothing
    it "are not the keyword of a folder that is no event" $
      forAll (genKeywordSpelling dayToDayKeyword) $ \spelling ->
        readKindKeyword spelling `shouldBe` Nothing
    it "are the only words that name a kind" $
      -- The folders without an event had a kind of their own in
      -- searches once, @noevent@.
      forM_ ["", "birthdays", "work", "trip", "event", "kind", "noevent"] $ \word ->
        (word, readKindKeyword word) `shouldBe` (word, Nothing)
  describe "the keywords that a kind had before" $ do
    let oldKeywords = [ (kind, old) | kind <- [minBound .. maxBound]
                                    , old <- kdOldKeywords (kindDef kind) ]
    it "are those of the kinds that got another name" $
      oldKeywords `shouldBe` [(GenericEvent, "generic"), (VacationEvent, "grand-vacation")]
    it "name their kind in a file as the file spelled them" $ do
      readFileKind "generic" `shouldBe` Just GenericEvent
      readFileKind "grand vacation" `shouldBe` Just VacationEvent
    it "name their kind in a file, however they are spelled" $
      forAll (elements oldKeywords) $ \(kind, old) ->
        forAll (genKeywordSpelling old) $ \spelling -> do
          readFileKind spelling `shouldBe` Just kind
          readDecl ("kind: \"" <> spelling <> "\"\n")
            `shouldBe` Right (DeclEvent kind Nothing [])
    it "name no kind in a file with a letter missing or added" $
      forAll (elements oldKeywords) $ \(_, old) ->
        forAll (genNearMiss old) $ \spelling ->
          readFileKind spelling `shouldBe` Nothing
    it "name no kind in a search" $
      forM_ oldKeywords $ \(_, old) ->
        (old, readKindKeyword old) `shouldBe` (old, Nothing)
  describe "the categories of the kinds" $ do
    let categories = [minBound .. maxBound] :: [EventCategory]
        allKinds = [minBound .. maxBound] :: [EventKind]
    it "are spelled as the manual spells them" $
      map categoryKeyword categories `shouldBe` ["yearly", "trip"]
    it "name one event of the category, with its article" $
      map categoryPhrase categories `shouldBe` ["a yearly event", "a trip"]
    it "hold the kinds that the manual lists for them" $ do
      categoryKinds YearlyCategory `shouldBe` [AnniversaryEvent, BirthdayEvent]
      categoryKinds TripCategory `shouldBe` [WorkTripEvent, GetawayEvent, VacationEvent]
    it "hold every kind but the occasion" $
      [ kind | kind <- allKinds, not (any ((kind `elem`) . categoryKinds) categories) ]
        `shouldBe` [GenericEvent]
    it "are no kind of a folder in a file, however they are spelled" $
      -- A folder is of one kind; a category is only searched by.
      forAll (elements categories) $ \category ->
        forAll (genKeywordSpelling (categoryKeyword category)) $ \spelling -> do
          readFileKind spelling `shouldBe` Nothing
          readDecl ("kind: \"" <> spelling <> "\"\n") `shouldSatisfy` isLeft
  describe "all the keywords of kinds and categories" $ do
    let keywords = map categoryKeyword [minBound .. maxBound] ++ fileKeywords
    it "are the keywords of the kinds, now and before, of the categories and of a folder that is no event" $
      sort keywords `shouldBe`
        [ "anniversary", "birthday", "day-to-day", "generic", "getaway"
        , "grand-vacation", "occasion", "trip", "vacation", "work-trip", "yearly" ]
    it "each name one thing only, as leniently as they are read" $
      forM_ keywords $ \keyword ->
        filter (`isKeyword` keyword) keywords `shouldBe` [keyword]
    it "are told apart whatever white space, dashes, underscores and case a text has" $
      forAll (elements keywords) $ \keyword ->
        forAll (genKeywordSpelling keyword) $ \spelling ->
          filter (`isKeyword` spelling) keywords `shouldBe` [keyword]
  describe "a corydalis.yaml" $ do
    it "names an occasion when it names no kind" $
      readDecl "name: Dinner\n" `shouldBe` Right (DeclEvent GenericEvent (Just "Dinner") [])
    it "names a kind however its keyword is spelled" $
      forAll (elements [minBound .. maxBound]) $ \kind ->
        forAll (genKeywordSpelling (eventKindKeyword kind)) $ \spelling ->
          readDecl ("kind: \"" <> spelling <> "\"\n")
            `shouldBe` Right (DeclEvent kind Nothing [])
    it "names a folder that is no event however that keyword is spelled" $
      forAll (genKeywordSpelling dayToDayKeyword) $ \spelling ->
        readDecl ("kind: \"" <> spelling <> "\"\n") `shouldBe` Right DeclDayToDay
  describe "hintKind" $
    it "suggests a kind for each hint" $ do
      hintKind SeveralDays `shouldBe` GetawayEvent
      hintKind AWeekOrMore `shouldBe` VacationEvent
      hintKind ManyPictures `shouldBe` GenericEvent
