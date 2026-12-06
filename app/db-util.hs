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

{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies        #-}

import           Cache                   (lockCache, releaseCache)
import           Cache.Rename            (RenameCounts (..), RenameEvent (..),
                                          renameCacheFiles)
import           Control.Monad.Logger
import           Data.Text.IO
import           Database.Persist
import           Database.Persist.Sqlite
import           Import                  hiding (getLine, hFlush, hGetEcho,
                                          hSetEcho, putStr, putStrLn)
import           Options.Applicative
import           System.Directory        (doesDirectoryExist)
import           System.Exit             (exitFailure)
import           System.IO               (hFlush, hGetEcho, hSetEcho)
import           Users                   (addOrUpdateUser, deleteUser,
                                          logoutUser)
import           Utils.Permissions       (databaseDirectory, privateDirMessage,
                                          protectPrivateDir)
import           Yesod.Auth.HashDB

data Options = Options
  { optSettingsFile :: FilePath
  , optCommand      :: Command
  }

data Command = CmdUser UserCommand
             | CmdRenameCache Bool

-- | The user commands, which use the database.
data UserCommand = UserAdd Text
                 | UserDel Text
                 | UserLogout Text
                 | UserList

parseAdd :: Parser Command
parseAdd = CmdUser . UserAdd <$> argument str (metavar "USERNAME")

parseDel :: Parser Command
parseDel = CmdUser . UserDel <$> argument str (metavar "USERNAME")

parseLogout :: Parser Command
parseLogout = CmdUser . UserLogout <$> argument str (metavar "USERNAME")

parseList :: Parser Command
parseList = pure $ CmdUser UserList

parseRenameCache :: Parser Command
parseRenameCache = CmdRenameCache <$>
  switch (long "dry-run" <>
          help "Only list the files to rename, changing nothing")

parseCommand :: Parser Command
parseCommand = subparser $
  command "add" (info (helper <*> parseAdd) (progDesc "Add/update a user")) <>
  command "del" (info (helper <*> parseDel) (progDesc "Remove a user")) <>
  command "logout" (info (helper <*> parseLogout)
                    (progDesc "End all the sessions of a user")) <>
  command "list" (info (helper <*> parseList) (progDesc "List the users")) <>
  command "rename-cache" (info (helper <*> parseRenameCache)
                          (progDesc "Rename the cache files from the names of \
                                    \older versions, with the server stopped"))

parseOptions :: Parser Options
parseOptions = Options
  <$> strOption (long "config" <>
                 short 'c' <>
                 metavar "FILE" <>
                 value "config/settings.yml" <>
                 help "Load configuration settings from FILE"
                )
  <*> parseCommand

upsertUser :: MonadIO m
           => Text -> ReaderT SqlBackend (NoLoggingT (ResourceT m)) ()
upsertUser username = do
  password <- liftIO $ do
    putStr "Enter password: "
    hFlush stdout
    bracket (hGetEcho stdin) (hSetEcho stdin) $ \_ -> do
      hSetEcho stdin False
      l <- getLine
      putChar '\n'
      return l
  let u = User { userName = username, userPassword = Nothing
               , userDeleted = False, userGeneration = 0 }
  withpw <- liftIO $ setPassword password u
  -- Adding a deleted user restores it, with the same id; both this and a
  -- password change end the existing sessions of the user.
  addOrUpdateUser withpw

-- | Applies a change to an existing user, warning if it doesn't exist.
changeUser :: MonadIO m
           => (Text -> ReaderT SqlBackend (NoLoggingT (ResourceT m)) Bool)
           -> Text -> ReaderT SqlBackend (NoLoggingT (ResourceT m)) ()
changeUser change user = do
  found <- change user
  unless found . liftIO . hPutStrLn stderr $
    concat ["User ", user, " not found. Ignoring."]

listUsers :: MonadIO m
          => ReaderT SqlBackend (NoLoggingT (ResourceT m)) ()
listUsers = do
  users <- selectList [] [Asc UserName]
  liftIO $ mapM_ (\(Entity _ user) ->
                    putStrLn $ if userDeleted user
                                 then userName user <> " (deleted)"
                                 else userName user
                 ) users

app :: MonadIO m
    => UserCommand -> ReaderT SqlBackend (NoLoggingT (ResourceT m)) ()
app cmd = do
  runMigration migrateAll
  case cmd of
    UserAdd u -> upsertUser u
    UserDel u -> changeUser deleteUser u
    UserLogout u -> changeUser logoutUser u
    UserList  -> listUsers

-- | Renames the cache files from the names of older versions (see
-- "Cache.Rename"), taking the cache's lock (as the server does, so it
-- must be stopped); a dry run only lists what it would rename, and
-- doesn't take the lock, as it changes nothing. A cache directory that
-- doesn't exist is an error (e.g. a mistyped setting, or a missing
-- volume), rather than an empty cache.
renameCache :: AppSettings -> Bool -> IO ()
renameCache settings dryRun = do
  let config = appConfig settings
      dir = cfgCacheDir config
      report (Renamed old new) =
        when dryRun . putStrLn . pack $ old ++ " -> " ++ new
      report (TargetExists old new) =
        hPutStrLn stderr . pack $ "Not renaming " ++ old ++ ": " ++ new ++
          " exists (the cache cleanup will delete the old file)"
      report (NameTooLong old _) =
        hPutStrLn stderr . pack $ "Not renaming " ++ old ++ ": its new name " ++
          "is too long (see Known limitations in the manual)"
      report (RenameFailed old err) =
        hPutStrLn stderr $ "Can't rename " <> pack old <> ": " <> err
      report (ReadFailed file err) =
        hPutStrLn stderr $ "Can't read " <> pack file <>
          " (its cache files weren't renamed): " <> err
      run = renameCacheFiles dryRun config report
      locked = bracket (lockCache config >>= either failWith return) releaseCache
                       (const run)
      failWith msg = hPutStrLn stderr msg >> exitFailure
  present <- doesDirectoryExist dir
  unless present . failWith $ "The cache directory " <> pack dir <> " doesn't exist"
  counts <- if dryRun then run else locked
  let note n what = if n > 0 then ", " <> tshow n <> what else ""
  putStrLn $ concat
    [ if dryRun then "Would rename " else "Renamed "
    , tshow (rcRenamed counts), " cache files"
    , note (rcExisting counts) " left alone as their new names exist"
    , note (rcTooLong counts) " left alone as their new names are too long"
    , note (rcFailed counts) " failed"
    ]
  when (rcFailed counts > 0) exitFailure

main :: IO ()
main = do
    let versionOption = infoOption corydalisVersionInfo
                          (long "version" <> help "Show the version and exit")
    opts <- execParser (info (helper <*> versionOption <*> parseOptions) $ progDesc "Corydalis maintenance: users and cache")

    -- Get the settings from all relevant sources
    settings <- loadYamlSettings [optSettingsFile opts] [] useEnv
    let conn = sqlDatabase $ appDatabaseConf settings
        withDatabase cmd = do
          -- Restrict the database directory, as the main application
          -- does, since this might create the database.
          forM_ (databaseDirectory conn) $ \dir ->
            protectPrivateDir dir >>= mapM_ (hPutStrLn stderr) . privateDirMessage dir
          runStderrLoggingT . runSqlite conn $ app cmd

    case optCommand opts of
      CmdUser cmd           -> withDatabase cmd
      CmdRenameCache dryRun -> renameCache settings dryRun
