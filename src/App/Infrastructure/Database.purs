-- | The SQLite database the repositories keep users and posts in, opened at startup with its
-- | tables created if they aren't there yet, and closed when the service stops.
module App.Infrastructure.Database
  ( Database
  , databaseLayer
  , migrate
  ) where

import Prelude

import App.Config (Config)
import Data.Either (Either, either)
import Data.Traversable (for_)
import Effect.Exception (error)
import Effect.Ref (Ref)
import Go.Database.SQL (Connection, SQL(..), SQLError)
import Go.Database.SQL as SQL
import Go.Database.SQL.SQLite as SQLite
import Go.FilePath (FilePath(..))
import Go.IO (IO, throwIO)
import Go.IO.Context (Context)
import Go.Log.Slog (Logger)
import Mog (ask, liftEffect, liftIO)
import Mog.Layer (MogLayer, scopedLayer)
import Mog.Slog (logInfo)

type Database = Connection

databaseLayer :: MogLayer (config :: Config, logger :: Logger, goContext :: Ref Context) () (database :: Database)
databaseLayer = scopedLayer openDatabase closeDatabase
  where
  openDatabase = do
    { config } <- ask
    opened <- SQLite.open (FilePath config.database.path) # liftEffect
    database <- orThrow opened # liftIO
    migrate database # liftIO
    logInfo "database ready" { path: config.database.path }
    pure { database }

  closeDatabase { database } = do
    SQL.close database >>= orThrow # liftIO
    logInfo "database closed" {}

-- | Creates the tables the repositories read and write.
migrate :: Database -> IO Unit
migrate database = for_ tables \statement -> SQL.execute statement [] database >>= orThrow
  where
  tables =
    [ SQL
        """
        CREATE TABLE IF NOT EXISTS users (
          id INTEGER PRIMARY KEY AUTOINCREMENT,
          email TEXT NOT NULL UNIQUE,
          display_name TEXT NOT NULL,
          password_hash TEXT NOT NULL
        )
        """
    , SQL
        """
        CREATE TABLE IF NOT EXISTS posts (
          id INTEGER PRIMARY KEY AUTOINCREMENT,
          author INTEGER NOT NULL REFERENCES users (id),
          title TEXT NOT NULL,
          body TEXT NOT NULL,
          published_at REAL NOT NULL
        )
        """
    ]

orThrow :: forall a. Either SQLError a -> IO a
orThrow = either (throwIO <<< error <<< show) pure
