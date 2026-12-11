-- | The SQLite database the repositories keep users and posts in, opened at startup with its
-- | tables created if they aren't there yet, and closed when the service stops.
module App.Infrastructure.Database
  ( Database
  , DATABASE
  , databaseLayer
  , migrate
  ) where

import Mog.Prelude

import App.Config (CONFIG)
import Effect.Exception (error)
import Go.Database.SQL (Connection, SQL(..), SQLError)
import Go.Database.SQL as SQL
import Go.Database.SQL.SQLite as SQLite
import Go.FilePath (FilePath(..))
import Go.IO (throwIO)

type Database = Connection

type DATABASE r = (database :: Database | r)

databaseLayer :: MogLayer (CONFIG + LOGGER + GO_CONTEXT + ()) () (DATABASE + ())
databaseLayer = scopedLayer openDatabase closeDatabase
  where
  openDatabase = do
    { config } <- ask
    database <- mog do
      opened <- SQLite.open (FilePath config.database.path) # liftEffect
      database <- orThrow opened
      migrate database
      pure database
    logInfo "database ready" { path: config.database.path }
    pure { database }

  closeDatabase { database } = do
    SQL.close database >>= orThrow # mog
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
