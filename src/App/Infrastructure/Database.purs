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
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (error, throw)
import Go.Database.SQL (Connection, SQL(..), SQLError)
import Go.Database.SQL as SQL
import Go.Database.SQL.SQLite as SQLite
import Go.FilePath (FilePath(..))
import Go.IO (IO, throwIO, toAff)
import Yoga.Om as Om
import Yoga.Om.Layer (OmLayer, Scope, acquireRelease, makeLayer)

type Database = Connection

databaseLayer :: OmLayer (scope :: Scope, config :: Config) () { database :: Database }
databaseLayer = makeLayer do
  { config } <- Om.ask
  database <- acquireRelease (openAndMigrate config.database.path) closeDatabase
  pure { database }
  where
  openAndMigrate path = do
    database <- SQLite.open (FilePath path) >>= either (throw <<< show) pure # liftEffect
    migrate database # toAff # liftAff
    pure database

  closeDatabase database = SQL.close database >>= orThrow # toAff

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
