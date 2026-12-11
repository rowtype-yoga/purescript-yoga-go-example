-- | Where users are kept. The service only knows this record of functions; the SQLite one runs
-- | in the service, the in-memory one in the tests.
module App.Users.Repository
  ( UserRepository
  , USERS
  , StoredUser
  , NewUser
  , sqliteUserRepository
  , inMemoryUserRepository
  ) where

import Mog.Prelude

import App.Infrastructure.Database (Database)
import App.Users.Types (DisplayName, Email, User, UserId(..))
import Data.Array as Array
import Effect.Exception (error)
import Effect.Ref as Ref
import Go.Crypto.Password (PasswordHash(..))
import Go.Database.SQL.Typed (executeSql, executeSqlOne)
import Go.IO (throwIO)
import Yoga.SQL.Types (arg, sql, (^))

type UserRepository =
  { findById :: UserId -> IO (Maybe User)
  , findByEmail :: Email -> IO (Maybe StoredUser)
  , insert :: NewUser -> IO User
  , latest :: Int -> IO (Array User)
  }

type USERS r = (users :: UserRepository | r)

-- | A user with the hash of their password, which only logging in needs.
type StoredUser = { user :: User, passwordHash :: PasswordHash }

type NewUser = { email :: Email, displayName :: DisplayName, passwordHash :: PasswordHash }

sqliteUserRepository :: Database -> UserRepository
sqliteUserRepository database =
  { findById: \id ->
      executeSqlOne @_ @User byId { id } database >>= orThrow
  , findByEmail: \email ->
      executeSqlOne @_ @UserRow byEmail { email } database >>= orThrow <#> map storedUser
  , insert: \newUser ->
      executeSqlOne @_ @User inserted newUser database
        >>= orThrow
        >>= maybe (throwIO (error "INSERT … RETURNING returned no row")) pure
  , latest: \limit -> executeSql @_ @User newestFirst { limit } database >>= orThrow
  }
  where
  newestFirst = sql ("SELECT id, email, display_name AS displayName FROM users ORDER BY id DESC LIMIT " ^ arg @Int @"limit")
  byId = sql ("SELECT id, email, display_name AS displayName FROM users WHERE id = " ^ arg @UserId @"id")
  byEmail = sql ("SELECT id, email, display_name AS displayName, password_hash AS passwordHash FROM users WHERE email = " ^ arg @Email @"email")
  inserted = sql
    ( "INSERT INTO users (email, display_name, password_hash) VALUES (" ^ arg @Email @"email" ^ ", " ^ arg @DisplayName @"displayName" ^ ", " ^ arg @PasswordHash @"passwordHash"
        ^ ") RETURNING id, email, display_name AS displayName"
    )

type UserRow = { id :: UserId, email :: Email, displayName :: DisplayName, passwordHash :: String }

storedUser :: UserRow -> StoredUser
storedUser { id, email, displayName, passwordHash } =
  { user: { id, email, displayName }, passwordHash: PasswordHash passwordHash }

inMemoryUserRepository :: Effect UserRepository
inMemoryUserRepository = do
  stored <- Ref.new []
  pure
    { findById: \id -> Ref.read stored <#> Array.find (\{ user } -> user.id == id) >>> map _.user # liftEffect
    , findByEmail: \email -> Ref.read stored <#> Array.find (\{ user } -> user.email == email) # liftEffect
    , insert: \{ email, displayName, passwordHash } -> liftEffect do
        existing <- Ref.read stored
        let user = { id: UserId (Array.length existing + 1), email, displayName }
        Ref.write (Array.snoc existing { user, passwordHash }) stored
        pure user
    , latest: \limit -> Ref.read stored <#> map _.user >>> Array.reverse >>> Array.take limit # liftEffect
    }

orThrow :: forall problem a. Show problem => Either problem a -> IO a
orThrow = either (throwIO <<< error <<< show) pure
