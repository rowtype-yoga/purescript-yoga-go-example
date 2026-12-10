-- | Where users are kept. The service only knows this record of functions; the SQLite one runs
-- | in the service, the in-memory one in the tests.
module App.Users.Repository
  ( UserRepository
  , StoredUser
  , NewUser
  , sqliteUserRepository
  , inMemoryUserRepository
  ) where

import Prelude

import App.Infrastructure.Database (Database)
import App.Users.Types (DisplayName(..), Email(..), User, UserId(..))
import Data.Array as Array
import Data.Either (Either, either)
import Data.Maybe (Maybe, maybe)
import Data.Newtype (un)
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref as Ref
import Go.Crypto.Password (PasswordHash(..))
import Go.Database.SQL.Typed (executeSqlOne)
import Go.IO (IO, throwIO)
import Yoga.SQL.Types (int, sql, str, (^))

type UserRepository =
  { findById :: UserId -> IO (Maybe User)
  , findByEmail :: Email -> IO (Maybe StoredUser)
  , insert :: NewUser -> IO User
  }

-- | A user with the hash of their password, which only logging in needs.
type StoredUser = { user :: User, passwordHash :: PasswordHash }

type NewUser = { email :: Email, displayName :: DisplayName, passwordHash :: PasswordHash }

sqliteUserRepository :: Database -> UserRepository
sqliteUserRepository database =
  { findById: \(UserId id) ->
      executeSqlOne @_ @User byId { id } database >>= orThrow
  , findByEmail: \email ->
      executeSqlOne @_ @UserRow byEmail { email: un Email email } database >>= orThrow <#> map storedUser
  , insert: \{ email, displayName, passwordHash } ->
      executeSqlOne @_ @User inserted { email: un Email email, displayName: un DisplayName displayName, passwordHash: un PasswordHash passwordHash } database
        >>= orThrow
        >>= maybe (throwIO (error "INSERT … RETURNING returned no row")) pure
  }
  where
  byId = sql ("SELECT id, email, display_name AS displayName FROM users WHERE id = " ^ int @"id")
  byEmail = sql ("SELECT id, email, display_name AS displayName, password_hash AS passwordHash FROM users WHERE email = " ^ str @"email")
  inserted = sql
    ( "INSERT INTO users (email, display_name, password_hash) VALUES (" ^ str @"email" ^ ", " ^ str @"displayName" ^ ", " ^ str @"passwordHash"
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
    }

orThrow :: forall problem a. Show problem => Either problem a -> IO a
orThrow = either (throwIO <<< error <<< show) pure
