-- | What the service does with users: sign them up, log them in, look them up. Each function
-- | reads like the rule it implements; the details of storage, hashing and logging are in the
-- | capabilities it takes from its context.
module App.Users.Service
  ( UsersContext
  , register
  , logIn
  , findUser
  ) where

import Prelude

import App.Users.Log (logLoginFailed, logUserRegistered)
import App.Users.Repository (UserRepository)
import App.Users.Types (Credentials, Email, Registration, User, UserId)
import Data.Either (either)
import Data.Maybe (Maybe(..), isJust, maybe)
import Effect.Ref (Ref)
import Go.Crypto.Password (hashPassword, verifyPassword)
import Go.IO.Context (Context)
import Go.Log.Slog (Logger)
import Go.OTel.Metric (Counter, counter, increment)
import Go.OTel.Trace (withSpan)
import Mog (Mog, ask, liftEffect, liftIO, throw)

-- | What the user functions need: the repository, a logger, and the request's Go context.
type UsersContext r = { users :: UserRepository, logger :: Logger, goContext :: Ref Context | r }

register :: forall r err. Registration -> Mog (UsersContext r) (emailTaken :: Email | err) User
register { email, displayName, password } = withSpan "register user" { email } do
  { users } <- ask
  alreadyRegistered <- users.findByEmail email # liftIO
  when (isJust alreadyRegistered) (throw @"emailTaken" email)
  passwordHash <- hashPassword password # liftEffect
  user <- users.insert { email, displayName, passwordHash } # liftIO
  logUserRegistered user
  increment registrations {}
  pure user

-- | The user the credentials belong to. A wrong password and an unknown email fail the same way,
-- | so the answer doesn't tell which emails are registered.
logIn :: forall r err. Credentials -> Mog (UsersContext r) (wrongCredentials :: Unit | err) User
logIn { email, password } = withSpan "log in" { email } do
  { users } <- ask
  stored <- users.findByEmail email # liftIO
  case stored of
    Nothing -> refuse
    Just { user, passwordHash } -> do
      matches <- verifyPassword passwordHash password # liftEffect
      matches # either (const refuse) (const (pure user))
  where
  refuse = do
    logLoginFailed email
    throw @"wrongCredentials" unit

findUser :: forall r err. UserId -> Mog (UsersContext r) (userNotFound :: UserId | err) User
findUser id = do
  { users } <- ask
  users.findById id # liftIO >>= maybe (throw @"userNotFound" id) pure

registrations :: Counter ()
registrations = counter @"users.registered" "Users who signed up"
