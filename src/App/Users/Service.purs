-- | What the service does with users: sign them up, log them in, look them up. Each function
-- | reads like the rule it implements; the details of storage, hashing and logging are in the
-- | capabilities it takes from its context.
module App.Users.Service
  ( EMAIL_TAKEN
  , WRONG_CREDENTIALS
  , USER_NOT_FOUND
  , register
  , logIn
  , findUser
  , newestUsers
  ) where

import Mog.Prelude

import App.Users.Log (logLoginFailed, logUserRegistered)
import App.Users.Repository (USERS)
import App.Users.Types (Credentials, Email, Registration, User, UserId)
import Go.Crypto.Password (hashPassword, verifyPassword)

type EMAIL_TAKEN r = (emailTaken :: Email | r)

type WRONG_CREDENTIALS r = (wrongCredentials :: Unit | r)

type USER_NOT_FOUND r = (userNotFound :: UserId | r)

register :: forall r err. Registration -> Mog { | USERS + LOGGER + GO_CONTEXT + r } (EMAIL_TAKEN + err) User
register { email, displayName, password } = withSpan "register user" { email } do
  { users } <- ask
  alreadyRegistered <- users.findByEmail email # mog
  throwWhen { emailTaken: email } (isJust alreadyRegistered)
  passwordHash <- hashPassword password # mog
  user <- users.insert { email, displayName, passwordHash } # mog
  logUserRegistered user
  increment registrations {}
  pure user

-- | The user the credentials belong to. A wrong password and an unknown email fail the same way,
-- | so the answer doesn't tell which emails are registered.
logIn :: forall r err. Credentials -> Mog { | USERS + LOGGER + GO_CONTEXT + r } (WRONG_CREDENTIALS + err) User
logIn { email, password } = withSpan "log in" { email } do
  { users } <- ask
  stored <- users.findByEmail email # mog
  case stored of
    Nothing -> refuse
    Just { user, passwordHash } -> do
      matches <- verifyPassword passwordHash password # mog
      matches # either (const refuse) (const (pure user))
  where
  refuse = do
    logLoginFailed email
    throw { wrongCredentials: unit }

findUser :: forall r err. UserId -> Mog { | USERS + r } (USER_NOT_FOUND + err) User
findUser id = do
  { users } <- ask
  users.findById id # mog >>= note { userNotFound: id }

-- | The users who signed up last, newest first, at most a page of them.
newestUsers :: forall r err. Mog { | USERS + r } err (Array User)
newestUsers = do
  { users } <- ask
  users.latest usersPerList # mog

-- | How many users a list answers with.
usersPerList :: Int
usersPerList = 50

registrations :: Counter ()
registrations = counter @"users.registered" "Users who signed up"
