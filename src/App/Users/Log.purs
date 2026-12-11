-- | What the user functions write to the log, one sentence each, so the service code reads as
-- | `logUserRegistered user` rather than as a message and a field list.
module App.Users.Log
  ( logUserRegistered
  , logLoginFailed
  ) where

import Mog.Prelude

import App.Users.Types (Email, User)

logUserRegistered :: forall r err. User -> Mog { | LOGGER + GO_CONTEXT + r } err Unit
logUserRegistered user = logInfo "user registered" { user: user.id, email: user.email }

logLoginFailed :: forall r err. Email -> Mog { | LOGGER + GO_CONTEXT + r } err Unit
logLoginFailed email = logWarn "login failed" { email }
