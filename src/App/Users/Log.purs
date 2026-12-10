-- | What the user functions write to the log, one sentence each, so the service code reads as
-- | `logUserRegistered user` rather than as a message and a field list.
module App.Users.Log
  ( logUserRegistered
  , logLoginFailed
  ) where

import Prelude

import App.Users.Types (Email, User)
import Effect.Ref (Ref)
import Go.IO.Context (Context)
import Go.Log.Slog (Logger)
import Mog (Mog)
import Mog.Slog (logInfo, logWarn)

logUserRegistered :: forall r err. User -> Mog { logger :: Logger, goContext :: Ref Context | r } err Unit
logUserRegistered user = logInfo "user registered" { user: user.id, email: user.email }

logLoginFailed :: forall r err. Email -> Mog { logger :: Logger, goContext :: Ref Context | r } err Unit
logLoginFailed email = logWarn "login failed" { email }
