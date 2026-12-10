-- | Session tokens: a JWT that names the user, signed with the service's secret, which the
-- | bearer middleware verifies on every request to a route that needs a login.
module App.Api.Sessions
  ( Sessions
  , Claims
  , sessionsLayer
  , sessionsSignedWith
  , signedInUser
  , audience
  ) where

import Prelude

import App.Config (Config)
import App.Users.Types (User, UserId)
import Data.Maybe (Maybe(..))
import Data.Time.Duration (Minutes(..))
import Effect (Effect)
import Go.Crypto.HMAC (hmacKey)
import Go.Bytes as Bytes
import Go.JWT (Keys, Token, VerificationKey(..), Verified, hs256, keys, signJWT, verifiedClaims)
import Yoga.Om as Om
import Yoga.Om.Layer (OmLayer, Scope, makeLayer)

-- | What a session token says: whose it is.
type Claims = { sub :: UserId }

type Sessions =
  { start :: User -> Effect Token
  , verifier :: Keys
  }

sessionsLayer :: OmLayer (scope :: Scope, config :: Config) () { sessions :: Sessions }
sessionsLayer = makeLayer do
  { config } <- Om.ask
  pure { sessions: sessionsSignedWith config.auth }

sessionsSignedWith :: { signingSecret :: String, tokenLifetimeMinutes :: Number } -> Sessions
sessionsSignedWith { signingSecret, tokenLifetimeMinutes } =
  { start: \user -> signJWT (hs256 secret) { expiresIn: tokenLifetimeMinutes # Minutes, audience: audience } { sub: user.id }
  , verifier: keys [ HS256Key Nothing secret ]
  }
  where
  secret = hmacKey (Bytes.fromString signingSecret)

audience :: String
audience = "yoga-go-example"

-- | The user a verified token belongs to.
signedInUser :: Verified Claims -> UserId
signedInUser auth = (verifiedClaims auth).sub
