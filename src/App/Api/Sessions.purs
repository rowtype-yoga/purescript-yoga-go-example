-- | Sessions: a JWT that names the user, signed with the service's secret. A client keeps it in
-- | one of two places: a browser in the `session` cookie, which `logIn` sets and `logOut`
-- | clears, sealed so the browser can neither read nor change it; an API client in an
-- | `Authorization: Bearer` header. Either way the same token is verified.
module App.Api.Sessions
  ( Sessions
  , SessionCookie
  , Claims
  , SESSIONS
  , NOT_SIGNED_IN
  , sessionsLayer
  , sessionsFrom
  , signedIn
  , sessionCookieName
  ) where

import Mog.Prelude

import App.Config (CONFIG, CONFIG_INVALID)
import App.Users.Types (User, UserId)
import Control.Alt ((<|>))
import Data.Int (round)
import Data.String (Pattern(..), stripPrefix)
import Data.Time.Duration (Minutes(..), Seconds(..))
import Go.Bytes as Bytes
import Go.Crypto.AES (AESKey, WrongKeySize(..), keyFromBytes)
import Go.Crypto.HMAC (hmacKey)
import Go.Crypto.Hash (Algorithm(..), digestBytes)
import Go.JWT (Keys, Token(..), VerificationKey(..), hs256, keys, signJWT, verifiedClaims)
import Go.Net.HTTP.Cookie (CookieName(..))
import Go.Net.HTTP.SecureCookie (openCookie, sealCookie)
import Yoga.HTTP.Mog.Security (verifyJWT)

-- | What a session token says: whose it is.
type Claims = { sub :: UserId }

type Sessions =
  { start :: User -> Effect Token
  , verifier :: Keys
  , cookie :: SessionCookie
  }

-- | The `session` cookie: the `Set-Cookie` value that remembers a token, the one that forgets
-- | it, and the token a cookie's value holds, if it was sealed here and hasn't expired.
type SessionCookie =
  { remember :: Token -> Effect String
  , forget :: String
  , token :: String -> Effect (Maybe Token)
  }

type SESSIONS r = (sessions :: Sessions | r)

-- | Why a request isn't signed in, in words a client can read.
type NOT_SIGNED_IN r = (notSignedIn :: String | r)

type Settings = { signingSecret :: String, tokenLifetimeMinutes :: Number, cookieSecret :: String, secureCookies :: Boolean }

sessionsLayer :: MogLayer (CONFIG + ()) (CONFIG_INVALID + ()) (SESSIONS + ())
sessionsLayer = layer do
  { config } <- ask
  sessions <- sessionsFrom config.auth # either cookieKeyInvalid pure
  pure { sessions }
  where
  cookieKeyInvalid (WrongKeySize size) = throw { configInvalid: "auth.cookieSecret makes a key of " <> show size <> " bytes" }

sessionsFrom :: Settings -> Either WrongKeySize Sessions
sessionsFrom settings = sessionsWith <$> cookieKey
  where
  sessionsWith key =
    { start: \user -> signJWT (hs256 signingKey) { expiresIn: settings.tokenLifetimeMinutes # Minutes, audience } { sub: user.id }
    , verifier: keys [ HS256Key Nothing signingKey ]
    , cookie: sessionCookie key
    }

  signingKey = hmacKey (Bytes.fromString settings.signingSecret)

  -- Any passphrase makes a 256-bit AES key.
  cookieKey = keyFromBytes (digestBytes SHA256 (Bytes.fromString settings.cookieSecret))

  sessionCookie :: AESKey -> SessionCookie
  sessionCookie key =
    { remember: \(Token token) -> sealCookie key sessionCookieName token <#> setCookie lifetime
    , forget: setCookie (Seconds 0.0) ""
    , token: \value -> openCookie [ key ] sessionCookieName lifetime value <#> map Token
    }

  lifetime = Seconds (settings.tokenLifetimeMinutes * 60.0)

  setCookie (Seconds maxAge) value = cookieText value (round maxAge) settings.secureCookies

-- | A `Set-Cookie` value for the session: for the whole site, out of reach of scripts, sent on
-- | the site's own requests and on links to it, and over HTTPS only when the service says so.
cookieText :: String -> Int -> Boolean -> String
cookieText value maxAge secure =
  name <> "=" <> value <> "; Path=/; Max-Age=" <> show maxAge <> "; HttpOnly; SameSite=Lax" <> secureFlag
  where
  CookieName name = sessionCookieName
  secureFlag = if secure then "; Secure" else ""

sessionCookieName :: CookieName
sessionCookieName = CookieName "session"

-- | The user a request is signed in as: from its `Authorization: Bearer` header if it has one,
-- | otherwise from its session cookie.
signedIn
  :: forall r err
   . { authorization :: Maybe String, cookie :: Maybe String }
  -> Mog { | SESSIONS + r } (NOT_SIGNED_IN + err) UserId
signedIn { authorization, cookie } = do
  { sessions } <- ask
  fromCookie <- traverse sessions.cookie.token cookie <#> join # mog
  token <- bearer <|> fromCookie # note { notSignedIn: "log in first" }
  verifyJWT @Claims sessions.verifier { audience } token
    <#> verifiedClaims >>> _.sub
    # handleErrors
        { invalidToken: \_ -> notSignedIn "that session isn't valid; log in again"
        , tokenExpired: \_ -> notSignedIn "that session has expired; log in again"
        , tokenNotYetValid: \_ -> notSignedIn "that session isn't valid yet"
        , wrongAudience: \_ -> notSignedIn "that session is for another service"
        , wrongIssuer: \_ -> notSignedIn "that session is from another issuer"
        }
  where
  bearer = authorization >>= stripPrefix (Pattern "Bearer ") <#> Token

  notSignedIn reason = throw { notSignedIn: reason }

audience :: String
audience = "yoga-go-example"
