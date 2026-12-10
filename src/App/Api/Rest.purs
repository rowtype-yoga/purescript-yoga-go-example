-- | The REST API: each route is a type, each handler reads like what the route does, and the
-- | services' errors become the route's answers where the handler names them.
module App.Api.Rest
  ( API
  , RestContext
  , restHandlers
  ) where

import Prelude

import App.Api.Sessions (Claims, Sessions, audience, signedInUser)
import App.Infrastructure.Clock (Clock)
import App.Infrastructure.Database (Database)
import App.Posts.Repository (PostRepository)
import App.Posts.Service (longestTitle)
import App.Posts.Service as Posts
import App.Posts.Types (Body, Post, PostId(..), Title)
import App.Users.Repository (UserRepository)
import App.Users.Service as Users
import App.Users.Types (DisplayName, Email, User, UserId(..))
import Data.Either (isRight)
import Go.Crypto.Password (Password(..))
import Go.Database.SQL as SQL
import Go.JWT (Token(..), Verified)
import Go.Log.Slog (Logger)
import Mog (ask, catch, liftEffect, liftIO)
import Yoga.Go.HTTP.Om (Handler, handle, reject, respond)
import Yoga.Go.HTTP.Om.Bearer (authenticated)
import Yoga.Go.HTTP.Om.Route (GET, POST, Route)
import Yoga.HTTP.API.Path (type (/), type (:))
import Yoga.HTTP.API.Route.Encoding (JSON)

type Problem = { body :: { error :: String } }

type SignUp = Route POST "users"
  { body :: JSON { email :: Email, displayName :: DisplayName, password :: String } }
  (created :: { body :: User }, conflict :: Problem)

type LogIn = Route POST "sessions"
  { body :: JSON { email :: Email, password :: String } }
  (created :: { body :: { token :: String } }, unauthorized :: Problem)

type GetUser = Route GET ("users" / "id" : Int) {} (ok :: { body :: User }, notFound :: Problem)

type PublishPost = Route POST "posts"
  { body :: JSON { title :: Title, body :: Body } }
  (created :: { body :: Post }, unprocessableEntity :: Problem)

type GetPost = Route GET ("posts" / "id" : Int) {} (ok :: { body :: Post }, notFound :: Problem)

type Liveness = Route GET "healthz" {} (ok :: { body :: { status :: String } })

type Readiness = Route GET "readyz" {} (ok :: { body :: { status :: String } }, serviceUnavailable :: Problem)

type API =
  { signUp :: SignUp
  , logIn :: LogIn
  , getUser :: GetUser
  , publishPost :: PublishPost
  , getPost :: GetPost
  , liveness :: Liveness
  , readiness :: Readiness
  }

-- | Everything the handlers take from the service's context.
type RestContext =
  ( users :: UserRepository
  , posts :: PostRepository
  , clock :: Clock
  , logger :: Logger
  , sessions :: Sessions
  , database :: Database
  )

restHandlers
  :: Sessions
  -> { signUp :: Handler SignUp RestContext
     , logIn :: Handler LogIn RestContext
     , getUser :: Handler GetUser RestContext
     , publishPost :: Handler PublishPost RestContext
     , getPost :: Handler GetPost RestContext
     , liveness :: Handler Liveness RestContext
     , readiness :: Handler Readiness RestContext
     }
restHandlers sessions =
  { signUp
  , logIn
  , getUser
  , publishPost: authenticated @Claims sessions.verifier { audience } publishPost
  , getPost
  , liveness
  , readiness
  }

signUp :: Handler SignUp RestContext
signUp = handle do
  { body: { email, displayName, password } } <- ask
  user <- Users.register { email, displayName, password: Password password }
    # catch @"emailTaken" \_ -> reject @"conflict" { error: "that email is already registered" }
  respond @"created" user

logIn :: Handler LogIn RestContext
logIn = handle do
  { body: { email, password }, sessions } <- ask
  user <- Users.logIn { email, password: Password password }
    # catch @"wrongCredentials" \_ -> reject @"unauthorized" { error: "wrong email or password" }
  Token token <- sessions.start user # liftEffect
  respond @"created" { token }

getUser :: Handler GetUser RestContext
getUser = handle do
  { path } <- ask
  user <- Users.findUser (UserId path.id)
    # catch @"userNotFound" \_ -> reject @"notFound" { error: "no such user" }
  respond @"ok" user

publishPost :: Handler PublishPost (auth :: Verified Claims | RestContext)
publishPost = handle do
  { body: { title, body }, auth } <- ask
  post <- Posts.publish { author: signedInUser auth, title, body }
    # catch @"titleMissing" (\_ -> reject @"unprocessableEntity" { error: "a post needs a title" })
    # catch @"titleTooLong" (\_ -> reject @"unprocessableEntity" { error: "a title has at most " <> show longestTitle <> " characters" })
  respond @"created" post

getPost :: Handler GetPost RestContext
getPost = handle do
  { path } <- ask
  post <- Posts.findPost (PostId path.id)
    # catch @"postNotFound" \_ -> reject @"notFound" { error: "no such post" }
  respond @"ok" post

liveness :: Handler Liveness RestContext
liveness = handle (respond @"ok" { status: "alive" })

-- | Ready once the database answers.
readiness :: Handler Readiness RestContext
readiness = handle do
  { database } <- ask
  databaseAnswers <- SQL.ping database # liftIO <#> isRight
  if databaseAnswers then respond @"ok" { status: "ready" }
  else reject @"serviceUnavailable" { error: "the database doesn't answer" }
