-- | The REST API: each route is a type, each handler reads like what the route does, and the
-- | services' errors become the route's answers where the handler names them.
module App.Api.Rest
  ( API
  , RestContext
  , restHandlers
  ) where

import Yoga.HTTP.Mog.Prelude

import App.Api.Sessions (Claims, SESSIONS, Sessions, audience, signedInUser)
import App.Infrastructure.Clock (CLOCK)
import App.Infrastructure.Database (DATABASE)
import App.Posts.Repository (POSTS)
import App.Posts.Service (longestTitle)
import App.Posts.Service as Posts
import App.Posts.Types (Body, Post, PostId(..), Title)
import App.Users.Repository (USERS)
import App.Users.Service as Users
import App.Users.Types (DisplayName, Email, User, UserId(..))
import Go.Crypto.Password (Password(..))
import Go.Database.SQL as SQL
import Go.JWT (Token(..), Verified)

type Problem = { body :: { error :: String } }

type SignUp = Route POST "users"
  { body :: JSON { email :: Email, displayName :: DisplayName, password :: String } }
  (created :: { body :: User }, conflict :: Problem)

type LogIn = Route POST "sessions"
  { body :: JSON { email :: Email, password :: String } }
  (created :: { body :: { token :: String } }, unauthorized :: Problem)

type ListUsers = Route GET "users" {} (ok :: { body :: Array User })

type GetUser = Route GET ("users" / "id" : Int) {} (ok :: { body :: User }, notFound :: Problem)

type PublishPost = Route POST "posts"
  { body :: JSON { title :: Title, body :: Body } }
  (created :: { body :: Post }, unprocessableEntity :: Problem)

type DeletePost = Route DELETE ("posts" / "id" : Int) {} (noContent :: {}, notFound :: Problem, forbidden :: Problem)

type ListPosts = Route GET "posts" {} (ok :: { body :: Array Post })

type GetPost = Route GET ("posts" / "id" : Int) {} (ok :: { body :: Post }, notFound :: Problem)

type Liveness = Route GET "healthz" {} (ok :: { body :: { status :: String } })

type Readiness = Route GET "readyz" {} (ok :: { body :: { status :: String } }, serviceUnavailable :: Problem)

type API =
  { signUp :: SignUp
  , logIn :: LogIn
  , listUsers :: ListUsers
  , getUser :: GetUser
  , publishPost :: PublishPost
  , deletePost :: DeletePost
  , listPosts :: ListPosts
  , getPost :: GetPost
  , liveness :: Liveness
  , readiness :: Readiness
  }

-- | Everything the handlers take from the service's context.
type RestContext = USERS + POSTS + CLOCK + LOGGER + SESSIONS + DATABASE + ()

restHandlers
  :: Sessions
  -> { signUp :: Handler SignUp RestContext
     , logIn :: Handler LogIn RestContext
     , listUsers :: Handler ListUsers RestContext
     , getUser :: Handler GetUser RestContext
     , publishPost :: Handler PublishPost RestContext
     , deletePost :: Handler DeletePost RestContext
     , listPosts :: Handler ListPosts RestContext
     , getPost :: Handler GetPost RestContext
     , liveness :: Handler Liveness RestContext
     , readiness :: Handler Readiness RestContext
     }
restHandlers sessions =
  { signUp
  , logIn
  , listUsers
  , getUser
  , publishPost: authenticated @Claims sessions.verifier { audience } publishPost
  , deletePost: authenticated @Claims sessions.verifier { audience } deletePost
  , listPosts
  , getPost
  , liveness
  , readiness
  }

signUp :: Handler SignUp RestContext
signUp = handle do
  { body: { email, displayName, password } } <- ask
  user <- Users.register { email, displayName, password: Password password }
    # handleErrors { emailTaken: \_ -> reject @"conflict" { error: "that email is already registered" } }
  respond @"created" user

logIn :: Handler LogIn RestContext
logIn = handle do
  { body: { email, password }, sessions } <- ask
  user <- Users.logIn { email, password: Password password }
    # handleErrors { wrongCredentials: \_ -> reject @"unauthorized" { error: "wrong email or password" } }
  Token token <- sessions.start user # mog
  respond @"created" { token }

listUsers :: Handler ListUsers RestContext
listUsers = handle do
  users <- Users.newestUsers
  respond @"ok" users

getUser :: Handler GetUser RestContext
getUser = handle do
  { path } <- ask
  user <- Users.findUser (UserId path.id)
    # handleErrors { userNotFound: \_ -> reject @"notFound" { error: "no such user" } }
  respond @"ok" user

publishPost :: Handler PublishPost (auth :: Verified Claims | RestContext)
publishPost = handle do
  { body: { title, body }, auth } <- ask
  post <- Posts.publish { author: signedInUser auth, title, body }
    # handleErrors
        { titleMissing: \_ -> reject @"unprocessableEntity" { error: "a post needs a title" }
        , titleTooLong: \_ -> reject @"unprocessableEntity" { error: "a title has at most " <> show longestTitle <> " characters" }
        }
  respond @"created" post

deletePost :: Handler DeletePost (auth :: Verified Claims | RestContext)
deletePost = handle do
  { path, auth } <- ask
  Posts.deletePost (signedInUser auth) (PostId path.id)
    # handleErrors
        { postNotFound: \_ -> reject @"notFound" { error: "no such post" }
        , notTheAuthor: \_ -> reject @"forbidden" { error: "only its author can delete a post" }
        }
  respondNoContent

listPosts :: Handler ListPosts RestContext
listPosts = handle do
  posts <- Posts.newestPosts
  respond @"ok" posts

getPost :: Handler GetPost RestContext
getPost = handle do
  { path } <- ask
  post <- Posts.findPost (PostId path.id)
    # handleErrors { postNotFound: \_ -> reject @"notFound" { error: "no such post" } }
  respond @"ok" post

liveness :: Handler Liveness RestContext
liveness = handle (respond @"ok" { status: "alive" })

-- | Ready once the database answers.
readiness :: Handler Readiness RestContext
readiness = handle do
  { database } <- ask
  databaseAnswers <- SQL.ping database # mog <#> isRight
  if databaseAnswers then respond @"ok" { status: "ready" }
  else reject @"serviceUnavailable" { error: "the database doesn't answer" }
