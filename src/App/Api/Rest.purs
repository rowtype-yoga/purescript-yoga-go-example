-- | The REST API: each route is a type, each handler reads like what the route does, and the
-- | services' errors become the route's answers where the handler names them.
module App.Api.Rest
  ( API
  , RestContext
  , restHandlers
  ) where

import Yoga.HTTP.Mog.Prelude

import App.Api.Sessions (SESSIONS)
import App.Api.Sessions as Sessions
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
import Go.JWT (Token(..))
import Yoga.HTTP.API.Route.Response (Response)
import Yoga.HTTP.Mog.Route.Handler (respondWith)

type Problem = { body :: { error :: String } }

type SignUp = Route POST "users"
  { body :: JSON { email :: Email, displayName :: DisplayName, password :: String } }
  (created :: { body :: User }, conflict :: Problem)

-- | A browser that signs in is signed in from then on by its session cookie; an API client sends
-- | the token it gets back as `Authorization: Bearer <token>`.
type LogIn = Route POST "sessions"
  { body :: JSON { email :: Email, password :: String } }
  (created :: { headers :: SetCookie, body :: { token :: String } }, unauthorized :: Problem)

type LogOut = Route DELETE "sessions" {} (noContent :: { headers :: SetCookie })

type SetCookie = { "Set-Cookie" :: String }

type UNAUTHORIZED r = (unauthorized :: Response () { error :: String } | r)

-- | Who a request says it is: its session cookie, or an `Authorization: Bearer` header.
type Credentials = { headers :: { authorization :: Maybe String }, cookies :: { session :: Maybe String } }

type ListUsers = Route GET "users" {} (ok :: { body :: Array User })

type GetUser = Route GET ("users" / "id" : Int) {} (ok :: { body :: User }, notFound :: Problem)

type PublishPost = Route POST "posts"
  { headers :: { authorization :: Maybe String }, cookies :: { session :: Maybe String }, body :: JSON { title :: Title, body :: Body } }
  (created :: { body :: Post }, unprocessableEntity :: Problem, unauthorized :: Problem)

type DeletePost = Route DELETE ("posts" / "id" : Int) Credentials (noContent :: {}, notFound :: Problem, forbidden :: Problem, unauthorized :: Problem)

type ListPosts = Route GET "posts" {} (ok :: { body :: Array Post })

type GetPost = Route GET ("posts" / "id" : Int) {} (ok :: { body :: Post }, notFound :: Problem)

type Liveness = Route GET "healthz" {} (ok :: { body :: { status :: String } })

type Readiness = Route GET "readyz" {} (ok :: { body :: { status :: String } }, serviceUnavailable :: Problem)

type API =
  { signUp :: SignUp
  , logIn :: LogIn
  , logOut :: LogOut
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
  :: { signUp :: Handler SignUp RestContext
     , logIn :: Handler LogIn RestContext
     , logOut :: Handler LogOut RestContext
     , listUsers :: Handler ListUsers RestContext
     , getUser :: Handler GetUser RestContext
     , publishPost :: Handler PublishPost RestContext
     , deletePost :: Handler DeletePost RestContext
     , listPosts :: Handler ListPosts RestContext
     , getPost :: Handler GetPost RestContext
     , liveness :: Handler Liveness RestContext
     , readiness :: Handler Readiness RestContext
     }
restHandlers =
  { signUp
  , logIn
  , logOut
  , listUsers
  , getUser
  , publishPost
  , deletePost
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
  session <- sessions.start user # mog
  cookie <- sessions.cookie.remember session # mog
  let Token token = session
  respondWith @"created" { "Set-Cookie": cookie } { token }

logOut :: Handler LogOut RestContext
logOut = handle do
  { sessions } <- ask
  respondWith @"noContent" { "Set-Cookie": sessions.cookie.forget } unit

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

publishPost :: Handler PublishPost RestContext
publishPost = handle do
  { body: { title, body }, headers, cookies } <- ask
  author <- signedIn { authorization: headers.authorization, cookie: cookies.session }
  post <- Posts.publish { author, title, body }
    # handleErrors
        { titleMissing: \_ -> reject @"unprocessableEntity" { error: "a post needs a title" }
        , titleTooLong: \_ -> reject @"unprocessableEntity" { error: "a title has at most " <> show longestTitle <> " characters" }
        }
  respond @"created" post

deletePost :: Handler DeletePost RestContext
deletePost = handle do
  { path, headers, cookies } <- ask
  someone <- signedIn { authorization: headers.authorization, cookie: cookies.session }
  Posts.deletePost someone (PostId path.id)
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

-- | The user the request is signed in as, or a 401 that says why not.
signedIn
  :: forall r err
   . { authorization :: Maybe String, cookie :: Maybe String }
  -> Mog { | SESSIONS + r } (UNAUTHORIZED + err) UserId
signedIn credentials = Sessions.signedIn credentials
  # handleErrors { notSignedIn: \reason -> reject @"unauthorized" { error: reason } }
