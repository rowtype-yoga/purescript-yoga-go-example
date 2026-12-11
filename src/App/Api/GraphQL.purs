-- | The GraphQL API, on the same server as the REST routes: users and their posts, read and
-- | written through the same services, so the rules and the logs are the same whichever way a
-- | client asks.
-- |
-- |   { users { displayName posts { title } } }
-- |   { posts { title author { displayName posts { title } } } }
-- |   mutation { logIn(email: "ada@example.com", password: "hunter22") { token } }   -- also sets the session cookie
-- |   { me { displayName } }
-- |   mutation { publishPost(title: "Hello", body: "World") { id } }   -- signed in by the cookie, or Authorization: Bearer <token>
-- |   mutation { deletePost(id: 1) }                                    -- likewise; only the author may
-- |   mutation { logOut }
module App.Api.GraphQL
  ( GraphQLContext
  , schema
  ) where

import Mog.Prelude

import App.Api.Sessions (SESSIONS, sessionCookieName)
import App.Api.Sessions as Sessions
import App.Infrastructure.Clock (CLOCK)
import App.Posts.Repository (POSTS)
import App.Posts.Service (longestTitle)
import App.Posts.Service as Posts
import App.Posts.Types (Body, Post, PostId, Title)
import App.Users.Repository (USERS)
import App.Users.Service as Users
import App.Users.Types (DisplayName, Email, User, UserId)
import Go.Crypto.Password (Password(..))
import Go.JWT (Token(..))
import Prospero (class IsGql, GraphQL, Object)
import Go.Net.HTTP.Cookie (CookieName(..))
import Prospero.GoHTTP (REQUEST_HEADERS, RESPONSE_HEADERS, RequestHeaders)
import Prospero.RootResolver (mkGraphQLWithMutations)

-- | What the resolvers take from the service's context.
type GraphQLContext = USERS + POSTS + CLOCK + LOGGER + SESSIONS + ()

-- | A resolver: it fails with `refused` and a reason the client reads in the GraphQL error.
type Resolver = Mog { | GO_CONTEXT + REQUEST_HEADERS + RESPONSE_HEADERS + GraphQLContext } (wrongArgumentType :: String, refused :: String)

newtype UserObject = UserObject { id :: UserId, displayName :: DisplayName, posts :: Resolver (Array PostObject) }

derive instance Newtype UserObject _
instance IsGql Object "User" UserObject

newtype PostObject = PostObject { id :: PostId, author :: Resolver (Maybe UserObject), title :: Title, body :: Body }

derive instance Newtype PostObject _
instance IsGql Object "Post" PostObject

newtype SessionObject = SessionObject { token :: String }

derive instance Newtype SessionObject _
instance IsGql Object "Session" SessionObject

schema :: forall gql. GraphQL Resolver gql
schema = mkGraphQLWithMutations queries mutations
  where
  queries
    :: { users :: Resolver (Array UserObject)
       , posts :: Resolver (Array PostObject)
       , user :: { id :: UserId } -> Resolver (Maybe UserObject)
       , post :: { id :: PostId } -> Resolver (Maybe PostObject)
       , me :: Resolver (Maybe UserObject)
       }
  queries =
    { users: Users.newestUsers <#> map userObject
    , posts: Posts.newestPosts <#> map postObject
    , user: \{ id } -> Users.findUser id <#> Just <<< userObject # handleErrors { userNotFound: \_ -> pure Nothing }
    , post: \{ id } -> Posts.findPost id <#> Just <<< postObject # handleErrors { postNotFound: \_ -> pure Nothing }
    , me
    }

  mutations
    :: { signUp :: { email :: Email, displayName :: DisplayName, password :: String } -> Resolver UserObject
       , logIn :: { email :: Email, password :: String } -> Resolver SessionObject
       , publishPost :: { title :: Title, body :: Body } -> Resolver PostObject
       , deletePost :: { id :: PostId } -> Resolver Boolean
       , logOut :: Resolver Boolean
       }
  mutations =
    { signUp
    , logIn
    , publishPost
    , deletePost
    , logOut
    }

signUp :: { email :: Email, displayName :: DisplayName, password :: String } -> Resolver UserObject
signUp { email, displayName, password } =
  Users.register { email, displayName, password: Password password }
    <#> userObject
    # handleErrors { emailTaken: \_ -> refuse "that email is already registered" }

logIn :: { email :: Email, password :: String } -> Resolver SessionObject
logIn { email, password } = do
  user <- Users.logIn { email, password: Password password }
    # handleErrors { wrongCredentials: \_ -> refuse "wrong email or password" }
  { sessions, responseHeaders } <- ask
  session <- sessions.start user # mog
  cookie <- sessions.cookie.remember session # mog
  responseHeaders.set "Set-Cookie" cookie # mog
  let Token token = session
  pure (SessionObject { token })

-- | Forgets the browser's session: the cookie goes. A bearer token stays valid until it expires.
logOut :: Resolver Boolean
logOut = do
  { sessions, responseHeaders } <- ask
  responseHeaders.set "Set-Cookie" sessions.cookie.forget # mog
  pure true

-- | Whoever the request is signed in as, or nothing.
me :: Resolver (Maybe UserObject)
me = do
  { requestHeaders } <- ask
  someone <- Sessions.signedIn (credentials requestHeaders) <#> Just # handleErrors { notSignedIn: \_ -> pure Nothing }
  case someone of
    Nothing -> pure Nothing
    Just id -> Users.findUser id <#> Just <<< userObject # handleErrors { userNotFound: \_ -> pure Nothing }

publishPost :: { title :: Title, body :: Body } -> Resolver PostObject
publishPost { title, body } = do
  author <- signedIn
  Posts.publish { author, title, body }
    <#> postObject
    # handleErrors
        { titleMissing: \_ -> refuse "a post needs a title"
        , titleTooLong: \_ -> refuse ("a title has at most " <> show longestTitle <> " characters")
        }

deletePost :: { id :: PostId } -> Resolver Boolean
deletePost { id } = do
  someone <- signedIn
  Posts.deletePost someone id
    $> true
    # handleErrors
        { postNotFound: \_ -> refuse "no such post"
        , notTheAuthor: \_ -> refuse "only its author can delete a post"
        }

-- | The user the request is signed in as: by its session cookie, or an `Authorization: Bearer`
-- | header from a client that isn't a browser.
signedIn :: Resolver UserId
signedIn = do
  { requestHeaders } <- ask
  Sessions.signedIn (credentials requestHeaders) # handleErrors { notSignedIn: refuse }

credentials :: RequestHeaders -> { authorization :: Maybe String, cookie :: Maybe String }
credentials requestHeaders = { authorization: requestHeaders.header "Authorization", cookie: requestHeaders.cookie cookieName }
  where
  CookieName cookieName = sessionCookieName

refuse :: forall a. String -> Resolver a
refuse reason = throw { refused: reason }

userObject :: User -> UserObject
userObject { id, displayName } = UserObject
  { id
  , displayName
  , posts: Posts.postsBy id <#> map postObject
  }

postObject :: Post -> PostObject
postObject { id, author, title, body } = PostObject
  { id
  , author: Users.findUser author <#> Just <<< userObject # handleErrors { userNotFound: \_ -> pure Nothing }
  , title
  , body
  }
