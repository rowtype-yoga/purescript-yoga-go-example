-- | The GraphQL API, on the same server as the REST routes: users and their posts, read and
-- | written through the same services, so the rules and the logs are the same whichever way a
-- | client asks.
-- |
-- |   { users { displayName posts { title } } }
-- |   { posts { title author { displayName posts { title } } } }
-- |   mutation { logIn(email: "ada@example.com", password: "hunter22") { token } }
-- |   mutation { publishPost(title: "Hello", body: "World") { id } }   -- with Authorization: Bearer <token>
-- |   mutation { deletePost(id: 1) }                                    -- likewise; only the author may
module App.Api.GraphQL
  ( GraphQLContext
  , schema
  ) where

import Mog.Prelude

import App.Api.Sessions (Claims, SESSIONS, audience, signedInUser)
import App.Infrastructure.Clock (CLOCK)
import App.Posts.Repository (POSTS)
import App.Posts.Service (longestTitle)
import App.Posts.Service as Posts
import App.Posts.Types (Body, Post, PostId, Title)
import App.Users.Repository (USERS)
import App.Users.Service as Users
import App.Users.Types (DisplayName, Email, User, UserId)
import Data.String (Pattern(..), stripPrefix)
import Go.Crypto.Password (Password(..))
import Go.JWT (Token(..))
import Prospero (class IsGql, GraphQL, Object)
import Prospero.GoHTTP (REQUEST_HEADERS)
import Prospero.RootResolver (mkGraphQLWithMutations)
import Yoga.HTTP.Mog.Security (verifyJWT)

-- | What the resolvers take from the service's context.
type GraphQLContext = USERS + POSTS + CLOCK + LOGGER + SESSIONS + ()

-- | A resolver: it fails with `refused` and a reason the client reads in the GraphQL error.
type Resolver = Mog { | GO_CONTEXT + REQUEST_HEADERS + GraphQLContext } (wrongArgumentType :: String, refused :: String)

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
       }
  queries =
    { users: Users.newestUsers <#> map userObject
    , posts: Posts.newestPosts <#> map postObject
    , user: \{ id } -> Users.findUser id <#> Just <<< userObject # handleErrors { userNotFound: \_ -> pure Nothing }
    , post: \{ id } -> Posts.findPost id <#> Just <<< postObject # handleErrors { postNotFound: \_ -> pure Nothing }
    }

  mutations
    :: { signUp :: { email :: Email, displayName :: DisplayName, password :: String } -> Resolver UserObject
       , logIn :: { email :: Email, password :: String } -> Resolver SessionObject
       , publishPost :: { title :: Title, body :: Body } -> Resolver PostObject
       , deletePost :: { id :: PostId } -> Resolver Boolean
       }
  mutations =
    { signUp
    , logIn
    , publishPost
    , deletePost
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
  { sessions } <- ask
  Token token <- sessions.start user # mog
  pure (SessionObject { token })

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

-- | The user whose session token the request's `Authorization: Bearer` header carries.
signedIn :: Resolver UserId
signedIn = do
  { requestHeaders, sessions } <- ask
  token <- requestHeaders.header "Authorization" >>= stripPrefix (Pattern "Bearer ")
    # note { refused: "log in first and send the token as Authorization: Bearer <token>" }
  verifyJWT @Claims sessions.verifier { audience } (Token token)
    <#> signedInUser
    # handleErrors
        { invalidToken: \_ -> refuse "that session token isn't valid"
        , tokenExpired: \_ -> refuse "that session has expired; log in again"
        , tokenNotYetValid: \_ -> refuse "that session token isn't valid yet"
        , wrongAudience: \_ -> refuse "that session token is for another service"
        , wrongIssuer: \_ -> refuse "that session token is from another issuer"
        }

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
