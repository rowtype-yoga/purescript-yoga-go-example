-- | The GraphQL API, on the same server as the REST routes: users and their posts, read through
-- | the same services, so the rules and the logs are the same whichever way a client asks.
-- |
-- |   { users { displayName posts { title } } }
-- |   { posts { title author { displayName } } }
-- |   { user(id: 1) { displayName posts { title } } }
module App.Api.GraphQL
  ( GraphQLContext
  , schema
  ) where

import Mog.Prelude

import App.Infrastructure.Clock (CLOCK)
import App.Posts.Repository (POSTS)
import App.Posts.Service as Posts
import App.Posts.Types (Body, Post, PostId, Title)
import App.Users.Repository (USERS)
import App.Users.Service as Users
import App.Users.Types (DisplayName, User, UserId)
import Prospero (class IsGql, GraphQL, Object)
import Prospero.RootResolver (mkGraphQL)

-- | What the resolvers take from the service's context.
type GraphQLContext = USERS + POSTS + CLOCK + LOGGER + ()

type Resolver = Mog { | GO_CONTEXT + GraphQLContext } (wrongArgumentType :: String)

newtype UserObject = UserObject { id :: UserId, displayName :: DisplayName, posts :: Resolver (Array PostObject) }

derive instance Newtype UserObject _
instance IsGql Object "User" UserObject

newtype PostObject = PostObject { id :: PostId, author :: Resolver (Maybe UserObject), title :: Title, body :: Body }

derive instance Newtype PostObject _
instance IsGql Object "Post" PostObject

schema :: forall gql. GraphQL Resolver gql
schema = mkGraphQL queries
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
