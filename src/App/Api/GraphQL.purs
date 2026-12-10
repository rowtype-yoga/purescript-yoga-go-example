-- | The GraphQL API, on the same server as the REST routes: users and their posts, read through
-- | the same services, so the rules and the logs are the same whichever way a client asks.
-- |
-- |   { user(id: 1) { displayName posts { title } } }
module App.Api.GraphQL
  ( GraphQLContext
  , schema
  ) where

import Prelude

import App.Infrastructure.Clock (Clock)
import App.Posts.Repository (PostRepository)
import App.Posts.Service as Posts
import App.Posts.Types (Body(..), Post, PostId(..), Title(..))
import App.Users.Repository (UserRepository)
import App.Users.Service as Users
import App.Users.Types (DisplayName(..), User, UserId(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype, un)
import Effect.Ref (Ref)
import Go.IO.Context (Context)
import Go.Log.Slog (Logger)
import Mog (Mog, catch)
import Prospero (class IsGql, GraphQL, Object)
import Prospero.RootResolver (mkGraphQL)

-- | What the resolvers take from the service's context.
type GraphQLContext = (users :: UserRepository, posts :: PostRepository, clock :: Clock, logger :: Logger)

type Resolver = Mog { goContext :: Ref Context | GraphQLContext } (wrongArgumentType :: String)

newtype UserObject = UserObject { id :: Int, displayName :: String, posts :: Resolver (Array PostObject) }

derive instance Newtype UserObject _
instance IsGql Object "User" UserObject

newtype PostObject = PostObject { id :: Int, author :: Int, title :: String, body :: String }

derive instance Newtype PostObject _
instance IsGql Object "Post" PostObject

schema :: forall gql. GraphQL Resolver gql
schema = mkGraphQL queries
  where
  queries :: { user :: { id :: Int } -> Resolver (Maybe UserObject), post :: { id :: Int } -> Resolver (Maybe PostObject) }
  queries =
    { user: \{ id } -> Users.findUser (UserId id) <#> Just <<< userObject # catch @"userNotFound" \_ -> pure Nothing
    , post: \{ id } -> Posts.findPost (PostId id) <#> Just <<< postObject # catch @"postNotFound" \_ -> pure Nothing
    }

userObject :: User -> UserObject
userObject user = UserObject
  { id: un UserId user.id
  , displayName: un DisplayName user.displayName
  , posts: Posts.postsBy user.id <#> map postObject
  }

postObject :: Post -> PostObject
postObject post = PostObject
  { id: un PostId post.id
  , author: un UserId post.author
  , title: un Title post.title
  , body: un Body post.body
  }
