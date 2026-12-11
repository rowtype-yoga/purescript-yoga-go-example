-- | Where posts are kept, as a record of functions: SQLite in the service, memory in the tests.
module App.Posts.Repository
  ( PostRepository
  , sqlitePostRepository
  , inMemoryPostRepository
  ) where

import Prelude

import App.Infrastructure.Database (Database)
import App.Posts.Types (Body, Post, PostId(..), PublishedAt, Title)
import App.Users.Types (UserId)
import Data.Array as Array
import Data.Either (Either, either)
import Data.Maybe (Maybe, maybe)
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Ref as Ref
import Go.Database.SQL.Typed (executeSql, executeSqlOne)
import Go.IO (IO, throwIO)
import Yoga.SQL.Types (arg, sql, (^))

type PostRepository =
  { findById :: PostId -> IO (Maybe Post)
  , byAuthor :: UserId -> IO (Array Post)
  , insert :: { author :: UserId, title :: Title, body :: Body, publishedAt :: PublishedAt } -> IO Post
  }

sqlitePostRepository :: Database -> PostRepository
sqlitePostRepository database =
  { findById: \id -> executeSqlOne @_ @Post byId { id } database >>= orThrow
  , byAuthor: \author -> executeSql @_ @Post byAuthor { author } database >>= orThrow
  , insert: \draft ->
      executeSqlOne @_ @Post inserted draft database
        >>= orThrow
        >>= maybe (throwIO (error "INSERT … RETURNING returned no row")) pure
  }
  where
  columns = "id, author, title, body, published_at AS publishedAt"
  byId = sql (("SELECT " <> columns <> " FROM posts WHERE id = ") ^ arg @PostId @"id")
  byAuthor = sql (("SELECT " <> columns <> " FROM posts WHERE author = ") ^ arg @UserId @"author" ^ " ORDER BY published_at DESC")
  inserted = sql
    ( "INSERT INTO posts (author, title, body, published_at) VALUES (" ^ arg @UserId @"author" ^ ", " ^ arg @Title @"title" ^ ", " ^ arg @Body @"body" ^ ", " ^ arg @PublishedAt @"publishedAt"
        ^ (") RETURNING " <> columns)
    )

inMemoryPostRepository :: Effect PostRepository
inMemoryPostRepository = do
  stored <- Ref.new []
  pure
    { findById: \id -> Ref.read stored <#> Array.find (\post -> post.id == id) # liftEffect
    , byAuthor: \author -> Ref.read stored <#> Array.filter (\post -> post.author == author) >>> Array.reverse # liftEffect
    , insert: \{ author, title, body, publishedAt } -> liftEffect do
        existing <- Ref.read stored
        let post = { id: PostId (Array.length existing + 1), author, title, body, publishedAt }
        Ref.write (Array.snoc existing post) stored
        pure post
    }

orThrow :: forall problem a. Show problem => Either problem a -> IO a
orThrow = either (throwIO <<< error <<< show) pure
