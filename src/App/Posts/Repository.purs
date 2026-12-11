-- | Where posts are kept, as a record of functions: SQLite in the service, memory in the tests.
module App.Posts.Repository
  ( PostRepository
  , POSTS
  , sqlitePostRepository
  , inMemoryPostRepository
  ) where

import Mog.Prelude

import App.Infrastructure.Database (Database)
import App.Posts.Types (Body, Post, PostId(..), PublishedAt, Title)
import App.Users.Types (UserId)
import Data.Array as Array
import Effect.Exception (error)
import Effect.Ref as Ref
import Go.Database.SQL.Typed (executeMutation, executeSql, executeSqlOne)
import Go.IO (throwIO)
import Yoga.SQL.Types (arg, sql, (^))

type PostRepository =
  { findById :: PostId -> IO (Maybe Post)
  , byAuthor :: UserId -> IO (Array Post)
  , insert :: { author :: UserId, title :: Title, body :: Body, publishedAt :: PublishedAt } -> IO Post
  , latest :: Int -> IO (Array Post)
  , delete :: PostId -> IO Unit
  }

type POSTS r = (posts :: PostRepository | r)

sqlitePostRepository :: Database -> PostRepository
sqlitePostRepository database =
  { findById: \id -> executeSqlOne @_ @Post byId { id } database >>= orThrow
  , byAuthor: \author -> executeSql @_ @Post byAuthor { author } database >>= orThrow
  , insert: \draft ->
      executeSqlOne @_ @Post inserted draft database
        >>= orThrow
        >>= maybe (throwIO (error "INSERT … RETURNING returned no row")) pure
  , latest: \limit -> executeSql @_ @Post newestFirst { limit } database >>= orThrow
  , delete: \id -> executeMutation deleted { id } database >>= orThrow # void
  }
  where
  columns = "id, author, title, body, published_at AS publishedAt"
  newestFirst = sql (("SELECT " <> columns <> " FROM posts ORDER BY published_at DESC, id DESC LIMIT ") ^ arg @Int @"limit")
  byId = sql (("SELECT " <> columns <> " FROM posts WHERE id = ") ^ arg @PostId @"id")
  deleted = sql ("DELETE FROM posts WHERE id = " ^ arg @PostId @"id")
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
    , latest: \limit -> Ref.read stored <#> Array.reverse >>> Array.take limit # liftEffect
    , delete: \id -> Ref.modify_ (Array.filter (\post -> post.id /= id)) stored # liftEffect
    }

orThrow :: forall problem a. Show problem => Either problem a -> IO a
orThrow = either (throwIO <<< error <<< show) pure
