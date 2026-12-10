-- | What the service does with posts: publish a draft, find a post, list an author's posts.
module App.Posts.Service
  ( PostsContext
  , publish
  , findPost
  , postsBy
  , longestTitle
  ) where

import Prelude

import App.Infrastructure.Clock (Clock)
import App.Posts.Log (logPostPublished)
import App.Posts.Repository (PostRepository)
import App.Posts.Types (Draft, Post, PostId, PublishedAt(..), Title(..))
import App.Users.Types (UserId)
import Data.DateTime.Instant (unInstant)
import Data.Maybe (maybe)
import Data.Newtype (un)
import Data.String as String
import Data.Time.Duration (Milliseconds(..))
import Effect.Ref (Ref)
import Go.IO.Context (Context)
import Go.Log.Slog (Logger)
import Go.OTel.Metric (Counter, counter, increment)
import Go.OTel.Trace (withSpan)
import Mog (Mog, ask, liftEffect, liftIO, throw)
import Mog.Slog (withLogFields)

-- | What the post functions need: the repository, the clock, a logger and the Go context.
type PostsContext r = { posts :: PostRepository, clock :: Clock, logger :: Logger, goContext :: Ref Context | r }

-- | Titles longer than this don't fit the front page.
longestTitle :: Int
longestTitle = 120

publish :: forall r err. Draft -> Mog (PostsContext r) (titleMissing :: Unit, titleTooLong :: Int | err) Post
publish { author, title, body } = withSpan "publish post" { author } $ withLogFields { author } do
  checkTitle title
  { posts, clock } <- ask
  publishedAt <- clock.now # liftEffect <#> publishedAtOf
  post <- posts.insert { author, title, body, publishedAt } # liftIO
  logPostPublished post
  increment postsPublished {}
  pure post
  where
  publishedAtOf instant = PublishedAt (un Milliseconds (unInstant instant))

findPost :: forall r err. PostId -> Mog (PostsContext r) (postNotFound :: PostId | err) Post
findPost id = do
  { posts } <- ask
  posts.findById id # liftIO >>= maybe (throw @"postNotFound" id) pure

postsBy :: forall r err. UserId -> Mog (PostsContext r) err (Array Post)
postsBy author = do
  { posts } <- ask
  posts.byAuthor author # liftIO

checkTitle :: forall ctx err. Title -> Mog ctx (titleMissing :: Unit, titleTooLong :: Int | err) Unit
checkTitle (Title title)
  | String.null (String.trim title) = throw @"titleMissing" unit
  | String.length title > longestTitle = throw @"titleTooLong" (String.length title)
  | otherwise = pure unit

postsPublished :: Counter ()
postsPublished = counter @"posts.published" "Posts that went out"
