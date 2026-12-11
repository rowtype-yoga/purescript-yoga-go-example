-- | What the service does with posts: publish a draft, find a post, list an author's posts and
-- | the newest ones.
module App.Posts.Service
  ( TITLE_MISSING
  , TITLE_TOO_LONG
  , POST_NOT_FOUND
  , NOT_THE_AUTHOR
  , publish
  , deletePost
  , findPost
  , postsBy
  , newestPosts
  , longestTitle
  ) where

import Mog.Prelude

import App.Infrastructure.Clock (CLOCK)
import App.Posts.Log (logPostDeleted, logPostPublished)
import App.Posts.Repository (POSTS)
import App.Posts.Types (Draft, Post, PostId, Title(..), publishedAtOf)
import App.Users.Types (UserId)
import Data.String as String

type TITLE_MISSING r = (titleMissing :: Unit | r)

type TITLE_TOO_LONG r = (titleTooLong :: Int | r)

type POST_NOT_FOUND r = (postNotFound :: PostId | r)

type NOT_THE_AUTHOR r = (notTheAuthor :: PostId | r)

-- | Titles longer than this don't fit the front page.
longestTitle :: Int
longestTitle = 120

publish :: forall r err. Draft -> Mog { | POSTS + CLOCK + LOGGER + GO_CONTEXT + r } (TITLE_MISSING + TITLE_TOO_LONG + err) Post
publish { author, title, body } = withSpan "publish post" { author } $ withLogFields { author } do
  checkTitle title
  { posts, clock } <- ask
  publishedAt <- clock.now # mog <#> publishedAtOf
  post <- posts.insert { author, title, body, publishedAt } # mog
  logPostPublished post
  increment postsPublished {}
  pure post

-- | Takes a post down. Only its author may.
deletePost :: forall r err. UserId -> PostId -> Mog { | POSTS + LOGGER + GO_CONTEXT + r } (POST_NOT_FOUND + NOT_THE_AUTHOR + err) Unit
deletePost someone id = withSpan "delete post" { post: id } do
  post <- findPost id
  throwUnless { notTheAuthor: id } (post.author == someone)
  { posts } <- ask
  posts.delete id # mog
  logPostDeleted post

findPost :: forall r err. PostId -> Mog { | POSTS + r } (POST_NOT_FOUND + err) Post
findPost id = do
  { posts } <- ask
  posts.findById id # mog >>= note { postNotFound: id }

postsBy :: forall r err. UserId -> Mog { | POSTS + r } err (Array Post)
postsBy author = do
  { posts } <- ask
  posts.byAuthor author # mog

-- | The posts published last, newest first, at most a page of them.
newestPosts :: forall r err. Mog { | POSTS + r } err (Array Post)
newestPosts = do
  { posts } <- ask
  posts.latest postsPerList # mog

-- | How many posts a list answers with.
postsPerList :: Int
postsPerList = 50

checkTitle :: forall ctx err. Title -> Mog ctx (TITLE_MISSING + TITLE_TOO_LONG + err) Unit
checkTitle (Title title) = do
  throwWhen { titleMissing: unit } (String.null (String.trim title))
  throwWhen { titleTooLong: String.length title } (String.length title > longestTitle)

postsPublished :: Counter ()
postsPublished = counter @"posts.published" "Posts that went out"
