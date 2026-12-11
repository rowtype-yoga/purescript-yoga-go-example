-- | What the post functions write to the log.
module App.Posts.Log
  ( logPostPublished
  , logPostDeleted
  ) where

import Mog.Prelude

import App.Posts.Types (Post)

logPostPublished :: forall r err. Post -> Mog { | LOGGER + GO_CONTEXT + r } err Unit
logPostPublished post = logInfo "post published" { post: post.id, title: post.title }

logPostDeleted :: forall r err. Post -> Mog { | LOGGER + GO_CONTEXT + r } err Unit
logPostDeleted post = logInfo "post deleted" { post: post.id, author: post.author }

