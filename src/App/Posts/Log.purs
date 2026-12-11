-- | What the post functions write to the log.
module App.Posts.Log
  ( logPostPublished
  ) where

import Mog.Prelude

import App.Posts.Types (Post)

logPostPublished :: forall r err. Post -> Mog { | LOGGER + GO_CONTEXT + r } err Unit
logPostPublished post = logInfo "post published" { post: post.id, title: post.title }
