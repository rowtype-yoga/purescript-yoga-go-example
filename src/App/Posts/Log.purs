-- | What the post functions write to the log.
module App.Posts.Log
  ( logPostPublished
  ) where

import Prelude

import App.Posts.Types (Post)
import Effect.Ref (Ref)
import Go.IO.Context (Context)
import Go.Log.Slog (Logger)
import Mog (Mog)
import Mog.Slog (logInfo)

logPostPublished :: forall r err. Post -> Mog { logger :: Logger, goContext :: Ref Context | r } err Unit
logPostPublished post = logInfo "post published" { post: post.id, title: post.title }
