-- | Keeping a lit line in view without jumping around when it already is.
module SideBySide.Scroll (Viewport, scrollFor) where

import Prelude

import CodeMirror.View (Pixels(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (un)

type Viewport = { lineTop :: Pixels, scrollTop :: Pixels, height :: Pixels }

-- | The new scroll position that shows the line a third of the way down, or nothing when it's visible.
scrollFor :: Viewport -> Maybe Pixels
scrollFor { lineTop, scrollTop, height } =
  if visible then Nothing else Just (max zero (lineTop - third))
  where
  visible = scrollTop <= lineTop && lineTop <= scrollTop + height - bottomMargin
  bottomMargin = Pixels 30.0
  third = Pixels (un Pixels height / 3.0)
