module UI.Celebration (celebrate) where

import Prelude

import Effect (Effect)

-- | Bounce the finished cards off the foundations and across the page, then
-- | run the given effect. A click or a key press skips to the end, and nothing
-- | is shown to people who prefer reduced motion.
foreign import celebrate :: Effect Unit -> Effect Unit
