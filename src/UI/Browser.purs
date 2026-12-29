-- | The few browser facilities not covered by the web-* packages.
module UI.Browser where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Nullable (Nullable)
import Effect (Effect)

foreign import every :: Int -> Effect Unit -> Effect Unit

-- | Runs when the page is hidden, shown or closed, with whether it is hidden.
foreign import onVisibility :: (Boolean -> Effect Unit) -> Effect Unit

-- | The `data-pile` code of the pile drawn at a viewport position.
foreign import pileAt :: Int -> Int -> Effect (Nullable Int)

foreign import focusFirst :: String -> Effect Unit

foreign import formatDate :: Number -> String

-- | Send a board to the solver worker, replacing any search under way. The
-- | reply is null if the worker fails.
foreign import askSolver :: Json -> (Nullable Json -> Effect Unit) -> Effect Unit

foreign import cancelSolver :: Effect Unit
