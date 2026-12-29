module Worker where

import Prelude

import Data.Argonaut.Core (Json, jsonNull)
import Data.Maybe (maybe)
import Effect (Effect)
import FreeCell.Codec (decodeBoard, encodeOutcome)
import FreeCell.Solver (solve)

foreign import serve :: (Json -> Json) -> Effect Unit

-- | Positions to examine before settling for a best guess; a few seconds.
budget :: Int
budget = 100000

main :: Effect Unit
main = serve \request -> maybe jsonNull (encodeOutcome <<< solve budget) (decodeBoard request)
