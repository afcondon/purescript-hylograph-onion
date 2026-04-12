-- | Interactive watercolour playground.
-- |
-- | The heavy lifting (simulation loop, shape generation, DOM manipulation)
-- | lives in Playground.js since it's tightly coupled to requestAnimationFrame
-- | and imperative DOM events. This module is just the PureScript entry point.
module Demo.Playground where

import Prelude
import Effect (Effect)

foreign import initPlayground :: Effect Unit
