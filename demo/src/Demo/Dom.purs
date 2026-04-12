-- | Minimal DOM FFI for the demo pages.
-- | This is the ONLY module with FFI in the demo — all other modules
-- | are pure PureScript.
module Demo.Dom
  ( setSvgContent
  , setCellsSvg
  , setCode
  , elementExists
  ) where

import Prelude
import Effect (Effect)

-- | Set innerHTML of a DOM element to an SVG string.
foreign import setSvgContent :: String -> String -> Effect Unit

-- | Set multiple SVG cells into a container element.
foreign import setCellsSvg :: String -> Array String -> Effect Unit

-- | Set text content of a code block element.
foreign import setCode :: String -> String -> Effect Unit

-- | Check whether a DOM element exists by id.
foreign import elementExists :: String -> Effect Boolean
