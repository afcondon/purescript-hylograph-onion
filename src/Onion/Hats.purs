-- | HATS bridge for watercolour rendering.
-- |
-- | Converts pre-computed watercolour geometry into HATS Trees that compose
-- | with the rest of the Hylograph visualization system. Supports solid
-- | colour fills, gradient fills, and radial fade effects.
-- |
-- | Usage pattern:
-- |   1. Pre-compute blobs at initialization with `mkBlob`
-- |   2. Position them in the scene with Group + transform
-- |   3. The inner Path elements are stable across ticks (keyed by index)
-- |
-- | Example:
-- | ```purescript
-- | import Onion.Hats as OH
-- | import Onion.Shape (ellipseBlob)
-- |
-- | -- Pre-compute once:
-- | let shape = (ellipseBlob { x: 0.0, y: 0.0 } 60.0 50.0 0.25 12 seed).polygon
-- |     { blob, seed: s' } = OH.mkBlob defaultWatercolour seed shape
-- |
-- | -- Render (each tick):
-- | elem Defs [] [ OH.radialFade "my-grad" "#c25a3c" ]
-- | <> elem Group
-- |      [ thunkedStr "transform" ("translate(" <> show cx <> "," <> show cy <> ")") ]
-- |      [ OH.blobTreeGrad "my-blob" "url(#my-grad)" blob ]
-- | ```
module Onion.Hats
  ( -- Pre-computed blob
    Blob
  , mkBlob
  , mkBlobHobbs
    -- Tree constructors
  , blobTree
  , blobTreeGrad
    -- The variant join, for callers who need their own template
    --
    -- `blobTree` renders a blob as a keyed join over its variants, which is
    -- what makes an animated reveal possible: transition the join's enter
    -- phase and the layers arrive in deposition order, the way a brush lays
    -- pigment down. A caller doing that needs its own template (to attach a
    -- GUPSpec), so it needs these two — they were internal until the first
    -- consumer tried to animate a wash and found the door shut.
  , IndexedVariant
  , indexedVariants
  , variantKey
    -- Gradient helpers
  , radialFade
  , radialFadeCustom
  , linearTwoColor
  ) where

import Prelude

import Data.Array as Array
import Data.Int (toNumber) as Int
import Hylograph.HATS (Tree, elem, forEach, staticStr)
import Hylograph.HATS.Friendly as F
import Hylograph.Internal.Element.Types (ElementType(..))
import Onion.PathData (pathDataClosed)
import Onion.Watercolour (WatercolourConfig, HobbsConfig, Polygon, watercolourBlob, watercolourBlobHobbs)
import Onion.Prng (Seed)

-- =============================================================================
-- Blob type (pre-computed geometry)
-- =============================================================================

-- | Pre-computed watercolour geometry.
-- | Compute this once (at initialization or when data changes), then
-- | reference it in HATS trees. The `opacity` field is `1.0 / layers`
-- | so variants stack to full saturation.
type Blob =
  { variants :: Array Polygon
  , opacity  :: Number
  }

-- | Pre-compute watercolour blob geometry.
mkBlob :: WatercolourConfig -> Seed -> Polygon -> { blob :: Blob, seed :: Seed }
mkBlob cfg seed shape =
  let wc = watercolourBlob cfg seed shape
  in { blob: { variants: wc.variants, opacity: 1.0 / Int.toNumber cfg.layers }
     , seed: wc.seed
     }

-- | Pre-compute using the two-stage Hobbs method (opaque center, soft edges).
mkBlobHobbs :: HobbsConfig -> Seed -> Polygon -> { blob :: Blob, seed :: Seed }
mkBlobHobbs cfg seed shape =
  let wc = watercolourBlobHobbs cfg seed shape
  in { blob: { variants: wc.variants, opacity: 1.0 / Int.toNumber cfg.layers }
     , seed: wc.seed
     }

-- =============================================================================
-- Tree constructors
-- =============================================================================

type IndexedVariant = { idx :: Int, poly :: Polygon }

indexedVariants :: Array Polygon -> Array IndexedVariant
indexedVariants = Array.mapWithIndex \i v -> { idx: i, poly: v }

variantKey :: IndexedVariant -> String
variantKey v = show v.idx

-- | Render a pre-computed blob as a stack of Path elements with a solid colour.
-- | Geometry is centered at origin — wrap in a Group with `transform` to position.
blobTree :: String -> String -> Blob -> Tree
blobTree name color blob =
  forEach name Path (indexedVariants blob.variants) variantKey \v ->
    elem Path
      [ F.d (pathDataClosed v.poly)
      , F.fill color
      , F.fillOpacity (show blob.opacity)
      , staticStr "stroke" "none"
      ]
      []

-- | Render a pre-computed blob with a gradient fill reference.
-- | The gradient must be defined separately in a `Defs` element
-- | (see `radialFade`, `linearTwoColor`).
blobTreeGrad :: String -> String -> Blob -> Tree
blobTreeGrad name gradRef blob =
  forEach name Path (indexedVariants blob.variants) variantKey \v ->
    elem Path
      [ F.d (pathDataClosed v.poly)
      , F.fill gradRef
      , F.fillOpacity (show blob.opacity)
      , staticStr "stroke" "none"
      ]
      []

-- =============================================================================
-- Gradient helpers
-- =============================================================================

-- | Radial gradient that fades from opaque center to transparent edge.
-- | Place inside a `Defs` element. Reference with `"url(#" <> gradId <> ")"`.
radialFade :: String -> String -> Tree
radialFade gradId color =
  elem RadialGradient [ F.attr "id" gradId ]
    [ elem Stop [ F.attr "offset" "0%", F.attr "stop-color" color, F.attr "stop-opacity" "1" ] []
    , elem Stop [ F.attr "offset" "100%", F.attr "stop-color" color, F.attr "stop-opacity" "0" ] []
    ]

-- | Radial gradient with custom stops.
radialFadeCustom :: String -> Array { offset :: String, color :: String, opacity :: String } -> Tree
radialFadeCustom gradId stops =
  elem RadialGradient [ F.attr "id" gradId ]
    (map (\s -> elem Stop
      [ F.attr "offset" s.offset
      , F.attr "stop-color" s.color
      , F.attr "stop-opacity" s.opacity
      ] []) stops)

-- | Linear gradient between two colours.
-- | Place inside a `Defs` element.
linearTwoColor :: String -> String -> String -> Tree
linearTwoColor gradId color1 color2 =
  elem LinearGradient [ F.attr "id" gradId ]
    [ elem Stop [ F.attr "offset" "0%", F.attr "stop-color" color1 ] []
    , elem Stop [ F.attr "offset" "100%", F.attr "stop-color" color2 ] []
    ]
