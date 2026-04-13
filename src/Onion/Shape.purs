-- | Pure shape generators for watercolour base polygons.
-- |
-- | Regular polygons, stars, amorphous blobs, and rotation. All pure,
-- | deterministic, no FFI.
module Onion.Shape
  ( Point
  , Polygon
  , regularPolygon
  , starShape
  , ellipseBlob
  , rotateAround
  ) where

import Prelude

import Data.Array as Array
import Data.Int (toNumber) as Int
import Data.Number (pi, sin, cos) as Number

type Point = { x :: Number, y :: Number }
type Polygon = Array Point

regularPolygon :: Number -> Number -> Number -> Int -> Polygon
regularPolygon cx cy r n =
  Array.range 0 (n - 1) <#> \i ->
    let angle = 2.0 * Number.pi * Int.toNumber i / Int.toNumber n - Number.pi / 2.0
    in { x: cx + r * Number.cos angle, y: cy + r * Number.sin angle }

starShape :: Number -> Number -> Number -> Number -> Int -> Polygon
starShape cx cy rOuter rInner points =
  Array.range 0 (points * 2 - 1) <#> \i ->
    let angle = 2.0 * Number.pi * Int.toNumber i / Int.toNumber (points * 2) - Number.pi / 2.0
        r = if i `mod` 2 == 0 then rOuter else rInner
    in { x: cx + r * Number.cos angle, y: cy + r * Number.sin angle }

ellipseBlob :: { x :: Number, y :: Number } -> Number -> Number -> Number -> Int -> Int
            -> { polygon :: Polygon, seed :: Int }
ellipseBlob ctr rx ry wobble nPoints seed0 =
  let p1v = phaseFromSeed seed0
      p2v = phaseFromSeed (seed0 + 7919)
      p3v = phaseFromSeed (seed0 + 104729)
      polygon = Array.range 0 (nPoints - 1) <#> \i ->
        let angle = 2.0 * Number.pi * Int.toNumber i / Int.toNumber nPoints
            perturbation = 1.0
              + wobble * 0.5 * Number.sin (2.0 * angle + p1v)
              + wobble * 0.3 * Number.sin (3.0 * angle + p2v)
              + wobble * 0.2 * Number.sin (5.0 * angle + p3v)
        in { x: ctr.x + rx * perturbation * Number.cos angle
           , y: ctr.y + ry * perturbation * Number.sin angle
           }
  in { polygon, seed: seed0 + 317 }
  where
  phaseFromSeed s =
    let s' = (s * 1103515245 + 12345) `mod` 2147483647
        a = if s' < 0 then -s' else s'
    in Int.toNumber a / 2147483647.0 * 2.0 * Number.pi

rotateAround :: Number -> Number -> Number -> Polygon -> Polygon
rotateAround cx cy angle pts = pts <#> \p ->
  let dx = p.x - cx
      dy = p.y - cy
      cosA = Number.cos angle
      sinA = Number.sin angle
  in { x: cx + dx * cosA - dy * sinA, y: cy + dx * sinA + dy * cosA }
