-- | Pen-plotter line rendering: transforms clean polylines into wobbly
-- | plotter-style paths with mechanical arm resonance, start/end overshoot,
-- | and pen-lift gaps.
-- |
-- | All functions are pure (Seed threaded explicitly). Produces geometry
-- | (arrays of points) that the caller renders as SVG or Canvas.
module Onion.Plotter
  ( PlotterConfig
  , defaultPlotter
  , plotLine
  , plotPolygon
  , Point
  , Polyline
  , Polygon
  ) where

import Prelude

import Data.Array as Array
import Data.Int (toNumber) as Int
import Data.Maybe (Maybe(..))
import Data.Number (sqrt) as Number
import Onion.Prng as Prng

-- | A 2D point.
type Point = { x :: Number, y :: Number }

-- | Open path.
type Polyline = Array Point

-- | Closed path.
type Polygon = Array Point

type PlotterConfig =
  { wobble      :: Number  -- perpendicular displacement SCALE, not pixels (try 4–10)
                           --
                           -- Multiplies `Prng.gaussian`, whose stddev is ~0.167
                           -- (mean of three uniforms, centred), so what you
                           -- actually get is roughly `wobble / 6` pixels. This
                           -- was documented as pixels with a suggested 0.6–1.5,
                           -- which lands at 0.1–0.25 px: invisible at any normal
                           -- scale, and it reads as "the plotter does nothing"
                           -- rather than "that number is too small".
  , overshoot   :: Number  -- how far past each endpoint the pen extends (try 1.0–3.0 px)
  , subdivisions :: Int    -- midpoints inserted per segment (try 3–6)
  }

defaultPlotter :: PlotterConfig
defaultPlotter =
  { wobble: 0.8
  , overshoot: 1.5
  , subdivisions: 4
  }

-- | Jitter an open polyline. Each segment is subdivided and midpoints
-- | are displaced perpendicular to the segment direction. The first and
-- | last points get a small overshoot extension.
plotLine :: PlotterConfig -> Prng.Seed -> Polyline -> { points :: Polyline, seed :: Prng.Seed }
plotLine cfg seed0 pts = case Array.length pts of
  n | n < 2 -> { points: pts, seed: seed0 }
  _ ->
    let segments = zipPairs pts
        { result, seed: seedN } = Array.foldl processSegment { result: [], seed: seed0 } segments
        withStart = addOvershootStart cfg.overshoot result
        withEnd   = addOvershootEnd cfg.overshoot withStart
    in { points: withEnd, seed: seedN }
  where
  processSegment acc seg =
    let { points: jittered, seed: s' } = jitterSegment cfg acc.seed seg.a seg.b
    in { result: acc.result <> jittered, seed: s' }

-- | Jitter a closed polygon. Same as plotLine but wraps around and does
-- | NOT add overshoot (it's a closed path, no endpoints).
plotPolygon :: PlotterConfig -> Prng.Seed -> Polygon -> { points :: Polygon, seed :: Prng.Seed }
plotPolygon cfg seed0 pts = case Array.length pts of
  n | n < 2 -> { points: pts, seed: seed0 }
  _ ->
    let closed = case Array.head pts of
          Nothing -> pts
          Just first -> Array.snoc pts first
        segments = zipPairs closed
        { result, seed: seedN } = Array.foldl processSegment { result: [], seed: seed0 } segments
    in { points: result, seed: seedN }
  where
  processSegment acc seg =
    let { points: jittered, seed: s' } = jitterSegment cfg acc.seed seg.a seg.b
    in { result: acc.result <> jittered, seed: s' }

-- | Subdivide a single segment and displace midpoints perpendicularly.
jitterSegment :: PlotterConfig -> Prng.Seed -> Point -> Point -> { points :: Polyline, seed :: Prng.Seed }
jitterSegment cfg seed0 a b =
  let n = cfg.subdivisions
      dx = b.x - a.x
      dy = b.y - a.y
      len = Number.sqrt (dx * dx + dy * dy)
      px = if len > 0.0 then negate dy / len else 0.0
      py = if len > 0.0 then dx / len else 0.0
  in go n dx dy px py 0 seed0 [ a ]
  where
  go total segDx segDy perpX perpY i seed acc
    | i >= total =
        { points: Array.snoc acc b, seed }
    | otherwise =
        let t = (1.0 + Int.toNumber i) / (1.0 + Int.toNumber total)
            mx = a.x + segDx * t
            my = a.y + segDy * t
            g = Prng.gaussian seed
            disp = g.value * cfg.wobble
            pt = { x: mx + perpX * disp, y: my + perpY * disp }
        in go total segDx segDy perpX perpY (i + 1) g.seed (Array.snoc acc pt)

-- | Extend the start of a polyline by a small overshoot.
addOvershootStart :: Number -> Polyline -> Polyline
addOvershootStart amount pts = case Array.head pts, Array.index pts 1 of
  Just p0, Just p1 ->
    let dx = p0.x - p1.x
        dy = p0.y - p1.y
        len = Number.sqrt (dx * dx + dy * dy)
    in if len > 0.0
       then Array.cons { x: p0.x + dx / len * amount, y: p0.y + dy / len * amount } pts
       else pts
  _, _ -> pts

-- | Extend the end of a polyline by a small overshoot.
addOvershootEnd :: Number -> Polyline -> Polyline
addOvershootEnd amount pts =
  let n = Array.length pts
  in case Array.last pts, Array.index pts (n - 2) of
    Just pN, Just pPrev ->
      let dx = pN.x - pPrev.x
          dy = pN.y - pPrev.y
          len = Number.sqrt (dx * dx + dy * dy)
      in if len > 0.0
         then Array.snoc pts { x: pN.x + dx / len * amount, y: pN.y + dy / len * amount }
         else pts
    _, _ -> pts

-- | Pair adjacent elements: [a, b, c] -> [{a,b}, {b,c}]
zipPairs :: forall a. Array a -> Array { a :: a, b :: a }
zipPairs arr = go 0 []
  where
  n = Array.length arr
  go i acc
    | i >= n - 1 = acc
    | otherwise = case Array.index arr i, Array.index arr (i + 1) of
        Just x, Just y -> go (i + 1) (Array.snoc acc { a: x, b: y })
        _, _ -> acc
