-- | Watercolour rendering via the Tyler Hobbs polygon-deform-and-stack method.
-- |
-- | A watercolour "blob" is a base polygon deformed recursively (edge
-- | midpoints displaced perpendicular to the edge direction) and then
-- | stacked N times at low opacity. The overlapping variants create soft
-- | edges and natural-looking rim pooling without any pixel-level
-- | simulation.
-- |
-- | All functions are pure (Seed threaded explicitly). Produces geometry
-- | (arrays of polygons) that the caller renders as SVG paths with low
-- | fill-opacity.
module Onion.Watercolour
  ( WatercolourConfig
  , HobbsConfig
  , defaultWatercolour
  , defaultHobbs
  , watercolourBlob
  , watercolourBlobHobbs
  , watercolourBlobVarEdge
  , watercolourInterleaved
  , subdivideAndDisplace
  , subdivideVarEdge
  , assignEdgeVariance
  , EdgePoly
  , Point
  , Polygon
  ) where

import Prelude

import Data.Array as Array
import Data.Int (toNumber) as Int
import Data.Maybe (Maybe(..))
import Data.Number (sqrt) as Number
import Onion.Prng as Prng

type Point = { x :: Number, y :: Number }
type Polygon = Array Point

type WatercolourConfig =
  { layers       :: Int     -- overlapping variants to stack (try 15–30)
  , depth        :: Int     -- subdivision iterations per variant (try 4–6)
  , displacement :: Number  -- perpendicular noise scale relative to edge length (try 0.1–0.25)
  }

defaultWatercolour :: WatercolourConfig
defaultWatercolour =
  { layers: 20
  , depth: 5
  , displacement: 0.15
  }

-- | Generate the full stack of deformed polygon variants for one blob.
-- | Each variant starts from the same base polygon but uses a different
-- | noise seed, so the deformations are independent. The caller renders
-- | each with a low fill-opacity (e.g. 0.04) and the same fill colour.
watercolourBlob :: WatercolourConfig -> Prng.Seed -> Polygon -> { variants :: Array Polygon, seed :: Prng.Seed }
watercolourBlob cfg seed0 base =
  go 0 seed0 []
  where
  go i seed acc
    | i >= cfg.layers = { variants: acc, seed }
    | otherwise =
        let { polygon: variant, seed: s' } = deformN cfg.depth cfg.displacement seed base
        in go (i + 1) s' (Array.snoc acc variant)

-- | Apply N rounds of subdivision and displacement to a polygon.
deformN :: Int -> Number -> Prng.Seed -> Polygon -> { polygon :: Polygon, seed :: Prng.Seed }
deformN depth disp seed0 poly =
  go 0 seed0 poly
  where
  -- Reduce displacement at deeper levels so the shape doesn't explode.
  -- Each iteration gets 75% of the previous displacement.
  go d seed p
    | d >= depth = { polygon: p, seed }
    | otherwise =
        let scale = disp * pow 0.75 (Int.toNumber d)
            { polygon: p', seed: s' } = subdivideAndDisplace scale seed p
        in go (d + 1) s' p'

-- | One pass of edge subdivision with perpendicular displacement.
-- |
-- | For each edge (p1, p2):
-- |   1. Compute the midpoint
-- |   2. Compute the perpendicular direction
-- |   3. Displace the midpoint by `scale * edgeLength * noise`
-- |   4. Insert the displaced midpoint between p1 and p2
-- |
-- | The result has roughly twice as many points as the input.
subdivideAndDisplace :: Number -> Prng.Seed -> Polygon -> { polygon :: Polygon, seed :: Prng.Seed }
subdivideAndDisplace scale seed0 poly = go 0 seed0 []
  where
  n = Array.length poly
  go i seed acc
    | i >= n = { polygon: acc, seed }
    | otherwise =
        let j = (i + 1) `mod` n
        in case Array.index poly i, Array.index poly j of
          Just p1, Just p2 ->
            let dx = p2.x - p1.x
                dy = p2.y - p1.y
                len = Number.sqrt (dx * dx + dy * dy)
                -- Perpendicular direction (normalised)
                px = if len > 0.0 then negate dy / len else 0.0
                py = if len > 0.0 then dx / len else 0.0
                -- Midpoint + displacement
                g = Prng.gaussian seed
                disp = g.value * scale * len
                mid = { x: (p1.x + p2.x) / 2.0 + px * disp
                      , y: (p1.y + p2.y) / 2.0 + py * disp
                      }
            in go (i + 1) g.seed (acc <> [p1, mid])
          _, _ -> go (i + 1) seed acc

-- =============================================================================
-- Two-stage Hobbs method
-- =============================================================================
-- Stage 1: deform the base polygon N times to create a shared "rough shape."
--          All layers share this coarse structure → solid opaque center.
-- Stage 2: deform the rough shape M more times per layer independently.
--          Each layer's fine detail differs → soft wispy edges.
-- Also: no decay on the per-layer fine passes, so rivulet-like protrusions
-- at the edges stay prominent instead of being tamed.

type HobbsConfig =
  { layers          :: Int     -- total layers to stack (try 60–100)
  , baseDepth       :: Int     -- stage-1 passes on the base (try 5–7)
  , baseDisplacement :: Number -- stage-1 displacement scale (try 0.15–0.25)
  , layerDepth      :: Int     -- stage-2 passes per layer (try 3–5)
  , layerDisplacement :: Number -- stage-2 displacement scale (try 0.2–0.4, NO decay)
  }

defaultHobbs :: HobbsConfig
defaultHobbs =
  { layers: 70
  , baseDepth: 6
  , baseDisplacement: 0.18
  , layerDepth: 4
  , layerDisplacement: 0.25
  }

watercolourBlobHobbs :: HobbsConfig -> Prng.Seed -> Polygon
                     -> { variants :: Array Polygon, seed :: Prng.Seed }
watercolourBlobHobbs cfg seed0 base =
  let { polygon: roughShape, seed: s1 } = deformN cfg.baseDepth cfg.baseDisplacement seed0 base
  in goLayers roughShape 0 s1 []
  where
  goLayers rough i seed acc
    | i >= cfg.layers = { variants: acc, seed }
    | otherwise =
        let { polygon: variant, seed: s' } = deformNFlat cfg.layerDepth cfg.layerDisplacement seed rough
        in goLayers rough (i + 1) s' (Array.snoc acc variant)

-- | Deform N times with CONSTANT displacement (no decay). Each round
-- | applies the same scale, so fine-level detail is as aggressive as
-- | coarse-level. This creates the rivulet-like protrusions at edges
-- | that Hobbs' results have.
deformNFlat :: Int -> Number -> Prng.Seed -> Polygon -> { polygon :: Polygon, seed :: Prng.Seed }
deformNFlat depth disp seed0 poly =
  go 0 seed0 poly
  where
  go d seed p
    | d >= depth = { polygon: p, seed }
    | otherwise =
        let { polygon: p', seed: s' } = subdivideAndDisplace disp seed p
        in go (d + 1) s' p'

-- =============================================================================
-- Per-edge variance (Hobbs refinement #1)
-- =============================================================================
-- Each edge carries its own displacement amplitude. High-variance edges
-- become diffuse and soft; low-variance edges stay sharp and defined.
-- Child segments inherit and randomize their parent's variance.

-- | A polygon where each vertex carries a variance weight (0..1).
-- | The variance controls how much that vertex's adjacent edges displace.
type EdgePoly = Array { x :: Number, y :: Number, variance :: Number }

-- | Assign random per-edge variance to a plain polygon. The `spread`
-- | parameter (0..1) controls how varied the variances are: 0 = all
-- | edges the same (equivalent to plain watercolour), 1 = some edges
-- | nearly rigid and others very loose.
assignEdgeVariance :: Number -> Prng.Seed -> Polygon -> { edgePoly :: EdgePoly, seed :: Prng.Seed }
assignEdgeVariance spread seed0 poly =
  go 0 seed0 []
  where
  n = Array.length poly
  go i seed acc
    | i >= n = { edgePoly: acc, seed }
    | otherwise = case Array.index poly i of
        Nothing -> { edgePoly: acc, seed }
        Just p ->
          let r = Prng.next seed
              -- variance ranges from near-0 (crisp edge) to 2.0 (extra diffuse)
              -- spread controls the range: 0 = all edges at 1.0 (uniform)
              -- 1.0 = edges range from 0.05 to 2.0 (very dramatic)
              v = clamp 0.05 2.0 (1.0 + (r.value * 2.0 - 1.0) * spread * 1.5)
          in go (i + 1) r.seed (Array.snoc acc { x: p.x, y: p.y, variance: v })

-- | Subdivide with per-edge variance. Each midpoint's displacement is
-- | scaled by the average variance of its two parent vertices. Child
-- | vertices inherit a randomized version of the parent variance.
subdivideVarEdge :: Number -> Prng.Seed -> EdgePoly -> { polygon :: EdgePoly, seed :: Prng.Seed }
subdivideVarEdge scale seed0 poly = go 0 seed0 []
  where
  n = Array.length poly
  go i seed acc
    | i >= n = { polygon: acc, seed }
    | otherwise =
        let j = (i + 1) `mod` n
        in case Array.index poly i, Array.index poly j of
          Just p1, Just p2 ->
            let dx = p2.x - p1.x
                dy = p2.y - p1.y
                len = Number.sqrt (dx * dx + dy * dy)
                px = if len > 0.0 then negate dy / len else 0.0
                py = if len > 0.0 then dx / len else 0.0
                edgeVar = (p1.variance + p2.variance) / 2.0
                g = Prng.gaussian seed
                disp = g.value * scale * len * edgeVar
                -- Child variance: inherit with some random drift
                rv = Prng.range 0.8 1.2 g.seed
                childVar = clamp 0.0 1.0 (edgeVar * rv.value)
                mid = { x: (p1.x + p2.x) / 2.0 + px * disp
                      , y: (p1.y + p2.y) / 2.0 + py * disp
                      , variance: childVar
                      }
            in go (i + 1) rv.seed (acc <> [p1, mid])
          _, _ -> go (i + 1) seed acc

-- | Generate watercolour blob with per-edge variance. Some edges will
-- | be sharp-defined (low variance), others soft and diffuse (high variance).
watercolourBlobVarEdge :: WatercolourConfig -> Number -> Prng.Seed -> Polygon
                       -> { variants :: Array Polygon, seed :: Prng.Seed }
watercolourBlobVarEdge cfg spread seed0 base =
  let { seed: s1 } = assignEdgeVariance spread seed0 base
  in goLayers 0 s1 []
  where
  goLayers i seed acc
    | i >= cfg.layers = { variants: acc, seed }
    | otherwise =
        let { edgePoly: fresh, seed: s1 } = assignEdgeVariance spread seed base
            { polygon: variant, seed: s2 } = deformVarN cfg.depth cfg.displacement s1 fresh
            plain = map (\p -> { x: p.x, y: p.y }) variant
        in goLayers (i + 1) s2 (Array.snoc acc plain)

  deformVarN depth disp seed0' poly' =
    goD 0 seed0' poly'
    where
    goD d seed p
      | d >= depth = { polygon: p, seed }
      | otherwise =
          let s = disp * pow 0.75 (Int.toNumber d)
              { polygon: p', seed: s' } = subdivideVarEdge s seed p
          in goD (d + 1) s' p'

-- =============================================================================
-- Interleaved colour layers (Hobbs refinement #3)
-- =============================================================================
-- Instead of stacking all layers of one colour then all of another,
-- alternate them: 5 red, 5 blue, 5 red, 5 blue. The optical mixing
-- at boundaries is richer and more like wet-on-wet painting.

-- | Generate interleaved watercolour variants for two colours.
-- | Returns two arrays of polygon variants, meant to be rendered
-- | alternating (draw a few of color A, then a few of color B, repeat).
watercolourInterleaved :: WatercolourConfig -> Prng.Seed -> Polygon -> Polygon
                       -> { variantsA :: Array Polygon, variantsB :: Array Polygon, seed :: Prng.Seed }
watercolourInterleaved cfg seed0 baseA baseB =
  go 0 seed0 [] []
  where
  go i seed accA accB
    | i >= cfg.layers = { variantsA: accA, variantsB: accB, seed }
    | otherwise =
        let { polygon: vA, seed: s1 } = deformN cfg.depth cfg.displacement seed baseA
            { polygon: vB, seed: s2 } = deformN cfg.depth cfg.displacement s1 baseB
        in go (i + 1) s2 (Array.snoc accA vA) (Array.snoc accB vB)

-- =============================================================================
-- Utilities
-- =============================================================================

clamp :: Number -> Number -> Number -> Number
clamp lo hi x
  | x < lo = lo
  | x > hi = hi
  | otherwise = x

-- | Simple exponentiation for positive integer-ish exponents.
pow :: Number -> Number -> Number
pow base exp
  | exp <= 0.0 = 1.0
  | exp <= 1.0 = base
  | otherwise  = base * pow base (exp - 1.0)
