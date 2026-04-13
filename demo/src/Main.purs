-- | Entry point for the hylograph-onion demos.
-- | Detects which page is loaded and dispatches to the right renderer.
module Demo.Main where

import Prelude

import Data.Int (toNumber) as Int
import Effect (Effect)
import Effect.Console (log)
import Demo.Catalogue as Catalogue
import Demo.Dom as Dom
import Demo.LesMis as LesMis
import Onion.Watercolour as Watercolour
import Onion.Svg as S

-- =============================================================================
-- Page dispatch
-- =============================================================================

main :: Effect Unit
main = do
  isCatalogue <- Dom.elementExists "dim-size"
  isLesMis <- Dom.elementExists "lesmis-graph"
  isLanding <- Dom.elementExists "hero"
  if isCatalogue
    then Catalogue.main
    else if isLesMis
      then do
        log "[Onion] Starting Les Mis"
        LesMis.initLesMis
      else if isLanding
        then renderLanding
        else log "[Onion] Unknown page"

-- =============================================================================
-- Landing page — Albers hero
-- =============================================================================

renderLanding :: Effect Unit
renderLanding = do
  log "[Onion] Rendering landing page"

  let wcfg = { layers: 25, depth: 5, displacement: 0.12 }
      opacity = 1.0 / Int.toNumber wcfg.layers
      triRed    = [ { x: 300.0, y: 30.0 },  { x: 180.0, y: 240.0 }, { x: 420.0, y: 240.0 } ]
      triYellow = [ { x: 180.0, y: 80.0 },  { x: 60.0,  y: 290.0 }, { x: 300.0, y: 290.0 } ]
      triBlue   = [ { x: 420.0, y: 80.0 },  { x: 300.0, y: 290.0 }, { x: 540.0, y: 290.0 } ]
      ar = Watercolour.watercolourBlob wcfg 7001 triRed
      ay = Watercolour.watercolourBlob wcfg 7002 triYellow
      ab = Watercolour.watercolourBlob wcfg 7003 triBlue

  Dom.setSvgContent "hero"
    ( "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 600 320\">"
    <> S.wcStack "#d42a2a" opacity ar.variants
    <> S.wcStack "#e8b818" opacity ay.variants
    <> S.wcStack "#2968a8" opacity ab.variants
    <> "</svg>"
    )

  log "[Onion] Done"
