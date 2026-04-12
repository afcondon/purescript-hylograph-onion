-- | Systematic catalogue of all 10 visual encoding dimensions.
-- | Each dimension varies while others are held constant.
module Demo.Catalogue where

import Prelude

import Data.Array as Array
import Data.Int (toNumber) as Int
import Data.Maybe (Maybe(..))
import Data.Number (pi, sin, cos) as Number
import Effect (Effect)
import Effect.Console (log)
import Demo.Dom as Dom
import Onion.Watercolour as WC
import Onion.Svg as S

-- =============================================================================
-- Constants
-- =============================================================================

defaultColor :: String
defaultColor = "#7a7672"

defaultLayers :: Int
defaultLayers = 25

defaultDisp :: Number
defaultDisp = 0.15

cellW :: Number
cellW = 160.0

cx :: Number
cx = cellW / 2.0

cy :: Number
cy = cellW / 2.0

cell :: String -> String
cell = S.svgRootSized cellW cellW

-- =============================================================================
-- Render one watercolour mark (shared helper)
-- =============================================================================

renderMark :: { shape :: Array S.Point, color :: String, layers :: Int, displacement :: Number } -> Int -> String
renderMark cfg seed =
  let wcfg = { layers: cfg.layers, depth: 5, displacement: cfg.displacement }
      wc = WC.watercolourBlob wcfg seed cfg.shape
      opacity = 1.0 / Int.toNumber cfg.layers
  in S.wcStack cfg.color opacity wc.variants

-- =============================================================================
-- Catalogue
-- =============================================================================

main :: Effect Unit
main = do
  log "[Catalogue] Rendering"

  -- SIZE: radius 25 → 75
  let sizeColor = "#c25a3c"  -- warm red
  Dom.setCellsSvg "dim-size" $ map (\r ->
    cell (renderMark { shape: S.regularPolygon cx cy r 8, color: sizeColor
                     , layers: defaultLayers, displacement: defaultDisp } 1000)
    ) [ 25.0, 37.0, 50.0, 63.0, 75.0 ]

  -- SHAPE: circle, triangle, square, star, blob
  let shapeColor = "#3c7a5c"  -- forest green
  Dom.setCellsSvg "dim-shape"
    [ cell (renderMark { shape: S.regularPolygon cx cy 50.0 24, color: shapeColor
                       , layers: defaultLayers, displacement: defaultDisp } 1100)
    , cell (renderMark { shape: S.regularPolygon cx cy 50.0 3, color: shapeColor
                       , layers: defaultLayers, displacement: defaultDisp } 1101)
    , cell (renderMark { shape: S.regularPolygon cx cy 50.0 4, color: shapeColor
                       , layers: defaultLayers, displacement: defaultDisp } 1102)
    , cell (renderMark { shape: S.starShape cx cy 50.0 22.0 5, color: shapeColor
                       , layers: defaultLayers, displacement: defaultDisp } 1103)
    , cell (renderMark { shape: (S.ellipseBlob { x: cx, y: cy } 55.0 42.0 0.3 12 1104).polygon
                       , color: shapeColor, layers: defaultLayers, displacement: defaultDisp } 1105)
    ]

  -- COLOUR: 5 from saudek palette
  Dom.setCellsSvg "dim-colour" $ map (\c ->
    cell (renderMark { shape: (S.ellipseBlob { x: cx, y: cy } 52.0 45.0 0.25 12 1200).polygon
                     , color: c, layers: defaultLayers, displacement: defaultDisp } 1210)
    ) [ "#c25a3c", "#3c7a5c", "#7a7672", "#a8831e", "#8c5c8c" ]

  -- FUZZINESS: displacement 0.02 → 0.35
  let fuzzColor = "#a8831e"  -- amber
  Dom.setCellsSvg "dim-fuzziness" $ map (\d ->
    cell (renderMark { shape: S.regularPolygon cx cy 50.0 6, color: fuzzColor
                     , layers: defaultLayers, displacement: d } 1300)
    ) [ 0.02, 0.08, 0.15, 0.25, 0.35 ]

  -- OPACITY: layers 5 → 40
  let opacityColor = "#8c5c8c"  -- dusty purple
  Dom.setCellsSvg "dim-opacity" $ map (\l ->
    cell (renderMark { shape: (S.ellipseBlob { x: cx, y: cy } 52.0 45.0 0.25 12 1400).polygon
                     , color: opacityColor, layers: l, displacement: defaultDisp } 1410)
    ) [ 5, 10, 20, 30, 40 ]

  -- GRADIENT: flat, radial, linear, rotating
  let gradShape = (S.ellipseBlob { x: cx, y: cy } 52.0 45.0 0.25 12 1500).polygon
      gradWcfg = { layers: 25, depth: 5, displacement: 0.15 }
      gWc = WC.watercolourBlob gradWcfg 1510 gradShape
      gOp = 1.0 / Int.toNumber gradWcfg.layers
      n = gradWcfg.layers

  Dom.setCellsSvg "dim-gradient"
    [ cell (S.wcStack defaultColor gOp gWc.variants)
    , cell ("<defs><radialGradient id=\"gr1\"><stop offset=\"0%\" stop-color=\"#c25a3c\" stop-opacity=\"1\"/><stop offset=\"100%\" stop-color=\"#c25a3c\" stop-opacity=\"0\"/></radialGradient></defs>"
        <> S.wcStackGrad "url(#gr1)" gOp gWc.variants)
    , cell ("<defs><linearGradient id=\"gl1\" x1=\"0%\" y1=\"0%\" x2=\"100%\" y2=\"100%\"><stop offset=\"0%\" stop-color=\"#c25a3c\"/><stop offset=\"100%\" stop-color=\"#2968a8\"/></linearGradient></defs>"
        <> S.wcStackGrad "url(#gl1)" gOp gWc.variants)
    , cell (mkRotatingGradDefs n <> mkRotatingGradPaths n gOp gWc.variants)
    ]

  -- ORIENTATION: triangle at 5 angles
  let orientColor = "#2a8a8a"  -- teal
  Dom.setCellsSvg "dim-orientation" $ map (\angle ->
    let shape = S.rotateAround cx cy (angle * Number.pi / 180.0) (S.regularPolygon cx cy 50.0 3)
    in cell (renderMark { shape, color: orientColor, layers: defaultLayers, displacement: defaultDisp } 1600)
    ) [ 0.0, 72.0, 144.0, 216.0, 288.0 ]

  -- ASPECT RATIO: wide → tall
  let aspectColor = "#c4783c"  -- burnt orange
  Dom.setCellsSvg "dim-aspect" $ map (\p ->
    cell (renderMark { shape: (S.ellipseBlob { x: cx, y: cy } p.rx p.ry 0.2 16 1700).polygon
                     , color: aspectColor, layers: defaultLayers, displacement: defaultDisp } 1710)
    ) [ { rx: 70.0, ry: 30.0 }, { rx: 60.0, ry: 42.0 }, { rx: 50.0, ry: 50.0 }
      , { rx: 42.0, ry: 60.0 }, { rx: 30.0, ry: 70.0 } ]

  -- PALETTE: same 3-blob composition × 4 palettes
  let pb1 = (S.ellipseBlob { x: 65.0, y: 70.0 } 35.0 30.0 0.3 8 1800).polygon
      pb2 = (S.ellipseBlob { x: 105.0, y: 60.0 } 30.0 35.0 0.25 8 1801).polygon
      pb3 = (S.ellipseBlob { x: 85.0, y: 105.0 } 32.0 28.0 0.28 8 1802).polygon
      pw = { layers: 22, depth: 5, displacement: 0.15 }
      po = 1.0 / Int.toNumber pw.layers
      rpal c1 c2 c3 s =
        let w1 = WC.watercolourBlob pw s pb1
            w2 = WC.watercolourBlob pw w1.seed pb2
            w3 = WC.watercolourBlob pw w2.seed pb3
        in cell (S.wcStack c1 po w1.variants <> S.wcStack c2 po w2.variants <> S.wcStack c3 po w3.variants)

  Dom.setCellsSvg "dim-palette"
    [ rpal "#c25a3c" "#3c7a5c" "#a8831e" 1810
    , rpal "#ff1493" "#00ff88" "#4444ff" 1820
    , rpal "#d42a2a" "#e8b818" "#2968a8" 1830
    , rpal "#3a3632" "#7a7672" "#bab6b2" 1840
    ]

  -- COMBINATIONS: mixing 3-4 dimensions
  Dom.setCellsSvg "dim-combos"
    [ cell (renderMark { shape: S.regularPolygon cx cy 65.0 3, color: "#a8831e"
                       , layers: 30, displacement: 0.28 } 1900)
    , cell (renderMark { shape: S.starShape cx cy 40.0 18.0 5, color: "#ff1493"
                       , layers: 20, displacement: 0.05 } 1910)
    , let s = (S.ellipseBlob { x: cx, y: cy } 70.0 35.0 0.3 10 1920).polygon
          wc = WC.watercolourBlob { layers: 25, depth: 5, displacement: 0.22 } 1925 s
          op = 1.0 / 25.0
      in cell ("<defs><linearGradient id=\"gc3\" x1=\"0%\" y1=\"0%\" x2=\"100%\" y2=\"0%\"><stop offset=\"0%\" stop-color=\"#c25a3c\"/><stop offset=\"100%\" stop-color=\"#2a8a8a\"/></linearGradient></defs>"
        <> S.wcStackGrad "url(#gc3)" op wc.variants)
    , cell (renderMark { shape: S.rotateAround cx cy (Number.pi / 6.0) (S.regularPolygon cx cy 55.0 4)
                       , color: "#3a3632", layers: 35, displacement: 0.12 } 1930)
    ]

  -- =========================================================================
  -- Code snippets (HATS-style API preview)
  -- =========================================================================

  Dom.setCode "code-size"
    "forEach \"marks\" Group data _.id \\d ->\n  watercolourMark { size: d.value * 50.0, shape: circle, color: gray }"

  Dom.setCode "code-shape"
    "forEach \"marks\" Group data _.id \\d ->\n  watercolourMark { shape: shapeFromCategory d.category }\n\nshapeFromCategory = case _ of\n  \"A\" -> circle\n  \"B\" -> triangle\n  \"C\" -> square\n  \"D\" -> star\n  _   -> blob"

  Dom.setCode "code-colour"
    "forEach \"marks\" Group data _.id \\d ->\n  watercolourMark { color: palette.saudek d.group }"

  Dom.setCode "code-fuzziness"
    "-- fuzziness encodes uncertainty: crisp = certain, diffuse = uncertain\nforEach \"marks\" Group data _.id \\d ->\n  watercolourMark { displacement: d.uncertainty * 0.35 }"

  Dom.setCode "code-opacity"
    "-- opacity encodes confidence: saturated = high confidence, faint = low\nforEach \"marks\" Group data _.id \\d ->\n  watercolourMark { layers: 5 + d.sampleCount }"

  Dom.setCode "code-gradient"
    "-- gradients encode internal variation or secondary dimensions\nforEach \"marks\" Group data _.id \\d ->\n  watercolourMark { gradient: radialFade d.color }\n  -- also: linearGradient, twoColour c1 c2, rotating"

  Dom.setCode "code-orientation"
    "forEach \"marks\" Group data _.id \\d ->\n  watercolourMark { shape: triangle, orientation: d.direction * pi / 180.0 }"

  Dom.setCode "code-aspect"
    "forEach \"marks\" Group data _.id \\d ->\n  watercolourMark { rx: d.width, ry: d.height }"

  Dom.setCode "code-palette"
    "-- palette constrains colour range for visual coherence\nforEach \"marks\" Group data _.id \\d ->\n  watercolourMark { color: (paletteFor d.theme) d.group }\n\npaletteFor = case _ of\n  \"muted\"  -> palette.saudek\n  \"vivid\"  -> palette.neon\n  \"primary\" -> palette.albers\n  _        -> palette.mono"

  Dom.setCode "code-combos"
    "-- combine dimensions freely — each parameter is independent\nforEach \"marks\" Group data _.id \\d ->\n  watercolourMark\n    { shape: shapeFromCategory d.type\n    , size: d.importance * 40.0\n    , color: palette.saudek d.group\n    , displacement: d.uncertainty * 0.3\n    , orientation: d.bearing\n    }"

  log "[Catalogue] Done"

-- =============================================================================
-- Rotating gradient helpers
-- =============================================================================

mkRotatingGradDefs :: Int -> String
mkRotatingGradDefs layers =
  "<defs>" <> Array.foldl (\acc i ->
    let a = Int.toNumber i * 360.0 / Int.toNumber layers
        rad = a * Number.pi / 180.0
        x2 = 50.0 + 50.0 * Number.cos rad
        y2 = 50.0 + 50.0 * Number.sin rad
    in acc <> "<linearGradient id=\"grot" <> show i <> "\" x1=\"50%\" y1=\"50%\" x2=\""
      <> S.showN x2 <> "%\" y2=\"" <> S.showN y2 <> "%\">"
      <> "<stop offset=\"0%\" stop-color=\"#5c6ca8\"/>"
      <> "<stop offset=\"100%\" stop-color=\"#8c5c8c\" stop-opacity=\"0.3\"/></linearGradient>"
    ) "" (Array.range 0 (layers - 1)) <> "</defs>"

mkRotatingGradPaths :: Int -> Number -> Array (Array S.Point) -> String
mkRotatingGradPaths layers opacity variants =
  Array.foldl (\acc i ->
    case Array.index variants i of
      Nothing -> acc
      Just v -> acc <> S.wcVariant ("url(#grot" <> show i <> ")") opacity v
    ) "" (Array.range 0 (layers - 1))
