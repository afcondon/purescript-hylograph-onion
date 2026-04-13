-- | Entry point for the hylograph-onion demos.
-- | Detects which page is loaded and dispatches to the right renderer.
module Demo.Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Int (toNumber) as Int
import Data.Maybe (Maybe(..))
import Data.Number (pi, sin, cos) as Number
import Effect (Effect)
import Effect.Console (log)
import Demo.Catalogue as Catalogue
import Demo.Dom as Dom
import Demo.LesMis as LesMis
import Demo.Playground as Playground
import Onion.Plotter as Plotter
import Onion.Watercolour as Watercolour
import Onion.Prng as Prng
import Onion.Svg as S

foreign import startForceSimulation :: Array { id :: String, x :: Number, y :: Number }
                                    -> { cx :: Number, cy :: Number, gravity :: Number
                                       , charge :: Number, damping :: Number, minDist :: Number }
                                    -> Effect Unit

-- =============================================================================
-- Page dispatch
-- =============================================================================

main :: Effect Unit
main = do
  isPlayground <- Dom.elementExists "playground-canvas"
  isCatalogue <- Dom.elementExists "dim-size"
  isLesMis <- Dom.elementExists "lesmis-graph"
  if isPlayground
    then do
      log "[Onion] Starting playground"
      Playground.initPlayground
    else if isCatalogue
      then Catalogue.main
      else if isLesMis
        then do
          log "[Onion] Starting Les Mis"
          LesMis.initLesMis
        else demoMain

-- =============================================================================
-- Demo page
-- =============================================================================

testLines :: Array (Array S.Point)
testLines =
  [ [ { x: 30.0, y: 300.0 }, { x: 370.0, y: 300.0 } ]
  , [ { x: 30.0, y: 330.0 }, { x: 370.0, y: 280.0 } ]
  , [ { x: 30.0, y: 360.0 }, { x: 370.0, y: 340.0 } ]
  ]

svgRootWide :: String -> String
svgRootWide content =
  "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 600 320\">" <> content <> "</svg>"

demoMain :: Effect Unit
demoMain = do
  log "[Onion] Rendering finish demos"

  let circleBase = S.regularPolygon 200.0 120.0 80.0 32
      starBase   = S.starShape 200.0 120.0 80.0 35.0 5
      seed0      = 42

  -- Panel 1: Plain
  Dom.setSvgContent "panel-plain" $ S.svgRoot
    ( S.plainPolygonPath circleBase
    <> S.plainPolygonPath starBase
    <> Array.foldl (\acc l -> acc <> S.plainLinePath l) "" testLines
    )

  -- Panel 2: Plotter
  let cfg = Plotter.defaultPlotter
      r1 = Plotter.plotPolygon cfg seed0 circleBase
      r2 = Plotter.plotPolygon cfg r1.seed starBase
      plotterLineResults = plotAllLines cfg r2.seed testLines
  Dom.setSvgContent "panel-plotter" $ S.svgRoot
    ( S.plotterPolygonPath "#1a1612" r1.points
    <> S.plotterPolygonPath "#1a1612" r2.points
    <> Array.foldl (\acc pts -> acc <> S.plotterPath "#1a1612" pts) "" plotterLineResults.lines
    )

  -- Panel 3: Watercolour
  let wcfg = Watercolour.defaultWatercolour
      w1 = Watercolour.watercolourBlob wcfg seed0 circleBase
      w2 = Watercolour.watercolourBlob wcfg w1.seed starBase
      perLayerOpacity = 1.0 / Int.toNumber wcfg.layers
  Dom.setSvgContent "panel-watercolour" $ S.svgRoot
    ( S.wcStack "#6b8f71" perLayerOpacity w1.variants
    <> S.wcStack "#a8831e" perLayerOpacity w2.variants
    )

  -- Panel 4: Hand-coloured
  let seeds = Prng.split 99
      hw1 = Watercolour.watercolourBlob wcfg seeds.left circleBase
      hw2 = Watercolour.watercolourBlob wcfg hw1.seed starBase
      hp1 = Plotter.plotPolygon cfg seeds.right circleBase
      hp2 = Plotter.plotPolygon cfg hp1.seed starBase
      hpLines = plotAllLines cfg hp2.seed testLines
  Dom.setSvgContent "panel-handcoloured" $ S.svgRoot
    ( S.wcStack "#6b8f71" perLayerOpacity hw1.variants
    <> S.wcStack "#a8831e" perLayerOpacity hw2.variants
    <> S.plotterPolygonPath "#1a1612" hp1.points
    <> S.plotterPolygonPath "#1a1612" hp2.points
    <> Array.foldl (\acc pts -> acc <> S.plotterPath "#1a1612" pts) "" hpLines.lines
    )

  -- Panel 5: Albers
  let albersWcfg = { layers: 25, depth: 5, displacement: 0.12 }
      albersOp = 1.0 / Int.toNumber albersWcfg.layers
      triRed    = [ { x: 300.0, y: 30.0 },  { x: 180.0, y: 240.0 }, { x: 420.0, y: 240.0 } ]
      triYellow = [ { x: 180.0, y: 80.0 },  { x: 60.0,  y: 290.0 }, { x: 300.0, y: 290.0 } ]
      triBlue   = [ { x: 420.0, y: 80.0 },  { x: 300.0, y: 290.0 }, { x: 540.0, y: 290.0 } ]
      ar = Watercolour.watercolourBlob albersWcfg 7001 triRed
      ay = Watercolour.watercolourBlob albersWcfg 7002 triYellow
      ab = Watercolour.watercolourBlob albersWcfg 7003 triBlue
  Dom.setSvgContent "panel-albers" $ svgRootWide
    ( S.wcStack "#d42a2a" albersOp ar.variants
    <> S.wcStack "#e8b818" albersOp ay.variants
    <> S.wcStack "#2968a8" albersOp ab.variants
    )

  -- Panel 6: Cluster blobs
  let clusterSeed = 5000
      c1 = generateCluster { x: 140.0, y: 130.0 } 40.0 18 clusterSeed
      c2 = generateCluster { x: 380.0, y: 180.0 } 55.0 22 c1.seed
      c3 = generateCluster { x: 250.0, y: 260.0 } 35.0 14 c2.seed
      blob1 = organicBlob { x: 140.0, y: 130.0 } 65.0 8 c3.seed
      blob2 = organicBlob { x: 380.0, y: 180.0 } 80.0 8 blob1.seed
      blob3 = organicBlob { x: 250.0, y: 260.0 } 60.0 8 blob2.seed
      blobWcfg = { layers: 25, depth: 5, displacement: 0.15 }
      blobOp = 1.0 / Int.toNumber blobWcfg.layers
      wb1 = Watercolour.watercolourBlob blobWcfg blob3.seed blob1.polygon
      wb2 = Watercolour.watercolourBlob blobWcfg wb1.seed blob2.polygon
      wb3 = Watercolour.watercolourBlob blobWcfg wb2.seed blob3.polygon
  Dom.setSvgContent "panel-clusters" $ svgRootWide
    ( S.wcStack "#c25a3c" blobOp wb1.variants
    <> S.wcStack "#3c7a5c" blobOp wb2.variants
    <> S.wcStack "#5c6ca8" blobOp wb3.variants
    <> S.renderDots "#8b2a1a" c1.points
    <> S.renderDots "#1a4a2a" c2.points
    <> S.renderDots "#2a3a6a" c3.points
    )

  -- Row 3: Blob variant comparison
  let blobCenter = { x: 200.0, y: 200.0 }
      blobColor = "#5c6ca8"
      compareWcfg = { layers: 25, depth: 5, displacement: 0.15 }
      compareOp = 1.0 / Int.toNumber compareWcfg.layers
      bSin8 = organicBlob blobCenter 100.0 8 8001
      bSin48 = organicBlob blobCenter 100.0 48 8001
      bEllipse = S.ellipseBlob blobCenter 110.0 85.0 0.3 48 8001
  Dom.setSvgContent "panel-blob-sin8" $ S.svgRoot
    (S.wcStack blobColor compareOp (Watercolour.watercolourBlob compareWcfg 8010 bSin8.polygon).variants)
  Dom.setSvgContent "panel-blob-sin48" $ S.svgRoot
    (S.wcStack blobColor compareOp (Watercolour.watercolourBlob compareWcfg 8010 bSin48.polygon).variants)
  Dom.setSvgContent "panel-blob-ellipse" $ S.svgRoot
    (S.wcStack blobColor compareOp (Watercolour.watercolourBlob compareWcfg 8010 bEllipse.polygon).variants)

  -- Row 4: Force layout
  let forceColors = [ "#c25a3c", "#3c7a5c", "#5c6ca8", "#a8831e", "#8c5c8c", "#2a8a8a", "#c4783c", "#6b8f71" ]
      forceBlobParams =
        [ { rx: 55.0, ry: 42.0, wobble: 0.25 }, { rx: 48.0, ry: 52.0, wobble: 0.30 }
        , { rx: 50.0, ry: 45.0, wobble: 0.20 }, { rx: 44.0, ry: 50.0, wobble: 0.35 }
        , { rx: 52.0, ry: 40.0, wobble: 0.28 }, { rx: 46.0, ry: 48.0, wobble: 0.22 }
        , { rx: 50.0, ry: 50.0, wobble: 0.32 }, { rx: 42.0, ry: 54.0, wobble: 0.26 }
        ]
      forceBlobSvg = Array.foldl buildForceBlob { svg: "", seed: 9000, idx: 0 }
        (Array.zipWith (\c p -> { color: c, params: p }) forceColors forceBlobParams)
      forceViewW = 800.0
      forceViewH = 320.0
      forceCx = forceViewW / 2.0
      forceCy = forceViewH / 2.0
      initialNodes = Array.mapWithIndex (\i _ ->
        let angle = 2.0 * Number.pi * Int.toNumber i / 8.0
            r = 100.0 + 40.0 * Number.sin (Int.toNumber i * 1.7)
        in { id: "force-blob-" <> show i
           , x: forceCx + r * Number.cos angle
           , y: forceCy + r * Number.sin angle
           }
        ) forceColors
  Dom.setSvgContent "panel-force"
    ("<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 "
    <> S.showN forceViewW <> " " <> S.showN forceViewH <> "\">"
    <> forceBlobSvg.svg <> "</svg>")
  startForceSimulation initialNodes
    { cx: forceCx, cy: forceCy, gravity: 0.003, charge: 800.0, damping: 0.92, minDist: 10.0 }

  -- Row 5: Gradient variations
  let gradBase = S.ellipseBlob { x: 200.0, y: 200.0 } 100.0 85.0 0.25 8 7700
      gradWcfg = { layers: 25, depth: 5, displacement: 0.15 }
      gN = gradWcfg.layers
      wGrad = Watercolour.watercolourBlob gradWcfg 7710 gradBase.polygon
      gOp = 1.0 / Int.toNumber gN

  Dom.setSvgContent "panel-grad-radial" $ S.svgRoot
    ("<defs><radialGradient id=\"grad-radial\" cx=\"50%\" cy=\"50%\" r=\"50%\"><stop offset=\"0%\" stop-color=\"#c25a3c\" stop-opacity=\"1\"/><stop offset=\"100%\" stop-color=\"#c25a3c\" stop-opacity=\"0\"/></radialGradient></defs>"
    <> S.wcStackGrad "url(#grad-radial)" gOp wGrad.variants)
  Dom.setSvgContent "panel-grad-twocol" $ S.svgRoot
    ("<defs><linearGradient id=\"grad-twocol\" x1=\"0%\" y1=\"0%\" x2=\"100%\" y2=\"100%\"><stop offset=\"0%\" stop-color=\"#c25a3c\"/><stop offset=\"100%\" stop-color=\"#2968a8\"/></linearGradient></defs>"
    <> S.wcStackGrad "url(#grad-twocol)" gOp wGrad.variants)
  Dom.setSvgContent "panel-grad-staggered" $ S.svgRoot (mkStaggeredDefs gN <> mkStaggeredPaths gN gOp wGrad.variants)
  Dom.setSvgContent "panel-grad-rotating" $ S.svgRoot (mkRotatingDefs gN <> mkRotatingPaths gN gOp wGrad.variants)

  -- Row 6: Edge variance comparison
  let varBase = S.ellipseBlob { x: 200.0, y: 200.0 } 100.0 80.0 0.25 6 6001
      varWcfg = { layers: 25, depth: 5, displacement: 0.20 }
      varOp = 1.0 / Int.toNumber varWcfg.layers
  Dom.setSvgContent "panel-var-uniform" $ S.svgRoot
    (S.wcStack "#5c6ca8" varOp (Watercolour.watercolourBlob varWcfg 6010 varBase.polygon).variants)
  Dom.setSvgContent "panel-var-edge" $ S.svgRoot
    (S.wcStack "#5c6ca8" varOp (Watercolour.watercolourBlobVarEdge varWcfg 1.0 6010 varBase.polygon).variants)

  -- Row 7: Interleaved layers
  let intBase1 = S.regularPolygon 160.0 200.0 90.0 24
      intBase2 = S.regularPolygon 280.0 200.0 90.0 24
      intWcfg = { layers: 20, depth: 5, displacement: 0.12 }
      intOp = 1.0 / Int.toNumber intWcfg.layers
      wSepA = Watercolour.watercolourBlob intWcfg 7100 intBase1
      wSepB = Watercolour.watercolourBlob intWcfg 7200 intBase2
      wInt = Watercolour.watercolourInterleaved intWcfg 7300 intBase1 intBase2
  Dom.setSvgContent "panel-interleave-separate" $ S.svgRoot
    (S.wcStack "#c25a3c" intOp wSepA.variants <> S.wcStack "#2968a8" intOp wSepB.variants)
  Dom.setSvgContent "panel-interleave-mixed" $ S.svgRoot
    (renderInterleaved "#c25a3c" "#2968a8" intOp wInt.variantsA wInt.variantsB)

  -- Row 8: Iris dataset
  let scaleX v = 60.0 + (v - 4.0) * 170.0
      scaleY v = 280.0 - (v - 1.0) * 43.3
      setosa = map (\r -> { x: scaleX r.sl, y: scaleY r.pl })
        [ {sl:5.1,pl:1.4},{sl:4.9,pl:1.4},{sl:4.7,pl:1.3},{sl:5.0,pl:1.5},{sl:5.4,pl:1.7}
        , {sl:4.6,pl:1.4},{sl:5.0,pl:1.5},{sl:4.4,pl:1.4},{sl:4.8,pl:1.6},{sl:5.8,pl:1.2}
        , {sl:5.7,pl:1.5},{sl:5.1,pl:1.5},{sl:5.4,pl:1.3},{sl:5.1,pl:1.4},{sl:4.3,pl:1.1}
        ]
      versicolor = map (\r -> { x: scaleX r.sl, y: scaleY r.pl })
        [ {sl:7.0,pl:4.7},{sl:6.4,pl:4.5},{sl:6.9,pl:4.9},{sl:5.5,pl:4.0},{sl:6.5,pl:4.6}
        , {sl:5.7,pl:4.2},{sl:6.3,pl:4.7},{sl:4.9,pl:3.3},{sl:6.6,pl:4.4},{sl:5.2,pl:3.9}
        , {sl:5.0,pl:3.5},{sl:5.9,pl:4.2},{sl:6.0,pl:4.0},{sl:6.1,pl:4.7},{sl:5.6,pl:3.6}
        ]
      virginica = map (\r -> { x: scaleX r.sl, y: scaleY r.pl })
        [ {sl:6.3,pl:6.0},{sl:5.8,pl:5.1},{sl:7.1,pl:5.9},{sl:6.3,pl:5.6},{sl:6.5,pl:5.8}
        , {sl:7.6,pl:6.6},{sl:4.9,pl:4.5},{sl:7.3,pl:6.3},{sl:6.7,pl:5.8},{sl:7.2,pl:6.1}
        , {sl:6.5,pl:5.1},{sl:6.4,pl:5.3},{sl:6.8,pl:5.5},{sl:5.7,pl:5.0},{sl:5.8,pl:5.1}
        ]
      centroid pts =
        let n = Int.toNumber (Array.length pts)
        in { x: Array.foldl (\a p -> a + p.x) 0.0 pts / n
           , y: Array.foldl (\a p -> a + p.y) 0.0 pts / n }
      setosaC = centroid setosa
      versicolorC = centroid versicolor
      virginicaC = centroid virginica
      irisWcfg = { layers: 25, depth: 5, displacement: 0.15 }
      irisOp = 1.0 / Int.toNumber irisWcfg.layers
      bSetosa = organicBlob setosaC 55.0 8 3001
      bVersicolor = organicBlob versicolorC 70.0 8 3002
      bVirginica = organicBlob virginicaC 65.0 8 3003
      wcS = Watercolour.watercolourBlob irisWcfg 3010 bSetosa.polygon
      wcV = Watercolour.watercolourBlob irisWcfg 3020 bVersicolor.polygon
      wcVi = Watercolour.watercolourBlob irisWcfg 3030 bVirginica.polygon
      plotCfg = Plotter.defaultPlotter { wobble = 0.5 }
      axX = Plotter.plotLine plotCfg 4001 [ { x: 50.0, y: 295.0 }, { x: 750.0, y: 295.0 } ]
      axY = Plotter.plotLine plotCfg 4002 [ { x: 50.0, y: 295.0 }, { x: 50.0, y: 10.0 } ]
  Dom.setSvgContent "panel-iris"
    ("<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 800 330\">"
    <> S.wcStack "#6b8f71" irisOp wcS.variants
    <> S.wcStack "#8c5c8c" irisOp wcV.variants
    <> S.wcStack "#2a8a8a" irisOp wcVi.variants
    <> S.plotterPath "#1a1612" axX.points
    <> S.plotterPath "#1a1612" axY.points
    <> S.renderDots "#3a5a3a" setosa
    <> S.renderDots "#5a3a5a" versicolor
    <> S.renderDots "#1a5a5a" virginica
    <> "<text x=\"400\" y=\"318\" text-anchor=\"middle\" font-size=\"9\" fill=\"#8a857d\" font-family=\"Inter, sans-serif\">Sepal length (cm)</text>"
    <> "<text x=\"15\" y=\"155\" text-anchor=\"middle\" font-size=\"9\" fill=\"#8a857d\" font-family=\"Inter, sans-serif\" transform=\"rotate(-90, 15, 155)\">Petal length (cm)</text>"
    <> "<text x=\"" <> S.showN setosaC.x <> "\" y=\"" <> S.showN (setosaC.y + 40.0) <> "\" text-anchor=\"middle\" font-size=\"8\" fill=\"#6b8f71\" font-family=\"Inter, sans-serif\" font-style=\"italic\">I. setosa</text>"
    <> "<text x=\"" <> S.showN versicolorC.x <> "\" y=\"" <> S.showN (versicolorC.y + 50.0) <> "\" text-anchor=\"middle\" font-size=\"8\" fill=\"#8c5c8c\" font-family=\"Inter, sans-serif\" font-style=\"italic\">I. versicolor</text>"
    <> "<text x=\"" <> S.showN virginicaC.x <> "\" y=\"" <> S.showN (virginicaC.y + 48.0) <> "\" text-anchor=\"middle\" font-size=\"8\" fill=\"#2a8a8a\" font-family=\"Inter, sans-serif\" font-style=\"italic\">I. virginica</text>"
    <> "</svg>")

  -- Row 9: Palettes
  let palBase1 = (S.ellipseBlob { x: 120.0, y: 180.0 } 80.0 70.0 0.3 12 9100).polygon
      palBase2 = (S.ellipseBlob { x: 240.0, y: 160.0 } 70.0 80.0 0.25 12 9200).polygon
      palBase3 = (S.ellipseBlob { x: 180.0, y: 260.0 } 75.0 65.0 0.28 12 9300).polygon
      palWcfg = { layers: 22, depth: 5, displacement: 0.15 }
      palOp = 1.0 / Int.toNumber palWcfg.layers
      renderPalette colA colB colC seed =
        let pw1 = Watercolour.watercolourBlob palWcfg seed palBase1
            pw2 = Watercolour.watercolourBlob palWcfg pw1.seed palBase2
            pw3 = Watercolour.watercolourBlob palWcfg pw2.seed palBase3
        in S.svgRoot (S.wcStack colA palOp pw1.variants <> S.wcStack colB palOp pw2.variants <> S.wcStack colC palOp pw3.variants)
  Dom.setSvgContent "panel-pal-saudek" (renderPalette "#c25a3c" "#3c7a5c" "#a8831e" 9400)
  Dom.setSvgContent "panel-pal-neon" (renderPalette "#ff1493" "#00ff88" "#4444ff" 9500)
  Dom.setSvgContent "panel-pal-albers" (renderPalette "#d42a2a" "#e8b818" "#2968a8" 9600)
  Dom.setSvgContent "panel-pal-mono" (renderPalette "#3a3632" "#7a7672" "#bab6b2" 9700)

  log "[Onion] Done"

-- =============================================================================
-- Helpers (demo-specific, not in Onion.Svg)
-- =============================================================================

plotAllLines :: Plotter.PlotterConfig -> Prng.Seed -> Array (Array S.Point) -> { lines :: Array (Array S.Point), seed :: Prng.Seed }
plotAllLines pCfg seed0 lines =
  Array.foldl (\acc pts ->
    let r = Plotter.plotLine pCfg acc.seed pts
    in { lines: Array.snoc acc.lines r.points, seed: r.seed }
  ) { lines: [], seed: seed0 } lines

generateCluster :: S.Point -> Number -> Int -> Prng.Seed -> { points :: Array S.Point, seed :: Prng.Seed }
generateCluster center spread count seed0 =
  go 0 seed0 []
  where
  go i seed acc
    | i >= count = { points: acc, seed }
    | otherwise =
        let rx = Prng.gaussian seed
            ry = Prng.gaussian rx.seed
            pt = { x: center.x + rx.value * spread * 2.0
                 , y: center.y + ry.value * spread * 2.0
                 }
        in go (i + 1) ry.seed (Array.snoc acc pt)

organicBlob :: S.Point -> Number -> Int -> Prng.Seed -> { polygon :: Array S.Point, seed :: Prng.Seed }
organicBlob center radius nPoints seed0 =
  let p1 = Prng.range 0.0 (2.0 * Number.pi) seed0
      p2 = Prng.range 0.0 (2.0 * Number.pi) p1.seed
      p3 = Prng.range 0.0 (2.0 * Number.pi) p2.seed
      p4 = Prng.range 0.0 (2.0 * Number.pi) p3.seed
      p5 = Prng.range 0.0 (2.0 * Number.pi) p4.seed
      seedOut = p5.seed
      radiusAt angle =
        radius * ( 1.0
          + 0.18 * Number.sin (2.0 * angle + p1.value)
          + 0.12 * Number.sin (3.0 * angle + p2.value)
          + 0.07 * Number.sin (5.0 * angle + p3.value)
          + 0.04 * Number.sin (7.0 * angle + p4.value)
          + 0.02 * Number.sin (11.0 * angle + p5.value)
        )
      polygon = Array.range 0 (nPoints - 1) <#> \i ->
        let angle = 2.0 * Number.pi * Int.toNumber i / Int.toNumber nPoints
            r = radiusAt angle
        in { x: center.x + r * Number.cos angle
           , y: center.y + r * Number.sin angle
           }
  in { polygon, seed: seedOut }

buildForceBlob :: { svg :: String, seed :: Prng.Seed, idx :: Int }
               -> { color :: String, params :: { rx :: Number, ry :: Number, wobble :: Number } }
               -> { svg :: String, seed :: Prng.Seed, idx :: Int }
buildForceBlob acc { color, params } =
  let o = { x: 0.0, y: 0.0 }
      blob = S.ellipseBlob o params.rx params.ry params.wobble 48 acc.seed
      fwcfg = { layers: 20, depth: 5, displacement: 0.15 }
      opacity = 1.0 / Int.toNumber fwcfg.layers
      wc = Watercolour.watercolourBlob fwcfg blob.seed blob.polygon
      blobPaths = S.wcStack color opacity wc.variants
      groupId = "force-blob-" <> show acc.idx
      groupSvg = "<g id=\"" <> groupId <> "\">" <> blobPaths <> "</g>"
  in { svg: acc.svg <> groupSvg, seed: wc.seed, idx: acc.idx + 1 }

renderInterleaved :: String -> String -> Number -> Array (Array S.Point) -> Array (Array S.Point) -> String
renderInterleaved colorA colorB opacity varsA varsB = go 0 ""
  where
  batchSize = 3
  nA = Array.length varsA
  nB = Array.length varsB
  maxBatches = (max nA nB + batchSize - 1) / batchSize
  go batch acc
    | batch >= maxBatches = acc
    | otherwise =
        let startIdx = batch * batchSize
        in go (batch + 1) (acc
          <> S.wcStack colorA opacity (Array.slice startIdx (startIdx + batchSize) varsA)
          <> S.wcStack colorB opacity (Array.slice startIdx (startIdx + batchSize) varsB))

mkStaggeredDefs :: Int -> String
mkStaggeredDefs layers =
  "<defs>" <> Array.foldl (\acc i ->
    let cx' = 40.0 + Int.toNumber i * 1.2
        cy' = 40.0 + Int.toNumber i * 0.8
    in acc <> "<radialGradient id=\"grad-stag-" <> show i <> "\" cx=\"" <> S.showN cx' <> "%\" cy=\"" <> S.showN cy' <> "%\" r=\"55%\"><stop offset=\"0%\" stop-color=\"#a8831e\" stop-opacity=\"1\"/><stop offset=\"70%\" stop-color=\"#c25a3c\" stop-opacity=\"0.6\"/><stop offset=\"100%\" stop-color=\"#c25a3c\" stop-opacity=\"0\"/></radialGradient>"
    ) "" (Array.range 0 (layers - 1)) <> "</defs>"

mkStaggeredPaths :: Int -> Number -> Array (Array S.Point) -> String
mkStaggeredPaths layers opacity variants =
  Array.foldl (\acc i -> case Array.index variants i of
    Nothing -> acc
    Just v -> acc <> S.wcVariant ("url(#grad-stag-" <> show i <> ")") opacity v
    ) "" (Array.range 0 (layers - 1))

mkRotatingDefs :: Int -> String
mkRotatingDefs layers =
  "<defs>" <> Array.foldl (\acc i ->
    let a = Int.toNumber i * 360.0 / Int.toNumber layers
        rad = a * Number.pi / 180.0
        x2 = 50.0 + 50.0 * Number.cos rad
        y2 = 50.0 + 50.0 * Number.sin rad
    in acc <> "<linearGradient id=\"grad-rot-" <> show i <> "\" x1=\"50%\" y1=\"50%\" x2=\"" <> S.showN x2 <> "%\" y2=\"" <> S.showN y2 <> "%\"><stop offset=\"0%\" stop-color=\"#5c6ca8\" stop-opacity=\"1\"/><stop offset=\"100%\" stop-color=\"#8c5c8c\" stop-opacity=\"0.3\"/></linearGradient>"
    ) "" (Array.range 0 (layers - 1)) <> "</defs>"

mkRotatingPaths :: Int -> Number -> Array (Array S.Point) -> String
mkRotatingPaths layers opacity variants =
  Array.foldl (\acc i -> case Array.index variants i of
    Nothing -> acc
    Just v -> acc <> S.wcVariant ("url(#grad-rot-" <> show i <> ")") opacity v
    ) "" (Array.range 0 (layers - 1))
