// FFI for Demo.Playground
//
// Interactive watercolour playground: multiple shapes under force
// simulation with controls for tuning visual parameters.

// =========================================================================
// Colour palette — muted, harmonious, Saudek-adjacent
// =========================================================================
const PALETTES = {
  saudek: [
    '#c25a3c',  // warm red
    '#3c7a5c',  // forest green
    '#5c6ca8',  // slate blue
    '#a8831e',  // amber
    '#8c5c8c',  // dusty purple
    '#2a8a8a',  // teal
    '#c4783c',  // burnt orange
    '#6b8f71',  // sage
    '#8b6b4a',  // umber
    '#a85c6c',  // dusty rose
  ],
  neon: [
    '#ff1493',  // hot pink
    '#00ff88',  // electric green
    '#4444ff',  // ultramarine
    '#ff6600',  // neon orange
    '#cc00ff',  // electric purple
    '#00ddff',  // cyan
    '#ffff00',  // yellow
    '#ff0044',  // neon red
    '#00ff00',  // lime
    '#ff00ff',  // magenta
  ],
  albers: [
    '#d42a2a',  // cadmium red
    '#e8b818',  // yellow ochre
    '#2968a8',  // cobalt blue
    '#e87830',  // orange
    '#6a2a6a',  // purple
    '#2a7a3a',  // viridian
    '#c8a040',  // gold
    '#884422',  // burnt sienna
  ],
  monochrome: [
    '#1a1612',  // near-black
    '#3a3632',  // dark charcoal
    '#5a5652',  // charcoal
    '#7a7672',  // medium gray
    '#9a9692',  // warm gray
    '#bab6b2',  // light gray
  ],
};

let activePalette = 'saudek';
function getPalette() { return PALETTES[activePalette]; }

// =========================================================================
// PRNG (same LCG as PureScript side)
// =========================================================================
let _seed = 42;
function nextRng() {
  _seed = (_seed * 1103515245 + 12345) % 2147483647;
  const a = _seed < 0 ? -_seed : _seed;
  return a / 2147483647;
}
function rngRange(lo, hi) { return lo + nextRng() * (hi - lo); }
function gaussian() { return (nextRng() + nextRng() + nextRng()) / 3 - 0.5; }

// =========================================================================
// Shape generators (produce polygon arrays, same algorithms as PureScript)
// =========================================================================
function makeCircle(cx, cy, r, n) {
  const pts = [];
  for (let i = 0; i < n; i++) {
    const a = 2 * Math.PI * i / n - Math.PI / 2;
    pts.push({ x: cx + r * Math.cos(a), y: cy + r * Math.sin(a) });
  }
  return pts;
}

function makeTriangle(cx, cy, r) {
  return makeCircle(cx, cy, r, 3);
}

function makeSquare(cx, cy, r) {
  return makeCircle(cx, cy, r, 4);
}

function makeStar(cx, cy, rOuter, rInner, points) {
  const pts = [];
  for (let i = 0; i < points * 2; i++) {
    const a = 2 * Math.PI * i / (points * 2) - Math.PI / 2;
    const r = i % 2 === 0 ? rOuter : rInner;
    pts.push({ x: cx + r * Math.cos(a), y: cy + r * Math.sin(a) });
  }
  return pts;
}

function makeBlob(cx, cy, rx, ry, wobble, n) {
  const phases = [nextRng() * 6.28, nextRng() * 6.28, nextRng() * 6.28];
  const pts = [];
  for (let i = 0; i < n; i++) {
    const a = 2 * Math.PI * i / n;
    const p = 1 + wobble * 0.5 * Math.sin(2*a + phases[0])
                + wobble * 0.3 * Math.sin(3*a + phases[1])
                + wobble * 0.2 * Math.sin(5*a + phases[2]);
    pts.push({ x: cx + rx * p * Math.cos(a), y: cy + ry * p * Math.sin(a) });
  }
  return pts;
}

// =========================================================================
// Watercolour deformation (Tyler Hobbs method, JS port)
// =========================================================================
function subdivideAndDisplace(poly, scale) {
  const result = [];
  const n = poly.length;
  for (let i = 0; i < n; i++) {
    const j = (i + 1) % n;
    const p1 = poly[i], p2 = poly[j];
    const dx = p2.x - p1.x, dy = p2.y - p1.y;
    const len = Math.sqrt(dx*dx + dy*dy);
    const px = len > 0 ? -dy/len : 0;
    const py = len > 0 ? dx/len : 0;
    const disp = gaussian() * scale * len;
    result.push(p1);
    result.push({
      x: (p1.x + p2.x)/2 + px * disp,
      y: (p1.y + p2.y)/2 + py * disp,
    });
  }
  return result;
}

function deformN(poly, depth, displacement) {
  let p = poly;
  for (let d = 0; d < depth; d++) {
    const scale = displacement * Math.pow(0.75, d);
    p = subdivideAndDisplace(p, scale);
  }
  return p;
}

function watercolourBlob(basePoly, layers, depth, displacement) {
  const variants = [];
  for (let i = 0; i < layers; i++) {
    variants.push(deformN(basePoly, depth, displacement));
  }
  return variants;
}

// =========================================================================
// SVG helpers
// =========================================================================
const SVG_NS = 'http://www.w3.org/2000/svg';

function pathData(pts) {
  if (pts.length === 0) return '';
  let d = `M ${pts[0].x.toFixed(1)} ${pts[0].y.toFixed(1)}`;
  for (let i = 1; i < pts.length; i++) {
    d += ` L ${pts[i].x.toFixed(1)} ${pts[i].y.toFixed(1)}`;
  }
  return d + ' Z';
}

function createWatercolourGroup(id, basePoly, color, layers, depth, displacement) {
  const g = document.createElementNS(SVG_NS, 'g');
  g.id = id;
  const variants = watercolourBlob(basePoly, layers, depth, displacement);
  const opacity = 1 / layers;
  for (const v of variants) {
    const path = document.createElementNS(SVG_NS, 'path');
    path.setAttribute('d', pathData(v));
    path.setAttribute('fill', color);
    path.setAttribute('fill-opacity', opacity.toFixed(3));
    path.setAttribute('stroke', 'none');
    g.appendChild(path);
  }
  return g;
}

// =========================================================================
// Simulation state
// =========================================================================
let nodes = [];
let nodeIdCounter = 0;
let svgEl = null;
let forceLineGroup = null;
let animId = null;
let clusterBy = null;  // null | 'color' | 'shape' | 'size'

let config = {
  gravity: 5,       // slider scale: tick uses × 0.001
  charge: 800,
  damping: 92,      // slider scale: tick uses ÷ 100
  layers: 20,
  depth: 5,
  displacement: 0.15,
  opacity: 5,   // 1-10 scale, maps to per-layer alpha multiplier
  sizeMin: 30,
  sizeMax: 70,
  showLinks: false,
};

function getViewSize() {
  const el = document.getElementById('playground-canvas');
  return { w: el.clientWidth || 800, h: el.clientHeight || 600 };
}

// =========================================================================
// Add a shape
// =========================================================================
function addShape(shapeType) {
  const { w, h } = getViewSize();
  const cx = 0, cy = 0; // generated at origin, positioned via transform
  const size = rngRange(config.sizeMin, config.sizeMax);
  const pal = getPalette();
  const color = pal[Math.floor(nextRng() * pal.length)];
  const id = `pg-node-${nodeIdCounter++}`;

  let basePoly;
  switch (shapeType) {
    case 'triangle':
      basePoly = makeTriangle(cx, cy, size);
      break;
    case 'square':
      basePoly = makeSquare(cx, cy, size);
      break;
    case 'star':
      basePoly = makeStar(cx, cy, size, size * 0.4, 5);
      break;
    case 'blob':
      basePoly = makeBlob(cx, cy, size, size * 0.8, 0.3, 12);
      break;
    case 'circle':
    default:
      basePoly = makeCircle(cx, cy, size, 24);
      break;
  }

  const g = createWatercolourGroup(id, basePoly, color, config.layers, config.depth, config.displacement);

  // Random starting position
  const startX = w/2 + rngRange(-w/4, w/4);
  const startY = h/2 + rngRange(-h/4, h/4);
  g.setAttribute('transform', `translate(${startX.toFixed(1)}, ${startY.toFixed(1)})`);

  svgEl.appendChild(g);
  nodes.push({ id, x: startX, y: startY, vx: rngRange(-5, 5), vy: rngRange(-5, 5), el: g,
    shape: shapeType, color, size });

  ensureRunning();
}

// =========================================================================
// Force simulation loop
// =========================================================================
let running = false;
let cooldown = 0;

function ensureRunning() {
  cooldown = 120; // run at least 120 frames after each disturbance
  if (!running) {
    running = true;
    animId = requestAnimationFrame(tick);
  }
}

function tick() {
  try {
  const { w, h } = getViewSize();
  const cx = w / 2, cy = h / 2;

  // Keep viewBox in sync with container size (window resizes, etc.)
  if (svgEl) svgEl.setAttribute('viewBox', `0 0 ${w} ${h}`);

  for (let i = 0; i < nodes.length; i++) {
    const ni = nodes[i];
    // Center-pulling gravity (forceX/forceY toward center)
    const grav = config.gravity * 0.002;
    ni.vx += (cx - ni.x) * grav;
    ni.vy += (cy - ni.y) * grav;

    // Boundary repulsion — push back from edges, scaling with penetration
    const margin = 80;
    if (ni.x < margin)     ni.vx += (margin - ni.x) * 0.05;
    if (ni.x > w - margin) ni.vx += (w - margin - ni.x) * 0.05;
    if (ni.y < margin)     ni.vy += (margin - ni.y) * 0.05;
    if (ni.y > h - margin) ni.vy += (h - margin - ni.y) * 0.05;

    // Charge repulsion
    for (let j = i + 1; j < nodes.length; j++) {
      const nj = nodes[j];
      const dx = nj.x - ni.x, dy = nj.y - ni.y;
      let dist = Math.sqrt(dx*dx + dy*dy);
      if (dist < 10) dist = 10;
      const force = config.charge / (dist * dist);
      const fx = (dx/dist) * force;
      const fy = (dy/dist) * force;
      ni.vx -= fx; ni.vy -= fy;
      nj.vx += fx; nj.vy += fy;
    }
  }

  // Clustering force: nodes with the same attribute are attracted to each other
  if (clusterBy) {
    const clusterStrength = 0.008;
    for (let i = 0; i < nodes.length; i++) {
      for (let j = i + 1; j < nodes.length; j++) {
        const ni = nodes[i], nj = nodes[j];
        const sameCluster = clusterBy === 'color' ? ni.color === nj.color
          : clusterBy === 'shape' ? ni.shape === nj.shape
          : clusterBy === 'size' ? Math.abs(ni.size - nj.size) < 15
          : false;
        if (sameCluster) {
          const dx = nj.x - ni.x, dy = nj.y - ni.y;
          ni.vx += dx * clusterStrength;
          ni.vy += dy * clusterStrength;
          nj.vx -= dx * clusterStrength;
          nj.vy -= dy * clusterStrength;
        }
      }
    }
  }

  let totalV = 0;
  for (const n of nodes) {
    n.vx *= config.damping / 100;
    n.vy *= config.damping / 100;
    n.x += n.vx;
    n.y += n.vy;

    // Hard clamp — shapes cannot leave the viewport, bounce off edges
    if (n.x < 0)  { n.x = 0; n.vx = Math.abs(n.vx) * 0.3; }
    if (n.x > w)  { n.x = w; n.vx = -Math.abs(n.vx) * 0.3; }
    if (n.y < 0)  { n.y = 0; n.vy = Math.abs(n.vy) * 0.3; }
    if (n.y > h)  { n.y = h; n.vy = -Math.abs(n.vy) * 0.3; }

    totalV += Math.abs(n.vx) + Math.abs(n.vy);
    n.el.setAttribute('transform', `translate(${n.x.toFixed(1)}, ${n.y.toFixed(1)})`);
  }

  // Force lines
  if (forceLineGroup) {
    while (forceLineGroup.firstChild) forceLineGroup.removeChild(forceLineGroup.firstChild);
    if (config.showLinks) {
      for (let i = 0; i < nodes.length; i++) {
        for (let j = i + 1; j < nodes.length; j++) {
          const ni = nodes[i], nj = nodes[j];
          const dx = nj.x - ni.x, dy = nj.y - ni.y;
          const dist = Math.sqrt(dx*dx + dy*dy);
          if (dist < 200) {
            const line = document.createElementNS(SVG_NS, 'line');
            line.setAttribute('x1', ni.x.toFixed(1));
            line.setAttribute('y1', ni.y.toFixed(1));
            line.setAttribute('x2', nj.x.toFixed(1));
            line.setAttribute('y2', nj.y.toFixed(1));
            const opacity = Math.max(0, 1 - dist/200);
            line.setAttribute('stroke', '#1a1612');
            line.setAttribute('stroke-width', '0.5');
            line.setAttribute('stroke-opacity', opacity.toFixed(2));
            forceLineGroup.appendChild(line);
          }
        }
      }
    }
  }

  cooldown--;
  if (cooldown > 0 || totalV > 0.1) {
    animId = requestAnimationFrame(tick);
  } else {
    running = false;
  }
  } catch(e) { console.error('[tick] ERROR:', e); }
}

// =========================================================================
// Controls wiring
// =========================================================================
function wireControls() {
  // Shape buttons
  for (const btn of document.querySelectorAll('[data-shape]')) {
    btn.addEventListener('click', () => addShape(btn.dataset.shape));
  }

  // Sliders
  function wireSlider(id, key, scale) {
    const input = document.getElementById(`ctrl-${id}`);
    const display = document.getElementById(`val-${id}`);
    if (!input) return;
    input.addEventListener('input', () => {
      const v = parseFloat(input.value);
      display.textContent = v;
      config[key] = scale ? v * scale : v;
      ensureRunning();
    });
  }
  wireSlider('gravity', 'gravity', 1);
  wireSlider('charge', 'charge', 1);
  wireSlider('damping', 'damping', 1);
  wireSlider('opacity', 'opacity', 1);
  wireSlider('layers', 'layers', 1);
  wireSlider('displacement', 'displacement', 0.01);
  wireSlider('size-min', 'sizeMin', 1);
  wireSlider('size-max', 'sizeMax', 1);

  // Show links checkbox
  const linksCheck = document.getElementById('ctrl-show-links');
  if (linksCheck) {
    linksCheck.addEventListener('change', () => {
      config.showLinks = linksCheck.checked;
      ensureRunning();
    });
  }

  // Palette buttons
  for (const btn of document.querySelectorAll('[data-palette]')) {
    btn.addEventListener('click', () => {
      activePalette = btn.dataset.palette;
      for (const b of document.querySelectorAll('[data-palette]')) {
        b.classList.toggle('active', b.dataset.palette === activePalette);
      }
    });
  }

  // Clustering buttons
  for (const btn of document.querySelectorAll('[data-cluster]')) {
    btn.addEventListener('click', () => {
      const val = btn.dataset.cluster;
      clusterBy = clusterBy === val ? null : val;  // toggle
      // Update button states
      for (const b of document.querySelectorAll('[data-cluster]')) {
        b.classList.toggle('active', b.dataset.cluster === clusterBy);
      }
      cooldown = 300;
      ensureRunning();
    });
  }

  // Clear button
  document.getElementById('btn-clear')?.addEventListener('click', () => {
    nodes = [];
    nodeIdCounter = 0;
    while (svgEl.firstChild) svgEl.removeChild(svgEl.firstChild);
  });

  // Scatter button — big velocity kick + reset cooldown high
  document.getElementById('btn-scatter')?.addEventListener('click', () => {
    for (const n of nodes) {
      n.vx += rngRange(-25, 25);
      n.vy += rngRange(-25, 25);
    }
    cooldown = 300;
    ensureRunning();
  });
}

// =========================================================================
// Initialization — called from PureScript
// =========================================================================
export const initPlayground = () => {
  const container = document.getElementById('playground-canvas');
  if (!container) return;

  const { w, h } = getViewSize();

  // Create SVG
  const svg = document.createElementNS(SVG_NS, 'svg');
  svg.setAttribute('viewBox', `0 0 ${w} ${h}`);
  svg.setAttribute('preserveAspectRatio', 'xMidYMid meet');
  // Force lines go behind everything
  const flg = document.createElementNS(SVG_NS, 'g');
  flg.id = 'force-lines';
  svg.appendChild(flg);
  forceLineGroup = flg;

  container.appendChild(svg);
  svgEl = svg;

  wireControls();

  // Seed a few initial shapes
  const shapes = ['circle', 'triangle', 'square', 'blob', 'star'];
  for (let i = 0; i < 12; i++) {
    addShape(shapes[i % shapes.length]);
  }
};
