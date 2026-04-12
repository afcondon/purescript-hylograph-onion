// FFI for Demo.Main — only the force simulation starter.
// All other DOM FFI is in Demo.Dom.

export const startForceSimulation = (nodeArray) => (config) => () => {
  const nodes = nodeArray.map(n => ({
    id: n.id, x: n.x, y: n.y,
    vx: (Math.random() - 0.5) * 2,
    vy: (Math.random() - 0.5) * 2,
  }));
  const { cx, cy, gravity, charge, damping, minDist } = config;
  let frame = 0;
  function tick() {
    for (let i = 0; i < nodes.length; i++) {
      const ni = nodes[i];
      ni.vx += (cx - ni.x) * gravity;
      ni.vy += (cy - ni.y) * gravity;
      for (let j = i + 1; j < nodes.length; j++) {
        const nj = nodes[j];
        const dx = nj.x - ni.x, dy = nj.y - ni.y;
        let dist = Math.sqrt(dx*dx + dy*dy);
        if (dist < minDist) dist = minDist;
        const force = charge / (dist * dist);
        ni.vx -= (dx/dist) * force;
        ni.vy -= (dy/dist) * force;
        nj.vx += (dx/dist) * force;
        nj.vy += (dy/dist) * force;
      }
    }
    let totalV = 0;
    for (const n of nodes) {
      n.vx *= damping;
      n.vy *= damping;
      n.x += n.vx;
      n.y += n.vy;
      totalV += Math.abs(n.vx) + Math.abs(n.vy);
      const el = document.getElementById(n.id);
      if (el) el.setAttribute('transform', `translate(${n.x.toFixed(1)}, ${n.y.toFixed(1)})`);
    }
    frame++;
    if (frame < 60 || totalV > 0.1) requestAnimationFrame(tick);
  }
  requestAnimationFrame(tick);
};
