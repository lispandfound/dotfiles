// Banded colour scales, their colour bars, and raster panels. build.py puts this in the page.
const $ = i => document.getElementById(i);
const lerp = (a, b, t) => a + (b - a) * t;
const hex = h => [1, 3, 5].map(i => parseInt(h.slice(i, i + 2), 16));
const rgb = c => `rgb(${c})`;
const fmt = v => Math.round(v).toLocaleString('en-NZ');

// A palette: t in [0, 1] -> [r, g, b].
const ramp = stops => t => {
  const x = Math.min(.99999, Math.max(0, t)) * (stops.length - 1), i = x | 0;
  const a = hex(stops[i]), b = hex(stops[i + 1]);
  return a.map((v, k) => Math.round(lerp(v, b[k], x - i)));
};
const VIRIDIS = ramp(['#fde725', '#b5de2b', '#6ece58', '#35b779', '#1f9e89', '#26828e', '#31688e', '#3e4989', '#482878', '#440154']); // a material or state: velocity, density, Vs30
const HEAT = ramp(['#e4e2da', '#ffffcc', '#ffeda0', '#fed976', '#feb24c', '#fd8d3c', '#fc4e2a', '#e31a1c', '#bd0026', '#800026', '#4d0013']); // an amount from zero: slip, PGV, intensity
const BLUES = ramp(['#f7fbff', '#deebf7', '#c6dbef', '#9ecae1', '#6baed6', '#4292c6', '#2171b5', '#08519c', '#08306b']); // a time or duration, or a second amount
const DIVERGING = ramp(['#2166ac', '#f4f4f4', '#b2182b']); // a value about a centre: residual, ratio, rake. Use an odd number of bands

// edges (n + 1 of them) -> value -> [r, g, b] of its band. Values outside take the end bands.
const banded = (edges, palette) => {
  const n = edges.length - 1, c = Array.from({length: n}, (_, i) => palette(n > 1 ? i / (n - 1) : 0));
  const f = v => { let i = 0; while (i < n - 1 && v >= edges[i + 1]) i++; return c[i]; };
  f.edges = edges; f.c = c;
  return f;
};

// The colour bar: equal-width bands with the edges labelled. title is markup, so never data.
// For an open end: bar(el, scale, 'Slip (m)', v => v == 25 ? '25+' : v)
const bar = (el, scale, title, label = v => v) => {
  const n = scale.c.length, skip = n > 9 ? 2 : 1;
  el.innerHTML = `${title}<i>${scale.c.map(c => `<b style="background:${rgb(c)}"></b>`).join('')}</i><div>` +
    scale.edges.map((e, i) => i % skip ? '' : `<span style="left:${i / n * 100}%">${label(e)}</span>`).join('') + '</div>';
};

// A grid on a <canvas class="p">, row by row from the top; NaN or null stays blank.
// tell(i) is the text for cell i, shown in the element `out` on hover.
const panel = (canvas, values, rows, cols, scale, {name, tell, out} = {}) => {
  canvas.width = cols; canvas.height = rows;
  const g = canvas.getContext('2d'), im = g.createImageData(cols, rows);
  for (let i = 0; i < rows * cols; i++) if (values[i] != null && !Number.isNaN(values[i])) {
    im.data.set(scale(values[i]), 4 * i); im.data[4 * i + 3] = 255;
  }
  g.putImageData(im, 0, 0);
  canvas.setAttribute('role', 'img');
  if (name) canvas.setAttribute('aria-label', name);
  if (tell) canvas.onpointermove = e => {
    const b = canvas.getBoundingClientRect();
    const c = Math.min(cols - 1, Math.max(0, (e.clientX - b.left) / b.width * cols | 0));
    const r = Math.min(rows - 1, Math.max(0, (e.clientY - b.top) / b.height * rows | 0));
    const i = r * cols + c;
    if (values[i] != null && !Number.isNaN(values[i])) out.textContent = tell(i);
  };
};

// A line chart on an <svg>, redrawn to fit its width. series: [{name, color: 'var(--c1)', points: [[x, y], ...]}].
// Lines are labelled at their right-hand end, so there is no legend.
const lines = (svg, series, {x, y, xlabel, ylabel, height = 260}) => {
  const esc = s => String(s).replace(/[&<>"']/g, c => `&#${c.charCodeAt(0)};`);
  const draw = () => {
    const w = svg.clientWidth, L = 48, R = 112, T = 26, B = 44;
    if (!w) return;
    const X = v => L + (v - x[0]) / (x[x.length - 1] - x[0]) * (w - L - R);
    const Y = v => height - B - (v - y[0]) / (y[y.length - 1] - y[0]) * (height - T - B);
    svg.setAttribute('viewBox', `0 0 ${w} ${height}`); svg.style.height = height + 'px';
    // Labels at the ends, pushed apart to 16 px and kept above the axis numbers.
    const ends = series.map(s => ({s, at: Y(s.points[s.points.length - 1][1])})).sort((a, b) => a.at - b.at);
    ends.forEach((e, i) => { if (i) e.at = Math.max(e.at, ends[i - 1].at + 16); });
    for (let i = ends.length - 1, low = height - B - 4; i >= 0; i--, low -= 16) ends[i].at = Math.min(ends[i].at, low);
    svg.innerHTML =
      `<text x="0" y="13">${esc(ylabel)}</text><text x="${(L + w - R) / 2}" y="${height - 4}" text-anchor="middle">${esc(xlabel)}</text>` +
      y.map(v => `<path d="M${L} ${Y(v)}H${w - R}" stroke="var(--rule)"/><text x="${L - 8}" y="${Y(v) + 4}" text-anchor="end">${esc(v)}</text>`).join('') +
      x.map(v => `<path d="M${X(v)} ${height - B}v5" stroke="var(--ink)"/><text x="${X(v)}" y="${height - B + 19}" text-anchor="middle">${esc(v)}</text>`).join('') +
      series.map(s => `<path d="M${s.points.map(p => `${X(p[0]).toFixed(1)} ${Y(p[1]).toFixed(1)}`).join('L')}" fill="none" stroke="${s.color}" stroke-width="2"/>`).join('') +
      `<path d="M${L} ${T}V${height - B}H${w - R}V${T}Z" fill="none" stroke="var(--ink)"/>` +
      ends.map(e => `<text x="${w - R + 8}" y="${e.at + 4}" style="fill:${e.s.color};font-weight:700">${esc(e.s.name)}</text>`).join('');
  };
  new ResizeObserver(draw).observe(svg);
};
