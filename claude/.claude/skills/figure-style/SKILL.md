---
name: figure-style
description: Jake's house style for artifacts, web pages and charts - white scientific figures with discrete (banded) colour scales, black text, thin black frames and no decoration. Load BEFORE writing or restyling any artifact, HTML page, dashboard, chart, map or 3D view, and start from its template. Loads Anthropic's default design guidance (the artifact server's guide and the dataviz skill) first, then overrides only its look: palette, ground, type and decoration.
---

# Figure style

Jake picked this style from the Maule pilot page ("clean clear colours, the discrete
colours"). Pages should look like a good figure in a paper: the data carries the colour
and everything else stays out of its way.

## Use it

0. **Load Anthropic's default guidance first, every time.** This style is a layer on top
   of it, not a replacement.
   - Artifact or page: call the artifact server's `guide` with `intent` (unless already done
     for this artifact), then `guide` with `topic: "pages"` and `topic: "design"`, and
     `topic: "diagrams"` if the page has a diagram.
   - Any chart, map, colour bar or stat: load the `dataviz` skill and use its method
     (choosing the form, mark specs, axes, labelling, hover and interaction rules).
1. Copy `template.html` to the working folder as `<name>.src.html`. Keep its `<head>` and
   script order, and replace the title, the search description and the body. Delete the
   CSS you don't use.
2. Build it, which puts in the fonts and `scales.js`:
   `uv run --no-project ~/.claude/skills/figure-style/build.py name.src.html name.html`
3. Look at the result once in light, dark and at phone width, then publish the built file.

Everything in that guidance still applies: the page rules (title, `claude:search` meta,
viewport, 400 px and 700 px widths, light/dark/unset themes, export, escaping, script
safety), its content rules (finding as the title, check every claim, no filler) and the
dataviz method. This style replaces only the **look**: the guide's colour fields, Google
fonts, illustrated hero picture and design cards, and dataviz's palette. Where the two
disagree on any of those, this style wins; on anything else, follow the guidance.

Slides, Claude Docs and matplotlib can't use the template. Follow the rules below in them,
with the palettes' hex values from `scales.js`. In matplotlib, use `BoundaryNorm` with a
`ListedColormap`.

## Rules

1. **Ground.** White, or near-black in dark mode. Black text, 1 px black frames, square
   corners. No cards, shadows, gradients, tinted boxes or icons.
2. **Colour is for data.** Text and controls are black and white. `--accent` is only for
   focus, sliders and checkboxes.
3. **Continuous values get discrete bands.** Use `banded(edges, palette)` with 7 to 11
   bands, and `bar()` to label the edges. Never a smooth gradient. Edges are round numbers
   and may be uneven, closer together where the detail matters. Mark an open end: `25+`.
4. **One palette for each kind of quantity,** the same all through the page:

   | Palette | For |
   | --- | --- |
   | `VIRIDIS` | a material or state: velocity, density, Vs30 |
   | `HEAT` | an amount from zero: slip, PGV, intensity |
   | `BLUES` | a time or duration, or a second amount |
   | `DIVERGING` | a value about a centre: residual, ratio, rake. Odd number of bands, so the centre is grey |

5. **Lines and categories** use `--c1` to `--c4`, in order, labelled on the mark and not in
   a legend. More than four: split into panels, or draw the rest in `--soft`.
6. **Compared panels share one scale and one colour bar.** Stack them when they are wide.
   Key numbers (mean, largest) go at the right of each panel's `h3`.
7. **Words.** An `h1` or `h2` says what the figure shows ("Both models put the slip in the
   same two places"), not its topic. A caption says how to read it: direction,
   exaggeration, averaging, symbols. Put units in the colour bar's title. Sources and
   caveats go in the footer.
8. **Data is drawn as it is.** Cells stay square-edged (`image-rendering: pixelated`), and
   missing values are blank. Hovering reads out the values, in words.
9. **Type.** DejaVu Sans, sentence case, body text at most 68 characters wide, nothing under
   13 px.

Pages with no data (a write-up, a tool) use the same ground, type, frames and controls, in
black and white. Don't add a chart for the sake of colour.

## What's in `scales.js`

- `ramp(stops)`, `banded(edges, palette)`, `bar(el, scale, title, label)`: the scales.
- `panel(canvas, values, rows, cols, scale, {name, tell, out})`: a grid with hover.
- `lines(svg, series, {x, y, xlabel, ylabel})`: a line chart, where `x` and `y` are the ticks.
- `$`, `lerp`, `hex`, `rgb`, `fmt`: small helpers.

For a 3D view in this style (cut-open block, draped surface, orbit controls), copy the
viewer from `~/src/chilean_pilot/maule/viz/page.src.html`, the page the style came from.
