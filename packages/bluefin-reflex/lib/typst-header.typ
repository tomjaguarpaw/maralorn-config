#let px = 1in / 96
#let ink = rgb("#0b1422")
#let deep-edge = rgb("#94a9ff")
#let light-edge = rgb("#e0e7ff")
#let deep-glow = rgb(32, 64, 255, 217)
#let light-glow = rgb(111, 140, 255, 204)
#let deep-fill = gradient.linear(
  (rgb(140, 165, 255, 140), 0%),
  (rgb(32, 64, 255, 77), 48%),
  (rgb(32, 64, 255, 117), 100%),
  angle: 90deg,
)
#let light-fill = gradient.linear(
  (rgb(205, 218, 255, 158), 0%),
  (rgb(111, 140, 255, 102), 48%),
  (rgb(111, 140, 255, 143), 100%),
  angle: 90deg,
)
#let elbow-fill = gradient.linear(rgb(110, 140, 255, 133), rgb(
  32,
  64,
  255,
  117,
))
#let frost = rgb(220, 229, 255, 224)
#let chrome-font = ("Oxanium", "B612", "DejaVu Sans")
#let text-font = ("Saira", "B612", "DejaVu Sans")
#let pad = 8 * px
#let arm = 36 * px
#let band = 26 * px
#let gap = 6 * px
#let fil = 8 * px
#let inset = 12 * px
#let haze(glow) = ((28, 10%), (18, 14%), (10, 20%), (5, 30%)).map(((w, a)) => (
  (w * px) + glow.transparentize(100% - a)
))
#let holo(shape, fill, edge, glow) = {
  shape(fill: black, stroke: none)
  shape(fill: fill, stroke: none)
  for s in haze(glow) { shape(fill: none, stroke: s) }
  shape(fill: none, stroke: 2 * px + edge)
}
#let grid-tiling(size, color) = tiling(size: (size, size), {
  place(rect(width: size, height: 1 * px, fill: color))
  place(rect(width: 1 * px, height: size, fill: color))
})
#let backdrop = {
  place(rect(width: 100%, height: 100%, fill: gradient.radial(
    (rgb("#081646"), 0%),
    (rgb("#020514"), 55%),
    (black, 100%),
    center: (50%, 45%),
    radius: 64%,
  )))
  place(rect(width: 100%, height: 100%, fill: grid-tiling(32 * px, rgb(
    40,
    70,
    255,
    18,
  ))))
}
#let scanlines = place(rect(width: 100%, height: 100%, fill: tiling(
  size: (3 * px, 3 * px),
  place(rect(width: 3 * px, height: 1 * px, fill: rgb(150, 175, 255, 9))),
)))
#let chrome-text(size, body) = text(
  font: chrome-font,
  size: size,
  weight: "bold",
  tracking: 1.5 * px,
  fill: white,
  upper(body),
)
#let stamp = sys.inputs.at("rendered", default: none)
#let dialog-frame(end: true, label: none) = place(top + left, layout(page => {
  let (pw, ph) = (page.width, page.height)
  let x0 = pad
  let x1 = pw - pad
  let y0 = pad
  let y1 = if end { ph - pad } else { ph + 60 * px }
  let cap-left = x1 - band
  let band-right = cap-left - gap
  backdrop
  let elbow(fill: none, stroke: none) = place(curve(
    fill: fill,
    stroke: stroke,
    curve.move((x0, y0 + 16 * px)),
    curve.quad((x0, y0), (x0 + 16 * px, y0)),
    curve.line((band-right, y0)),
    curve.line((band-right, y0 + band)),
    curve.line((x0 + arm + fil, y0 + band)),
    curve.quad((x0 + arm, y0 + band), (x0 + arm, y0 + band + fil)),
    ..if end {
      (
        curve.line((x0 + arm, y1)),
        curve.line((x0 + 14 * px, y1)),
        curve.quad((x0, y1), (x0, y1 - 14 * px)),
      )
    } else {
      (curve.line((x0 + arm, y1)), curve.line((x0, y1)))
    },
    curve.close(),
  ))
  let cap(fill: none, stroke: none) = place(dx: cap-left, dy: y0, rect(
    width: band,
    height: band,
    radius: (right: band / 2),
    fill: fill,
    stroke: stroke,
  ))
  let slate(fill: none, stroke: none) = place(
    dx: x0 + arm + gap,
    dy: y0 + band + fil,
    rect(
      width: x1 - x0 - arm - gap,
      height: y1 - y0 - band - fil,
      fill: fill,
      stroke: stroke,
    ),
  )
  holo(slate, frost, deep-edge, deep-glow)
  slate(fill: gradient.linear(
    (rgb(255, 255, 255, 115), 0%),
    (rgb(255, 255, 255, 0), 35%),
    (rgb(255, 255, 255, 0), 100%),
    angle: 25deg,
  ))
  slate(fill: grid-tiling(24 * px, rgb(32, 64, 255, 18)))
  place(dx: x0 + arm + gap, dy: y0 + band + fil, rect(
    width: x1 - x0 - arm - gap,
    height: 2 * px,
    fill: white,
  ))
  holo(elbow, elbow-fill, deep-edge, deep-glow)
  holo(cap, light-fill, light-edge, light-glow)
  place(dx: x0 + arm, dy: y0, box(
    width: band-right - x0 - arm - 10 * px,
    height: band,
    align(right + horizon, chrome-text(11 * px, [#if label != none [#label#h(
          14 * px,
        )]#stamp])),
  ))
}))
#let page-label = context {
  let total = counter(page).final().first()
  if total > 1 [Seite #counter(page).get().first()/#total]
}
#set page(
  width: 1080 * px,
  height: auto,
  margin: (
    left: pad + arm + gap + inset,
    top: pad + band + fil + inset,
    right: pad + inset,
    bottom: pad + inset,
  ),
  fill: black,
  background: dialog-frame(),
  foreground: scanlines,
)
#set text(font: text-font, size: 15 * px, fill: ink)
#let options-frame = place(top + left, layout(page => {
  let elbow(fill: none, stroke: none) = place(dx: pad, dy: -60 * px, rect(
    width: arm,
    height: page.height + 60 * px - pad,
    radius: (bottom-left: 14 * px),
    fill: fill,
    stroke: stroke,
  ))
  backdrop
  holo(elbow, elbow-fill, deep-edge, deep-glow)
}))
#let holo-block(fill, edge, glow, radius, body) = block(
  width: 100%,
  fill: black,
  radius: radius,
  haze(glow).fold(
    block(
      width: 100%,
      fill: fill,
      radius: radius,
      stroke: 2 * px + edge,
      inset: inset,
      body,
    ),
    (inner, s) => block(width: 100%, radius: radius, stroke: s, inner),
  ),
)
#let dialog-options(columns, entries) = {
  grid(
    columns: (1fr,) * columns,
    column-gutter: 8 * px,
    row-gutter: 8 * px,
    ..entries
      .enumerate()
      .map(((i, (key, label))) => {
        let (fill, edge, glow) = if calc.even(calc.quo(i, columns)) {
          (deep-fill, deep-edge, deep-glow)
        } else {
          (light-fill, light-edge, light-glow)
        }
        let cap = calc.rem(i, columns) == columns - 1 or i == entries.len() - 1
        let radius = if cap { (right: 24 * px) } else { 0pt }
        holo-block(fill, edge, glow, radius, grid(
          columns: (auto, 1fr),
          column-gutter: 8 * px,
          align: (left + horizon, right + horizon),
          box(
            fill: light-edge,
            radius: 2 * px,
            inset: (x: 6 * px, y: 3 * px),
            text(
              font: chrome-font,
              size: 15 * px,
              weight: "bold",
              fill: ink,
              key,
            ),
          ),
          chrome-text(15 * px, label.replace(regex("[_./]"), m => (
            m.text + "\u{200B}"
          ))),
        ))
      }),
  )
}
