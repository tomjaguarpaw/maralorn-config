#let px = 1in / 96
#let hull = rgb("#070d18")
#let signal-deep = rgb("#2040ff")
#let signal = rgb("#6f8cff")
#let on-signal = rgb("#f4f8ff")
#let slate = rgb("#e8edf3")
#let ink = rgb("#0b1422")
#let arm = 36 * px
#let band = 26 * px
#let gap = 6 * px
#let slate-gap = 8 * px
#let inset = 10 * px
#let chrome-font = ("B612", "DejaVu Sans")
#let dialog-frame(end: true, label: none) = {
  place(top + left, rect(
    width: arm,
    height: 100%,
    fill: signal-deep,
    radius: (top-left: 16 * px, bottom-left: if end { 14 * px } else { 0pt }),
  ))
  place(top + left, dx: arm, rect(
    width: 100% - arm - gap - band,
    height: band,
    fill: signal-deep,
  ))
  place(top + right, rect(
    width: band,
    height: band,
    fill: signal,
    radius: (right: band / 2),
  ))
  if label != none {
    place(top + right, dx: -(band + gap + inset), box(height: band, align(
      horizon,
      text(font: chrome-font, size: 14 * px, weight: "bold", fill: on-signal, label),
    )))
  }
  place(top + left, dx: arm, dy: band, rect(
    width: slate-gap,
    height: slate-gap,
    fill: signal-deep,
  ))
  place(top + left, dx: arm, dy: band, circle(radius: slate-gap, fill: hull))
  place(top + left, dx: arm + gap, dy: band + slate-gap, rect(
    width: 100% - arm - gap,
    height: 100% - band - slate-gap,
    fill: slate,
    stroke: (top: 2 * px + signal),
  ))
}
#set page(
  width: 1080 * px,
  height: auto,
  margin: (
    left: arm + gap + inset,
    top: band + slate-gap + 2 * px + inset,
    rest: inset,
  ),
  fill: hull,
  background: dialog-frame(),
)
#set text(font: "Libertinus Serif", size: 15 * px, fill: ink)
#let page-label = context {
  let total = counter(page).final().first()
  if total > 1 [Seite #counter(page).get().first()/#total ␣]
}
#let options-frame = place(top + left, rect(
  width: arm,
  height: 100%,
  fill: signal-deep,
  radius: (bottom-left: 14 * px),
))
#let dialog-options(columns, entries) = {
  set text(font: chrome-font, size: 16 * px, weight: "bold")
  grid(
    columns: (1fr,) * columns,
    column-gutter: 3 * px,
    row-gutter: 6 * px,
    ..entries.enumerate().map(((i, (key, label))) => {
      let (fill, fg, badge, badge-fg) = if calc.even(calc.quo(i, columns)) {
        (signal-deep, on-signal, signal, hull)
      } else {
        (signal, hull, signal-deep, on-signal)
      }
      let cap = calc.rem(i, columns) == columns - 1 or i == entries.len() - 1
      block(
        width: 100%,
        fill: fill,
        inset: 12 * px,
        radius: if cap { (right: 24 * px) } else { 0pt },
        grid(
          columns: (auto, 1fr),
          column-gutter: 8 * px,
          align: (left + horizon, right + horizon),
          box(fill: badge, inset: (x: 6 * px, y: 3 * px), text(fill: badge-fg, key)),
          text(fill: fg, label.replace(regex("[_./]"), m => m.text + "\u{200B}")),
        ),
      )
    }),
  )
}
