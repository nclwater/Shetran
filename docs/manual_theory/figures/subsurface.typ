// Figures of the chapter on the variably saturated subsurface.
#import "../../manual_common/drawing.typ": *

#let _blue = rgb("#1f3f8f")

#let _brace(x, top, bottom) = {
  let mid = (top + bottom) / 2
  smooth((x, top), (x - 0.2, top + 0.15), (x - 0.2, mid - 0.2), (x - 0.4, mid))
  smooth((x - 0.4, mid), (x - 0.2, mid + 0.2), (x - 0.2, bottom - 0.15), (x, bottom))
}

#let subsurface-processes = canvas(13, 7.6, {
  let column(x, layers) = {
    let (top, side) = (rgb("#80e5cc"), rgb("#9fcfb5"))
    segment((x, 1.2), (x + 1, 0.7), (x + 2, 0.9), (x + 1.3, 1.3), closed: true, fill: top, stroke: 0.6pt + _blue)
    segment((x + 1.3, 1.3), (x + 2, 0.9), (x + 2, 6.9), (x + 1.3, 7.4), closed: true, fill: side)
    segment((x, 1.2), (x + 1.3, 1.3), (x + 1.3, 7.4), (x, 7.3), closed: true, fill: white)
    if layers {
      segment((x, 3.1), (x + 1.3, 3.2), (x + 1.3, 4.6), (x, 4.5), closed: true, fill: rgb("#e8cd86"))
      for i in range(1, 13) {
        let y = 1.2 + i * 0.47
        segment((x, y), (x + 1.3, y + 0.1), stroke: (paint: luma(120), thickness: 0.4pt, dash: "dashed"))
      }
    }
  }
  column(5.4, true)
  column(10, false)
  let level(y, body) = {
    segment((4.4, y), (5.4, y), stroke: (thickness: 0.7pt, dash: "dashed"))
    segment((4.75, y - 0.3), (5.05, y - 0.3), (4.9, y - 0.03), closed: true, fill: rgb("#99ccff"), stroke: 0.5pt)
    note(3.6, y - 0.35, width: 1.7, body)
  }
  level(0.9, [surface water])
  level(2.7, [water table])
  level(4, [piezometric surface])
  _brace(2.6, 1, 2.75)
  _brace(2.6, 2.85, 7.3)
  note(1.1, 1.5, width: 2.1)[*unsaturated zone*]
  note(1.1, 4.7, width: 2.1)[*saturated zone*]
  arrow((6, 1.3), (6, 2.2), both: true)
  arrow((6, 4.9), (6, 6.1), both: true)
  note(4.6, 5.2, width: 1.4)[vertical flows]
  for y in (1, 2.4, 3.3, 4.3) { arrow((7.5, y), (9.9, y), both: true) }
  note(8.7, 0.1, width: 2)[lateral flows]
})

#let _plot(title, unit, ticks, points) = canvas(6.6, 6, {
  node(0, 0, 6.4, 6, stroke: 0.6pt + _blue)[]
  note(3.2, 0.15, width: 6, size: 10pt, title)
  note(0.4, 0.75, unit)
  segment((1.7, 1.2), (1.7, 4.7), (5.7, 4.7))
  for (i, tick) in ticks.enumerate() {
    let y = 4.7 - 3.5 * i / (ticks.len() - 1)
    segment((1.5, y), (1.7, y))
    place(dx: 0.3cm, dy: y * 1cm - 0.17cm, block(width: 1.1cm, align(right, tick)))
  }
  for i in range(6) {
    segment((1.7 + i * 0.75, 4.7), (1.7 + i * 0.75, 4.85))
    note(1.7 + i * 0.75, 4.95, width: 0.7)[#(i / 10)]
  }
  note(3.6, 5.45, width: 4.5)[Volumetric water content]
  smooth(..points.map(((x, y)) => (1.7 + x * 7.5, 4.7 - 3.5 * y)), stroke: 1.2pt + _blue)
})

// Points are read off the figure in the report: water content, height as a fraction of the axis.
#let soil-characteristics = grid(columns: 2, column-gutter: 0.5cm,
  _plot([Hydraulic conductivity], [cm hr#super[−1]], ([10#super[−4]], [10#super[−3]], [10#super[−2]], [10#super[−1]], [1], [10]),
    ((0.09, 0.06), (0.13, 0.27), (0.18, 0.49), (0.23, 0.67), (0.3, 0.81), (0.38, 0.9), (0.49, 1))),
  _plot([Pressure potential], [pF], ([0], [2], [4], [6], [8]),
    ((0.06, 1), (0.09, 0.7), (0.12, 0.38), (0.15, 0.22), (0.2, 0.18), (0.3, 0.16), (0.4, 0.145), (0.46, 0.115), (0.48, 0.08), (0.49, 0.03))),
)
