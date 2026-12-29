// Figures of the chapter on evapotranspiration and interception.
#import "../../manual_common/drawing.typ": *

#let _leaf = rgb("#336633")
#let _wood = rgb("#663300")
#let _soil = rgb("#99b399")
#let _water = rgb("#ccffff")

// Tree with its foot at x, y; the crown is about 6 wide and 3 high.
#let _tree(x, y) = {
  segment((x - 0.35, y + 0.1), (x - 0.25, y - 1.6), (x - 1.2, y - 2.6), (x - 0.1, y - 1.9), (x + 1.3, y - 2.6), (x + 0.3, y - 1.5),
    (x + 0.35, y + 0.1), closed: true, fill: _wood, stroke: none)
  for (dx, dy, w, h) in ((-2.6, -3.4, 2.4, 1.5), (-1.8, -4.4, 2.6, 2), (-0.6, -4.8, 2.4, 2.4), (0.6, -4.2, 2.3, 1.9), (0.9, -3.2, 1.8, 1.2)) {
    place(dx: (x + dx) * 1cm, dy: (y + dy) * 1cm, ellipse(width: w * 1cm, height: h * 1cm, fill: _leaf))
  }
}

#let _roots(x, y, depth) = for (dx, d, bend) in ((-2, 0.45, 0.6), (-1.3, 0.75, 0.3), (-0.4, 1, 0), (0.4, 0.85, 0), (1.2, 0.7, 0.2), (2, 0.4, 0.5)) {
  smooth((x + dx * 0.1, y), (x + dx * 0.55, y + depth * d * 0.45 + bend * 0.1), (x + dx, y + depth * d), stroke: 2pt + _wood)
}

#let et-processes = canvas(14, 11, {
  // ground
  segment((0, 8.4), (14, 8.4), (14, 11), (0, 11), closed: true, fill: _soil, stroke: none)
  segment((0, 8.4), (14, 8.4), stroke: 1pt + _leaf)
  _roots(7, 8.5, 1.5)
  _tree(7, 8.4)
  // cloud and rain
  for (x, y, w, h) in ((4.8, 0.4, 2, 1), (5.7, 0, 2.4, 1.4), (7.3, 0.3, 2, 1.1)) {
    place(dx: x * 1cm, dy: y * 1cm, ellipse(width: w * 1cm, height: h * 1cm, fill: luma(180)))
  }
  for x in (5.6, 6.6, 7.6, 8.6) { arrow((x, 1.6), (x, 2.7), colour: rgb("#1f3f8f")) }
  note(4.2, 2)[Rainfall]
  node(5.9, 4.4, 2.2, 0.5, fill: _water, stroke: none)[Interception]
  // upward fluxes
  broad-arrow((7, 9.4), (3.6, 3.8), fill: _water, width: 9pt, head: 14pt)
  note(2.1, 3.2, width: 3)[Transpiration of water taken up by roots]
  broad-arrow((9, 5.2), (10.6, 3.9), fill: _water, width: 9pt, head: 14pt)
  note(12.3, 3.2, width: 3.2)[Evaporation of intercepted water from canopy]
  broad-arrow((1.6, 9.3), (1.6, 7.6), fill: _water, width: 9pt, head: 14pt)
  note(1.6, 6.6, width: 2.6)[Evaporation from soil]
  // downward fluxes
  for x in (4.5, 5.3, 8.5, 9.3) { arrow((x, 6.6), (x, 7.6)) }
  note(11.2, 6.5, width: 2.6)[Drainage from canopy]
  note(11.8, 7.35, width: 4.2)[Net rainfall reaching soil]
  for x in (10.9, 11.7, 12.5) { arrow((x, 7.85), (x, 8.7)) }
  note(10.6, 9.9, width: 4.6)[Uptake of water in root zone]
})

#let et-ratio = canvas(9, 5.6, {
  segment((1.4, 0), (1.4, 4.4), (8.6, 4.4))
  segment((1.2, 0.4), (1.4, 0.4))
  note(1, 0.22, width: 0.4)[1]
  note(1, 4.22, width: 0.4)[0]
  note(0.4, 2, width: 1)[$E_a \/ E_p$]
  segment((2.1, 4.4), (6.4, 0.4), (7.9, 0.4), (7.9, 4.4), stroke: 1.2pt)
  segment((6.4, 0.4), (6.4, 4.4), stroke: 0.7pt)
  note(2.1, 4.5, width: 1)[$psi_w$]
  note(6.4, 4.5, width: 1)[$psi_L$]
  note(7.9, 4.5, width: 1)[$psi_s$]
  note(5, 5.1, width: 5)[Soil moisture tension $psi$]
})

#let canopy-cover = canvas(12.5, 5.6, {
  let (bare, able, now) = (rgb("#3f51b5"), rgb("#ccffff"), rgb("#99ccff"))
  node(0, 0, 5.6, 5.6, fill: able)[]
  smooth((0.4, 0.9), (0.8, 0.5), (1.3, 1.1), (0.9, 1.7), closed: true, fill: now)
  smooth((1.9, 0.6), (2.6, 0.4), (3.4, 1), (2.7, 1.9), closed: true, fill: now)
  smooth((0.4, 2.7), (0.9, 2.3), (1.3, 2.5), (0.6, 2.95), closed: true, fill: now)
  smooth((1.4, 3), (1.9, 3.1), (2.1, 4.6), (1.5, 5.2), (1.3, 4.2), closed: true, fill: now)
  smooth((0.3, 4.8), (0.7, 4.6), (1, 4.9), (0.6, 5.2), closed: true, fill: now)
  segment((2.4, 5.6), (2.5, 4.9), (2.9, 4), (2.8, 2.9), (2.7, 2.2), (3.7, 2.1), (4.2, 1.4), (5.1, 0.8), (5.6, 1), (5.6, 5.6),
    closed: true, fill: bare)
  for (y, colour, body) in ((0.4, bare, [Fraction of bare ground: $1 - p$]),
    (1.9, able, [Fraction of ground that can be covered by vegetation: $p$]),
    (3.4, now, [Fraction of ground covered by vegetation at a given time: $p p'$])) {
    node(6.4, y, 0.7, 0.7, fill: colour)[]
    place(dx: 7.4cm, dy: y * 1cm, block(width: 4.8cm, body))
  }
})

#let transpiration-model = canvas(14, 9.5, {
  segment((2.4, 4.8), (8, 4.8), (8, 8.6), (7.4, 8), (6.8, 8.7), (6, 8), (5.2, 8.8), (4.3, 8), (3.4, 8.7), (2.9, 8), (2.4, 8.5),
    closed: true, fill: rgb("#8fcfae"))
  _roots(5, 4.9, 2.5)
  _tree(5, 4.8)
  segment((0.4, 4.8), (10.4, 4.8), stroke: 0.7pt + _leaf)
  segment((0.4, 7.8), (10.4, 7.8))
  arrow((1.7, 4.8), (1.7, 7.8), both: true)
  note(0.8, 5.9, width: 1.4)[Root zone]
  for i in range(8) {
    let y = 5 + i * 0.37
    dot(7.6, y)
    arrow((7.6, y), (8.8, y - 0.25))
  }
  node(5.5, 6.9, 1.9, 0.85, fill: rgb("#8fcfae"), stroke: none)[Root distribution]
  note(9.8, 5.7, width: 2)[Calculation of $E_a$ for each node]
  segment((10.7, 4.8), (11.1, 4.8), (11.1, 7.8), (10.7, 7.8))
  arrow((11.5, 6.6), (11.5, 4.9))
  note(11.3, 4.4)[ERZ]
  note(12.7, 5.1, width: 2.2)[Summation to give total transpiration]
  note(5.2, 9, width: 4)[Soil column]
})
