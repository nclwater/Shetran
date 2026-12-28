// Figures of the chapter on overland and channel flow.
#import "../../manual_common/drawing.typ": *

#let _water = rgb("#99ccff")

#let flow-types = canvas(14, 9.2, {
  let thin = 0.6pt
  // grid lines
  for y in (0.7, 4.6, 8.4) { segment((0, y), (10, y), stroke: thin) }
  segment((3.1, 0.7), (3.1, 2.7), stroke: thin)
  segment((3.1, 3.9), (3.1, 8.4), stroke: thin)
  segment((9.7, 0.7), (9.7, 8.4), stroke: thin)
  // channel running down, with a bank on each side, and a tributary from the left
  for x in (6.2, 6.55, 7.25, 7.6) { segment((x, 0), (x, 8.4), stroke: thin) }
  node(0, 2.7, 6.9, 1.2, stroke: none)[]
  node(6.55, 0.75, 0.7, 3.8, stroke: none)[]
  segment((0, 2.7), (6.2, 2.7), stroke: thin)
  segment((0, 3.1), (6.55, 3.1), stroke: thin)
  segment((0, 3.5), (6.55, 3.5), stroke: thin)
  segment((0, 3.9), (6.2, 3.9), stroke: thin)
  segment((3.1, 3.5), (3.1, 3.9), stroke: thin)
  segment((3.1, 2.7), (3.1, 3.1), stroke: thin)
  segment((6.55, 0), (6.55, 3.1), stroke: thin)
  segment((6.55, 3.5), (6.55, 4.6), stroke: thin)
  segment((6.55, 4.6), (7.25, 4.6), stroke: thin)
  segment((6.55, 0.7), (7.25, 0.7), stroke: thin)
  segment((7.25, 0), (7.25, 4.6), stroke: thin)
  segment((7.6, 3), (9.7, 3), stroke: thin)
  note(8.7, 1.3, width: 2)[Grid element]
  note(4.6, 2.75, width: 3, size: 8pt)[Bank element]
  note(1.3, 3.14, width: 3, size: 8pt)[Channel link]
  let flow(a, b) = broad-arrow(a, b, both: true)
  flow((5.8, 1.5), (6.6, 1.5)); note(5.2, 1.7)[$Q_"GRD"$]
  flow((2.7, 3.7), (3.5, 3.7)); note(3.3, 3.95)[$Q_"GRD"$]
  flow((2.7, 6), (3.5, 6)); note(3.3, 6.2)[$Q_"GRD"$]
  flow((6.9, 4.2), (6.9, 5)); note(7.0, 3.72, size: 8pt)[$Q_"LNK"$]
  flow((6.2, 6.6), (7, 6.6)); note(7.0, 6.85, size: 8pt)[$Q_"BNK"$]
  flow((4.8, 8), (4.8, 8.8)); note(5, 8.5)[$Q_"BC"$]
  flow((6.9, 8), (6.9, 8.8)); note(7.1, 8.5)[$Q_"BC"$]
})

#let flow-type-key = {
  set text(size: 9pt)
  set align(left)
  grid(columns: (1.4cm, 12cm), row-gutter: 0.7em,
    [$Q_"GRD"$], [Manning resistance flow equation between two grid or bank elements],
    [$Q_"BNK"$], [Manning resistance flow equation for inflow from a grid or bank element into a channel link; or flat-crested weir equation for overbank flooding],
    [$Q_"LNK"$], [Manning resistance flow equation between two channel links of varying cross-section],
    [$Q_"BC"$], [Flux boundary conditions: (a) flat-crested weir (channel only); (b) prescribed flow rate; (c) flow is a polynomial function of water depth],
  )
}

#let overland-processes = canvas(13, 6.2, {
  let ground = rgb("#d9b36c")
  smooth((0, 0.9), (2.2, 1.2), (3.5, 2.1), (4.6, 2.8), (5.8, 4.1), (6.3, 5.1), (6.9, 5.5), (7.5, 5.1), (8.1, 4.1), (9.6, 2.5), (11.4, 1.9), (13, 1.3), stroke: 1.2pt + rgb("#7a4a12"))
  smooth((0, 0.9), (2.2, 1.2), (3.5, 2.1), (4.6, 2.8), (5.8, 4.1), (6.3, 5.1), (6.9, 5.5), (7.5, 5.1), (8.1, 4.1), (9.6, 2.5), (11.4, 1.9), (13, 1.3),
    then: ((13, 6.2), (0, 6.2)), fill: ground, stroke: none)
  smooth((5.8, 4.1), (6.3, 5.1), (6.9, 5.5), (7.5, 5.1), (8.1, 4.1), fill: _water, stroke: none)
  segment((5.8, 4.1), (8.1, 4.1), stroke: 0.7pt + rgb("#1f3f8f"))
  arrow((6.9, 0), (6.9, 1.2)); note(5.6, 0.1)[rainfall]
  arrow((8.4, 3), (8.8, 2)); note(9.9, 0.9, width: 2.6)[free surface evaporation]
  arrow((4.7, 2.3), (5.5, 3.1)); note(5.4, 1.6, width: 2)[overland flow]
  arrow((3.4, 1.4), (3.4, 2.8), both: true); note(3, 2.95, width: 2.6)[infiltration/ exfiltration]
  note(6.95, 3.2, width: 2)[channel flow]
  arrow((7, 4.5), (8.2, 5), both: true); note(9.8, 4.8, width: 2.8)[stream-aquifer interaction]
})

// Grid element on the left and channel link on the right; levels are y coordinates.
#let _section(title, letter, ground, bank, channel, arrow-body) = canvas(4.7, 4.9, {
  note(2.35, 0, width: 4.7, size: 8.5pt)[(#letter) #title]
  node(0, ground, 2.7, 0.35, fill: _water, stroke: 0.6pt)[]
  segment((0, ground), (0, 4.8))
  node(2.7, channel, 0.8, 4.2 - channel, fill: _water, stroke: 0.6pt)[]
  segment((2.7, bank), (2.7, 4.2), (3.5, 4.2), (3.5, bank), stroke: 1.8pt)
  segment((2.7, 4.2), (2.7, 4.8))
  segment((3.5, 4.8), (3.5, 1.7), (4.6, 1.7))
  arrow-body
})

#let overbank-cases = grid(columns: 3, column-gutter: 0.4cm,
  _section([Undrowned inflow; without banks, channel bank-full elevation lower than grid elevation], "a", 2.6, 2.95, 3.9,
    arrow((2.4, 2.4), (3.1, 2.4), (3.1, 3.4))),
  _section([Flooded grid, no inflow; channel bank-full elevation higher than grid elevation], "b", 2.6, 2, 3.9, none),
  _section([Overbank flow; without banks], "c", 2.9, 3.25, 2.3, arrow((3.1, 2.1), (1.9, 2.1))),
)
