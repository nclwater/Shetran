// Figures of the nitrate chapter.
#import "../../manual_common/drawing.typ": *

#let _organic = rgb("#f3e6c8")
#let _mineral = rgb("#d6e6f5")
#let _brown = rgb("#7a5a1e")
#let _blue = rgb("#1f3f8f")
#let _green = rgb("#2c7a3f")

#let _label(x, y, width: auto, body) = note(x, y, width: width, size: 8pt, fill: white, body)

// Nitrogen cycle: sources on top, the three groups of pools in a row, losses on the right and below.
#let nitrogen-cycle = canvas(16, 9.6, {
  let source(x, width, body) = node(x, 0, width, 0.9, radius: 3pt, fill: luma(245), text(size: 8pt, body))
  source(0, 4.6)[Leaf litter, crop residues, \ dead roots, manure]
  source(5.1, 2.2)[Fertiliser]
  source(7.8, 2.6)[Atmospheric \ deposition]
  source(11, 2)[Plants]
  source(13.5, 2.5)[Gases lost \ to the air]
  segment((0, 1.6), (16, 1.6), stroke: 1pt + luma(120))
  note(0, 1.7, size: 8pt, text(fill: luma(90))[Ground surface])

  node(0.6, 4.6, 3.4, 1.7, radius: 8pt, fill: _organic)[*Organic nitrogen* \ litter, manure, \ humus]
  node(6.4, 4.6, 2.6, 1.7, radius: 8pt, fill: _mineral)[*Ammonium* \ $"NH"_4^+$]
  node(11.4, 4.6, 2.6, 1.7, radius: 8pt, fill: _mineral)[*Nitrate* \ $"NO"_3^-$]

  // sources
  arrow((2.3, 0.9), (2.3, 4.6), colour: _brown)
  arrow((6.2, 0.9), (6.2, 2.4), (7, 2.4), (7, 4.6), colour: _blue)
  segment((6.2, 2.4), (12, 2.4), stroke: 0.9pt + _blue)
  segment((9.1, 0.9), (9.1, 2.4), stroke: 0.9pt + _blue)
  arrow((12, 2.4), (12, 4.6), colour: _blue)
  dot(9.1, 2.4, fill: _blue)

  // uptake by plants
  segment((8.1, 4.6), (8.1, 3.3), (12.6, 3.3), stroke: 0.9pt + _green)
  segment((12.6, 4.6), (12.6, 3.3), stroke: 0.9pt + _green)
  arrow((12.6, 3.3), (12.6, 0.9), colour: _green)
  dot(12.6, 3.3, fill: _green)
  _label(10, 3.2, width: 2)[Plant uptake]

  // gases
  arrow((14, 5.1), (14.4, 5.1), (14.4, 0.9))
  _label(14.7, 3.5, width: 2.3)[Denitrification \ $"N"_2"O", "N"_2$]
  arrow((8.6, 6.3), (8.6, 7.1), (15.75, 7.1), (15.75, 0.9))
  _label(10.3, 7, width: 2.6)[Volatilisation $"NH"_3$]

  // between the pools
  arrow((4, 5), (6.4, 5))
  _label(5.2, 4.56, width: 2.2)[Mineralisation]
  arrow((6.4, 5.9), (4, 5.9))
  _label(5.2, 6, width: 2.2)[Immobilisation]
  arrow((9, 5.4), (11.4, 5.4))
  _label(10.2, 4.96, width: 1.9)[Nitrification]
  arrow((12.1, 6.3), (12.1, 8), (2.3, 8), (2.3, 6.3))
  _label(6.4, 7.9, width: 3.6)[Immobilisation of nitrate]
  arrow((13.3, 6.3), (13.3, 9.1), stroke: 0.9pt)
  _label(13.3, 9.15, width: 2)[Leaching]
})

// Flows between the pools of carbon (left) and nitrogen (right).
#let carbon-nitrogen-pools = canvas(16, 8.6, {
  let pool(x, y, fill: _organic, body) = node(x, y, 2.6, 1.1, fill: fill, strong(body))
  let s = 8pt

  // carbon
  node(1.7, 0, 3.6, 0.7, stroke: none)[Added organic matter]
  pool(2.2, 1.6)[C manure]
  pool(2.2, 4.1)[C litter]
  pool(2.2, 6.9)[C humus]
  segment((0.4, 0.95), (3.5, 0.95))
  segment((3.5, 0.65), (3.5, 0.95))
  arrow((3.5, 0.95), (3.5, 1.6))
  arrow((1, 0.95), (1, 4.4), (2.2, 4.4))
  arrow((0.4, 0.95), (0.4, 7.6), (2.2, 7.6))
  // manure
  segment((4.8, 2.15), (6.7, 2.15))
  arrow((5.5, 2.15), (5.5, 3.5), (3.9, 3.5), (3.9, 4.1))
  note(4.75, 3.08, size: s)[$f_"e"$]
  arrow((6.7, 2.15), (7.1, 2.15))
  note(7.15, 1.95, size: s)[$"CO"_2$]
  note(6.2, 1.65, width: 1, size: s)[$1 - f_"e"$]
  dot(5.5, 2.15)
  // litter
  arrow((4.8, 4.65), (7.1, 4.65))
  note(7.15, 4.45, size: s)[$"CO"_2$]
  note(6.35, 3.8, width: 1.4, size: s)[$(1 - f_"e") \ (1 - f_"h")$]
  arrow((5.2, 4.65), (5.2, 5.6), (4.2, 5.6), (4.2, 5.2))
  note(4.35, 5.65, size: s)[$f_"e"$]
  dot(5.2, 4.65)
  arrow((5.8, 4.65), (5.8, 7.2), (4.8, 7.2))
  note(5.9, 6.2, size: s)[$(1 - f_"e") f_"h"$]
  dot(5.8, 4.65)
  // humus
  arrow((3, 6.9), (3, 5.2))
  note(3.1, 6.3, size: s)[$f_"e"$]
  arrow((3, 6.1), (1.75, 6.1))
  note(2.3, 5.65, width: 1, size: s)[$1 - f_"e"$]
  note(1.05, 5.9, size: s)[$"CO"_2$]
  dot(3, 6.1)

  segment((8.4, 0), (8.4, 8.4), stroke: 0.5pt + luma(160))

  // nitrogen
  node(9.6, 0, 3.6, 0.7, stroke: none)[Added organic matter]
  pool(10.1, 1.6)[N manure]
  pool(10.1, 4.1)[N litter]
  pool(10.1, 6.9)[N humus]
  segment((9.1, 0.95), (11.4, 0.95))
  segment((11.4, 0.65), (11.4, 0.95))
  arrow((11.4, 0.95), (11.4, 1.6))
  arrow((9.1, 0.95), (9.1, 4.65), (10.1, 4.65))
  arrow((11.4, 2.7), (11.4, 4.1))
  arrow((10.8, 6.9), (10.8, 5.2))
  arrow((11.8, 5.2), (11.8, 6.9))
  arrow((11.8, 6), (12.4, 6), (12.4, 5.2))
  dot(11.8, 6)
  node(14.4, 4.1, 1.6, 1.1, fill: _mineral)[*Inorganic N*]
  arrow((12.7, 4.35), (14.4, 4.35))
  arrow((14.4, 4.95), (12.7, 4.95))
  note(13.55, 3.92, width: 2, size: 7.5pt)[Mineralisation]
  note(13.55, 5.05, width: 2, size: 7.5pt)[Immobilisation]
})
