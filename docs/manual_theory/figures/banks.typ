// Figure of the chapter on bank elements.
#import "../../manual_common/drawing.typ": *

#let bank-exchanges = canvas(13, 8.6, {
  let level = 2.4pt
  // grid elements on both sides, bank elements and channel
  segment((0.4, 1.3), (2.2, 1.3), (2.2, 8.4), (0.4, 8.4))
  segment((9.2, 7.8), (9.2, 0.2), (11, 0.2))
  segment((2.2, 2.2), (3.8, 2.2), (3.8, 4.8), (7.5, 4.8), (7.5, 2.2), (9.2, 2.2))
  segment((2.2, 7.8), (9.2, 7.8))
  segment((5.65, 5.3), (5.65, 7.8))
  // cells of the left bank element
  for y in (2.6, 3, 3.4, 3.8, 4.2, 4.5) { segment((2.2, y), (3.8, y), stroke: 0.4pt) }
  for y in (4.9, 5.3, 5.7, 6.1, 6.5, 6.9, 7.3) { segment((2.2, y), (5.65 - if y < 5.2 { 1.2 } else { 0 }, y), stroke: 0.4pt) }
  // roots
  smooth((2.4, 2.25), (2.55, 2.9), (2.85, 3.4), (3, 4.2), stroke: 0.5pt)
  smooth((3.6, 2.25), (3.45, 2.9), (3.15, 3.4), (3, 4.2), stroke: 0.5pt)
  for y in (2.4, 2.8, 3.2, 3.6, 4, 4.35) { dot(3, y, radius: 1pt) }
  // channel section with water
  smooth((4.2, 4.15), (4.5, 4.75), (4.95, 5.15), (5.65, 5.3), (6.35, 5.15), (6.8, 4.75), (7.1, 4.15), fill: rgb("#99ccff"), stroke: none)
  smooth((3.8, 2.2), (3.95, 3.3), (4.2, 4.15), (4.5, 4.75), (4.95, 5.15), (5.65, 5.3), (6.35, 5.15), (6.8, 4.75), (7.1, 4.15), (7.35, 3.3), (7.5, 2.2), stroke: 1pt)
  segment((3.8, 4.8), (7.5, 4.8), stroke: (thickness: 0.6pt, dash: "dashed"))
  // phreatic surface
  segment((0.4, 2.9), (2.2, 2.9), stroke: level)
  segment((2.2, 3.5), (3.8, 3.5), stroke: level)
  segment((4.2, 4.15), (7.1, 4.15), stroke: level)
  segment((7.5, 2.9), (9.2, 2.9), stroke: level)
  segment((9.2, 2.4), (11, 2.4), stroke: level)
  note(11.9, 1.9, width: 1.8)[phreatic surface level]
  note(5.65, 2.5, width: 1.6)[Channel link]
  note(8.2, 6, width: 1.6)[Bank element]
  note(10.2, 4.2, width: 1.6)[Grid element]
  // flows
  broad-arrow((1.7, 6.7), (2.7, 6.7)); note(1, 6.5)[$Q_(S 2)$]
  broad-arrow((6.1, 6.7), (5.2, 6.7)); note(6.2, 6.5)[$Q_(S 1)$]
  broad-arrow((4.7, 5.8), (4.7, 5.1)); note(4.85, 5.75, fill: white)[$Q_B$]
  broad-arrow((3.4, 4.35), (4.3, 4.35)); note(3.3, 3.85, fill: white, size: 8pt)[$Q_F$]
  broad-arrow((4.35, 4.6), (3.6, 5.15)); note(3.05, 5, fill: white, size: 8pt)[$Q_I$]
  broad-arrow((2.45, 3.1), (2.45, 3.9)); note(1.5, 3.6)[$Q_R$]
  broad-arrow((4.5, 2.7), (4.1, 2)); note(4.55, 2.55)[$Q_E$]
})

#let bank-exchange-key = {
  set text(size: 9pt)
  set align(left)
  grid(columns: (0.9cm, 5.4cm, 0.9cm, 5.4cm), row-gutter: 0.7em, column-gutter: 0.3cm,
    [$Q_(S 1)$], [Saturated zone flow beneath channel],
    [$Q_(S 2)$], [Saturated zone flow from adjacent grid element],
    [$Q_B$], [Exchange flow through (effective) channel bed],
    [$Q_F$], [Exchange flow through (effective) channel face],
    [$Q_I$], [Infiltration into dry channel bed (precipitation minus evaporation)],
    [$Q_R$], [Recharge from unsaturated zone],
    [$Q_E$], [Direct plant uptake from channel water],
    grid.cell(colspan: 2)[Ground surface and water surface fluxes are not shown],
  )
}
