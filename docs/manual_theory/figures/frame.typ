// Figures of the chapter on the frame module.
#import "../../manual_common/drawing.typ": *

#let _light = rgb("#99ccff")

#let computational-elements = canvas(15, 7.2, {
  // (a) channel link with bank elements, seen obliquely
  note(0, 0)[(a) Channel link with bank elements]
  let far(p) = (p.at(0) - 3, p.at(1) - 2.4)
  let left = ((3, 3.7), (3.6, 3.7), (3.6, 4.5), (3.85, 4.95), (4.2, 5.1), (4.2, 6.3), (3, 6.3))
  let right = ((5.4, 3.7), (4.8, 3.7), (4.8, 4.5), (4.55, 4.95), (4.2, 5.1), (4.2, 6.3), (5.4, 6.3))
  // channel bed and outside of the left bank
  segment((3.6, 3.7), (3.6, 4.5), (3.85, 4.95), (4.2, 5.1), (4.55, 4.95), (4.8, 4.5), (4.8, 3.7), far((4.8, 3.7)), far((3.6, 3.7)),
    closed: true, fill: luma(235), stroke: none)
  segment((4.8, 3.7), (5.4, 3.7), far((5.4, 3.7)), far((4.8, 3.7)), closed: true, fill: luma(170))
  segment((3, 3.7), (3.6, 3.7), far((3.6, 3.7)), far((3, 3.7)), closed: true, fill: luma(170))
  segment((3, 3.7), (3, 6.3), far((3, 6.3)), far((3, 3.7)), closed: true, fill: white)
  segment(..left, closed: true, fill: white)
  segment(..right, closed: true, fill: white)
  for q in ((4.8, 4.5), (4.55, 4.95)) { segment(q, (q.at(0) - 1.7, q.at(1) - 1.36), stroke: 0.4pt + luma(110)) }

  // (b) plan
  note(7.6, 0)[(b) Grid square, channel links and bank elements]
  let (x, y) = (9, 1.2)
  segment((x, y), (x, y + 5.1))
  for (d, name) in ((0, [Bank element]), (0.5, [Channel link]), (1.0, [Bank element])) {
    segment((x, y + d), (x + 4.9 - if d == 0 { 0 } else { d * 0.5 }, y + d))
    note(x + 2.1, y + d + 0.08, width: 3, size: 8pt, name)
  }
  segment((x, y + 1.5), (x + 3.9, y + 1.5))
  segment((x + 3.9, y + 1.5), (x + 3.9, y + 5.1))
  segment((x + 4.4, y + 1), (x + 4.4, y + 5.1))
  segment((x + 3.9, y + 1.5), (x + 4.4, y + 1))
  segment((x + 4.65, y + 0.5), (x + 4.65, y + 5.1), stroke: 0.4pt)
  node(x + 4.9, y + 0.5, 0.5, 4.6, fill: luma(170))[]
  segment((x, y + 5.1), (x + 5.4, y + 5.1))
  note(x + 1.9, y + 2.9, width: 2)[Grid square]
  arrow((x - 0.6, y + 0.75), (x - 0.6, y + 5.1), both: true)
  note(x - 1.2, y + 2.7)[$Delta y$]
  arrow((x, y + 5.45), (x + 4.65, y + 5.45), both: true)
  note(x + 2.3, y + 5.28, width: 0.8, fill: white)[$Delta x$]
})

#let execution-order = canvas(12, 4.6, {
  for (i, (code, name)) in (("VSS", [3D variably saturated subsurface flow]), ("ET", [Evapotranspiration]),
    ("SM", [Snowmelt]), ("OC", [Overland/channel flow])).enumerate() {
    note(0, 0.9 + i * 0.7)[*#code*]
    note(1, 0.9 + i * 0.7, name)
  }
  segment((7.6, 0.5), (9.9, 0.5))
  segment((7.6, 0.5), (7.6, 4))
  for (x, y, name) in ((6.9, 0, "ET"), (9.2, 0, "SM"), (6.9, 1.7, "VSS"), (6.9, 3.4, "OC")) {
    node(x, y, 1.4, 0.95, fill: _light, strong(name))
  }
  broad-arrow((11, 0), (11, 4.4), width: 9pt, head: 14pt, fill: _light)
  note(11.4, 0)[$t^n$]
  note(11.4, 4)[$t^(n+1)$]
})

#let timestep-example = canvas(11, 9, {
  // rainfall
  arrow((1.5, 4), (1.5, 0))
  arrow((1.5, 4), (9.8, 4))
  for i in range(1, 5) {
    segment((1.4, 4 - i * 0.9), (1.5, 4 - i * 0.9))
    note(1.2, 3.85 - i * 0.9, width: 0.4)[#i]
  }
  note(0.5, 0.25, width: 1)[mm/hr]
  segment((1.5, 3.1), (3.4, 3.1), (3.4, 2.2), (4.3, 2.2), (4.3, 4), stroke: 1.2pt)
  segment((7.2, 4), (7.2, 0.4), (8.1, 0.4), (8.1, 4), stroke: 1.2pt)
  note(9.2, 0.2)[*Rainfall*]
  note(9.2, 4.1)[time]
  // timestep
  arrow((1.5, 8.6), (1.5, 4.7))
  arrow((1.5, 8.6), (9.8, 8.6))
  segment((1.4, 5), (1.5, 5))
  segment((1.4, 6.8), (1.5, 6.8))
  note(0.65, 4.85, width: 1.3)[TMAX]
  note(0.45, 6.65, width: 1.8)[0.5 TMAX]
  segment((1.5, 6.8), (3.4, 6.8), (3.4, 7.7), (5.2, 7.7), (5.2, 6.8), (6.2, 6.8), (6.2, 5), (7.2, 5), (7.2, 8.15), (8.5, 8.15), (8.5, 7.7), (9.1, 7.7), stroke: 1.2pt)
  note(9.2, 4.9)[*Timestep*]
  note(9.2, 8.7)[time]
})

#let data-exchange = {
  let to(..rows) = rows.pos().map(((module, what)) => [→ *#module* (#what)]).join(linebreak())
  table(columns: (2.3cm, 4.6cm, 7.4cm), align: (center, center, left),
    table.header([Component], [calculates], [transfers data to]),
    table.cell(rowspan: 2)[*ET*], [net rainfall],
    to(("OC", [ponded water]), ("VSS", [infiltration]), ("SM", [as snowfall, if T < 0 °C])),
    [evaporation], to(("OC", [open water evaporation]), ("VSS", [transpiration and soil evaporation])),
    table.cell(rowspan: 2)[*SM*], [snowpack depth], to(("ET", [reduces evaporation]),),
    [snowmelt rate], to(("OC", [ponded water]), ("VSS", [infiltration])),
    table.cell(rowspan: 2)[*VSS*], [groundwater levels and flows], to(("OC", [river-aquifer exchange and seepage]),),
    [soil moisture in the unsaturated zone], to(("ET", [controls transpiration]),),
    [*OC*], [surface/river levels], to(("VSS", [river-aquifer exchange, infiltration, seepage]),),
  )
}
