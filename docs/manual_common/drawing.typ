// Small set of drawing functions for the figures, so that no Typst package has to be downloaded.
//
//   #canvas(10cm, 6cm, {
//     node(0cm, 0cm, 3cm, 1cm)[Frame]          // box with text; x, y is its top left corner
//     arrow((3cm, 0.5cm), (5cm, 0.5cm))
//     note(5cm, 0.2cm)[Text without a box]
//   })

#let canvas(width, height, body) = block(width: width, height: height, breakable: false, {
  set text(size: 9pt)
  set par(justify: false)
  set align(left + top)
  body
})

#let node(x, y, width, height, fill: white, stroke: 0.7pt, radius: 0pt, body) = place(dx: x, dy: y,
  rect(width: width, height: height, fill: fill, stroke: stroke, radius: radius, inset: 3pt,
    align(center + horizon, body)))

// Text placed with its top left corner at x, y; with a width it is centred on x.
#let note(x, y, width: auto, body) = if width == auto { place(dx: x, dy: y, box(body)) } else {
  place(dx: x - width / 2, dy: y, block(width: width, align(center, body)))
}

#let segment(..points, stroke: 0.7pt) = {
  let p = points.pos()
  place(curve(stroke: stroke, curve.move(p.first()), ..p.slice(1).map(q => curve.line(q))))
}

#let _head(from, to, size, colour) = {
  let (dx, dy) = (to.at(0) - from.at(0), to.at(1) - from.at(1))
  let angle = calc.atan2(dx.pt(), dy.pt())
  let (c, s) = (calc.cos(angle), calc.sin(angle))
  let at(along, across) = (to.at(0) - along * c - across * s, to.at(1) - along * s + across * c)
  place(polygon(fill: colour, to, at(size, size * 0.4), at(size, -size * 0.4)))
}

// Line through all points with a head at the end, or at both ends.
#let arrow(..points, both: false, stroke: 0.9pt, size: 5pt, colour: black) = {
  let p = points.pos()
  segment(..p, stroke: stroke + colour)
  _head(p.at(-2), p.at(-1), size, colour)
  if both { _head(p.at(1), p.at(0), size, colour) }
}
