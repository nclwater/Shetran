// Small set of drawing functions for the figures, so that no Typst package has to be downloaded.
// Coordinates are numbers in cm from the top left corner; y points down. Later items cover earlier ones.
//
//   #canvas(10, 6, {
//     node(0, 0, 3, 1)[Frame]                  // box with text; x, y is its top left corner
//     arrow((3, 0.5), (5, 0.5))                // line through points with a head at the end
//     note(5, 0.2)[Text]                       // top left corner at x, y
//     note(5, 0.2, width: 2)[Centred text]     // centred on x
//   })

#let _cm(v) = if type(v) == length { v } else { v * 1cm }
#let _point(p) = (_cm(p.at(0)), _cm(p.at(1)))

#let canvas(width, height, body) = block(width: _cm(width), height: _cm(height), breakable: false, {
  set text(size: 9pt)
  set par(justify: false, leading: 0.45em)
  set align(left + top)
  body
})

#let node(x, y, width, height, fill: white, stroke: 0.7pt, radius: 0pt, body) = place(dx: _cm(x), dy: _cm(y),
  rect(width: _cm(width), height: _cm(height), fill: fill, stroke: stroke, radius: radius, inset: 2pt,
    align(center + horizon, body)))

#let note(x, y, width: auto, size: 9pt, fill: none, body) = {
  let body = text(size: size, body)
  if width == auto { place(dx: _cm(x), dy: _cm(y), box(fill: fill, body)) } else {
    place(dx: _cm(x) - _cm(width) / 2, dy: _cm(y), block(width: _cm(width), fill: fill, align(center, body)))
  }
}

// Straight lines through the points; closed: and fill: make an area.
#let segment(..points, stroke: 0.7pt, fill: none, closed: false) = {
  let p = points.pos().map(_point)
  place(curve(stroke: stroke, fill: fill, curve.move(p.first()), ..p.slice(1).map(q => curve.line(q)),
    ..if closed { (curve.close(mode: "straight"),) }))
}

// Smooth curve through the points (Catmull-Rom). then: further points, joined by straight lines, to close an area.
#let smooth(..points, stroke: 0.7pt, fill: none, closed: false, then: ()) = {
  let p = points.pos().map(_point)
  let n = p.len()
  let at(i) = if closed { p.at(calc.rem-euclid(i, n)) } else { p.at(calc.clamp(i, 0, n - 1)) }
  let mix(a, b, c) = (a.at(0) + (b.at(0) - c.at(0)) / 6, a.at(1) + (b.at(1) - c.at(1)) / 6)
  place(curve(stroke: stroke, fill: fill, curve.move(p.first()),
    ..for i in range(if closed { n } else { n - 1 }) {
      (curve.cubic(mix(at(i), at(i + 1), at(i - 1)), mix(at(i + 1), at(i), at(i + 2)), at(i + 1)),)
    }, ..then.map(q => curve.line(_point(q))), ..if then != () { (curve.close(mode: "straight"),) }))
}

#let dot(x, y, radius: 1.3pt, fill: black, stroke: none) = place(dx: _cm(x) - radius, dy: _cm(y) - radius,
  circle(radius: radius, fill: fill, stroke: stroke))

#let _turned(from, to) = {  // coordinate system at "to" that looks back along the line
  let (dx, dy) = (to.at(0) - from.at(0), to.at(1) - from.at(1))
  let angle = calc.atan2(dx.pt(), dy.pt())
  let (c, s) = (calc.cos(angle), calc.sin(angle))
  (along, across) => (to.at(0) - along * c - across * s, to.at(1) - along * s + across * c)
}

// Line through all points with a head at the end, or at both ends.
#let arrow(..points, both: false, stroke: 0.9pt, size: 5pt, colour: black) = {
  let p = points.pos().map(_point)
  let head(from, to) = {
    let at = _turned(from, to)
    place(polygon(fill: colour, to, at(size, size * 0.4), at(size, -size * 0.4)))
  }
  segment(..p, stroke: stroke + colour)
  head(p.at(-2), p.at(-1))
  if both { head(p.at(1), p.at(0)) }
}

// Hollow arrow from one point to another.
#let broad-arrow(from, to, both: false, width: 4pt, head: 7pt, fill: white, stroke: 0.6pt) = {
  let (a, b) = (_point(from), _point(to))
  let (at-b, at-a) = (_turned(a, b), _turned(b, a))
  let (w, h) = (width / 2, width)
  place(polygon(fill: fill, stroke: stroke, b, at-b(head, h), at-b(head, w),
    ..if both { (at-a(head, -w), at-a(head, -h), a, at-a(head, h), at-a(head, w)) } else { (at-a(0pt, -w), at-a(0pt, w)) },
    at-b(head, -w), at-b(head, -h)))
}
