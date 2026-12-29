// British soil texture triangle with the soil types of the parameter library.
#import "../../manual_common/drawing.typ": *

#let _side = 11  // length of a side in cm
#let _height = _side * calc.sqrt(3) / 2
#let _left = 1.6
#let _top = 0.6

// Point for percentages of clay and silt; the rest is sand.
#let _at(clay, silt) = (_left + _side * (silt + clay / 2) / 100, _top + _height * (1 - clay / 100))

#let _blue = rgb("#1f3f8f")
#let _red = rgb("#c0392b")

#let _turned-label(point, dx, dy, angle, size: 9pt, body) = place(dx: (point.at(0) + dx) * 1cm, dy: (point.at(1) + dy) * 1cm,
  place(center + horizon, box(width: 6cm, height: 2cm,
    align(center + horizon, rotate(angle, text(size: size, body))))))

#let soil-triangle = canvas(_side + 3.2, _height + 2, {
  // grid every 10 %
  for i in range(1, 10) {
    let p = 10 * i
    let thin = 0.4pt + luma(190)
    segment(_at(p, 0), _at(p, 100 - p), stroke: thin)
    segment(_at(0, p), _at(100 - p, p), stroke: thin)
    segment(_at(0, 100 - p), _at(100 - p, 0), stroke: thin)
  }
  segment(_at(0, 0), _at(100, 0), _at(0, 100), closed: true, stroke: 0.8pt)

  // limits of the classes: (clay, silt)
  let limit(..points) = segment(..points.pos().map(p => _at(..p)), stroke: 1.2pt + _blue)
  limit((55, 0), (35, 20), (30, 20), (0, 50))
  limit((55, 45), (35, 45), (0, 80))
  limit((35, 20), (35, 65))
  limit((30, 0), (30, 20))
  limit((19, 0), (19, 81))
  limit((15, 0), (0, 30))
  limit((10, 0), (0, 15))

  // soil types of the library: sand, clay, name, shift of the name in cm
  for (sand, clay, dx, dy, name) in (
    (20, 60, 0, -0.4, [Clay]),
    (10, 40, 0.35, -0.55, [Silty \ clay]),
    (10, 27, -0.15, -0.5, [Silty clay \ loam]),
    (10, 10, 0, -0.4, [Silt loam]),
    (35, 27, 0, -0.35, [Clay loam]),
    (35, 10, 0, -0.4, [Sandy silt loam]),
    (52, 40, 0.1, 0.5, [Sandy \ clay]),
    (65, 24, 0.35, -0.3, [Sandy clay loam]),
    (65, 10, 0.1, -0.35, [Sandy loam]),
    (85, 6, -2.0, -0.85, [Loamy sand]),
    (92, 5, -0.75, 0.05, [Sand]),
  ) {
    let p = _at(clay, 100 - sand - clay)
    dot(..p, radius: 2.4pt, fill: _red)
    _turned-label(p, dx, dy, 0deg, size: 8pt, align(center, name))
  }

  // the class of loamy sand is too small for its name
  {
    let (x, y) = _at(6, 9)
    segment((x - 1.35, y - 0.72), (x - 0.08, y - 0.06), stroke: 0.5pt)
  }

  // scales
  for i in range(0, 6) {
    let p = 20 * i
    _turned-label(_at(p, 0), -0.4, 0, 0deg, size: 8pt)[#p]
    _turned-label(_at(100 - p, p), 0.3, -0.2, -60deg, size: 8pt)[#p]
    _turned-label(_at(0, 100 - p), 0.15, 0.3, 60deg, size: 8pt)[#p]
  }
  _turned-label(_at(50, 0), -1.15, -0.6, -60deg)[Clay fraction < 2 µm (%)]
  _turned-label(_at(50, 50), 1.15, -0.6, 60deg)[Silt fraction 2–60 µm (%)]
  _turned-label(_at(0, 50), 0, 0.95, 0deg)[Sand fraction 60–2000 µm (%)]
})
