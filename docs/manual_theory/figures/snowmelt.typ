// Figures of the snowmelt chapter.
#import "../../manual_common/drawing.typ": *

#let _blue = rgb("#1f3f8f")
#let _ground = rgb("#99ccff")

// Snowpack above the ground surface; y is the top of the snowpack.
#let _pack(width, y, height) = {
  node(0, y, width, height, stroke: 1pt + _blue)[]
  node(0, y + height, width, 0.4, fill: _ground, stroke: 0.7pt + _blue)[]
  segment((0, y + height), (0, y + height + 1.7), stroke: 1pt + _blue)
  segment((width, y + height), (width, y + height + 1.7), stroke: 1pt + _blue)
  note(width - 2.4, y + 0.15, width: 4.4, align(right, strong[Snowpack]))
  note(width - 2.4, y + height - 0.5, width: 4.4, align(right, strong[Ground surface]))
}

#let snowmelt-processes = canvas(11, 6.6, {
  for x in (1.1, 3.3, 5.5, 7.7, 9.9) { arrow((x, 0), (x, 1)) }
  note(5.5, 1.15, width: 4, strong[Snowfall])
  _pack(11, 2, 2.9)
  note(1.6, 2.8, width: 2.4)[Meltwater movement]
  arrow((3.3, 2.8), (3.3, 4.3))
  arrow((5, 2.8), (5, 4.3))
  arrow((1.9, 5.5), (1.9, 6.5))
  note(2.4, 5.8)[Net delivery of water to soil]
})

#let snowpack-energy-fluxes = canvas(12, 7.3, {
  note(1.5, 0, width: 2.8)[Heat flux from precipitation]
  for x in (1.1, 1.9) { arrow((x, 1), (x, 2.3)) }
  note(4.6, 0.7, width: 2.6)[Heat flux from evaporation]
  for x in (4.2, 5) { arrow((x, 2.4), (x, 1.7)) }
  note(7.7, 0.7, width: 2.6)[Heat flux from convection]
  for x in (7.3, 8.1) { arrow((x, 2.4), (x, 1.7)) }
  note(10.4, 0, width: 2)[Net radiation]
  for x in (10, 10.8) { arrow((x, 1), (x, 2.3)) }
  _pack(12, 2.6, 2.8)
  note(1.6, 3.2, width: 2.4)[Heat flux from water input]
  for x in (3.2, 4.5) { arrow((x, 3.2), (x, 4.7)) }
  for x in (5.1, 5.9) { arrow((x, 7.1), (x, 6.1)) }
  note(7.4, 6.2, width: 2.4)[Heat flux from ground]
})
