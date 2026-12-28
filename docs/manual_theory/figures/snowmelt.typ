// Figures of the snowmelt chapter.
#import "../../manual_common/drawing.typ": *

#let _blue = rgb("#1f3f8f")
#let _ground = rgb("#99ccff")

// Snowpack above the ground surface; y is the top of the snowpack.
#let _pack(width, y, height) = {
  node(0cm, y, width, height, stroke: 1pt + _blue)[]
  node(0cm, y + height, width, 0.4cm, fill: _ground, stroke: 0.7pt + _blue)[]
  segment((0cm, y + height), (0cm, y + height + 1.7cm), stroke: 1pt + _blue)
  segment((width, y + height), (width, y + height + 1.7cm), stroke: 1pt + _blue)
  note(width - 2.4cm, y + 0.15cm, width: 4.4cm, align(right, strong[Snowpack]))
  note(width - 2.4cm, y + height - 0.5cm, width: 4.4cm, align(right, strong[Ground surface]))
}

#let snowmelt-processes = canvas(11cm, 6.6cm, {
  for x in (1.1cm, 3.3cm, 5.5cm, 7.7cm, 9.9cm) { arrow((x, 0cm), (x, 1cm)) }
  note(5.5cm, 1.15cm, width: 4cm, strong[Snowfall])
  _pack(11cm, 2cm, 2.9cm)
  note(1.6cm, 2.8cm, width: 2.4cm)[Meltwater movement]
  arrow((3.3cm, 2.8cm), (3.3cm, 4.3cm))
  arrow((5cm, 2.8cm), (5cm, 4.3cm))
  arrow((1.9cm, 5.5cm), (1.9cm, 6.5cm))
  note(2.4cm, 5.8cm)[Net delivery of water to soil]
})

#let snowpack-energy-fluxes = canvas(12cm, 7.3cm, {
  note(1.5cm, 0cm, width: 2.8cm)[Heat flux from precipitation]
  for x in (1.1cm, 1.9cm) { arrow((x, 1cm), (x, 2.3cm)) }
  note(4.6cm, 0.7cm, width: 2.6cm)[Heat flux from evaporation]
  for x in (4.2cm, 5cm) { arrow((x, 2.4cm), (x, 1.7cm)) }
  note(7.7cm, 0.7cm, width: 2.6cm)[Heat flux from convection]
  for x in (7.3cm, 8.1cm) { arrow((x, 2.4cm), (x, 1.7cm)) }
  note(10.4cm, 0cm, width: 2cm)[Net radiation]
  for x in (10cm, 10.8cm) { arrow((x, 1cm), (x, 2.3cm)) }
  _pack(12cm, 2.6cm, 2.8cm)
  note(1.6cm, 3.2cm, width: 2.4cm)[Heat flux from water input]
  for x in (3.2cm, 4.5cm) { arrow((x, 3.2cm), (x, 4.7cm)) }
  for x in (5.1cm, 5.9cm) { arrow((x, 7.1cm), (x, 6.1cm)) }
  note(7.4cm, 6.2cm, width: 2.4cm)[Heat flux from ground]
})
