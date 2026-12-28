// Boxes that stand out from the text.

#let _box(colour, title, body) = block(width: 100%, breakable: false, above: 1.4em, below: 1.4em,
  fill: colour.lighten(90%), stroke: (left: 3pt + colour, rest: 0.5pt + colour.lighten(40%)), inset: 9pt, {
    set par(justify: false)
    block(below: 0.7em, sticky: true, text(fill: colour.darken(25%), strong(title)))
    body
  })

// Marked difference between the text and the program. The body says what the program does;
// source: is the place in the source code. Every use has an entry in the code check.
//   #code-warning(source: "SMmod.f90, SM")[Melting starts at 2 °C, not at 0 °C.]
#let code-warning(source: none, title: [Differs from the program], body) = {
  [#metadata(source)<code-warning>]
  _box(rgb("#b8560f"), title, {
    body
    if source != none { block(above: 0.8em, text(size: 9pt, fill: luma(90))[Source code: #raw(source)]) }
  })
}

// Origin of a chapter, with the full reference: #source-note(<sheffield2008>)[...]
#let source-note(..keys, body) = _box(rgb("#2f6690"), [Source of this chapter], {
  for key in keys.pos() { block(below: 0.7em, cite(key, form: "full")) }
  body
})

// A block equation without a number.
#let unnumbered(body) = math.equation(block: true, numbering: none, body)
