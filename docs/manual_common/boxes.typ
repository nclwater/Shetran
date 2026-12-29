// Boxes that stand out from the text.
#import "records.typ": band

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

// Origin of a chapter, or of a part of it, with the full reference: #source-note(<sheffield2008>, part: "section")[...]
#let source-note(..keys, part: "chapter", body) = _box(rgb("#2f6690"), [Source of this #part], {
  for key in keys.pos() { block(below: 0.7em, cite(key, form: "full")) }
  body
})

// List of symbols below an equation, banded like a table, written as a term list without "=":
//   #symbols[
//     / $E_p$: potential evapotranspiration
//   ]
#let symbols(width: 1.8cm, body) = {
  // Short lists stay on one page.
  show terms: it => block(above: 1em, below: 1.2em, breakable: it.children.len() > 10, grid(columns: (width, 1fr), inset: (x: 5pt, y: 0.35em),
    align: (center + horizon, left + horizon), fill: (_, y) => if calc.even(y) { band },
    ..it.children.map(c => (c.term, c.description)).flatten()))
  body
}

// A block equation without a number.
#let unnumbered(body) = math.equation(block: true, numbering: none, body)

// Unit with exponents: #unit("kg m^-2 s^-1")
#let unit(text) = text.split(" ").map(part => {
  let pieces = part.split("^")
  pieces.first() + if pieces.len() > 1 { super(pieces.last().replace("-", "−")) }
}).join([~])

// Table that may continue on the next page: #long-table[#figure(table(...), caption: [...]) <tab-x>]
#let long-table(body) = {
  show figure.where(kind: table): set block(breakable: true)
  body
}

// Changes of the program that affect the text above, oldest first: commit, its date, and what changed in a few words.
//   #changelog(
//     ("cd2002e", "2026-12-23", [Level above the table: error 1074]),
//   )
// Commit and date: git log -1 --format="%h %cs" <commit>
#let changelog(..entries) = {
  let colour = rgb("#3f7d58")
  block(above: 1.4em, below: 1.4em, table(
    columns: (2.6cm, 1fr),
    stroke: 0.5pt + colour.lighten(40%),
    fill: (x, y) => if y == 0 { colour.lighten(75%) } else if x == 0 { colour.lighten(90%) },
    table.header(table.cell(colspan: 2)[Changelog]),
    ..for (commit, date, what) in entries.pos() {
      (table.cell(align: center + horizon)[#raw(commit) \ #text(size: 9pt, date)], table.cell(align: left + horizon, what))
    },
  ))
}

// Text about programs that are no longer in use or not part of the repository.
#let old-program(body) = _box(rgb("#b8560f"), [Old programs], body)
