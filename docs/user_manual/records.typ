// Building blocks for the input-format sections (chapter 2).
//
//   #record("FR3", format: "(*)", notes: [...], vars: (
//     NX: [Number of grid squares in the x-direction.],
//   ))[NX, NY]
//
// describes one line of an input file. See README.md for the full explanation.

#let _draft = sys.inputs.at("draft", default: "0") == "1"
#let _id(code) = "line-" + code.trim(":")

// Link to an input line: #line-ref("FR25"). Compilation fails if FR25 does not exist
// (with --input draft=1 it is only marked in red).
#let line-ref(code) = {
  let target = label(_id(code))
  if _draft {
    context if query(target).len() == 0 { text(red, code) } else { link(target, code) }
  } else { link(target, code) }
}

// Column widths and titles. "variable" is used by the sediment section.
#let _layouts = (
  standard: (
    columns: (1.7cm, 3.3cm, 1fr, 2.3cm, 3.7cm, 5.2cm),
    titles: ([Code], [Format], [Description], [Repeat count], [Data only required if], [Notes]),
  ),
  variable: (
    columns: (1.7cm, 1.8cm, 1fr, 7.2cm, 3.7cm),
    titles: ([Code], [Format], [Description], [Variable name], [Data only required if]),
  ),
)
#let _gutter = 8pt

// Fortran formats may wrap after a comma or slash.
#let _format(f) = raw(f.replace(regex("[,/]"), m => m.text + sym.zws))

#let _row(code: none, format: none, repeat: none, only-if: none, notes: none, variable: none, vars: (:), items) = {
  let layout = if variable == none { "standard" } else { "variable" }
  // vars is a dictionary, or an array of (name, description) if a name needs markup.
  let vars = if type(vars) == dictionary { vars.pairs() } else { vars }
  let side(body) = grid.cell(rowspan: vars.len() + 1, body)
  let mark = [#metadata(layout)<record-layout>]
  // Short records stay on one page; a TITLE line stays with the line that follows it.
  block(width: 100%, breakable: vars.len() > 8, sticky: items == [TITLE] and vars.len() == 0, above: if code == none { 5pt } else { 0.8em }, below: 5pt,
    stroke: if code != none { (top: 0.4pt + luma(160)) },
    inset: (top: if code == none { 0pt } else { 5pt }), {
      set text(size: 9.5pt)
      set par(justify: false)
      grid(columns: _layouts.at(layout).columns, column-gutter: _gutter, row-gutter: 5pt,
        if code != none { strong(code) } + mark,
        if format != none { _format(format) },
        items,
        ..if layout == "standard" { (side(repeat), side(only-if), side(notes)) } else { (variable, only-if) },
        ..for (name, description) in vars {
          ([], if type(name) == str { raw(name) } else { name }, description + mark)
        })
    })
}

// One line of an input file. Its code becomes a link target; use id: if the code occurs twice.
#let record(code, id: none, ..args) = [
  #figure(kind: "input-line", supplement: none, numbering: none, outlined: false, _row(code: code, ..args))
  #label(_id(if id == none { code } else { id }))
]

// A further row that belongs to the record above.
#let record-more(..args) = _row(..args)

// "START OF LOOP ..." and "END OF LOOP ..."
#let loop-marker(body) = block(above: 1.2em, below: 1.2em, strong(body))

// Show rules that records need; applied by the template.
#let record-rules(doc) = {
  show figure.where(kind: "input-line"): set block(breakable: true)
  show figure.where(kind: "input-line"): it => { set align(left); it.body }
  doc
}

// Landscape pages. Where records appear, their column titles are repeated in the page header.
#let landscape(doc) = page(flipped: true, header: context {
  let found = query(<record-layout>).filter(m => m.location().page() == here().page())
  if found.len() > 0 {
    let layout = _layouts.at(found.first().value)
    set text(size: 9pt, weight: "bold")
    grid(columns: layout.columns, column-gutter: _gutter, ..layout.titles)
  }
}, doc)
