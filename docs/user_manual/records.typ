// Building blocks for the input-format sections (chapter 2).
//
//   #record("FR3", format: "(*)", notes: [...], vars: (
//     NX: [Number of grid squares in the x-direction.],
//   ))[NX, NY]
//
// describes one line of an input file, #record(":CM3", row[...], row(...)[...]) one with several rows. See README.md for the full explanation.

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

// Background of every second table row and record.
#let band = luma(243)
#let _records = counter("records")

// Fortran formats may wrap after a comma or slash.
#let _format(f) = raw(f.replace(regex("[,/]"), m => m.text + sym.zws))

// One row of a record that needs several: a further format line, or the variables of a
// sediment line. Takes the same arguments as record(), without a code.
#let row(format: none, repeat: none, only-if: none, notes: none, variable: none, vars: (:), items) = (
  format: format, repeat: repeat, only-if: only-if, notes: notes, variable: variable, vars: vars, items: items,
)

// Format and description side by side, followed by the variables with their descriptions.
#let _description(r, columns) = {
  // vars is a dictionary, or an array of (name, description) if a name needs markup.
  let vars = if type(r.vars) == dictionary { r.vars.pairs() } else { r.vars }
  grid(columns: columns, column-gutter: _gutter, row-gutter: 7pt, align: horizon,
    if r.format != none { _format(r.format) }, r.items,
    ..for (name, description) in vars {
      (if type(name) == str { raw(name) } else { name }, description)
    })
}

// One line of an input file. Its code becomes a link target; use id: if the code occurs twice.
//   #record("FR38", format: "(I7)")[IY]
//   #record(":CM3", row[Number of contaminants], row(format: "I")[NCON])
#let record(code, id: none, ..args) = {
  let rows = if type(args.pos().first()) == dictionary { args.pos() } else { (row(..args),) }
  let layout = if rows.first().variable == none { "standard" } else { "variable" }
  let (first, format-column, ..rest) = _layouts.at(layout).columns
  let size = rows.map(r => 1 + r.vars.len()).sum()
  let body = {
    _records.step()
    // Every second record is shaded. Records of normal length stay on one page, and a title
    // line stays with the line that follows it.
    context block(width: 100%, above: 0pt, below: 0pt,
      breakable: size > 14, sticky: size == 1 and layout == "standard",
      fill: if calc.even(_records.get().first()) { band },
      stroke: (y: 0.4pt + luma(150)), inset: (x: 4pt, y: 5pt), {
        set text(size: 9.5pt)
        set par(justify: false)
        grid(columns: (first, ..rest), column-gutter: _gutter, row-gutter: 7pt,
          align: horizon,
          grid.cell(rowspan: rows.len(), if code != none { strong(code) }),
          ..for r in rows {
            ([#metadata(layout)<record-layout>] + _description(r, (format-column, 1fr)),
              ..if layout == "standard" { (r.repeat, r.only-if, r.notes) } else { (r.variable, r.only-if) })
          })
      })
  }
  if code == none { return body }  // a few files have lines without a code
  [#figure(kind: "input-line", supplement: none, numbering: none, outlined: false, body)
   #label(_id(if id == none { code } else { id }))]
}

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
    pad(x: 4pt, grid(columns: layout.columns, column-gutter: _gutter, ..layout.titles))
  }
}, doc)
