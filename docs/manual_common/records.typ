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
// (with --input draft=1 it is only marked in red). For the end of a short range like
// SY11-12 give the text to show: #line-ref("SY11")-#line-ref("SY12", shown: "12").
#let line-ref(code, shown: auto) = {
  let target = label(_id(code))
  let body = if shown == auto { code } else { shown }
  if _draft {
    context if query(target).len() == 0 { text(red, body) } else { link(target, body) }
  } else { link(target, body) }
}

// Marks a description that is still incomplete.
#let to-be-done = text(red, strong[To be done: ])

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

// Conditions, repeat counts and notes: no line or page break within "NLF > 0" or the like.
#let _side(content) = if content != none {
  show regex("[^\\s(]+ [=<>≠] [^\\s,;)]+"): box
  block(breakable: false, content)
}

// One row of a record that needs several: a further format line, or the variables of a
// sediment line. Takes the same arguments as record(), without a code.
#let row(format: none, repeat: none, only-if: none, notes: none, variable: none, vars: (:), items) = (
  format: format, repeat: repeat, only-if: only-if, notes: notes, variable: variable, vars: vars, items: items,
)

// Fine lines separate the entries within a record; cells that belong to all of them are joined.
#let _fine = 0.4pt + luma(205)
#let _entry = (y: 3.5pt)  // space above and below an entry

#let _items(body) = {
  show ",": it => it + sym.zws  // lists without spaces may wrap, too
  body
}

// Format and description side by side, followed by one row for each variable.
#let _description(r, columns) = {
  // vars is a dictionary, or an array of (name, description) if a name needs markup.
  let vars = if type(r.vars) == dictionary { r.vars.pairs() } else { r.vars }
  grid(columns: columns, column-gutter: _gutter, inset: _entry,
    align: (center + horizon, left + horizon),
    if r.format != none { _format(r.format) },
    _items(r.items),
    ..for (name, description) in vars {
      (grid.hline(stroke: _fine), if type(name) == str { raw(name) } else { name }, description)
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
  let long = size > 14
  let body = {
    _records.step()
    // Every second record is shaded. Records of normal length stay on one page, and a title
    // line stays with the line that follows it.
    context block(width: 100%, above: 0pt, below: 0pt,
      breakable: long, sticky: size == 1 and layout == "standard",
      fill: if calc.even(_records.get().first()) { band },
      stroke: (y: 0.4pt + luma(150)), inset: (x: 4pt, y: 1.5pt), {
        set text(size: 9.5pt)
        set par(justify: false)
        [#metadata(none)<record-start>]
        let align = if long { top } else { horizon }  // a long record may run over several pages
        let title = if code != none { strong(code) }
        [#metadata(layout)<record-layout>]
        if layout == "variable" {
          // One entry per row; a format is joined over the rows it applies to.
          let starts = rows.enumerate().filter(((i, r)) => i == 0 or r.format != none).map(((i, r)) => i)
          grid(columns: (first, format-column, ..rest), column-gutter: _gutter, inset: _entry,
            align: (center + align, center + align, left + align, left + align, center + align),
            grid.cell(rowspan: rows.len(), title),
            ..for (i, r) in rows.enumerate() {
              if i > 0 { (grid.hline(start: if i in starts { 1 } else { 2 }, stroke: _fine),) }
              if i in starts {
                let next = starts.find(k => k > i)
                (grid.cell(rowspan: (if next == none { rows.len() } else { next }) - i,
                  if r.format != none { _format(r.format) }),)
              }
              (_items(r.items), r.variable, _side(r.only-if))
            })
        } else {
          // A single note is centred beside all rows.
          let notes = rows.filter(r => r.notes != none)
          let beside = notes.len() == 1
          let body = grid(columns: if beside { rest.slice(0, -1) } else { rest }, column-gutter: _gutter,
            align: (left + align, center + align, center + align, left + align),
            ..for (i, r) in rows.enumerate() {
              if i > 0 { (grid.hline(stroke: _fine),) }
              (_description(r, (format-column, 1fr)),
                ..(r.repeat, r.only-if, ..if not beside { (r.notes,) }).map(c => pad(.._entry, _side(c))))
            })
          grid(columns: (first, 1fr, ..if beside { (rest.last(),) }), column-gutter: _gutter,
            align: (center + align, left + align, left + align),
            pad(.._entry, title), body, ..if beside { (pad(.._entry, _side(notes.first().notes)),) })
        }
        [#metadata(none)<record-end>]
      })
  }
  if code == none { return body }  // a few files have lines without a code
  [#figure(kind: "input-line", supplement: none, numbering: none, outlined: false, body)
   #label(_id(if id == none { code } else { id }))]
}

// "START OF LOOP ..." and "END OF LOOP ..."
#let loop-start(body) = block(above: 1.2em, below: 1.2em, sticky: true, strong(body))
#let loop-end(body) = block(above: 1.2em, below: 1.2em, strong(body))

// A remark or condition between two records; it stays with the record that follows.
#let between(body) = block(above: 1.2em, below: 0.9em, sticky: true, body)

// Show rules that records need; applied by the template.
#let record-rules(doc) = {
  show figure.where(kind: "input-line"): set block(breakable: true)
  show figure.where(kind: "input-line"): it => { set align(left); it.body }
  doc
}

// Contents of a text file, shown as a figure.
#let listing(content) = block(width: 100%, stroke: 0.5pt + luma(150), inset: 7pt, {
  set align(left)
  set par(leading: 0.42em)
  text(size: 8.5pt, raw(content, block: true))
})

// Landscape pages. Where records appear, their column titles are repeated in the page header.
#let landscape(doc) = page(flipped: true, header: context {
  let current = here().page()
  let found = query(<record-layout>).filter(m => m.location().page() == current)
  // A page may also hold only the continuation of a long record.
  if found.len() == 0 {
    let earlier = query(<record-layout>).filter(m => m.location().page() < current)
    let ended = query(<record-end>).filter(m => m.location().page() < current)
    let started = query(<record-start>).filter(m => m.location().page() < current)
    if started.len() > ended.len() { found = (earlier.last(),) }
  }
  if found.len() > 0 {
    let layout = _layouts.at(found.first().value)
    set text(size: 9pt, weight: "bold")
    pad(x: 4pt, grid(columns: layout.columns, column-gutter: _gutter, align: center + horizon, ..layout.titles))
  }
}, doc)
