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

// Format and description side by side, followed by the variables with their descriptions.
#let _description(r, columns) = {
  // vars is a dictionary, or an array of (name, description) if a name needs markup.
  let vars = if type(r.vars) == dictionary { r.vars.pairs() } else { r.vars }
  grid(columns: columns, column-gutter: _gutter, row-gutter: 7pt,
    align: (center + horizon, horizon),  // the format column is centred
    if r.format != none { _format(r.format) },
    { show ",": it => it + sym.zws; r.items },  // lists without spaces may wrap, too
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
  let long = size > 14
  let body = {
    _records.step()
    // Every second record is shaded. Records of normal length stay on one page, and a title
    // line stays with the line that follows it.
    context block(width: 100%, above: 0pt, below: 0pt,
      breakable: long, sticky: size == 1 and layout == "standard",
      fill: if calc.even(_records.get().first()) { band },
      stroke: (y: 0.4pt + luma(150)), inset: (x: 4pt, y: 5pt), {
        set text(size: 9.5pt)
        set par(justify: false)
        [#metadata(none)<record-start>]
        let align = if long { top } else { horizon }  // a long record may run over several pages
        let style = (column-gutter: _gutter, row-gutter: 7pt, align: align)
        // The rows, without the code. A single note is centred beside all rows.
        let notes = rows.filter(r => r.notes != none)
        let beside = layout == "standard" and notes.len() == 1
        let columns = if beside { rest.slice(0, -1) } else { rest }
        // Repeat count and condition are centred; notes and variable names are not.
        let aligns = if layout == "standard" { (left, center, center, left) } else { (left, left, center) }
        let body = grid(columns: columns, ..style, align: aligns.map(a => a + align), ..for r in rows {
          ([#metadata(layout)<record-layout>] + _description(r, (format-column, 1fr)),
            ..if beside { (_side(r.repeat), _side(r.only-if)) }
              else if layout == "standard" { (_side(r.repeat), _side(r.only-if), _side(r.notes)) }
              else { (r.variable, _side(r.only-if)) })
        })
        let title = if code != none { strong(code) }
        if beside { grid(columns: (first, 1fr, rest.last()), ..style, title, body, _side(notes.first().notes)) }
        else { grid(columns: (first, 1fr), ..style, title, body) }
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
