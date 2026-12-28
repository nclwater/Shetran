// Description of one line of a SHETRAN input file. Use inside #landscape[...].
#let _id(code) = "line-" + code.trim(":")
#let _columns = (1.7cm, 3.4cm, 1fr, 2.1cm, 3.6cm, 5.2cm)

// Fortran formats may wrap after a comma or slash.
#let _format(f) = raw(f.replace(regex("[,/]"), m => m.text + sym.zws))

// Link to a record: #line-ref("FR25"). Compilation fails if FR25 does not exist.
#let line-ref(code, text: none) = link(label(_id(code)), if text == none { code } else { text })

#let record(code, format: none, id: none, repeat: none, only-if: none, notes: none, vars: (:), items) = {
  let rows = vars.len() + 1
  let side(body) = grid.cell(rowspan: rows, body)
  let body = block(width: 100%, breakable: true, above: 0.8em, below: 0.8em,
    stroke: (top: 0.4pt + luma(160)), inset: (top: 5pt), {
      set text(size: 9.5pt)
      set par(justify: false)
      grid(columns: _columns, column-gutter: 8pt, row-gutter: 5pt,
        strong(code), if format != none { _format(format) }, items,
        side(repeat), side(only-if), side(notes),
        ..for (name, v) in vars {
          let (d, c) = if type(v) == dictionary { (v.desc, v.at("only-if", default: none)) } else { (v, none) }
          ([], raw(name), { d; if c != none [ (_only if_ #c)] })
        })
    })
  [#figure(kind: "input-line", supplement: none, numbering: none, outlined: false, body)
   #label(_id(if id == none { code } else { id }))]
}

// Column titles, repeated at the top of every landscape page.
#let _titles = {
  set text(size: 9pt, weight: "bold")
  grid(columns: _columns, column-gutter: 8pt,
    [Code], [Format], [Description], [Repeat count], [Only required if], [Notes])
}

// Landscape pages for the input-format sections (2.2 to 2.12). Starts and ends on a new page.
#let landscape(titles: true, doc) = page(flipped: true, header: if titles { _titles }, doc)
