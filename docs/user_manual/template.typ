// Page layout, title page, contents and numbering of the manual.
#import "records.typ": record-rules, band

#let manual(title: "", subtitle: "", version: "", commit: none, date: none, summary: none, doc) = {
  set document(title: title + " " + version + " - " + subtitle)
  set text(font: "Libertinus Serif", size: 11pt, lang: "en", region: "GB")
  show raw: set text(font: "DejaVu Sans Mono")
  set par(justify: true)
  set page(paper: "a4", margin: 2.2cm)
  // Banded tables: light grey on every second row, lines in between, cells centred vertically.
  set table(
    stroke: 0.5pt + luma(150),
    inset: 5pt,
    fill: (_, y) => if y == 0 { luma(215) } else if calc.even(y) { band },
  )
  set table.cell(align: horizon, breakable: false)
  // The title row is bold and centred, whatever the alignment of its columns.
  show table.cell.where(y: 0): it => align(center + horizon, block(inset: it.inset, strong(it.body)))
  show table: set par(justify: false)
  show link: set text(fill: rgb("#1a4f8a"))
  show ref: set text(fill: rgb("#1a4f8a"))
  show heading: set block(above: 1.6em, below: 0.9em)
  show figure.caption: set text(size: 10pt)
  show figure.where(kind: table): set figure.caption(position: top)
  show figure.caption.where(kind: table): it => block(sticky: true, it)  // stays with its table
  show figure.where(kind: table): set block(above: 1.6em, below: 1.6em)
  show figure.where(kind: image): set block(above: 1.6em, below: 1.6em)
  show terms: set block(below: 1.2em)
  show: record-rules

  page(numbering: none, {
    set align(center)
    v(1fr)
    text(26pt, strong(title))
    v(0.6cm)
    text(17pt, subtitle)
    v(1.6cm)
    text(14pt)[Version #version]
    v(1fr)
    set text(10pt, fill: luma(90))
    if commit != none [Built from commit #raw(commit)]
    if commit != none and date != none [ of #date]
  })

  set page(numbering: "i")
  counter(page).update(1)
  heading(outlined: false, numbering: none)[Executive Summary]
  summary
  pagebreak()
  outline(depth: 3)
  pagebreak()
  outline(title: [Tables], target: figure.where(kind: table))
  outline(title: [Figures], target: figure.where(kind: image))
  pagebreak()

  set heading(numbering: "1.1")
  set figure(numbering: n => numbering("1.1", counter(heading).get().first(), n))
  show heading.where(level: 1): it => {
    counter(figure.where(kind: image)).update(0)
    counter(figure.where(kind: table)).update(0)
    it
  }
  set page(numbering: "1")
  counter(page).update(1)
  doc
}

// #show: appendices - everything after it is numbered A, B, ...
#let appendices(doc) = {
  counter(heading).update(0)
  set heading(numbering: "A.1", supplement: [Appendix])
  show heading.where(level: 2): set heading(outlined: false)  // as in the contents of the Word manual
  set figure(numbering: n => numbering("A.1", counter(heading).get().first(), n))
  doc
}
