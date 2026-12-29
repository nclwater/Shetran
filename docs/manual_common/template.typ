// Page layout, title page, contents and numbering of the manuals.
#import "records.typ": record-rules, band
#import "links.typ": link-targets
#import "version.typ": version

// Figures, tables and equations are numbered within their chapter: 6.3, in appendices A.3.
#let _in-chapter(pattern) = n => numbering(pattern, counter(heading).get().first(), n)

// Commit and date are passed in by cmake/BuildUserManual.cmake; they are absent in editor previews.
//   short-name:    name used by the other manuals, if it is not part of the subtitle
//   authors:       names on the title page; if a person is known: ("A. Name", "SHETRAN Team")
//   summary-title: heading of the text before the contents
//   equations:     number the block equations
//   bibliography:  list the cited works of references.bib at the end
#let manual(title: "", subtitle: "", short-name: none, authors: ("SHETRAN Team",), summary: none, summary-title: [Executive Summary],
    equations: false, bibliography: false, doc) = {
  let commit = sys.inputs.at("commit", default: none)
  let date = sys.inputs.at("date", default: none)
  set document(title: title + " " + version + " - " + subtitle, author: authors)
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
  show cite.where(form: "prose"): set text(fill: rgb("#1a4f8a"))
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
    if short-name != none { v(0.1cm); text(13pt, [(#short-name)]) }
    v(1.6cm)
    text(14pt, authors.join(", ", last: " and "))
    v(0.6cm)
    text(14pt)[Version #version]
    v(1fr)
    set text(10pt, fill: luma(90))
    if commit != none [Built from commit #raw(commit)]
    if commit != none and date != none [ of #date]
  })

  set page(numbering: "i")
  counter(page).update(1)
  heading(outlined: false, numbering: none, summary-title)
  summary
  pagebreak()
  outline(depth: 3)
  pagebreak()
  context for (name, kind) in (([Tables], table), ([Figures], image)) {
    let target = figure.where(kind: kind)
    if query(target).len() > 0 { outline(title: name, target: target) }
  }
  pagebreak(weak: true)

  set heading(numbering: "1.1", supplement: it => if it.depth == 1 [Chapter] else [Section])
  set figure(numbering: _in-chapter("1.1"))
  set math.equation(numbering: _in-chapter("1.1"), supplement: [Equation]) if equations
  show heading.where(level: 1): it => {
    counter(figure.where(kind: image)).update(0)
    counter(figure.where(kind: table)).update(0)
    counter(math.equation).update(0)
    it
  }
  set page(numbering: "1")
  counter(page).update(1)
  doc
  if bibliography {
    pagebreak(weak: true)
    set heading(numbering: none)
    std.bibliography("references.bib", title: [Bibliography], style: "harvard-newcastle-university.csl")
  }
  link-targets()
}

// #show: appendices - everything after it is numbered A, B, ...
#let appendices(equations: false, doc) = {
  counter(heading).update(0)
  set heading(numbering: "A.1", supplement: [Appendix])
  show heading.where(level: 2): set heading(outlined: false)  // as in the contents of the Word manual
  set figure(numbering: _in-chapter("A.1"))
  set math.equation(numbering: _in-chapter("A.1")) if equations
  doc
}
