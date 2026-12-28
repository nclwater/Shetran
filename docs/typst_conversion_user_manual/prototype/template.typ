#import "records.typ": *
#let manual(title: "", subtitle: "", version: "", commit: none, date: none, doc) = {
  set document(title: title + " V" + version)
  set text(font: "Libertinus Serif", size: 11pt, lang: "en", region: "GB")
  set par(justify: true)
  set page(paper: "a4", margin: 2.2cm)
  show figure.where(kind: "input-line"): it => { set align(left); it.body }
  show figure.where(kind: "input-line"): set block(breakable: true)
  // title page
  page(numbering: none, align(center + horizon)[#text(26pt, strong(title))\ #v(1em) #text(16pt, subtitle)\ #v(2em) Version #version #if commit != none [\ Commit #raw(commit)] #if date != none [\ #date]])
  set page(numbering: "i"); counter(page).update(1)
  include "summary.typ"
  outline(depth: 3)
  outline(title: [Tables], target: figure.where(kind: table))
  outline(title: [Figures], target: figure.where(kind: image))
  set heading(numbering: "1.1")
  let per-chapter(n) = numbering("1.1", counter(heading).get().first(), n)
  set figure(numbering: per-chapter)
  show heading.where(level: 1): it => { pagebreak(weak: true); counter(figure.where(kind: image)).update(0); counter(figure.where(kind: table)).update(0); it }
  set page(numbering: "1"); counter(page).update(1)
  doc
}
#let appendices(doc) = { counter(heading).update(0); set heading(numbering: "A.1", supplement: [Appendix]); set figure(numbering: n => numbering("A.1", counter(heading).get().first(), n)); doc }
