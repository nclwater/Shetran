// References from one manual to another.
//
//   #manual-ref("user", "sec-frame")    ->  User Guide, section 2.2
//   #input-line("SM4")                  ->  SM4   (an input line of the user guide)
//
// The build runs twice: first every manual is asked for its labels (<manual-targets>, written by
// link-targets below), then the manuals are compiled with the result (--input links=...). A label
// that does not exist stops the build. In editor previews the label itself is shown instead.

#let manual-names = (
  user: "User Guide",
  setup: "Setup Guide",
  theory: "Theory Manual",
  developer: "Developer Guide",
)

#let _targets = {
  let path = sys.inputs.at("links", default: none)
  if path != none { json(path) }
}

#let _shown(manual, target) = {
  assert(manual in manual-names, message: "Unknown manual \"" + manual + "\"")
  if _targets == none { return "[" + target + "]" }
  let found = _targets.at(manual).at(target, default: none)
  assert(found != none, message: "The manual \"" + manual + "\" has no label <" + target + ">")
  found
}

#let manual-ref(manual, target) = [#emph(manual-names.at(manual)), #_shown(manual, target)]

#let input-line(code) = _shown("user", "line-" + code).replace(regex("^line "), "")

// All labels of this manual with the text to show for them. Placed at the end by the template.
#let link-targets() = context {
  let result = (:)
  let add(it, text) = if it.at("label", default: none) != none { ((str(it.label)): text) } else { (:) }
  // Chapters are numbered 1, 2, ... and appendices A, B, ...
  let chapter(it) = {
    let before = query(selector(heading.where(level: 1)).before(it.location())).filter(h => h.numbering != none)
    if before.len() == 0 { none } else {
      numbering(before.last().numbering, ..counter(heading).at(before.last().location()))
    }
  }
  for it in query(heading).filter(h => h.numbering != none) {
    let number = numbering(it.numbering, ..counter(heading).at(it.location()))
    let appendix = number.first() not in "0123456789"
    result += add(it, (if appendix { "appendix " } else if it.level == 1 { "chapter " } else { "section " }) + number)
  }
  for it in query(figure) {
    let number() = chapter(it) + "." + str(counter(figure.where(kind: it.kind)).at(it.location()).first())
    if it.kind == "input-line" and it.at("label", default: none) != none {
      result += add(it, "line " + str(it.label).replace(regex("^line-"), ""))
    } else if it.kind == table { result += add(it, "table " + number())
    } else if it.kind == image { result += add(it, "figure " + number()) }
  }
  for it in query(math.equation.where(block: true)).filter(e => e.numbering != none) {
    result += add(it, "equation " + chapter(it) + "." + str(counter(math.equation).at(it.location()).first()))
  }
  [#metadata(result)<manual-targets>]
}
