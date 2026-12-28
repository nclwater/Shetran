// SHETRAN user manual. Build with: ./build.sh --manual-only   (or build.bat --manual-only)
#import "template.typ": manual, appendices

// The version comes from project(SHETRAN VERSION ...) in the top-level CMakeLists.txt.
// A final ".0" is dropped: 4.7.5.0 is shown as 4.7.5. Needs --root <repository>.
#let version = {
  let found = read("/CMakeLists.txt").match(regex("project\(SHETRAN VERSION ([0-9.]+)"))
  assert(found != none, message: "No SHETRAN version found in CMakeLists.txt")
  found.captures.first().replace(regex("^(\d+\.\d+\.\d+)\.0$"), m => m.captures.first())
}

// Commit and date are passed in by cmake/BuildUserManual.cmake; they are absent in editor previews.
#show: manual.with(
  title: "SHETRAN Standard Version",
  subtitle: "User Guide and Data Input Manual",
  version: version,
  commit: sys.inputs.at("commit", default: none),
  date: sys.inputs.at("date", default: none),
  summary: {
    import "summary.typ": summary
    summary(version)
  },
)

#include "chapters/01-introduction.typ"
#pagebreak(weak: true)
#include "chapters/02-input-formats.typ"
#pagebreak(weak: true)
#include "chapters/03-results.typ"
#show: appendices
#pagebreak(weak: true)
#include "chapters/appendix-a-data-formats.typ"
#pagebreak(weak: true)
#include "chapters/appendix-b-sediment-concentration.typ"
