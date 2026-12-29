#import "template.typ": *

// The version comes from project(SHETRAN VERSION ...) in the top-level CMakeLists.txt.
// A final ".0" is dropped: 4.7.2.0 is shown as 4.7.2. Needs --root <repository>.
#let version = {
  let found = read("/CMakeLists.txt").match(regex("project\\(SHETRAN VERSION ([0-9.]+)"))
  assert(found != none, message: "No SHETRAN version found in CMakeLists.txt")
  found.captures.first().replace(regex("^(\\d+\\.\\d+\\.\\d+)\\.0$"), m => m.captures.first())
}

// Commit and date are passed in by cmake/BuildUserManual.cmake; absent in editor previews.
#show: manual.with(
  title: "SHETRAN",
  subtitle: "User Guide and Data Input Manual",
  version: version,
  commit: sys.inputs.at("commit", default: none),
  date: sys.inputs.at("date", default: none),
)
#include "chapters/a.typ"
#include "chapters/b.typ"
#show: appendices
#include "chapters/c.typ"
