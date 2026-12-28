// SHETRAN user manual. Build with: ./build.sh --manual-only   (or build.bat --manual-only)
#import "../manual_common/template.typ": manual, appendices, version

#show: manual.with(
  title: "SHETRAN Standard Version",
  subtitle: "User Guide and Data Input Manual",
  summary: {
    import "summary.typ": summary
    summary(version)
  },
  bibliography: true,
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
