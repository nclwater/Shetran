// SHETRAN developer manual. Build with: ./build.sh --manual-only   (or build.bat --manual-only)
#import "../manual_common/template.typ": manual, appendices, version

#show: manual.with(
  title: "SHETRAN Standard Version",
  subtitle: "Source Code Guide",
  summary-title: [About this manual],
  summary: {
    import "summary.typ": summary
    summary(version)
  },
)

#include "chapters/01-source-code.typ"
#pagebreak(weak: true)
#include "chapters/02-nitrate.typ"
#pagebreak(weak: true)
#include "chapters/03-reservoir.typ"
#pagebreak(weak: true)
#include "chapters/04-hdf5.typ"
