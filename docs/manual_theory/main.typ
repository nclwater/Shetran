// SHETRAN theory manual. Build with: ./build.sh --manual-only   (or build.bat --manual-only)
#import "../manual_common/template.typ": manual, appendices, version

#show: manual.with(
  title: "SHETRAN Standard Version",
  subtitle: "Equations and Algorithms",
  short-name: "Theory Manual",
  summary-title: [About this manual],
  summary: {
    import "summary.typ": summary
    summary(version)
  },
  equations: true,
  bibliography: true,
)

#include "chapters/01-introduction.typ"
#pagebreak(weak: true)
#include "chapters/02-frame.typ"
#pagebreak(weak: true)
#include "chapters/03-evapotranspiration.typ"
#pagebreak(weak: true)
#include "chapters/04-overland-channel.typ"
#pagebreak(weak: true)
#include "chapters/05-subsurface.typ"
#pagebreak(weak: true)
#include "chapters/06-snowmelt.typ"
#pagebreak(weak: true)
#include "chapters/07-bank-elements.typ"
#pagebreak(weak: true)
#include "chapters/08-sediment.typ"
#pagebreak(weak: true)
#include "chapters/09-contaminants.typ"
#pagebreak(weak: true)
#include "chapters/10-nitrate.typ"
#pagebreak(weak: true)
#include "chapters/11-reservoir.typ"
#show: appendices.with(equations: true)
#pagebreak(weak: true)
#include "chapters/a-symbols.typ"
