// SHETRAN setup manual. Build with: ./build.sh --manual-only   (or build.bat --manual-only)
#import "../manual_common/template.typ": manual, appendices, version

#show: manual.with(
  title: "SHETRAN Standard Version",
  subtitle: "Setting up a Catchment Model",
  short-name: "Setup Guide",
  summary-title: [About this manual],
  summary: {
    import "summary.typ": summary
    summary(version)
  },
  bibliography: true,
)

#include "chapters/01-ways.typ"
#pagebreak(weak: true)
#include "chapters/02-spatial-data.typ"
#pagebreak(weak: true)
#include "chapters/03-physical-properties.typ"
#pagebreak(weak: true)
#include "chapters/04-time-data.typ"
#pagebreak(weak: true)
#include "chapters/05-prepare.typ"
#pagebreak(weak: true)
#include "chapters/06-standard-files.typ"
#pagebreak(weak: true)
#include "chapters/07-initial-conditions.typ"
#pagebreak(weak: true)
#include "chapters/08-reservoirs.typ"
#pagebreak(weak: true)
#include "chapters/09-calibration.typ"
#pagebreak(weak: true)
#include "chapters/10-gui.typ"

#show: appendices

#pagebreak(weak: true)
#include "chapters/a-soil.typ"
#pagebreak(weak: true)
#include "chapters/b-vegetation.typ"
