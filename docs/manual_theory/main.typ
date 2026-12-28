// SHETRAN theory manual. Build with: ./build.sh --manual-only   (or build.bat --manual-only)
#import "../manual_common/template.typ": manual, appendices, version

#show: manual.with(
  title: "SHETRAN Standard Version",
  subtitle: "Equations and Algorithms",
  summary-title: [About this manual],
  summary: {
    import "summary.typ": summary
    summary(version)
  },
  equations: true,
  bibliography: true,
)

// Chapters 1 to 5 follow; the numbers already agree with the report.
#counter(heading).update(5)
#include "chapters/06-snowmelt.typ"
