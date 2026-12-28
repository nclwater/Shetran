// SHETRAN setup manual. Build with: ./build.sh --manual-only   (or build.bat --manual-only)
#import "../manual_common/template.typ": manual, appendices, version

#show: manual.with(
  title: "SHETRAN Standard Version",
  subtitle: "Setting up a Catchment Model",
  summary-title: [About this manual],
  summary: {
    import "summary.typ": summary
    summary(version)
  },
  bibliography: true,
)
