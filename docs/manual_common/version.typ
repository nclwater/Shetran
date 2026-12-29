// The version comes from project(SHETRAN VERSION ...) in the top-level CMakeLists.txt.
// A final ".0" is dropped: 4.7.5.0 is shown as 4.7.5. Needs --root <repository>.
#let version = {
  let found = read("/CMakeLists.txt").match(regex("project\(SHETRAN VERSION ([0-9.]+)"))
  assert(found != none, message: "No SHETRAN version found in CMakeLists.txt")
  found.captures.first().replace(regex("^(\d+\.\d+\.\d+)\.0$"), m => m.captures.first())
}
