#import "../../../manual_common/boxes.typ": changelog
#import "../../../manual_common/records.typ": *

== Time-Varying Boundary Conditions <sec-boundary-conditions>

Time-varying boundary condition data files are set up in a standard format for both flow and head data.
Flow data are input as constant values up to the breakpoint time, and are averaged over the computational timestep.
Head data are interpolated to give the value at the computational time.

Each file contains data for several categories.
The elements associated with each category are input in the data files for the relevant component.
The eight types of boundary data files are given in @tab-boundary-files.

#figure(
  caption: [Time-varying boundary data files],
  table(
    columns: (4.6cm, 3.6cm, 1fr, 3.2cm),
    align: (left + horizon, center + horizon, center + horizon, center + horizon),
    table.header[Description][Units][Number of Categories][File Only Read If],
    [Pumping well], [m#super[3]/s], [NVSWL (#line-ref("VS11"))], [NVSWL \>0],
    [Lateral subsurface flow boundary], [m#super[3]/s], [NVSLF (#line-ref("VS11"))†], [NVSLF \>0],
    [Lateral subsurface head boundary], [metres above datum], [NVSLH (#line-ref("VS11"))†], [NVSLH \>0],
    [Lateral subsurface head gradient boundary (not implemented)], [\-], [NVSLG (#line-ref("VS11"))†], [NVSLG \>0],
    [Bottom flow boundary], [m/s], [NVSBF (#line-ref("VS11"))], [NVSBF \>0],
    [Bottom head boundary], [metres above datum], [NVSBH (#line-ref("VS11"))], [NVSBH \>0],
    [Overland/channel flow boundary], [m#super[3]/s], [NOCFB (#line-ref("OC21")) plus the number of channel links of type 10(F)], [NOCFB\>0 or such links],
    [Overland/channel head boundary], [metres of water depth above the ground or the channel bed], [NOCHB (#line-ref("OC21")) plus the number of channel links of type 9(H)], [NOCHB\>0 or such links],
  ),
) <tab-boundary-files>

† A category that applies only to selected layers (lines #line-ref("VS16a")-#line-ref("VS16b")) has one value for each of its NLDUM layers.

Positive flows are into the catchment, except for wells.
The data must cover the whole simulation; the program stops if a file ends too early (error 1075).
Lines before the start of the simulation are skipped.
Lateral subsurface head data are depths below ground if BHELEV = .FALSE. (#line-ref("VS02")).
#v(6pt)

#record("BC1", format: "(A80)")[TITLE]

#record("BC2", format: "(*)",
  vars: (
    I1: [Year.],
    I2: [Month.],
    I3: [Day.],
    I4: [Hour.],
    I5: [Minute.],
    VALUE: [Input value (constant flux since the last breakpoint, or head).],
    NCAT: [Number of categories (see @tab-boundary-files).],
  ))[I1, I2, I3, I4, I5, (VALUE(J), J=1, NCAT)]

#changelog(
  ("f8d4fbc", "2026-12-23", [File that ends before the simulation: error 1075]),
  ("68c9464", "2026-12-23", [More categories than the program can store: error 1076]),
  ("b75bccd", "2026-12-23", [A line before the start no longer changes the first flow]),
)
