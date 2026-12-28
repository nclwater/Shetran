#import "../../records.typ": *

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
    columns: (auto, auto, 1fr, auto),
    align: (left + horizon, center + horizon, center + horizon, center + horizon),
    table.header[Description][Units][Number of Categories][File Only Read If],
    [Pumping well], [m#super[3]/s], [NVSWL (#line-ref("VS11"))], [NVSWL \>0],
    [Lateral subsurface flow boundary], [m#super[3]/s], [NVSLF \* NLB(I), I=1,NVSLF (#line-ref("VS11") and #line-ref("VS16"))], [NVSLF \>0],
    [Lateral subsurface head boundary], [metres above datum], [NVSLH \* NLB(I), I=1,NVSLH (#line-ref("VS11") and #line-ref("VS16"))], [NVSLH \>0],
    [Lateral subsurface head gradient boundary], [\-], [NVSLG \* NLB(I), I=1,NVSLG (#line-ref("VS11") and #line-ref("VS16"))], [NVSLG \>0],
    [Bottom flow boundary], [m/s], [NVSBF (#line-ref("VS11"))], [NVSBF \>0],
    [Bottom head boundary], [metres above datum], [NVSBH (#line-ref("VS11"))], [NVSBH \>0],
    [Overland/channel flow boundary], [m#super[3]/s], [NOCFB (#line-ref("OC21"))], [NOCFB\>0],
    [Overland/channel head boundary], [metres above ground], [NOCHB (#line-ref("OC21"))], [NOCHB\>0],
  ),
) <tab-boundary-files>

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
