#import "../../../manual_common/boxes.typ": changelog
#import "../../../manual_common/records.typ": *

== Snowmelt Module <sec-snowmelt>

#record("SM1", format: "(20A4)")[TITLE]

#record("SM2", format: "(L7)",
  vars: (
    BINSMP: [.TRUE. for print of input data.],
  ))[BINSMP]

#record("SM3", format: "(20A4)")[TITLE]

#record("SM4", format: "(2F7.5,F7.2,2I7)", notes: [Initial snowpack temperature TSIN not used if degree-day calculation method (MSM=1) is selected; for MSM=2 it must not be above 0 °C. \ MSM=2 needs a MED file (BMETAL = .FALSE., #line-ref("ET2")). \ If BMETAL = .TRUE., the files of maximum and minimum temperature (@sec-temperature-files) are needed. \ Otherwise the program stops with error 1077.],
  vars: (
    DDF: [Degree-day factor (mm of snow s#super[-1] °C#super[-1]).],
    RHOS: [Default specific gravity of snow.],
    TSIN: [Initial snow temperature (°C).],
    NSD: [\= 0 for uniform initial snowpack depth and specific gravity. \
      \= 1 for spatially-varying initial depth and specific gravity.],
    MSM: [Calculation method. \
      \= 1 for Degree-day. \
      \= 2 for Energy Budget.],
  ))[DDF, RHOS, TSIN, NSD, MSM]

During the simulation, the program stops with error 1078 if the snowpack is no longer a finite number, or if more than 400 amounts of meltwater are on their way through the snowpack of one element.

#changelog(
  ("f4e8e26", "2026-12-23", [Checks of MSM, NSD and TSIN, and of the files they need: error 1077]),
  ("97bec6c", "2026-12-23", [Checks of the snowpack during the simulation: error 1078]),
)

#record("SM5", format: "(20A4)", only-if: [MSM=2 (#line-ref("SM4"))])[TITLE]

#record("SM6", format: "(3F7.5)",
  vars: (
    ZO: [Aerodynamic roughness of snow (m).],
    ZD: [Zero plane displacement (m).],
    ZU: [Height of anemometer above ground (m).],
  ))[ZO, ZD, ZU]

#record("SM6a", format: "(20A4)", only-if: [MSM=2 (#line-ref("SM4"))], notes: [The location of each meteorological station. Read in but has no effect in the current version.])[TITLE]

#record("SM6b", format: "(10I7)",
  vars: (
    IMET: [Element numbers of meteorological station locations.],
  ))[(IMET(I), I=1, NM)]

#record("SM7", format: "(20A4)", only-if: [NSD=0 (#line-ref("SM4"))])[TITLE]

#record("SM8", format: "(F7.1)",
  vars: (
    UNIFSD: [Uniform initial snowpack depth (mm).],
  ))[UNIFSD]

#record("SM9", format: "(20A4)", only-if: [NSD=1 (#line-ref("SM4"))])[TITLE]

#record("SM10", format: "(I7)", repeat: [NY],
  vars: (
    IY: [Model grid line IY (used for checking).],
  ))[IY]

#record("SM11", format: "(10F7.0)", repeat: [NY],
  vars: (
    SD: [Snowpack depth (mm) at all elements on the model line IY.],
  ))[(SD(J,IY), J=1, NX)]

#record("SM12", format: "(20A4)", only-if: [NSD=1 (#line-ref("SM4"))])[TITLE]

#record("SM13", format: "(I7)", repeat: [NY],
  vars: (
    IY: [Model grid line IY (used for checking).],
  ))[IY]

#record("SM14", format: "(10F7.0)", repeat: [NY],
  vars: (
    RHOSAR: [Specific gravity of snowpack at all elements on the model line IY.],
  ))[(RHOSAR (J,IY), J=1, NX)]
