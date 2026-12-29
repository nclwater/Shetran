#import "../../../manual_common/boxes.typ": changelog
#import "../../../manual_common/records.typ": *

== Meteorology <sec-meteorology>

=== Full meteorological data

This file is used only if BMETAL = .FALSE. (#line-ref("ET2")).

Data are read for each station at regular time intervals DTMET (#line-ref("ET4")). They must reach the end of the simulation (@sec-met-checks).

#between[*NM=NRAIN.* If NM=NRAIN the rainfall and general meteorological data are assumed to be measured at the same locations and to have the same distribution across the catchment. Both rainfall and general meteorological data are then read from the same line.]

#record("ME1", only-if: [NM=NRAIN])[TITLE]

#record("ME2", format: "(2I6,4G12.6/12X,3G12.6,I12)", repeat: [NM], notes: [Each data set occupies two lines, plus an extra line for OBSPE (#line-ref("ME3")) if this is required.],
  vars: (
    ISITE: [The measuring station reference number.],
    METIME: [This may be given as the day of the year (Jan 1st = 1, Dec 31st = 365) followed by the hour of the day. (It is not used in the program.)],
    P: [Rainfall Rate (mm/hr).],
    RN: [Net radiation (W/m#super[2]).],
    U: [Windspeed at height ZU above the ground (m/s).],
    PA: [Atmospheric pressure (mb). This is not currently required by the SHE program but is included for later eventualities.],
    TA: [Air temperature (°C).],
    DEL: [Slope of the saturation vapour pressure/temperature curve (mb/°C).],
    VPD: [Vapour pressure deficit of air (mb).],
    IDATA: [A data quality indicator.],
    I: [Running index.],
  ))[ISITE, METIME, P(I), RN(I), U(I), PA(I), TA(I), DEL(I), VPD(I), IDATA]

#record("ME3", format: "(12X,G12.6)", repeat: [NM], only-if: [MEASPE=1 (#line-ref("ET6"))],
  vars: (
    OBSPE: [Measured potential evapotranspiration (mm/hr).],
  ))[OBSPE(I)]

#between[*NM\<NRAIN.* If NM \< NRAIN the rainfall and general meteorological data are read from separate lines in the data file. Thus, for each time interval there are NM sets of meteorological data (#line-ref("ME4"), occupying 2 lines and #line-ref("ME5")) followed by NRAIN sets of rainfall data (#line-ref("ME6"), occupying 1 line).]

#record("ME1", id: "ME1-separate", only-if: [NM\<NRAIN])[TITLE]

#record("ME4", format: "(2I6,12X,3G12.6/12X,3G12.6,I12)", repeat: [NM], notes: [For explanation of the parameters see lines #line-ref("ME2") and #line-ref("ME3").])[ISITE, METIME, RN(I), U(I), PA(I), TA(I), DEL(I), VPD(I), IDATA]

#record("ME5", format: "(12X,G12.6)", repeat: [NM], only-if: [MEASPE=1 (#line-ref("ET6"))])[OBSPE(I)]

#record("ME6", format: "(2I6,G12.6,24X,I12)", repeat: [NRAIN])[ISITE, METIME, P(I), IDATA]

=== Precipitation data

This file is used only if BMETAL = .TRUE. (#line-ref("ET2")).

#between[Rainfall is read in at regular time intervals DTMET2 (#line-ref("ET4"))]

#record("PR1", format: "(20A4)")[TITLE]

#record("PR2", format: "(*)",
  vars: (
    PINP: [Measured rainfall (mm) in the time interval DTMET2.],
    NRAIN: [Number of rainfall stations.],
  ))[(PINP(I), I=1, NRAIN)]

=== Potential Evaporation data

This file is used only if BMETAL = .TRUE. (#line-ref("ET2")).

#between[Potential evaporation is read in at regular time intervals DTMET3 (#line-ref("ET4")). Other meteorological data are not read in.]

#record("EP1", format: "(20A4)")[TITLE]

#record("EP2", format: "(*)",
  vars: (
    OBSPE: [Measured potential evaporation (mm) in the time interval DTMET3.],
    NM: [Number of meteorological stations.],
  ))[(OBSPE(I), I=1, NM)]

=== Files with dates <sec-dated-files>

If BMETDATES = .TRUE. (#line-ref("ET2")), each line of the files of precipitation, potential evaporation and temperature begins with a date.

- The date is the *start* of the interval that the values apply to. The length of the interval comes from #line-ref("ET4"). If the dates in a file are those of the ends of the intervals, move them by one interval.
- The first date must not be after the start of the simulation, and the dates must increase (error 1079). Lines before the start are skipped.
- The dates determine when the values apply. A date that is not one interval after the last one leads to warning 1079 and is used as in @tab-dated-files.

#figure(
  table(columns: (3.6cm, 1fr, 1fr, 1fr), align: left + horizon,
    table.header[Next date][Precipitation][Potential evaporation][Temperature],
    [later (gap)], [zero in the gap], [interpolated in the gap], [last value is kept],
    [earlier], [the whole depth falls before the next date], [as precipitation], [next value from its date on],
  ),
  caption: [Use of values if the next date is not one interval later],
) <tab-dated-files>

In files without dates there are no gaps: the first line belongs to the start of the simulation, and each line follows the one before.

=== Checks <sec-met-checks>

- Every file must reach the end of the simulation, with a tolerance of 0.01 hours. Otherwise the program stops with error 1075.
- A missing value (`,,`) in a line that the simulation needs stops the program as well (error 1075).
- Blank lines at the end of a file are ignored.

#changelog(
  ("f8d4fbc", "2026-12-23", [File that ends before the simulation: error 1075]),
  ("0453c1e", "2026-12-23", [Dates determine when the values apply; gaps and early values: warning 1079]),
  ("0371f3d", "2026-12-23", [Blank lines at the end are ignored; missing value: error 1075]),
)
