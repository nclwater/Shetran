#import "../../../manual_common/records.typ": *

== Meteorology <sec-meteorology>

=== Full meteorological data

This file is used only if BMETAL = .FALSE. (#line-ref("ET2")).

Data are read for each station at regular time intervals DTMET (#line-ref("ET4")).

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
