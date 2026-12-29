#import "../../../manual_common/boxes.typ": changelog
#import "../../../manual_common/records.typ": *

== Evapotranspiration/Interception Module <sec-evapotranspiration>

#record("ET1", format: "(20A4)",
  vars: (
    TITLE: [Description of data on the next line(s).],
  ))[TITLE]

#record("ET2", format: "(4L7)", notes: [If BMETAL is .TRUE., only potential evapotranspiration is available, so MODE=3 (#line-ref("ET8")) and MEASPE=1 (#line-ref("ET6")) must be used. BMETDATES = .TRUE. needs BMETAL = .TRUE. Other combinations stop the program (error 1077).],
  vars: (
    BMETP: [If .TRUE., the meteorological input data are printed once they have been read in.],
    BINETP: [If .TRUE., the ET input data are printed once they have been read in.],
    BMETAL: [If .TRUE., the reading procedure for the PRD and EPD data files is used.],
    BMETDATES: [Optional. If .TRUE., the first column in PRD and EPD data files must have dates in ISO8601 format. The default is no dates are present. The use of “T” in the ISO8601 format is optional. The setting also applies to the maximum and minimum temperature files. For the meaning of the dates see @sec-dated-files.],
  ))[BMETP, BINETP, BMETAL, BMETDATES]

#record("ET3")[TITLE]

#record("ET4", format: "(*)", notes: [The values for the files that are used must be greater than 0 (error 1077).],
  vars: (
    DTMET: [Timestep (hours) for updating of full meteorological data (MED) file],
    DTMET2: [Timestep (hours) for updating of precipitation data (PRD) file],
    DTMET3: [Timestep (hours) for updating of potential evaporation data (EPD) file],
  ))[DTMET,DTMET2,DTMET3]

#changelog(
  ("f4e8e26", "2026-12-23", [Options in #line-ref("ET2"), #line-ref("ET6") and #line-ref("ET8") that do not fit together: error 1077]),
  ("0453c1e", "2026-12-23", [The dates determine when the data apply (BMETDATES)]),
  ("06f9e8c", "2026-12-23", [Without BMETDATES in the line, files are always read without dates]),
  ("a69a110", "2026-12-27", [Interval not greater than 0: error 1077]),
)

#record("ET5", format: "(20A4)")[TITLE]

#record("ET6", format: "(10I7)", notes: [If MEASPE=1 and no other meteorological data are available, MODE=3 (#line-ref("ET8")) must be used. If MEASPE=1 and the full set of meteorological data are available, or if MEASPE=0, MODE=1 or 2 (#line-ref("ET8")) can also be used.],
  vars: (
    MEASPE: [Control parameter. \
      \= 1 potential evapotranspiration is measured and is read from meteorological file. \
      \= 0 potential evapotranspiration is not measured.],
  ))[(MEASPE(I), I=1, NM)]

#loop-start[START OF LOOP OVER VEGETATION TYPES (NV): lines #line-ref("ET7")-#line-ref("ET18").]

#record("ET7", format: "(20A4)", repeat: [NV])[TITLE]

#record("ET8", format: "(L7,5F7.0,I7/I7,4F7.0,I7,3F7.0)", repeat: [(#line-ref("FR29")) NV], only-if: [If MODE = 1, the value of RC is important. If MODE = 2 or 3, the necessary data are tabulated elsewhere, see below (#line-ref("ET15")-#line-ref("ET16")).],
  vars: (
    I: [Running index for vegetation type.],
    BAR: [Logical variable, which determines how the aerodynamic resistance RA is to be evaluated. \
      If .TRUE., a value of RA does not need to be specified, but values for ZU, ZD and ZO are required. If .FALSE., a constant value of RA is used and must be specified, but values of ZU, ZD and ZO are not required.],
    RA: [Aerodynamic resistance (s/m).],
    ZU: [Height of the anemometer above the ground (m).],
    ZD: [Zero plane displacement (m).],
    ZO: [Roughness height of the vegetation canopy (m).],
    RC: [Canopy resistance (s/m).],
    MODE: [The mode by which actual evapotranspiration is to be calculated. \
      \= 1, a constant value of RC is used varying only with vegetation type. \
      \= 2, RC is set to vary with soil moisture tension as well as with vegetation type. \
      \= 3, actual evapotranspiration is derived from the dependency of the ratio of actual/potential evapotranspiration on soil moisture tension.],
    NF: [Number of rows in the above-mentioned table of parameters dependent on soil moisture tension. If MODE = 1, NF is a dummy variable.],
    PLAI: [The proportion of ground covered by vegetation at its maximum seasonal extent (between 0 and 1).],
    CSTCAP: [Canopy storage capacity (mm).],
    "CK, CB": [Drainage parameters K and b (mm/s and mm#super[-1] respectively).],
    NRD: [Number of UZ node points which lie in the root zone.],
    CLAI: [The canopy leaf area index, defined as the ratio of total projected leaf area to area of ground covered by vegetation. It can exceed unity.],
    VHT: [Vegetation height (m). At present this is required for the snowmelt calculations only.],
    RDL: [Proportion of roots that take water from the channel (bank elements only). Read in but has no effect in the current version.],
  ))[BAR(I), RA(I), ZU(I), ZD(I), ZO(I), RC(I), MODE(I), NF(I), PLAI(I), CSTCAP(I), CK(I), CB(I), NRD(I), CLAI(I), VHT(I), RDL(I)]

#record("ET9", format: "(20A4)", repeat: [NV])[TITLE]

#record("ET10", format: "(4I7)", repeat: [NV], notes: [If all the MODEs are zero no further data concerning a time-varying parameter are necessary. However, if any of the MODEs are 1, the following data are needed for the parameter in question. This is illustrated by reading time-varying CSTCAP below.],
  vars: (
    MODECS: [\= 1, time-varying CSTCAP. \
      \= 0, otherwise.],
    MODEPL: [\= 1, time-varying PLAI.],
    MODECL: [\= 1, time-varying CLAI.],
    MODEVH: [\= 1, time-varying VHT.],
  ))[MODECS(I), MODEPL(I), MODECL(I), MODEVH(I)]

#record("ET11", format: "(20A4)", repeat: [NV], only-if: [MODECS=1 (#line-ref("ET10")) (similarly for MODEPL, MODECL, MODEVH)])[TITLE]

#record("ET12", format: "(I7)", repeat: [NV],
  vars: (
    NUMCST: [Number of rows in the table giving the variation of the parameter with time (1 to 140).],
  ))[NUMCST(I)]

#record("ET13", format: "(20A4)", repeat: [NV])[TITLE]

#record("ET14", format: "(*)", repeat: [NV, NUMCST (#line-ref("FR29"), #line-ref("ET12"))], notes: [The first value of TIMCST must be 0, the values must increase, and the last one must not be before the end of the simulation (error 1075). The parameter is interpolated in every timestep. \ Lines #line-ref("ET11")-#line-ref("ET14") are repeated for the other time-varying parameters, in the order CSTCAP, PLAI, CLAI, VHT.],
  vars: (
    RELCST: [Ratio of value of CSTCAP at time TIMCST to the initial value of CSTCAP at time zero (specified in line #line-ref("ET8")).],
    TIMCST: [Specified time (days).],
    J: [Row index.],
  ))[RELCST(I,J), TIMCST(I,J)]

#changelog(
  ("d91d01b", "2026-12-23", [Tables are checked: error 1075]),
  ("68c9464", "2026-12-23", [More than 140 rows: error 1076]),
  ("94ff23f", "2026-12-23", [Parameters are updated in every timestep, also with a MED file]),
)

#record("ET15", format: "(20A4)", repeat: [NV], only-if: [MODE=2 or 3 (#line-ref("ET8"))])[TITLE]

#record("ET16", format: "(3F7.2)", repeat: [NV], notes: [This method (as well as MODE 1) can be adapted to give actual evapotranspiration as a quantity independent of soil moisture. If only one row is entered in the table (NF=1) then the one value of RCF is used for canopy resistance if MODE=2 and the one value of FET is used for the ratio of actual to potential evapotranspiration if MODE=3. This holds as long as the current value of soil moisture tension is negative. If it is zero or positive, RC takes the default value of RCF and FE takes the value 1.0.],
  vars: (
    PS1: [Soil moisture tension (m). The rows must be in ascending order, starting with the most negative value.],
    RCF: [Canopy resistance (s/m).],
    FET: [Actual/potential evapotranspiration.],
    N1: [NF(I) see line #line-ref("ET8").],
  ))[(PS1(I,J), RCF(I,J), FET(I,J), J=1, N1)]

#record("ET17", format: "(20A4)", repeat: [NV])[TITLE]

#record("ET18", format: "(2F7.4)", repeat: [NV, NRD (#line-ref("FR29"), #line-ref("ET8"))], notes: [#line-ref("ET18") is repeated NRD(I) times, see #line-ref("ET8"). \ #strong[The distances of DEPTH are for reference only]. The RDF values correspond to the depth of each UZ node, starting with the top cell, so the values of DEPTH should correspond to the cell sizes in the VS data file (line #line-ref("VS06")).],
  vars: (
    DEPTH: [Depth below ground surface.],
    RDF: [The proportion of the roots at DEPTH. The sum of RDF over the root zone should be one.],
    J: [Running index from 1 to NRD.],
  ))[DEPTH, RDF(I,J)]

#loop-end[END OF LOOP OVER VEGETATION TYPES]
