#import "../../../manual_common/boxes.typ": changelog
#import "../../../manual_common/records.typ": *

== Frame Module <sec-frame>

#record("FR1", format: "(20A4)",
  vars: (
    TITLE: [General title for the simulation.],
  ))[TITLE]

#record("FR2", format: "(20A4)",
  vars: (
    TITLE: [Description of data on the next line(s).],
  ))[TITLE]
#record("FR3", format: "(*)", notes: [NX and NY should be set equal to the maximum number of "active" grid squares plus 2 in each of the two directions.],
  vars: (
    NX: [Number of grid squares in the x-direction.],
    NY: [Number of grid squares in the y-direction.],
  ))[NX, NY]

#record("FR4")[TITLE]
#record("FR5", format: "(*)",
  vars: (
    ISYEAR: [Start year of simulation.],
    ISMTH: [Start month of simulation.],
    ISDAY: [Start day of simulation.],
    ISHOUR: [Start hour of simulation.],
    ISMIN: [Start minute of simulation.],
  ))[ISYEAR, ISMTH, ISDAY, ISHOUR, ISMIN]

#record("FR6")[TITLE]
#record("FR7", format: "(*)", notes: [The end must be after the start (#line-ref("FR5")), otherwise the program stops with error 1070.],
  vars: (
    IEYEAR: [End year of simulation.],
    IEMTH: [End month of simulation.],
    IEDAY: [End day of simulation.],
    IEHOUR: [End hour of simulation.],
    IEMIN: [End minute of simulation.],
  ))[IEYEAR, IEMTH, IEDAY, IEHOUR, IEMIN]

#record("FR7a")[TITLE]
#record("FR7b", format: "(*)", notes: [If the sediment or contaminant components are not included (see line #line-ref("FR25")), lines #line-ref("FR7a")-#line-ref("FR7d") are ignored. \ If both are included, the sediment simulation must not start later than the contaminant simulation.],
  vars: (
    JSYEAR: [Start year for sediment simulation.],
    JSMTH: [Start month for sediment simulation.],
    JSDAY: [Start day for sediment simulation.],
    JSHOUR: [Start hour for sediment simulation.],
    JSMIN: [Start minute for sediment simulation.],
  ))[JSYEAR, JSMTH, JSDAY, JSHOUR, JSMIN]

#record("FR7c")[TITLE]
#record("FR7d", format: "(*)",
  vars: (
    JCYEAR: [Start year for contaminant simulation.],
    JCMTH: [Start month for contaminant simulation.],
    JCDAY: [Start day for contaminant simulation.],
    JCHOUR: [Start hour for contaminant simulation.],
    JCMIN: [Start minute for contaminant simulation.],
  ))[JCYEAR, JCMTH, JCDAY, JCHOUR, JCMIN]

#record("FR8", format: "(20A4)")[TITLE]
#record("FR9", format: "(10F7.0)", notes: [The grid boundaries are at the midpoints between adjacent nodes (see @fig-grid-size)],
  vars: (
    DXIN: [Distances (metres) between nodes in x-direction.],
  ))[(DXIN(J), J=1, NX-1)]

#record("FR10", format: "(20A4)")[TITLE]
#record("FR11", format: "(10F7.0)", notes: [The program calculates the actual grid sizes DXQQ and DYQQ from DXIN and DYIN respectively.],
  vars: (
    DYIN: [Distance (metres) between nodes in y-direction. See @fig-grid-size. Data is input from the bottom to the top],
  ))[(DYIN(K), K=1, NY-1)]

#figure(
  image("../../figures/grid-size-specification.svg", width: 100%),
  caption: [Specification of grid size],
) <fig-grid-size>

#record("FR12", format: "(20A4)")[TITLE]
#record("FR13", format: "(F7.0,I7,4L7,F7.0)", notes: [DTAO, BFRTS1, BFRTS2 and PSTART are read in but have no effect in the current version. The only effect of IAOUT is that lines #line-ref("FR22")-#line-ref("FR23") are read if it is 2.],
  vars: (
    DTAO: [Timestep (hours) between print output of results. This applies only to the end results of the computations in each component as described below.],
    IAOUT: [\= 1 gives a "molecular" print at DTAO intervals where all results for each point are printed together. Results at all model points are obtained. \
      \= 2 gives a print of selected results at DTAO intervals where each result for the whole model area is printed as a separate array. This option is usually used.],
    BINFRP: [\= .TRUE. for a print of all the data read and set-up by the frame during its initialisation phase.],
    BFRTS1: [\= .TRUE. for a screen output of the calculation sequence during the simulation.],
    BFRTS2: [\= .TRUE. for a print of all the data passed from the frame to the components and back to the frame at each timestep.],
    BSTORE: [\= .TRUE. for the old method of outputting result data],
    PSTART: [Start time (hours) for printing of results on PRI file.],
  ))[DTAO, IAOUT, BINFRP, BFRTS1, BFRTS2, BSTORE, PSTART]

#record("FR20", format: "(20A4)")[TITLE]
#record("FR21", format: "(4F7.0,L7)", notes: [For the length of the timesteps see @sec-timestep-length. \ PMAX and TMAX must be greater than 0, TMAX at most 2 hours, and QMAX and PALFA not negative. Other values stop the program (error 1070). \ In version 4.4.5 PMAX was fixed at 1.0 and PALFA at 0.15, and the values in the file were ignored. Values in older files now take effect.],
  vars: (
    PMAX: [Maximum depth of rainfall (mm) in one timestep, at any station. Usually 1.0.],
    PALFA: [Sets how soon the timestep can grow again after a reduction. Usually 0.15, that is after 5 timesteps.],
    QMAX: [Maximum discharge (m#super[3]/s) in a channel link. Above it, the timestep is calculated again with half its length. \= 0 for no check.],
    TMAX: [Basic timestep (hours), which is also the longest one.],
    BSOFT: [\= .TRUE. for a ‘soft start’: short timesteps at the start of the simulation, as the initial conditions may not be in balance. Ignored if a simulation is continued from a hotstart file.],
  ))[PMAX, PALFA, QMAX, TMAX, BSOFT]

=== Length of the timesteps <sec-timestep-length>

A timestep has the length TMAX, TMAX/2, TMAX/4 and so on. Every multiple of TMAX is the end of a timestep.

- *Shorter.* The timestep is halved until the rainfall in it is not above PMAX. During the soft start and while snow can melt (0.5 hours at most) it is limited as well.
- *Calculated again.* A timestep without a valid solution is calculated again with half its length. This happens if a correction of the overland or channel flow creates water or does not converge (1024, 1030, 1060), if the subsurface does not converge (1039), or if the discharge in a channel link is above QMAX (1029). If this does not help down to 0.0003 hours, the program stops with error 1073, which names the reason. The number of repeats is at the end of the PRI file.
- *Longer.* The timestep can double if the last _n_ timesteps were valid, and if the calculated values are low or the last _n_ timesteps had the same length. PALFA sets _n_ (@tab-palfa). With PALFA = 0 the timestep never grows again.
- *Output and hotstart intervals* that are multiples of TMAX are reached exactly. With other intervals, a line of the mass balance or a set of hotstart data comes at the end of the first timestep after this time, and the regular output is averaged over parts of timesteps.

#figure(
  table(columns: 6, align: center,
    table.header[PALFA][0.05][0.10][0.15][0.25][≥ 1],
    [_n_], [15], [8], [5], [4], [1],
  ),
  caption: [Number of valid timesteps before the timestep can double: ln 2 / ln(1 + PALFA), rounded up],
) <tab-palfa>

#changelog(
  ("0e91689", "2026-12-23", [Checks of #line-ref("FR7") and #line-ref("FR21"): error 1070, warning 1072. TMAX above 2 hours is no longer reduced]),
  ("3c712ab", "2026-12-23", [Lengths TMAX, TMAX/2, TMAX/4 …; new meaning of PALFA]),
  ("cbff9d7", "2026-12-23", [Timesteps without a valid solution are calculated again; QMAX no longer stops the program; error 1073]),
  ("396668b", "2026-12-23", [Also if the subsurface does not converge]),
  ("7a9d2ae", "2026-12-27", [Doubling also depends on the calculated values]),
)

#record("FR22", format: "(20A4)", only-if: [IAOUT=2 (#line-ref("FR13"))])[TITLE]
#record("FR23", format: "(10L7)", notes: [The values are read in but have no effect in the current version.],
  vars: (
    BPPNET: [\= .TRUE. for net rainfall.],
    BPEPOT: [\= .TRUE. for potential evapotranspiration.],
    BPQOC: [\= .TRUE. for overland flows.],
    BPDEP: [\= .TRUE. for depths of overland flows.],
    BPQF: [\= .TRUE. for river levels and flows.],
    BPQH: [\= .TRUE. for infiltration.],
    BPQSZ: [\= .TRUE. for saturated zone flow.],
    BPHSZ: [\= .TRUE. for phreatic surface level.],
    BPBAL: [\= .TRUE. for mass balance state.],
    BPSD: [\= .TRUE. for printing snowpack depth, temperature and snowfall.],
  ))[BPPNET, BPEPOT, BPQOC, BPDEP, BPQF, BPQH, BPQSZ, BPHSZ, BPBAL, BPSD \
    Indicators of which results are required to be printed at the DTAO intervals.]

#record("FR24", format: "(20A4)")[TITLE]
#record("FR25", format: "(4L7)", notes: [The frame component (FR) and the basic flow modules (ET, OC, VS) are automatically run for every simulation. The bank (BK) and snowmelt (SM) flow components may be omitted if not required. If the CM component is included, however, the BK component must also be included.],
  vars: (
    BEXSM: [\= .TRUE. if the SM component is to be included in the simulation.],
    BEXBK: [For the BK component.],
    BEXSY: [For the SY component.],
    BEXCM: [For the CM component.],
  ))[BEXSM, BEXBK, BEXSY, BEXCM \
    Component execution control parameters]

#record("FR26", format: "(20A4)")[TITLE]
#record("FR27", format: "(2L7, 2F7.2), then (*)", notes: [MODE and the date are optional; without them, MODE is 0. The date (IHYEAR to IHMIN) is only for MODE = 2. \ With MODE = 1 or 2, sediment, contaminants and nitrate start from their own input files (warning 1081), and hotstart data are written to a new file with `_new` at the end of its name. \ Files in the format of older versions can still be read, but the simulation is then not continued exactly (warning 1081). \ Without usable data in the file, the program stops with error 1080. \ For the procedure see the Setup Guide.],
  vars: (
    BHOTRD: [\= .TRUE. for reading of initial conditions from hotstart file.],
    BHOTPR: [\= .TRUE. for printing of relevant variables on hotstart file.],
    BHOTTI: [The first hotstart data at or after this time (hours) are read.],
    BHOTST: [Interval (hours) for writing hotstart data. They are also written at the end of the simulation. \= 0 for the end only.],
    MODE: [Use of the hotstart data. \
      \= 0 to continue the simulation that wrote them, exactly as if it had not stopped. \
      \= 1 as initial state (water, snow) at the start of the simulation (#line-ref("FR5")). \
      \= 2 as initial state at the date that follows.],
    IHYEAR: [Year, and in the same way month, day, hour and minute, at which the simulation starts.],
  ))[BHOTRD, BHOTPR, BHOTTI, BHOTST, MODE, IHYEAR, IHMTH, IHDAY, IHHOUR, IHMIN]

#changelog(
  ("371ffd2", "2026-12-23", [Error 1080 if there are no usable hotstart data]),
  ("3258d4f", "2026-12-23", [New file format; a simulation is continued exactly (water, snow)]),
  ("8a2ac66", "2026-12-23", [The same with sediment]),
  ("a2e9861", "2026-12-23", [The same with contaminants]),
  ("acdee08", "2026-12-23", [The same with nitrate]),
  ("b95f6de", "2026-12-23", [Added MODE and the date]),
)

#record("FR28")[TITLE]
#record("FR29", format: "(5I7)", notes: [NRAIN must be equal to or greater than NM. In the case that NRAIN = NM, one would normally expect the meteorological and rain codes also to be the same, that is NRAINC = NMC (lines #line-ref("FR43")-#line-ref("FR47")).],
  vars: (
    NM: [Number of meteorological data stations.],
    NRAIN: [Number of rainfall data stations.],
    NV: [Number of vegetation types in the model area.],
    NDUM1: [Value read in but not used],
    NDUM2: [Value read in but not used.],
  ))[NM, NRAIN, NV, NDUM1, NDUM2]

#record("FR30", format: "(20A4)")[TITLE]
#record("FR31", format: "(L7, 2F7.0, L7)", notes: [The whole line is skipped. It must be present.],
  vars: (
    LDUM1: [Value read in but not used],
    DUM1: [Value read in but not used],
    DUM2: [Value read in but not used],
    LDUM2: [Value read in but not used],
  ))[LDUM1,DUM1,DUM2,LDUM2]

#record("FR32", format: "(20A4)")[TITLE]
#record("FR33", format: "(5I7)", notes: [If the value of any of the parameters is zero, a corresponding array of codes for all grid elements is entered below (note that bank data are entered separately). \ If a value is non-zero, this is used as the default value for all grid elements.],
  vars: (
    IDMC: [Default meteorological grid code.],
    IDRA: [Default rainfall grid code.],
    IDVE: [Default vegetation type grid code.],
    IDLYR: [Value read in but not used],
  ))[IDMC, IDRA, IDVE, IDLYR \
    Default values for meteorological, rain, vegetation and soil codes.]

#record("FR34", format: "(20A4)")[TITLE]
#record("FR35", format: "(I7, 1X, 500I1)", repeat: [NY (#line-ref("FR3"))], notes: [This format limits the size of the grid to 500 elements in the x direction. \ The rows are entered from the top (IY=NY) to the bottom (IY=1).],
  vars: (
    IY: [Model grid line IY (used for checking the data).],
    NGRID: [Computation grid code. It can be given the following values: \
      1: Normal computational element inside the model area. \
      0: Element outside the model area where no computation or data are required.],
  ))[IY, (NGRID(J,IY), J=1, NX) \
    (Integer array, see introduction)]

#record("FR35a", format: "(20A4)")[TITLE]
#record("FR35b", format: "(I7, 1X, 500A1)", repeat: [NY],
  vars: (
    LCODEX: [The flow code, which defines the boundaries between grid overland elements in the West-East direction, or river links running North-South, for model line IY (see @tab-flow-codes).],
  ))[(IY, LCODEX(J,IY), J=1, NX+1)]

#record("FR35c", format: "(20A4)")[TITLE]
#record("FR35d", format: "(I7, 1X, 500A1)", repeat: [NY+1],
  vars: (
    LCODEY: [The flow code, which defines the boundaries between grid overland elements in the North-South direction, or river links running West-East, for model boundaries below line IY (see @tab-flow-codes).],
  ))[(IY, LCODEY(J,IY), J=1, NX)]

#figure(
  table(
    columns: 3,
    align: (center, center, left),
    table.header[Code][Mnemonic][Description],
    [1], [I], [Impermeable boundary],
    [2], [.], [Internal overland flow],
    [3], [], [Overland head boundary†],
    [4], [], [Overland flux boundary†],
    [5], [], [Overland polynomial function boundary†],
    [6], [R], [River link],
    [7], [W], [Weir link],
    [8], [A], [River and weir in parallel],
    [9], [H], [River head boundary],
    [10], [F], [River flux boundary],
    [11], [P], [River polynomial function boundary],
  ),
  caption: [Overland/channel flow codes],
) <tab-flow-codes>

#align(center, text(size: 9.5pt)[† Note that overland boundary conditions are specified for individual elements in the OC data file, and are not entered in the OC definition grids.])
#v(0.8em)

#record("FR37", format: "(20A4)")[TITLE]
#record("FR38", format: "(I7)", repeat: [NY])[IY]
#record("FR39", format: "(10G7.0)", repeat: [NY],
  vars: (
    ZGRUND: [Ground surface elevation at all elements on the model grid line IY (metres above datum).],
  ))[(ZGRUND(J,IY), J=1, NX)]

#record("FR43", format: "(20A4)", only-if: [IDMC=0 (#line-ref("FR33"))])[TITLE]
#record("FR44", format: "(I7,1X,500I1)", repeat: [NY],
  vars: (
    NMC: [Meteorological grid codes at all elements on the model line IY.],
  ))[IY, (NMC(J,IY), J=1, NX) \
    (Integer array, see introduction)]

#record("FR46", format: "(20A4)", only-if: [IDRA=0 (#line-ref("FR33"))])[TITLE]
#record("FR47", format: "(I7,1X,500I1)", repeat: [NY],
  vars: (
    NRAINC: [Rainfall station grid codes at all elements on the model line IY.],
  ))[IY, (NRAINC(J,IY), J=1, NX) \
    (Integer array, see introduction)]

#record("FR49", format: "(20A4)", only-if: [IDVE=0 (#line-ref("FR33"))])[TITLE]
#record("FR50", format: "(I7,1X,500I1)", repeat: [NY],
  vars: (
    NVC: [Vegetation type code at all elements on the model line IY.],
  ))[IY, (NVC(J,IY), J=1, NX) \
    (Integer array, see introduction)]

#record("FR52", format: "(20A4)")[TITLE]
#record("FR53", format: "(*)", notes: [Optional – Default is 24 hours],
  vars: (
    TOUTPUT: [Interval (hours) of the regular output of discharge, sediment and contaminant at the outlet. The simulated values are averaged over this interval.],
  ))[TOUTPUT]

