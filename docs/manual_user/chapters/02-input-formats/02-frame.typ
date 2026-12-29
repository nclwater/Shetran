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
#record("FR7", format: "(*)",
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
#record("FR21", format: "(4F7.0,L7)", notes: [The maximum allowable value for TMAX is 2 hours; larger values are reduced to this. \ With QMAX greater than zero, the simulation stops if the flow in a channel link exceeds QMAX. With zero there is no check. \ In version 4.4.5 PMAX was fixed at 1.0 and PALFA at 0.15, and the values in the file were ignored. Values in older files now take effect. \ The ‘soft start’ facility shortens the timestep at the start of the simulations, to enable the system to cope with imbalances in initial conditions],
  vars: (
    PMAX: [Maximum rainfall volume (mm) allowed in one timestep (hours).],
    PALFA: [Rate of increase of timestep after reduction. The timestep is increased until the basic timestep TMAX is reached.],
    QMAX: [Maximum river discharge (m#super[3]/s) allowed.],
    TMAX: [Basic timestep (hours).],
    BSOFT: [=TRUE to activate ‘soft start’ facility. Ignored if the simulation starts from a hotstart file.],
  ))[PMAX, PALFA, QMAX, TMAX, BSOFT]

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
#record("FR27", format: "(2L7, 2F7.2)",
  vars: (
    BHOTRD: [\= .TRUE. for reading of initial conditions from hotstart file.],
    BHOTPR: [\= .TRUE. for printing of relevant variables on hotstart file.],
    BHOTTI: [Time (hours) for hotstart of simulation.],
    BHOTST: [Timestep (hours) for storing data on hotstart file.],
  ))[BHOTRD, BHOTPR, BHOTTI, BHOTST]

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

