#import "../../../manual_common/boxes.typ": changelog
#import "../../../manual_common/records.typ": *

== Variably Saturated Subsurface Module <sec-subsurface>

=== Variably saturated subsurface data (VSD) file

#record(":VS01",
  row(format: "(C80)")[VSD file title],
  row(format: "(C80)")[TITLE],
)

#record(":VS02",
  row(format: "(C80)")[Logical Flags],
  row(format: "(*)",
  vars: (
    BFAST: [\= .TRUE. soil property tables with 100 values, for fast simulation \
      \= .FALSE. soil property tables with 500 values, for slow accurate simulation],
    BSOILP: [\= .TRUE. print soil hydraulic tables],
    BHELEV: [\= .TRUE. boundary condition head data are elevations \
      \= .FALSE. boundary condition head data are depths below ground \
      This applies to lateral head boundaries only.],
  ))[BFAST, BSOILP, BHELEV],
)

#record(":VS03",
  row(format: "(C80)")[Integer Parameters],
  row(format: "(*)",
  vars: (
    NS: [Number of soil/lithology types],
    NCSZON: [Number of cells in the soil zone],
    NCRBED: [Number of cells below the river bed],
    INITYP: [Type of initial conditions \
      \= 1 equilibrium profile of potentials, with uniform phreatic surface depth below ground, given by VSIPSD (#line-ref("VS04")) \
      \= 2 equilibrium profile of potentials, with phreatic surface elevations for each element from the VS initial conditions file (VSI) \
      \= 3 potentials for each cell in each column read from the VS initial conditions file (VSI)],
  ))[NS,NCSZON,NCRBED,INITYP],
)

#record(":VS04",
  row(format: "(C80)")[Real Parameters],
  row(format: "(*)", notes: [VSZMIN and VSZMAX are only used for the ‘aquifer zone’ where cell sizes are set up automatically \ Values for VSWV or VSWL of 0.0 correspond to a weighted harmonic mean, and a value of 1.0 corresponds to an arithmetic mean. The use of other values may significantly increase simulation times due to the calculation of the exponents],
  vars: (
    VSIPSD: [Initial depth of phreatic surface below ground (m) (read for INITYP = 1 only (#line-ref("VS03")))],
    VSZMIN: [Minimum depth of a cell (m)],
    VSZMAX: [Maximum depth of a cell (m)],
    VSWV: [Value for w in the w-mean averaging of vertical hydraulic conductivity],
    VSWL: [Value for w in the w-mean averaging of lateral hydraulic conductivity],
  ))[VSIPSD,VSZMIN,VSZMAX,VSWV,VSWL],
)

#record(":VS05",
  row(format: "(C80)")[Physical property data],
  row(format: "(*)", repeat: [NS],
  vars: (
    IS: [Soil type],
    IVSFLG: [Flag for soil hydraulic property functions \
      1 – van Genuchten \
      2 – user defined tables ( θ(ψ) and K(ψ) ) \
      3 – exponential functions \
      4 – user defined table for θ(ψ), and Averjanov function for K(θ(ψ)) (not available in the current version: the program stops)],
    IVSNTB: [Number of values in soil property tables (only used for IVSFLG=2 or 4)],
  ))[IS,IVSFLG,IVSNTB],
  row(format: "(*)", repeat: [NS], notes: [*In the current version the relative conductivity of all soil types below saturation is calculated as ((θ-θ#sub[res])/(θ#sub[sat]-θ#sub[res]))#super[2], whatever the value of IVSFLG. The van Genuchten, tabulated and exponential relative conductivities are not used.* \ IF IVSFLG = 2 then n and α are not used. IF IVSFLG = 3 then α is the exponent for the exponential function and n is not used. IF IVSFLG = 4 then n is the exponent for the Averjanov function and α is not used],
  vars: (
    ([K#sub[x]], [Saturated hydraulic conductivity in the x direction (m/day)]),
    ([K#sub[y]], [Saturated hydraulic conductivity in the y direction (m/day)]),
    ([K#sub[z]], [Saturated hydraulic conductivity in the z direction (m/day)]),
    ([θ#sub[sat]], [Volumetric saturated soil water content (porosity)]),
    ([θ#sub[res]], [Volumetric residual water content]),
    ([S#sub[s]], [Specific storage (m#super[-1])]),
    (`n`, [Van Genuchten n parameter]),
    ([α], [Van Genuchten α parameter (cm#super[-1]), or exponent of the exponential function (m#super[-1]) for IVSFLG = 3]),
  ))[K#sub[x],K#sub[y],K#sub[z], θ#sub[sat], θ#sub[res], S#sub[s], n, α],
)

#record(":VS05a",
  row(format: "(*)", repeat: [For each soil type IS for which IVSFLG = 2 or 4],
  vars: (
    IS: [Soil type],
  ))[IS],
  row(format: "(*)", repeat: [IVSNTB (IS) for each soil type IS for which IVSFLG = 2 or 4], notes: [The rows must run from wet to dry and cover potentials from -0.01 m to -10#super[4] m; the program stops if the table ends before the driest value that it needs (error 1075). At most 20 rows are allowed (error 1076). \ For IVSFLG = 4 the values for K#sub[r] are not used (although they must still be entered)],
  vars: (
    ([Ψ], [Soil water potential (m), less than zero]),
    ([θ], [Soil moisture content relative to saturation (0 to 1). The program multiplies it by θ#sub[sat]]),
    ([K#sub[r]], [Relative hydraulic conductivity]),
  ))[Ψ, θ, K#sub[r]],
)

#changelog(
  ("68c9464", "2026-12-23", [Table that ends too early: error 1075. Too many rows: error 1076]),
)

#record(":VS06",
  row(format: "(C80)", only-if: [NCSZON \>0])[Soil zone cell sizes],
  row(format: "(*)", only-if: [NCSZON \>0],
  vars: (
    DCSZON: [Thickness (m) of each cell in the soil zone (starting at the ground surface)],
  ))[DCSZON(I),I=1,NCSZON],
)

#record(":VS07",
  row(format: "(C80)", only-if: [NCRBED \>0])[River bed cell sizes],
  row(format: "(*)", only-if: [NCRBED \>0],
  vars: (
    DCRBED: [Thickness (m) of each cell in the river bed (starting at the bed surface)],
  ))[DCRBED(I),I=1,NCRBED],
)

#record(":VS08",
  row(format: "(C80)")[Aquifer zone layer definitions],
  row(format: "(*)",
  vars: (
    NCAT: [Number of categories for aquifer zone layer definitions],
    NELEM: [Number of individual elements, for aquifer zone layer definitions. It must equal the number of zero category codes in #line-ref(":VS08b") and #line-ref(":VS08c"), or the number of all elements if NCAT = 0 (without bank elements, and without links if BEXBK = .FALSE.)],
  ))[NCAT,NELEM],
)

#record(":VS08a",
  row(format: "(C80)", only-if: [NCAT\>0])[Category definitions],
  row(format: "(*)", repeat: [NCAT], only-if: [NCAT\>0], notes: [If there is only 1 category all the elements are given this category and data #line-ref(":VS08b") to #line-ref(":VS08d") should not be input],
  vars: (
    ICAT: [Category number],
    NLAYER: [Number of layers],
  ))[ICAT,NLAYER],
  row(format: "(*)", repeat: [NCAT], only-if: [NCAT\>0],
  vars: (
    IVSDUM: [Soil / lithology type of each layer],
  ))[IVSDUM(I),I=1,NLAYER],
  row(format: "(*)", repeat: [NCAT], only-if: [NCAT\>0],
  vars: (
    RVSDUM: [Depth to the bottom of layer I, starting at the bottom layer],
  ))[RVSDUM(I),I=1,NLAYER],
)

#record(":VS08b",
  row(format: "(C80)", only-if: [NCAT \> 1, BEXBK = .TRUE. and NLF \> 0], notes: [Category codes for the river links are only required if banks are being used and there are link elements])[Aquifer zone category codes for links],
  row(format: "(*)", only-if: [NCAT \> 1, BEXBK = .TRUE. and NLF \> 0],
  vars: (
    IVSCAT: [Category type for each channel link],
  ))[IVSCAT(I),I=1,NLF],
)

#record(":VS08c",
  row(format: "(C80)", only-if: [NCAT \> 1])[Distribution grid for aquifer zone category codes],
  row(format: "(IG)", only-if: [NCAT \> 1])[Integer Grid (see @app-data-formats) for IVSCAT(I)],
)

#record(":VS08d",
  row(format: "(C80)", only-if: [NELEM \> 0])[Individual elements for aquifer zone layer definitions],
  row(format: "(*)", repeat: [NELEM], only-if: [NELEM \> 0],
  vars: (
    IELEM: [Element number],
    NLAYER: [Number of layers],
  ))[IELEM,NLAYER],
  row(format: "(*)", repeat: [NELEM], only-if: [NELEM \> 0],
  vars: (
    IVSDUM: [Soil / lithology type of each layer],
  ))[IVSDUM(I),I=1,NLAYER],
  row(format: "(*)", repeat: [NELEM], only-if: [NELEM \> 0],
  vars: (
    RVSDUM: [Depth to the bottom of layer I, starting at the bottom layer],
  ))[RVSDUM(I),I=1,NLAYER],
)

#record(":VS09",
  row(format: "(C80)", only-if: [BEXBK = .TRUE. and NLF \> 0])[Soil types for river links],
  row(format: "(*)", only-if: [BEXBK = .TRUE. and NLF \> 0],
  vars: (
    ISRBED: [Soil types for river beds],
  ))[ISRBED(I),I=1,NLF],
)

#record(":VS09a",
  row(format: "(C80)", only-if: [BEXBK = .TRUE. and NLF \> 0])[Soil depths for river links],
  row(format: "(*)", only-if: [BEXBK = .TRUE. and NLF \> 0],
  vars: (
    DRBED: [Soil depth for river beds],
  ))[DRBED(I),I=1,NLF],
)

#record(":VS10",
  row(format: "(C80)")[Aquifer zone user-defined connectivity],
  row(format: "(*)",
  vars: (
    NAQCON: [Number of user-defined aquifer connectivity lines],
  ))[NAQCON],
)

#record(":VS10a",
  row(format: "(C80)", only-if: [NAQCON \> 0])[Aquifer zone user-defined connectivity data],
  row(format: "(*)", only-if: [NAQCON \> 0], notes: [If NAQCON = 1 and the values input are 1,1,2,2. Then element 1 layer 1 is connected to element 2 layer 2],
  vars: (
    IAQCON: [User-defined connectivity],
  ))[IAQCON(I,J), I=1,4, J=1,NAQCON],
)

#record(":VS11",
  row(format: "(C80)")[Boundary conditions categories],
  row(format: "(*)",
  vars: (
    NVSWL: [Number of categories for well elements],
    NVSSP: [Number of spring elements],
    NVSLF: [Number of categories for lateral flow boundary conditions],
    NVSLH: [Number of categories for lateral head boundary conditions],
    NVSLG: [Number of categories for lateral head gradient boundary conditions (not implemented in the current version; has no effect, warning 1082)],
    NVSBF: [Number of categories for bottom flow boundary conditions],
    NVSBH: [Number of categories for bottom head boundary conditions],
    NVSBD: [Number of categories for bottom free drainage boundary conditions (not implemented in the current version; treated as no flow, warning 1082)],
  ))[NVSWL,NVSSP,NVSLF,NVSLH,NVSLG,NVSBF,NVSBH,NVSBD],
)

#record(":VS12",
  row(format: "(C80)", only-if: [NVSWL \> 0])[Number of well elements],
  row(format: "(*)", only-if: [NVSWL \> 0],
  vars: (
    NW: [Number of well elements],
  ))[NW],
)

#record(":VS12a",
  row(format: "(C80)", only-if: [NVSWL \> 0])[Well element data],
  row(format: "(*)", repeat: [NW], only-if: [NVSWL \> 0], notes: [If IWT is less than or equal to zero the water from the well is removed from the catchment],
  vars: (
    IEL: [Element number of the well],
    NVSWLC: [Well element category number],
    IWT: [Target element for the water from the well],
  ))[IEL, NVSWLC,IWT],
)

#record(":VS12b",
  row(format: "(C80)", only-if: [NVSWL \> 0])[Well screen data],
  row(format: "(*)", repeat: [NW], only-if: [NVSWL \> 0],
  vars: (
    VSZWLB: [Depth below ground (m) of bottom of well screen],
    VSZWLT: [Depth below ground (m) of top of well screen],
  ))[VSZWLB,VSZWLT],
)

#record(":VS13a",
  row(format: "(C80)", only-if: [NVSSP \> 0])[Spring element data],
  row(format: "(*)", repeat: [NVSSP], only-if: [NVSSP \> 0], notes: [NVSSPT only has an effect with OPTION = 1 in #line-ref("VS13c"). Otherwise the water from the spring is removed from the catchment],
  vars: (
    IEL: [Element number of the spring],
    NVSSPT: [Target element for the water from the spring (0 if it is outside the catchment)],
  ))[IEL,NVSSPT],
)

#record(":VS13b",
  row(format: "(C80)", only-if: [NVSSP \> 0])[Spring element properties],
  row(format: "(*)", repeat: [NVSSP], only-if: [NVSSP \> 0],
  vars: (
    VSSPD: [Depth of the spring source below ground (m)],
    VSSPZ: [Elevation of discharge point (m)],
    VSSPCO: [Spring coefficient (m#super[2]/s)],
  ))[VSSPD,VSSPZ,VSSPCO],
)

#record(":VS13c",
  row(format: "(C80)", only-if: [NVSSP \> 0; optional], notes: [The heading must contain the text :VS13c. Without this line and the next one, OPTION is 0])[Use of the water from the springs],
  row(format: "(*)", only-if: [NVSSP \> 0; optional], notes: [With OPTION = 1, channel links get the water in the same time step and grid and bank elements in the next one. Several springs can have the same target element. The water contains no sediment, and contaminants are treated as for rain],
  vars: (
    OPTION: [0 - the water is removed from the catchment \
      1 - the water is applied to the surface of the target element NVSSPT],
  ))[OPTION],
)

#record(":VS14",
  row(format: "(C80)", only-if: [NVSLF \> 0 or NVSLH \> 0 or NVSLG \> 0])[Distribution grid for types of lateral boundary conditions],
  row(format: "(IG)", only-if: [NVSLF \> 0 or NVSLH \> 0 or NVSLG \> 0], notes: [Code 5 is not implemented in the current version and has no effect (warning 1082). \ The FLAG for the format of the input is the maximum of (NVSLF, NVSLH, NVSLG). Each element in the catchment can be given only a single lateral boundary condition])[Integer Grid (see @app-data-formats) for NLBTYP . The following codes are used in the integer grid: \
      3 - lateral flow boundary condition \
      4 - lateral head boundary condition \
      5 - lateral head gradient boundary condition],
)

#record(":VS15",
  row(format: "(C80)", only-if: [NVSLF \> 0 or NVSLH \> 0 or NVSLG \> 0])[Distribution grid for category numbers for lateral boundary conditions],
  row(format: "(IG)", only-if: [NVSLF \> 0 or NVSLH \> 0 or NVSLG \> 0], notes: [Non-zero values in the grid must correspond to non-zero values in NLBTYP])[Integer Grid (see @app-data-formats) for NLBCAT. Category types for lateral flow, head and head gradient boundary conditions],
)

#record(":VS16",
  row(format: "(C80)", only-if: [NVSLF \> 0 or NVSLH \> 0 or NVSLG \> 0])[Number of lateral boundary categories with boundary conditions set only on selected layers],
  row(format: "(*)", only-if: [NVSLF \> 0 or NVSLH \> 0 or NVSLG \> 0],
  vars: (
    NLB: [Number of categories],
  ))[NLB],
)

#record(":VS16a",
  row(format: "(C80)", repeat: [NLB], only-if: [( NVSLF \> 0 or NVSLH \> 0 or NVSLG \> 0 ) and NLB \> 0])[Boundary condition type, category number and number of layer],
  row(format: "(*)", repeat: [NLB], only-if: [( NVSLF \> 0 or NVSLH \> 0 or NVSLG \> 0 ) and NLB \> 0],
  vars: (
    ITYPE: [Boundary condition type (either 3,4 or 5) corresponding to NLBTYP],
    ICAT: [Category number corresponding to NLBCAT],
    NLDUM: [Number of layers],
  ))[ITYPE,ICAT,NLDUM],
)

#record(":VS16b",
  row(format: "(C80)", repeat: [NLB], only-if: [( NVSLF \> 0 or NVSLH \> 0 or NVSLG \> 0 ) and NLB \> 0])[Layer numbers for each category],
  row(format: "(*)", repeat: [NLB], only-if: [( NVSLF \> 0 or NVSLH \> 0 or NVSLG \> 0 ) and NLB \> 0],
  vars: (
    NVSL: [Layer numbers for each boundary condition and category type],
  ))[NVSL(I),I=1,NLDUM],
)

#record(":VS17", id: "VS17-links",
  row(format: "(C80)", only-if: [(NVSBF \> 0 or NVSBH \> 0 or NVSBD \> 0), BEXBK = .TRUE. and NLF \> 0], notes: [This line and the grid that follows have the same code])[Types of bottom boundary conditions for river links],
  row(format: "(*)", only-if: [(NVSBF \> 0 or NVSBH \> 0 or NVSBD \> 0), BEXBK = .TRUE. and NLF \> 0],
  vars: (
    NBBTYP: [Type for each channel link, with the codes given below],
  ))[NBBTYP(I),I=1,NLF],
)

#record(":VS17",
  row(format: "(C80)", only-if: [NVSBF \> 0 or NVSBH \> 0 or NVSBD \> 0])[Distribution grid for types of bottom boundary conditions],
  row(format: "(IG)", only-if: [NVSBF \> 0 or NVSBH \> 0 or NVSBD \> 0], notes: [Code 8 is not implemented in the current version and is treated as no flow (warning 1082). \ The FLAG for the format of the input is the maximum of (NVSBF, NVSBH, NVSBD). Each element in the catchment can be given only a single bottom boundary condition])[Integer Grid (see @app-data-formats) for NBBTYP . The following codes are used in the integer grid: \
      6 - bottom flow boundary condition \
      7 - bottom head boundary condition \
      8 - bottom free drainage boundary condition],
)

#record(":VS18", id: "VS18-links",
  row(format: "(C80)", only-if: [(NVSBF \> 0 or NVSBH \> 0 or NVSBD \> 0), BEXBK = .TRUE. and NLF \> 0], notes: [This line and the grid that follows have the same code])[Category numbers for bottom boundary conditions for river links],
  row(format: "(*)", only-if: [(NVSBF \> 0 or NVSBH \> 0 or NVSBD \> 0), BEXBK = .TRUE. and NLF \> 0],
  vars: (
    NBBCAT: [Category number for each channel link],
  ))[NBBCAT(I),I=1,NLF],
)

#record(":VS18",
  row(format: "(C80)", only-if: [NVSBF \> 0 or NVSBH \> 0 or NVSBD \> 0])[Distribution grid for category numbers for bottom boundary conditions],
  row(format: "(IG)", only-if: [NVSBF \> 0 or NVSBH \> 0 or NVSBD \> 0], notes: [Non-zero values in the grid must correspond to non-zero values in NBBTYP])[Integer Grid (see @app-data-formats) for NBBCAT. Category types for bottom flow, head and free drainage boundary conditions],
)

=== Variably saturated subsurface initial conditions (VSI) file

#between[Only required if INITYP = 2 or 3 (#line-ref("VS03"))]

#record(none, format: "(20A4)")[TITLE]

#record(none, format: "(*)", only-if: [INITYP = 2 (#line-ref("VS03"))],
  vars: (
    ZVSPSL: [Initial phreatic surface elevation (metres above datum) for each element. If banks are not used, the values start at the first grid element (NLF+1)],
  ))[ZVSPSL(IEL),IEL=1,NEL]

#record(none, format: "(*)", repeat: [NEL], only-if: [INITYP = 3 (#line-ref("VS03"))],
  vars: (
    IEL: [Element number],
  ))[IEL]

#record(none, format: "(*)", repeat: [NEL], only-if: [INITYP = 3 (#line-ref("VS03"))],
  vars: (
    VSPSI: [Initial pressure potential for each cell in the element, starting from the bottom],
  ))[VSPSI(ICL),ICL=ICBOT,ICTOP]
