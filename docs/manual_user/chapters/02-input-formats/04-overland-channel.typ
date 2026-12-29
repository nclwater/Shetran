#import "../../../manual_common/records.typ": *

== Overland/Channel Module <sec-overland-channel>

Apart from the grid arrays, the program reads the lines of this file in free format, so every value must be present and values must be separated by spaces.
The formats below show the usual layout.

#record("OC1", format: "(A80)")[TITLE]

#record("OC1a", format: "(3I7,L7)", notes: [KONT determines only output from the OC routines; the output of results from the FRAME are often sufficient during the simulation phase.],
  vars: (
    NT: [Number of different timesteps used in the simulation (not used).],
    NCATR: [Number of different categories of roughness parameters in the grid squares. \
      \> 0 the roughness parameter distribution across the model area is defined by the distribution of the categories read in STRX and STRY (#line-ref("OC14")-#line-ref("OC19", shown: "19")) and CATR (#line-ref("OC4")). \
      \= 0 the roughness parameter distribution across the model area is defined directly by the values read in STRX and STRY if CDRS = 0 (#line-ref("OC3a")), or by the value of CDRS if it is greater than zero.],
    KONT: [Print control parameter. \
      \= 0 no print. \
      \= 1 print of initialisation data and initial phase results. \
      \= 2 print from simulation phase only. \
      \= 3 extensive print from both phases.],
    BIOWAT: [If .TRUE., then initial overland flow levels are entered below (#line-ref("OC5")-#line-ref("OC7")). If .FALSE., then no initial overland flow exists.],
  ))[NT, NCATR, KONT, BIOWAT]

#record("OC2", format: "(20A4)")[TITLE]

#record("OC2a", format: "(10F7.0)", notes: [The values of PT and TEMPS in line #line-ref("OC2a") are presently not used, as the timestep specification is made in the FRAME dataset. Exactly one line must be present, whatever the value of NT.],
  vars: (
    PT: [Timestep (hours) for the OC-computations.],
    TEMPS: [Corresponding end time (hours) for validity period of timestep PT.],
  ))[(PT(I), TEMPS(I), I=1, NT)]

#record("OC3", format: "(20A4)")[TITLE]

#record("OC3a", format: "(5F7.0)",
  vars: (
    SMIN: [Minimum surface area of a river node (not used).],
    CDRS: [Default value of overland flow roughness parameter. \
      \> 0 The value of CDRS will be used in all grids. \
      \= 0 The roughness parameters will be defined by STRX and STRY, see below (#line-ref("OC14")-#line-ref("OC19")).],
    TDC: [Time (hours) for start of print control output. Read in but has no effect in the current version.],
    TFC: [Time (hours) for termination of print control output. Read in but has no effect in the current version.],
    DET: [Homogeneous detention storage parameter (metres) applied all over the grid (not currently used).],
  ))[SMIN, CDRS, TDC, TFC, DET]

#record("OC4", format: "(10F7.0)", only-if: [CDRS=0 (#line-ref("OC3a")) and NCATR ≠ 0 (#line-ref("OC1a"))], notes: [The distribution of the categories is read later, see STRX and STRY below (#line-ref("OC14")-#line-ref("OC19")).],
  vars: (
    CATR: [Roughness coefficient attached to category I (m#super[1/3]s#super[-1]).],
  ))[(CATR(I), I=1, NCATR)]

#record("OC5", format: "(20A4)", only-if: [BIOWAT=.TRUE. (#line-ref("OC1a"))])[TITLE]

#record("OC6", format: "(I7)", repeat: [NY],
  vars: (
    IY: [Model grid line IY (used for checking the data).],
  ))[IY]

#record("OC7", format: "(10G7.0)", repeat: [NY],
  vars: (
    HRF: [Initial depth of overland water (m) at all elements in model line IY.],
  ))[(HRF(J,IY), J=1, NX)]

#record("OC14", format: "(20A4)", only-if: [CDRS=0 (#line-ref("OC3a"))])[TITLE]

#record("OC15", format: "(I7)", repeat: [NY])[IY]

#record("OC16", format: "(10F7.0)", repeat: [NY],
  vars: (
    STRX: [For NCATR = 0, table of roughness parameters for each grid square for model line IY. \
      For NCATR ≠ 0, table of category belonging to each grid square for model line IY. The table is then an integer array (see introduction): lines #line-ref("OC15")-#line-ref("OC16") and #line-ref("OC18")-#line-ref("OC19") are replaced by lines with IY and the categories in the format (I7,1X,500I1), or by the full grid format if NCATR is 10 or more.],
  ))[(STRX(J,IY), J=1, NX)]

#record("OC17", format: "(20A4)", only-if: [CDRS=0 (#line-ref("OC3a"))])[TITLE]

#record("OC18", format: "(I7)", repeat: [NY])[IY]

#record("OC19", format: "(10F7.0)", repeat: [NY],
  vars: (
    STRY: [Analogous to STRX in y-direction.],
  ))[(STRY(J,IY), J=1, NX)]

#record("OC20", format: "(20A4)")[TITLE]

#record("OC21", format: "(3I7)", notes: [NOCHB, NOCFB, NOCPB apply to grid elements only. If only channel boundary conditions are used, enter zeros and leave out the grid arrays (#line-ref("OC22")-#line-ref("OC27")). \ Each channel link of type 9(H) or 10(F) (see #line-ref("FR35a")-#line-ref("FR35d", shown: "d") and @tab-flow-codes) adds one category to the head or flux boundary file, after the grid categories. \ The total number of overland and channel boundary conditions is limited to NOCTAB (@tab-array-sizes).],
  vars: (
    NOCHB: [Number of head boundary categories.],
    NOCFB: [Number of flux boundary categories.],
    NOCPB: [Number of polynomial function boundary categories.],
  ))[NOCHB, NOCFB, NOCPB]

#record("OC22", format: "(20A4)", only-if: [NOCHB \> 0 (#line-ref("OC21"))])[TITLE]

#record("OC23", format: "(I7,1X,500I1)", repeat: [NY],
  vars: (
    IDUM: [Array of head boundary categories for each grid element.],
  ))[IY, (IDUM(J,IY), J=1, NX) \
    (Integer array, see introduction)]

#record("OC24", format: "(20A4)", only-if: [NOCFB \> 0 (#line-ref("OC21"))])[TITLE]

#record("OC25", format: "(I7,1X,500I1)", repeat: [NY],
  vars: (
    IDUM: [Array of flux boundary categories for each grid element.],
  ))[IY, (IDUM(J,IY), J=1, NX) \
    (Integer array, see introduction)]

#record("OC26", format: "(20A4)", only-if: [NOCPB \> 0 (#line-ref("OC21"))])[TITLE]

#record("OC27", format: "(I7,1X,500I1)", repeat: [NY],
  vars: (
    IDUM: [Array of polynomial function boundary categories for each grid element.],
  ))[IY, (IDUM(J,IY), J=1, NX) \
    (Integer array, see introduction)]

#record("OC28", only-if: [NOCPB \> 0 (#line-ref("OC21"))])[TITLE]

#record("OC29", format: "(I7,5F7.0)", repeat: [NOCPB],
  vars: (
    ICAT: [Category code.],
    OCPBA: [Coefficient A of polynomial function \
      Q = AH#super[4]+BH#super[3]+CH#super[2]+DH+E where H is the water depth (m) in the element, for each category.],
    OCPBB: [Coefficient B.],
    OCPBC: [Coefficient C.],
    OCPBD: [Coefficient D.],
    OCPBE: [Coefficient E.],
  ))[ICAT, OCPBA(ICAT), OCPBB(ICAT), OCPBC(ICAT), OCPBD(ICAT), OCPBE(ICAT)]

#record("OC30", format: "(20A4)")[TITLE]

#record("OC31", format: "(I7)",
  vars: (
    NDEFCT: [Number of default channel cross-section categories.],
  ))[NDEFCT]

#record("OC32", format: "(20A4)", only-if: [NDEFCT \> 0 (#line-ref("OC31"))])[TITLE]

#record("OC33", format: "(I7)", repeat: [NDEFCT], notes: [The first value of XDEFH must be zero. The last value of XDEFH defines the bank-full depth of the channel.],
  vars: (
    NXDEF: [Number of width/elevation pairs in cross-section.],
  ))[NXDEF(IDEF)]

#record("OC34", format: "(10F7.0)", repeat: [NDEFCT],
  vars: (
    XDEFW: [Width of channel corresponding to XDEFH (m).],
    XDEFH: [Depth of channel cross-section above channel bed (m).],
  ))[(XDEFW(IDEF,J), XDEFH(IDEF,J), J=1, NXDEF(IDEF))]

#between[START OF CHANNEL DATA: line #line-ref("OC36") is repeated once for each channel link (defined by the arrays in #line-ref("FR35a")-#line-ref("FR35d")) in numerical order. Each line may be followed by a cross-section table, if a unique cross-section for the link is required, and/or further data for boundary elements if these have been defined as types 7(W), 8(A), 9(H), 10(F), or 11(P) in #line-ref("FR35a")-#line-ref("FR35d") (see @tab-flow-codes).]

#record("OC35")[TITLE]

#record("OC36", format: "(I7,3F7.0,I7)",
  vars: (
    IEL: [Element number of the channel link.],
    ZGRUND: [Elevation of the channel bed at the mid-point of the link (metres above datum).],
    WDEPTH: [Initial depth of water in the link (m).],
    STR: [Strickler coefficient for the link.],
    IDEFX: [If \< 0, -ve default cross-section category. \
      If \> 0, number of width/elevation pairs in cross-section for this link (at least 2, at most NOCTAB, see @tab-array-sizes). \
      The values 0 and 1 are not allowed.],
  ))[IEL, ZGRUND(IEL), WDEPTH, STR, IDEFX]

#record("OC37", format: "(10F7.0)", only-if: [IDEFX \> 0 (#line-ref("OC36"))], notes: [The first value of XINH must be zero. The last value of XINH defines the bank-full depth of the channel.],
  vars: (
    XINW: [Width of channel cross-section corresponding to XINH (m).],
    XINH: [Height of channel cross-section above channel bed (m).],
  ))[(XINW(IEL,J), XINH(IEL,J), J=1, IDEFX)]

#between[Boundary type 7 and 8 (weir, or river and weir in parallel):]

#record("OC38", format: "(7X,I7,4F7.0)", only-if: [Type 7(W) or 8(A)],
  vars: (
    IFACE: [Element face number (1-4) at which the weir is located.],
    COEFF: [Weir coefficient.],
    SUBRIO: [Submergence ratio.],
    ZSILL: [Elevation of the sill of the weir (metres above datum).],
    ZL: [Water surface elevation downstream of weir (external boundary elements only).],
  ))[IFACE, COEFF, SUBRIO, ZSILL, ZL]

#between[Boundary type 9 (time-varying head boundary):]

#record("OC39", format: "(7X,I7)", only-if: [Type 9(H)],
  vars: (
    NCAT: [Head boundary category code.],
  ))[NCAT]

#between[Boundary type 10 (time-varying flow boundary):]

#record("OC40", format: "(7X,2I7)", only-if: [Type 10(F)],
  vars: (
    IFACE: [Element face number (1-4) through which boundary flow is specified.],
    NCAT: [Flow boundary category code.],
  ))[IFACE, NCAT]

#between[Boundary type 11 (polynomial function boundary):]

#record("OC41", format: "(7X,I7,5F7.0)", only-if: [Type 11(P)],
  vars: (
    IFACE: [Element face number (1-4) through which boundary flow is specified.],
    A-E: [Coefficients of polynomial function \
      Q = AH#super[4]+BH#super[3]+CH#super[2]+DH+E where H is the water depth (m) in the element.],
  ))[IFACE, A, B, C, D, E]
