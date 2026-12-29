#import "../../../manual_common/records.typ": *

== Bank Element Module <sec-bank-elements>

The data for bank elements consist of arrays of data already read in for grid or channel elements in the other components.
There are 13 array types, each of which must be assigned values or dummy values, even if the array is not used or set up in the other components:

#table(
  columns: (auto, auto, auto, 1fr),
  align: (center + horizon, center + horizon, center + horizon, left + horizon),
  table.header[No.][Array][Type][Description],
  [1], [ZGRUND], [R], [ground surface elevation (metres above datum) (#line-ref("FR39"))],
  [2], [NMC], [I], [meteorological station codes (#line-ref("FR33"), #line-ref("FR44"))],
  [3], [NRAINC], [I], [rainfall station codes (#line-ref("FR33"), #line-ref("FR47"))],
  [4], [NVC], [I], [vegetation codes (#line-ref("FR33"), #line-ref("FR50"))],
  [5], [DUMMY], [I], [no longer used data must still be input],
  [6], [STRX], [R], [Strickler coefficient in x-direction (#line-ref("OC2"), #line-ref("OC3a"), #line-ref("OC4"), #line-ref("OC16"))],
  [7], [STRY], [R], [Strickler coefficient in y-direction (#line-ref("OC2"), #line-ref("OC3a"), #line-ref("OC4"), #line-ref("OC19"))],
  [8], [DUMMY], [I], [no longer used data must still be input],
  [9], [DUMMY], [I], [no longer used data must still be input],
  [10], [SD], [R], [initial snowpack depth (mm) (#line-ref("SM8"), #line-ref("SM11"))],
  [11], [RHOSAR], [R], [specific gravity of snowpack (#line-ref("SM4"), #line-ref("SM14"))],
  [12], [ZVSPSL], [R], [initial phreatic surface level (#line-ref("VS03"), #line-ref("VS04"), VSI file), given as depth below ground level (m). Data must be input but have no effect: the initial conditions of the VS module replace them],
  [13], [HRF], [R], [initial surface water depth (#line-ref("OC1a"), #line-ref("OC7")), given as depth above ground level (m)],
)

R denotes a double precision real variable, I denotes an integer variable.

The input format for each array is similar for integer variables and for real variables.
Four methods of input are available, allowing datasets to be set up simply and quickly, while still allowing full flexibility of input if required.
These are controlled by an input type, INTYPE:

/ Type 1: the value of the array for each bank element is given the value of the adjacent grid element.
  The only exception to this is that ZGRUND is set to the bank-full elevation of the adjacent channel link (#line-ref("OC33")).
  ZVSPSL is set to the depth below ground, and HRF set to the depth above ground, of the adjacent grid element (rather than the absolute elevations).
/ Type 2: a default value is input for all bank elements.
  For ZGRUND this value is added to the bank-full elevation of the adjacent channel link.
/ Type 3: no longer used (the program stops)
/ Type 4: a value is given for each individual bank element.

#record("BK1", format: "(A80)")[TITLE]

#record("BK2", format: "(L7)",
  vars: (
    BINBKD: [Print control parameter for printing of input data.],
  ))[BINBKD]

#loop-start[START OF LOOP OVER 13 ARRAY VARIABLES]

#record("BK3", repeat: [13])[TITLE]

#record("BK4", format: "(2I7)", repeat: [13],
  vars: (
    INTYPE: [Type of input for this array variable. \
      \= 1 set to adjacent value. \
      \= 2 set to default value. \
      \= 3 no longer used \
      \= 4 assign value for each bank element.],
    NVALUE: [No longer used.],
  ))[INTYPE, NVALUE]

#between[*INTYPE = 1* \
  No further input required for this array variable.]

#between[*INTYPE = 2* (integer variable)]

#record("BK5", format: "(I7)", only-if: [INTYPE=2 (#line-ref("BK4"))],
  vars: (
    IFAULT: [Default value used for all bank elements.],
  ))[IFAULT]

#between[*INTYPE = 2* (real variable)]

#record("BK6", format: "(F7.0)", only-if: [INTYPE=2 (#line-ref("BK4"))],
  vars: (
    DFAULT: [Default value used for all bank elements.],
  ))[DFAULT]

#between[*INTYPE = 4* (integer variable)]

#record("BK9", format: "(10I7)", only-if: [INTYPE=4 (#line-ref("BK4"))],
  vars: (
    IELEM: [Bank element number.],
    IVALUE: [Value to be used for bank element IELEM.],
    NLF: [Total number of channel links (calculated automatically from definition arrays #line-ref("FR35b") and #line-ref("FR35d")). Note that there are 2\*NLF bank elements.],
  ))[(IELEM(I), IVALUE(I), I=1, 2\*NLF)]

#between[*INTYPE = 4* (real variable)]

#record("BK10", format: "(5(I7,F7.0))", only-if: [INTYPE=4 (#line-ref("BK4"))],
  vars: (
    IELEM: [Bank element number.],
    VALUE: [Value to be used for bank element IELEM.],
    NLF: [Total number of channel links.],
  ))[(IELEM(I), VALUE(I), I=1, 2\*NLF)]

#loop-end[END OF LOOP OVER 13 ARRAY VARIABLES]
