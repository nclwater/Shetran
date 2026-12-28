#import "../../manual_common/records.typ": landscape, line-ref

= Data Input File Formats <ch-input-formats>

== Introduction <sec-input-introduction>

Some of the SHETRAN data files are set out in a fixed format, described in the following sections for each component.
Some of the data are input in a 7 character format.
Where free format (\*) is used, the input variable type is signified by the first letter of the variable name, following FORTRAN 77 defaults (double precision, A-H, O-Z; integer, I\_N).
Each of the groups of data items is preceded by a title line, which can be used for documenting the following lines of data.
In addition, a general title for the simulation is held in the first line of the frame data file.
A slightly different format is used for the sediment and contaminant input data files: this is discussed in @app-data-formats.

Each data line in each file is described with reference to a short identifier code (e.g. #line-ref("FR5")).
To retain consistency between versions of SHETRAN where input data are changed, the codes are not renumbered, so that lines may have been inserted (e.g. #line-ref("FR35a")-#line-ref("FR35d")), or removed (e.g FR40-FR42).

The variable names described in the input data formats are mostly the FORTRAN variable names used in the program.
However, where processing of the input data occurs in the initialisation phase of a simulation, the internal variable names may differ from those described in this report.

Distributed data are held in grid arrays in a standard format for grid elements.
Real arrays consist of a title line, and the grid row numbers in descending order, each followed by the row of data, extending over several lines if necessary.
See the ground surface elevation array, ZGRUND (lines #line-ref("FR37")-#line-ref("FR39")), for an example of a real variable array.
Integer arrays are normally input in a simpler format, with the row number and the row of data on the same line.
See the meteorological grid code array, NMC (lines #line-ref("FR43")-#line-ref("FR44")).
This input format is only used if the number of possible categories in the array (e.g the number of vegetation types) is less than 10 (so that the one-character format is sufficient).
If the number of categories is greater than or equal to 10, a full grid format is automatically used, in the format:

#grid(
  columns: 2, column-gutter: 1cm, row-gutter: 6pt,
  [`(I7)`], [IY],
  [`IY`], [row number (in descending order)],
  [`(*)`], [(IDUM (J,IY), J=1,NX)],
  [`IDUM`], [input array],
  [`NX`], [number of grid squares in x-direction],
)

Distributed data for the bank elements are input separately in the bank component data file.
Although the bank module is part of the frame component its use is optional, so its input data file format is presented after those for the water flow component in this manual.

In many cases, the input of distributed data can be simplified by defining categories of types, each sharing a common data value.
The indication of a category value for an element, rather than an individual value, is generally achieved by using a negative category code rather than a positive element number.
See for example, the use of default channel cross-sections (#line-ref("OC30")-#line-ref("OC34")), and the use of category codes in the time-varying boundary conditions in the OC and VS components.

Many of the lines of input data must be repeated, either as single lines (eg meteorological grid codes #line-ref("FR44")), or as groups of data (e.g. vegetation parameters, #line-ref("ET7")-#line-ref("ET18")).
These are indicated in the format descriptions by a repeat count, including reference to the line where the repeat count number is input.

Depending upon the options chosen and the complexity of the input data set, some lines of the data files may be omitted.
These lines need only be included if the condition under the 'data only required if' column is true.
This column includes a reference to the line where the condition variable is set.
Note that the condition is entered against the title line of a group of data items, but refers to the whole group of items.
For example, the meteorological grid code array (lines #line-ref("FR43")-#line-ref("FR44")) need only be input if no default code has been entered (i.e. IDMC is zero in line #line-ref("FR33")).

#landscape[
  #include "02-input-formats/02-frame.typ"
  #include "02-input-formats/03-evapotranspiration.typ"
  #include "02-input-formats/04-overland-channel.typ"
  #include "02-input-formats/05-subsurface.typ"
  #include "02-input-formats/06-snowmelt.typ"
  #include "02-input-formats/07-bank-elements.typ"
  #include "02-input-formats/08-sediment.typ"
  #include "02-input-formats/09-contaminants.typ"
  #include "02-input-formats/10-meteorology.typ"
  #include "02-input-formats/11-boundary-conditions.typ"
  #include "02-input-formats/12-nitrate.typ"
]

#include "02-input-formats/13-output-specification.typ"
#include "02-input-formats/14-further-files.typ"
