#import "../../manual_common/records.typ": line-ref
#import "../../manual_common/links.typ": manual-ref

= Introduction to Running SHETRAN <ch-introduction>

== SHETRAN Basics <sec-basics>

SHETRAN should run on any Windows or Linux machine.

There is also a SHETRAN-prepare.exe that uses an XML (Library File) together with map files and time series data and sets up all the SHETRAN input files so that SHETRAN can be run.
SHETRAN-prepare.exe and SHETRAN.exe are usually run sequentially using the start.exe or a Python script.
This is the preferred method of setting up and running a SHETRAN simulation.

The SHETRAN-prepare.exe is not described here.
There are some missing capabilities using the SHETRAN-prepare.exe (for example most boundary conditions, see #manual-ref("setup", "ch-ways")), if these are needed the following User Guide is useful.

To run SHETRAN do the following:

+ Download and unzip the model
+ Go to the Shetran-Model folder
+ Run a simulation.
  To run Shetran double-click Shetran.exe in the Shetran-Model folder.
  This opens a window (@fig-rundata-dialog).
  Use this to find the catchment's rundata directory, then double-click on the catchment's rundata file. At the end, or after an error, press Enter to close the window. \[Note, if the window disappears before the message can be read then run from a command prompt window, the error message will then remain in the window\]
+ Look for a file named #emph[output\_CATCHMENT-NAME\_shegraph.h5].
+ Examine the output using any HDF5 application.
  If, for example, HDFView is the default HDF5 application (it will be, if it is the only HDF5 application you have installed), double-clicking on #emph[\_CATCHMENT-NAME\_shegraph.h5] will automatically open HDFView and load #emph[shegraph.h5].
  HDFView is freely available software that can be downloaded from https://www.hdfgroup.org/download-hdfview/ and Panoply from https://www.giss.nasa.gov/tools/panoply/download/

#figure(
  image("../figures/rundata-file-dialog.png", width: 11cm),
  caption: [File select window],
) <fig-rundata-dialog>

== Command line options <sec-command-line>

The standard method of running SHETRAN is to double click on the shetran.exe in the program directory.
However there are other command line options that can be seen below:

Syntax:

#quote(block: true)[_executable \[option\]\[ name\]_]

Where

/ _executable_: is Shetran executable e.g. Shetran.exe
/ _option_: is -c or -f (standing for 'catchment' and 'file')
/ _name_: is a filename or catchment name

For option -c, the file 'catchments.txt' in the current directory is searched for the catchment name.
File names that contain a forward slash, as on Linux, must be in quotes in this file.

#strong[Examples]

Say the current directory contains the executable Shetran and a file called catchments.txt which contains only the following 6 lines of text:

```
default
c:\valsa\rundata\rundata.val
slapton
c:\slapton\rundata\rundata.sla
valsa
c:\valsa\rundata\rundata.val
```

Then the outcome is as follows:

#table(
  columns: (auto, 1fr),
  table.header[Command Line Entry][Outcome],
  [`Shetran.exe`], [brings up a popup window, which asks for the rundata filename (Windows version only; other versions stop with an error message)],
  [`Shetran.exe -c`], [runs the default (i.e. valsa)],
  [`Shetran.exe -c slapton`], [runs slapton],
  [`Shetran.exe -c valsa`], [runs valsa],
  [`Shetran.exe -f c:\slapton\rundata\rundata.sla`], [runs slapton],
  [`Shetran -f C:\ouse\rundata\rundata.ouse`], [runs ouse (Note: filename for -f option does not need to be listed in catchments.txt file)],
)

A `-wait-on-error` option can be added to the command line entry.
This means "Enter" is required if there is an error.
E.g `Shetran -f C:\ouse\rundata\rundata.ouse -wait-on-error`

== SHETRAN modules <sec-modules>

SHETRAN consists of 10 main modules

#table(
  columns: (auto, auto),
  align: (center, left),
  table.header[Code][Module],
  [FR], [Frame module],
  [ET], [Evapotranspiration module],
  [OC], [Overland/channel module],
  [VS], [Variably saturated subsurface module],
  [BK], [Bank module (optional)],
  [SM], [Snowmelt module (optional)],
  [SY], [Sediment erosion and transport module (optional)],
  [CM], [Contaminant transport module (optional)],
  [MN], [Nitrate module (optional – requires CM module to be used)],
  [ZQ], [Reservoir module (optional)],
)

== SHETRAN Array Sizes <sec-array-sizes>

SHETRAN is written mainly in FORTRAN 90.
Some array sizes are specified before running SHETRAN, the dimensions of the main arrays must be checked to ensure that they are sufficiently large to accommodate the required catchment configuration (the program halted if the array sizes are too small).
Below is a list of the dimensions sizes in the attached executable.
These are now set to be very large and the main issue will be long run times rather than these array sizes.

#figure(
  table(
    columns: (auto, 1fr, auto),
    align: (center, left, center),
    table.header[Parameter][Meaning][Dimension],
    [NXEE], [Number of basic grid elements in the x direction], [1000],
    [NYEE], [Number of basic grid elements in the y direction], [1000],
    [NELEE], [Number of elements], [250000],
    [NLFEE], [Number of channel links], [20000],
    [LLEE], [Number of cells in the vertical], [50],
    [NVEE], [Maximum of the number of vegetation types, meteorological stations, and rainfall stations], [250000],
    [NSEE], [Number of soil types], [1000],
    [NVSEE], [Size of tables used in VS module], [20],
    [NVBP], [Number of time varying vegetation breakpoints], [140],
    [NUZTAB], [Size of tables used in ET module], [20],
    [NLYREE], [Maximum number of soil layers at any element, plus one], [20],
    [NOCTAB], [Size of tables in OC component (Maximum of number roughness categories, number of channel cross-section categories)], [20],
    [NSEDEE], [Number of sediment size fractions], [7],
    [NCONEE], [Number of contaminants], [3],
  ),
  caption: [Array sizes],
) <tab-array-sizes>

== SHETRAN Rundata file <sec-rundata>

SHETRAN uses a number of different input and output files for setting up and controlling a simulation, and for storing output.
The pathnames of the files used are set up in a rundata file, with the format:

```
Main title
Subtitle
File pathname
Subtitle
File pathname
...
```

If any file is omitted, the subtitle must still be included, with a blank line (or the number 0) replacing the filename.
The list must run at least to unit 50; units 51 to 60 can be left out if they are not needed.
Example of rundata files can be seen in the SHETRAN example datasets document.
The order of the files and the file unit number correspond to those in @tab-file-units below.

// The table is longer than a page.
#[
#show figure.where(kind: table): set block(breakable: true)
#figure(
  table(
    columns: (2cm, 2.3cm, 1fr, auto),
    align: (center, center, left, left),
    inset: (x: 5pt, y: 3.5pt),
    table.header[File Unit Number][Mnemonic Variable][Description][Type],
    [10], [FRD], [Frame data], [input],
    [11], [VSD], [Variable saturated subsurface data], [input],
    [12], [OCD], [Overland/channel data], [input],
    [13], [ETD], [Evapotranspiration data], [input],
    [14], [PPD], [Output data; no longer used], [\*],
    [15], [SMD], [Snowmelt data], [input (optional)],
    [16], [BKD], [Bank element data], [input (optional)],
    [17], [SYD], [Sediment yield data], [input (optional)],
    [18], [CMD], [Contaminant data], [input (optional)],
    [19], [MED], [Full meteorological data], [input (time-varying)],
    [20], [PRD], [Precipitation], [input (time-varying)],
    [21], [EPD], [Potential evaporation], [input (time-varying)],
    [22], [TIM], [Time-counter file], [ASCII output],
    [23], [PRI], [Formatted flow output], [ASCII output],
    [24], [SPR], [Formatted sediment yield output], [ASCII output],
    [25], [CPR], [Formatted contaminant output], [ASCII output],
    [26], [BUG], [Debug output (for code develop. only)], [ASCII output],
    [27], [RES], [Results of the old output method (BSTORE, line #line-ref("FR13"))], [unformatted output],
    [28], [HOT], [Hotstart file], [ASCII input / output],
    [29], [VSI], [VSS initial conditions], [input initial conditions],
    [30], [VED], [Vegetation data; no longer used], [\*],
    [31], [WLD], [Well abstraction], [input (optional time-varying)],
    [32], [LFB], [Lateral subsurface flow boundary], [input (optional time-varying)],
    [33], [LHB], [Lateral subsurface head boundary], [input (optional time-varying)],
    [34], [LGB], [Lateral subsurface head gradient b’ry], [input (optional time-varying)],
    [35], [BFB], [Aquifer base flow boundary], [input (optional time-varying)],
    [36], [BHB], [Aquifer head boundary], [input (optional time-varying)],
    [37], [OFB], [Overland/channel flow boundary], [input (optional time-varying)],
    [38], [OHB], [Overland/channel head boundary], [input (optional time-varying)],
    [39], [CMT], [Contaminant migration boundary 1], [input (optional time-varying)],
    [40], [CMB], [Contaminant migration boundary 2], [input (optional time-varying)],
    [41], [DIS], [Regular discharge at outlet], [ASCII output],
    [42], [VSE], [Data for hotstart], [ASCII output],
    [43], [MAS], [Mass balance data], [ASCII output],
    [44], [DIS2], [Discharge at outlet every timestep], [ASCII output],
    [45], [TAH], [Max temperature], [input (optional time-varying)],
    [46], [TAL], [Min temperature], [input (optional time-varying)],
    [47], [DISEXTRA], [Extra output discharge points], [input],
    [48], [VP\_IN], [Visualisation\_plan data], [input],
    [49], [VP\_OUT], [Check visualisation plan], [ASCII output],
    [50], [-], [Shegraph HDF output data], [HDF Output],
    [51], [ZQD], [Weir Data], [input (optional)],
    [52], [PSLEXTRA], [Water Table points], [input (optional)],
    [53], [MND], [Nitrogen and Carbon data], [input (optional)],
    [54], [MNFC], [External carbon input], [input (optional time-varying)],
    [55], [MNFN], [External nitrogen input], [input (optional time-varying)],
    [56], [MNPL], [Nitrate plant uptake input], [input (optional time-varying)],
    [57], [MNPR], [Nitrate output], [ASCII output],
    [58], [MNOUT1], [Nitrate extra output (carbon)], [ASCII output],
    [59], [MNOUT2], [nitrate extra output (nitrogen)], [ASCII output],
    [60], [MNOUTPL], [Nitrate plant output], [ASCII output],
  ),
  caption: [File unit numbers],
) <tab-file-units>
]

\* Not currently used

== Setting Up Catchment Data <sec-catchment-data>

=== General layout of data input files <sec-file-layout>

The catchment geometry and basic simulation control parameters are set up in the frame module (FR) data set.
Logical flags (line #line-ref("FR25")) are used to control execution of the optional bank (BK), snowmelt (SM), sediment (SY) and contaminant (CM) modules.
Parameter data are read in from the appropriate data file for each component or module selected.
The frame and the basic flow components are all mutually inter-dependent and are automatically used in every simulation (evapotranspiration (ET), overland/channel (OC), variably saturated subsurface (VS)).
The visualisation\_plan.txt file is used in every simulation and specifies the contents of the HDF5 output file (@ch-results).

Meteorological data are read in throughout the simulation.
Two methods of reading in the meteorological data are available, controlled by a logical flag in the ET data file (line #line-ref("ET2")): full sets of meteorological data at regular intervals (MED file); or precipitation (PRD file) and potential evapotranspiration (EPD file), also read in at regular intervals.

Time-varying boundary conditions can be set up for the VS and OC components.
The flags controlling these are in the parameter files for each of these components.
All the boundary condition data files (time-varying heads or flows) are set up in a standard format.

=== Catchment geometry <sec-geometry>

Three types of elements are used to describe the finite difference representation of a catchment; basic elements (often called grid elements or grid squares, although they may be non-square rectangles - note however that graphically only squares can be depicted as the basic element), bank elements, and channel links.
At the start of the initialisation phase of a simulation, each element is assigned a unique element number, which is used both for data input and internally throughout the program.

Each element has four faces, numbered 1 (east), 2 (north), 3 (west), 4 (south).
These are used to define OC boundary data (e.g. weir locations).
Output data in the shegraph.h5 file (@ch-results) is displayed using the standard numbering system for faces, numbered 1 (north), 2 (east), 3 (south), 4 (west).

The basic catchment topography (catchment boundary and drainage network) and geometry (grid sizes, basic ground surface level) are set up in the FR data file.
The sizes of the vertical cells for the VS and CM components are set up in the VS data file.
The cell sizes are referred to ground level at each element.
Soil horizons and impermeable bed elevations are also defined in the VS file.
Soil horizon and impermeable bed elevations are automatically adjusted to lie on the nearest cell boundary at each grid square.

The detailed channel geometry (cross-section, and channel bed elevation) is set up in the OC data file.
A unique cross-section can be assigned individually to each channel link.
If a group of channel links have identical cross-sections, they can be assigned the same cross-section category code, and the width/elevation pairs describing the cross-section need only be input once for that category.
The bank-full elevation (used to control overbank flooding) is established as the elevation above the channel bed of the last value in the cross-section table.
Two types of channel cross-section are used internally within SHETRAN: channel flow is calculated using the cross-sections input by the user; subsurface flow exchanges use an effective rectangular channel with the same cross-sectional area as the input channel.

Bank elements are narrow strips of land at either side of the channel, automatically set up for every link whenever the bank component is included.
It is assumed that channel link and bank element widths are small compared with the basic grid sizes.
The bank element width is hard-coded within the program as 10 metres.
All other data for bank elements are input in the BK data file.
The elevation of the impermeable bed at each bank element must be at least 0.5 metres below the channel bed at the adjacent link.

=== Output <sec-output>

The standard method of obtaining results from SHETRAN is via HDF files, with the type of output specified in the visualisation\_plan.txt file.
When SV4 is run, its content is echoed to the file with unit number 49 (@tab-file-units).
ASCII print output is held in a separate file for flow (PRI), sediment (SPR), contaminants (CPR) and nitrate (MNPR).
These contain initialisation phase information, diagnostic warning and error messages, some further data output and summary statistics.
During normal simulations these need not be used for data output.

=== Sediment and contaminant components <sec-transport>

Either the sediment component or the contaminant components (called the transport components), or both, may be selected in addition to the flow components, by setting the appropriate flags in the frame data file (line #line-ref("FR25")).
Either of these may be selected in the absence of the other or both may be selected.
If the contaminant migration component is selected, the bank element component must be included.

The transport components can be started later than the flow components, to allow any inconsistencies in the flow initial conditions to decay before the transport components are introduced.
The usual procedure is to run only the flow components until a satisfactory flow simulation is established.
The simulation is then re-run with the transport components included.

=== Time-varying boundary data files <sec-boundary-files>

Prescribed time-varying boundary conditions can be set up for the OC and the VS components.
Boundary conditions for the OC component are specified channel discharge or stage, and overland water level or flow.
Boundary conditions for the VS component are specified lateral subsurface head and flow, aquifer bed head and flow, and well extraction rate.

All time-varying boundary data files are in a standard format with values given at breakpoint times.
Head or stage boundary data are interpolated at each timestep between the given values.
Flux boundary data are given as constant values up to the breakpoint time, and values for each timestep are calculated as the equivalent averaged value over the computational timestep.

In all cases, the boundary elements are assigned boundary category codes, and the time-varying data are read in for each category.
If different time-varying conditions are required for each boundary element, a unique category code must be assigned to each element.

Boundary conditions may not be specified for bank elements (other than regional aquifer flows).

=== Error handling <sec-errors>

SHETRAN is a highly flexible modelling system, capable of simulating hydrological flow and transport for a wide variety of catchment sizes and configurations.
In order to retain this degree of flexibility, as few restrictions as possible have been imposed on the relationships between parameter values for each of the components, and on the catchment geometry, including the sizes of the elements and vertical cells.

It is the user's responsibility to ensure that data sets are self-consistent and physically plausible.
The use of parameter values outside physically realistic bounds, and the use of inappropriate modelling parameters such as tolerance criteria or grid spacings, is likely to result in physically unrealistic, inaccurate, or unstable simulations.
Any user of SHETRAN should therefore have sufficient hydrological and modelling experience to use the complexities of the system correctly.

A minimum amount of necessary checking of the input data files is made, where obvious inconsistencies may occur.
In addition, the simulation is monitored, and messages written to the print output files (PRI, SPR, CPR, MNPR).
Each message is given a unique number, which is printed along with the element and cell numbers (where applicable), the simulation time, and a short error message on the same line.
The first digit of the error number indicates in which component the error originated:

#enum(start: 0, numbering: "1",
  [General library routines;],
  [Water flow components;],
  [Sediment component;],
  [Contaminant and Nitrate components.],
)

A longer message description may follow the summary message line.

Three types of message are written, of increasing severity:

/ WARNINGS: warning messages are written for example, where input data have been adjusted, or where mass balance errors exceed certain values;
/ ERRORS: error messages may be written due to inconsistencies in input data sets, or where unphysical values have occurred during a simulation, but where the situation is recoverable;
/ FATAL ERRORS: a fatal error is written if the simulation terminates prematurely, as a result of either errors in input data sets, or non-recoverable unphysical situations during the simulation.

A complete listing and summary of all errors may be found in a subdirectory ‘helpmessages’ within the main #emph[program] directory.
Note: this needs updating
