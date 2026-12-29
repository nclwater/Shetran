#import "../../manual_common/boxes.typ": changelog, source-note
#import "../../manual_common/links.typ": input-line, manual-ref
#let line(code) = [line #input-line(code)]
#let example(name) = raw("examples/" + name)

= Lakes and Reservoirs <ch-reservoirs>

#source-note(<hughes2020-user>)[
  The three models of the guide are in the folder `examples` of the SHETRAN repository.
]

SHETRAN can model lakes and reservoirs from version 4.5 onwards @hughes2021. This chapter describes the steps to include them in a model. #manual-ref("theory", "ch-reservoir") explains how the outflow is calculated.

== Overview

@tab-reservoir-data lists the data for lakes and reservoirs that are necessary in addition to the standard input files. The files are in the example models.

#figure(
  table(columns: (4.2cm, 6.3cm, 1fr), align: left,
    table.header([Data], [Example file], [Use]),
    [Filled mean DEM], raw("sh500_demmenf_tidy.txt"), [ground elevation of the elements, standard model],
    [Hollow mean DEM], raw("sh500_demmen_tidy.txt"), [ground elevation of the elements, model with lakes],
    [Filled minimum DEM], raw("sh500_demminf_tidy.txt"), [river network (links), standard model],
    [Hollow minimum DEM], raw("sh500_demmin_tidy.txt"), [river network (links), model with lakes],
    [Elevation-discharge (ZQ) tables for control structures, e.g. dams, weirs, valves], raw("input_cockeratscalehill-500m_\ncustomZQs.txt"), [outflow from lakes and reservoirs],
    [Time series of abstraction], raw("input_cockeratscalehill-500m_\nabstraction.txt"), [removes water from reservoirs],
  ),
  caption: [Data for lakes and reservoirs],
) <tab-reservoir-data>

*Filled and hollow DEMs.* A model without lakes needs only one mean and one minimum DEM. With water bodies, two kinds must be distinguished:

- A *filled* DEM shows a lake as a flat water surface. This is common, because LiDAR does not easily penetrate water. For most hydrological purposes it is not valid.
- A *hollow* DEM includes the shape of the lake bed, that is the ground surface below the water.

Hollow DEMs must be found or made. If the lake has been surveyed, use this survey. Otherwise the shape of the bed can be estimated.
A good estimate may be useful for shallow lakes, where the water surface is likely to change a lot with the depth of the water. For deep lakes a simple estimate will usually do. It can be made with a GIS or in the text file of the DEM.

*Steps.* A model with reservoirs is created in these steps:

+ Create a standard SHETRAN model with the filled mean and minimum DEMs.
+ Replace the filled DEMs by the hollow ones.
+ Change the river network to make room for the lakes.
+ Specify the location and characteristics of any control structures.
+ Specify the location and discharge of any abstraction points.

== Create a standard model <sec-reservoir-standard>

The most efficient way is to create a standard model without lakes and reservoirs first. The program SHETRAN-Prepare makes this easier (@ch-prepare). Lakes and reservoirs are added afterwards.

Use the filled DEMs, because SHETRAN-Prepare was not designed for lakes. Hollow DEMs are possible but not recommended: the algorithm for the river network treats lakes as sinks and fills them.

The result is a model in which the lakes are filled (@fig-reservoir-filled).

#figure(image("../figures/reservoir-filled.png", width: 8.2cm),
  caption: [Model with filled lakes. Map: © OpenStreetMap contributors],
) <fig-reservoir-filled>

*Example.* #example("reservoir-step1-standard") is a standard model of the Upper Cocker catchment, UK, with a 500 m grid. The folder contains the input files of SHETRAN and, in `prepare_files`, the library file `cockeratscalehill-500m.xml` and the maps for the mask, the DEMs, precipitation, potential evaporation and vegetation. To create the model again, start SHETRAN-Prepare and select the library file.

*Output.* As the water level of reservoirs is important, the depth of surface water should be written daily or hourly instead of monthly, the default. For daily output, change this entry in the visualisation plan (see #manual-ref("user", "sec-output-specification")):

```
item
NUMBER^6 : NAME^srf_dep : BASIS^grid_as_grid : SCOPE^squares :
EXTRA_DIMENSIONS^none
GRID_OR_LIST_NO^7 : TIMES^9 : ENDITEM
```

Here `TIMES^9` stands for daily output.

== Replace the filled DEMs <sec-reservoir-hollow>

To include the lakes, they must be hollowed out. For this, replace the ground elevations of the filled grid squares in the frame file (#line("FR39"), after the title #input-line("FR37")) by the hollow ones.
This can be done by hand but is laborious and prone to errors, as the format differs from that of the DEM files.

At this point the model is not valid and does not run, because there is a river network that hovers above the lakes.

== Change the river network <sec-reservoir-network>

The river network must match the real one. Remove the links within the lakes, and adjust the bed elevations of the remaining links to the new elevations of the grid squares:

- Find all links that must be removed, and note their element numbers.
- Mark the changes in a copy of the overland/channel file (#line("OC36"), after the title #input-line("OC35"), and #input-line("OC37") for its cross-sections) and in a copy of the frame file (lines #input-line("FR35b") and #input-line("FR35d")).
- Make the changes in further copies of the two files. In this way they remain traceable.

#figure(image("../figures/reservoir-hollow.png", width: 8.2cm),
  caption: [Model with hollow lakes and changed river network. Map: © OpenStreetMap contributors],
) <fig-reservoir-hollow>

*Example.* #example("reservoir-step2-lakes") contains this model with lakes, but without control structures and their operation. The mean DEM has been replaced in the frame file, and several links in the channels of the lakes have been removed and bed elevations changed.
In `prepare_files`, the files with `_changes` in their names show the marked changes: `x` stands for links to be removed and `y` for links to be added. The files with `_hollow` in `model` contain the result.

== Specify control structures <sec-reservoir-structures>

Outflow structures such as dams and weirs can be complex, and their operation can change with time. They are described by tables of water level and discharge (ZQ tables).

- Create the file with the ZQ tables with a script or a spreadsheet, and save it as a text file with spaces between the columns.
- Enter the file name under number 51 in the rundata file:

```
51: Weir data
input_cockeratscalehill-500m_customZQs.txt
```

The file can contain several tables, for catchments with more than one outlet. Each table starts with information on its position and operation. For example:

```
: NUMBER OF ZQ TABLES NEEDED
3
: ZQ TABLE REFERENCE NUMBER
1
: ZQ TABLE LINK NUMBER
37
: ZQ TABLE FACE NUMBER
2
: ZQ TABLE OPERATION HOUR
12
: ZQ TABLE NUMBER OF ROWS
4001
 ZQ TABLE1 Crummock
Z ZQ>96.00 ZQ>98.10 ZQ>98.50 ZQ>98.56
96.000 0.000 0.000 0.000 0.000
```

The number of tables appears only once, at the start of the file. All other lines are repeated for each table. For the exact format see #manual-ref("user", "sec-zq-file").

The header of the table contains `Z` and at least one `ZQ` column. Each column is named after the lowest water level at which it is valid. For example, `ZQ>95.00` holds the discharges for when the water level of the reservoir is higher than 95 m above Ordnance Datum.
Each day at the operation hour the column for the current water level is activated. For the following 24 hours the discharge is looked up in this column for the current water level.
The hour of operation H is counted differently from what one would expect, as the column changes 24 − H hours after the start of each day of the simulation; see the box in #manual-ref("user", "sec-zq-file").

The number of rows is free, but they must cover all water levels that may occur in the simulation: above the last row the simulation stops with error 1074. The interval should be small enough to avoid large steps in the discharge. An interval of 0.001 m has given good results.

#changelog(
  ("cd2002e", "2026-12-23", [Water level above the last row: error 1074]),
)

*Example.* #example("reservoir-ZQmodule-example") contains three tables: for the dynamic weir at Crummock and for the lake outlets of Buttermere and Loweswater.

== Add abstractions <sec-reservoir-abstraction>

Abstraction from a reservoir, and inflow in the case of pumped storage, is defined at a certain location:

- Create a file with the time series of the abstraction, in the example \ `input_cockeratscalehill-500m_abstraction.txt`. \ After the title, each line contains year, month, day, hour, minute and the abstraction (#box[m#super[3]/s]):

```
Well abstraction for each category (m3/s) constant since the previous breakpoint. ...
2010   1   1   0   0   0.193
2010   1   2   0   0   0.193
```

- Enter the file name under number 31 in the rundata file:

```
31: well extraction (WLD)
input_cockeratscalehill-500m_abstraction.txt
```

- Specify the location of the abstraction in the VSD file (lines #input-line("VS11") to #input-line("VS12b")). In the example it is a well at element 247 in Crummock with a depth of 2 m, as the soil is 2 m deep there:

```
:VS11 no. of categories for boundary conditions
      1      0      0      0      0      0      0      0
:VS12 no of well elements
1
:VS12a Well element data. Element number, category number, target number (0 means water is removed)
247    1    0
:VS12b Well screen data (depth of bottom and top of the well, where water is removed)
2    0
```

If the depths do not match the ground surface elevation in the model, there may be an error.
