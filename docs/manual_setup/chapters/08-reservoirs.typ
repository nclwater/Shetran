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
    [Elevation-discharge (ZQ) tables for control structures, e.g. dams, weirs, valves], raw("zq_connections.yaml\nzq_tables/"), [outflow from lakes and reservoirs],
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

Outflow structures such as dams and weirs can be complex, and their operation can change with time. They are described by ZQ connections: tables of water level and discharge that replace the channel flow between two links.
All fields and rules of the files are in #manual-ref("user", "sec-zq-file").

*Steps.*

+ Find the element numbers of the outlet link of the lake (the source) and of the next link downstream (the target), and the bed elevations of both.
+ Write a table file with the discharge for each water level at the source. If the outlet has several positions, write one table for each.
+ Write the connection file.
+ Enter its name under number 51 in the rundata file:

```
51: ZQ connections
zq_connections.yaml
```

*Example.* #example("reservoir-ZQmodule-example") contains three connections: the weir with a gate at Crummock, and the lake outlets of Buttermere and Loweswater. This is the entry for Crummock:

```
- name: Crummock
  source: 37                    # element number of the outlet link of the lake
  target: 39
  mode: symmetric
  replace_existing: true        # the table replaces the channel flow between 37 and 39
  type: controlled
  check:
    element: 37
    quantity: water_level
    daily_at: 12:00
  full_travel_s: 1800
  opening_order: decreasing     # the low outlet closes when the lake rises
  states:
    - opening: 1.000
      value: 96.00
      table: zq_tables/crummock_from_96.00.txt
    - opening: 0.333
      value: 98.56              # above it, the low outlet closes to one third
      value_return: 98.559
      table: zq_tables/crummock_from_98.56.txt
```

If the outlet does not change, leave out `type` and everything from `check` on, and name one `table`. The example #example("zq-link-to-link") is of this kind.

*Where a table has to start.* The first water level of a table is the last one without discharge, for example the crest of a weir. It must not be below the bed of the links, otherwise water would leave an empty link; the program stops with an error.
The first row title is the higher one of the two beds. If the water level downstream has no influence, use two equal rows.

*Water levels of the table.* The discharge is interpolated, so a few levels are enough: straight parts need only their ends, and curved parts need more. The highest level should be above all levels that occur. Above it, the table is continued as a straight line, with warning 1087.

*Other links at the source and target.* Links that join the outlet link of the lake are assumed to be there on purpose; the program does not report them.
Their water raises the level of this link, passes through the table together with that of the lake, and is held back with it if the gate closes. It can also flow into the lake.
If a tributary must bypass the outlet, it has to join the river below the target link.

*Thresholds of a gate.*

- `value` is the threshold for a rising level, `value_return` that for a falling one. Choose both. The default for `value_return` is only 0.001 m below `value`, a protection against rounding.
- The discharge through the gate changes the level that is checked. If the two thresholds are close to each other, the gate opens and closes all the time. The distance should be larger than the change of the level between two checks that is caused by the gate itself.
- Warning 1086 shows that a gate goes back and forth. The file with the output of the connections (`output_..._zq_connections.csv`) shows its movements.

*Time between checks.*

- Use the interval of the real operation, e.g. once a day.
- `interval_s` below TMAX shortens all timesteps of the simulation. An interval of 900 s instead of 1 hour needs up to four times as many steps.
- While a gate moves, the steps are shorter than `full_travel_s`. A gate that moves often and slowly therefore costs time as well.

*Outlets that drown.* The discharge in a table must not fall when the level downstream rises. An outlet that drowns can be described by a gate that is controlled by the level of the target:

- `check: element` is the target, `opening_order: decreasing`;
- the first state has the table of the free outlet. Each further state has the table for one range of the target level, computed for the middle of the range;
- check often, e.g. every hour. The interval is more important than the number of states. For the lake Buttermere, ranges of 0.4 m were sufficient;
- `opening` is then only the order of the tables, not the position of a gate.

See #example("zq-drowned-outlet").

*Tables for a channel.* A table can also describe a steep channel: compute the discharge of the source link for a series of levels with the equation that SHETRAN uses for channels, and list more levels at small depths, where the discharge is strongly curved.
#example("zq-link-to-link") gives the results of the normal channel flow in this way. This is possible only if the bed falls so much that the level downstream has almost no influence. A flat channel with backwater cannot be described.

*Travel time.* `full_travel_s` is the time for a change of the opening by 1. Use the real value if it is known. Short times (at least 60 s) need short timesteps, long times delay the effect.

#changelog(
  ("2b3505b", "2026-12-30", [Connection file and table files replace the file with the reservoir and weir tables; levels above a table no longer stop the program]),
  ("b4b1ba6", "2026-12-31", [The old file is no longer read: error 1083]),
)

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
