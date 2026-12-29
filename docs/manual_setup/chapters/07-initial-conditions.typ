#import "../../manual_common/boxes.typ": changelog, source-note
#import "../../manual_common/links.typ": input-line, manual-ref
#let line(code) = [line #input-line(code)]

= Initial Conditions and Hotstart <ch-initial-conditions>

== Types of initial conditions <sec-initial-types>

#source-note(<shetran-data-requirements>, part: "section")[Section 7 of the report.]

Input lines refer to the #emph[User Guide].

=== Depth of water

The depth of surface water in the *grid squares* is nearly always set to zero. Appropriate values are obtained rapidly at the start of the simulation.
A depth of zero for all grid squares is entered in #line("OC1a"). If there is water on some grid squares, this is specified in #line("OC1a") and the depths on all grid squares are entered in lines #input-line("OC6") and #input-line("OC7").

The depth of water in the *channels* is also nearly always set to zero, for the same reason. It is specified for each river link in #line("OC36").

=== Subsurface

The importance of the initial conditions depends entirely on the catchment. In surface water systems their effect dies away after a few days. In deep soil and groundwater systems they are more important, as their influence is felt over years.

*Equilibrium profile.* This is used if no other data are available or if the effect of the initial conditions dies away rapidly. Generally the simulation starts with a run-in period, in which the spurious effects of the initial conditions die away.
Alternatively the whole simulation is performed, and the subsurface conditions at a suitable time of year are extracted and used as initial conditions in one of the two ways below.

*Phreatic surface elevations.* If they are known for every element, they can be used as initial conditions. Alternatively they are extracted from a preliminary simulation with an equilibrium profile, at a time of year that suits the start of the simulation.

*Potentials.* They are useful for a complex subsurface geometry or complex boundary conditions. Generally they are extracted from the end of a preliminary simulation that started with an equilibrium profile or phreatic surface elevations.

=== Input lines

The type of the subsurface initial condition is specified in #line("VS03"):

- An equilibrium profile also needs #line("VS04"). Without other information the initial depth of the phreatic surface is often set to half of the smallest soil column depth in the catchment.
- The phreatic surface elevation of each grid element is entered in a VSI file.
- The potentials for each cell in each grid element, starting at the bottom, are entered in a VSI file.

== Set the subsurface initial conditions <sec-set-initial>

#source-note(<shetran-initial-conditions>, part: "section")[]

There is also a #link("https://youtu.be/NJToJhIUJ7M")[video] on this subject.
The initial conditions of the subsurface can be defined in three ways:

+ the same depth of the water table (m below ground) for each column,
+ a different water table level (m above sea level) for each column,
+ a head (m) for every cell in every column.

For the first simulation of a catchment the easiest option, the first, is always best. In reality, however, the water table is not at the same depth everywhere. It is closer to the ground in the valleys, and further from it on the ridges and at the edge of the catchment.
There are two solutions: a run-in period, in which the water reaches equilibrium, or options 2 and 3.

=== Option 1: the same depth everywhere

SHETRAN-Prepare uses this option. The depth is specified in the library file, and SHETRAN-Prepare writes it to the VSD file:

```xml
<InitialConditions>0</InitialConditions>
```

The example Cobres contains these lines in `input_cob_vsd.txt`:

```
:VS03 integer variables NS,NCSZON,NCRBED,INITYP
      3     35      0      1
:VS04 real variables VSIPSD,VSZMIN,VSZMAX,VSWV,VSWL
    2.0      0      0    1.0    1.0
```

INITYP in #line("VS03") is the type of the initial condition. With the value 1 the depth is the same for every column. The depth is VSIPSD in #line("VS04"): with 2.0, the water table is 2 m below ground in every column.

With this option an equilibrium is reached eventually. The time varies considerably, from months to many years. The deeper the soil and the lower the conductivities, the longer it takes.

=== Option 2: water table levels from an earlier simulation

At the end of a simulation, the file `output_cob_vsi.txt` contains two sets of data for this time: the "phreatic surface level", for option 2, and the "Heads at end of simulation", for option 3.

+ In #line("VS03"), change INITYP from 1 to 2.
+ Copy the data "phreatic surface level" from `output_cob_vsi.txt` to a new file `input_cob_vsi.txt`. It begins like this:

```
 phreatic surface level
  360.004 376.002 320.005 358.002 301.007 299.005 282.003 287.006 289.004 280.003
  277.003 275.007 275.004 277.002 256.006 271.003 272.003 273.002 267.002 247.005
  260.005 254.009 253.005 263.003 252.002 236.006 251.006 247.010 245.006 258.003
```

3. Enter the new file in the rundata file:

```
29: VSS initial conditions
input_cob_vsi.txt
```

=== Option 3: heads from an earlier simulation

+ In #line("VS03"), change INITYP from 1 to 3.
+ Copy the data "Heads at end of simulation" from `output_cob_vsi.txt` to a new file `input_cob_vsi.txt`. It begins like this:

```
 Heads at end of simulation
   133
   5.498   4.499   3.499   2.900   2.700   2.501   2.301   2.101   1.901   1.702
   1.502   1.302   1.102   0.953   0.853   0.753   0.653   0.553   0.453   0.354
   0.254   0.154   0.054
```

3. Enter the new file in the rundata file as for option 2.

== Hotstart <sec-hotstart>

SHETRAN can write its state to a hotstart file at regular times. A later simulation can start from it (#line("FR27")):

- to *continue* the first simulation, for example over a longer period or after it was stopped,
- to use the water and the snow as the *initial state* of another simulation, for example after a run-in period.

=== Write the hotstart file

Enter the file in the rundata file:

```
28: hostart file                        -------INITIAL CONDITIONS
input_output_dunsop_hot.txt
```

Switch on the writing in the frame file (#line("FR27"), after the title FR26):

```
:FR26 - HOTSTART PARAMETERS
      F      T     0.   168.
```

In this case the state is written every 168 hours and at the end of the simulation. With an interval of 0 it is only written at the end. The times are exact if the interval is a multiple of the basic timestep; otherwise the state is written at the end of the first timestep after them.
This example is `examples/dunsop-hot1`.

=== Continue a simulation

The file must also be in the rundata file of the second simulation. Switch on the reading in the frame file:

```
:FR26 - HOTSTART PARAMETERS
      T      F  500.0    0.0
```

The first state at or after 500 hours is read, and the simulation starts at its time.
The results are exactly those of the first simulation after this time, if both have the same input. This includes sediment, contaminants and nitrate.

- To simulate a longer period, change only the end of the simulation (#line("FR7")), not its start.
- The output files contain only the time after the restart. Use another folder, otherwise the results of the first simulation are overwritten.
- If the second simulation also writes hotstart data, they are added to the same file after the state that was read. Later states that are already in the file are removed.

`examples/dunsop-hot2` continues `dunsop-hot1` at 504.77 hours. Its hotstart file is in the format of older versions, which do not contain everything. Such files can still be read, with warning 1081, but the results are only very similar to those of the first simulation.

=== Use the state as initial conditions

A third setting (mode) and a date can follow after the two times:

```
:FR26 - HOTSTART PARAMETERS
      T      F 480.00   0.00      2   1977     10     26      0      0
```

#figure(
  table(columns: (1.6cm, 1fr, 1fr, 3.4cm), align: (center + horizon, left + horizon, left + horizon, left + horizon),
    table.header[Mode][Use][The simulation starts][Example],
    [0, or none], [continue the simulation], [at the time of the state], [`dunsop-hot2`],
    [1], [initial state: water levels, soil water potentials, water on the canopy, snow], [at the start of the simulation (#line("FR5"))], [`timestep-hotstart-` \ `initial-start`],
    [2], [as mode 1], [at the date after the mode: year, month, day, hour, minute], [`timestep-hotstart-` \ `initial-date`],
  ),
  caption: [Modes of a hotstart],
) <tab-hotstart-modes>

In modes 1 and 2 only the state counts, not the time at which it was written. Sediment, contaminants and nitrate start from their own input files (warning 1081), and the totals of the mass balance start at zero.

Mode 2 is for a start in the middle of the input files. With mode 1 and a changed start of the simulation,

- meteorological files without dates are read from their first line, so they must begin at the new start,
- the times in the vegetation tables and in the visualisation plan count from the new start.

If such a simulation writes hotstart data itself, they are written to a new file with `_new` at the end of its name.

=== Messages

- Error 1080: there is no complete state at or after the given time, or it belongs to another grid or to other numbers of soils, vegetation types, sediment sizes or contaminants.
- Warning 1081: the simulation is not continued exactly, or something is not taken from the file. The message names it.

Changed parameter values, for example of soils, are not detected.

=== The hotstart file

The hotstart file is a text file. The data for each time start with `time=` and end with `end_dump`. In between, each value has a line with its name, its type and its size:

```
 time=  4.8000000000000000E+002  5.0000000000000000E-001 24 version= 5
item run/time real
 4.8000000000000000E+002
...
end_dump
```

Values can be changed by hand, for example the water levels (`oc/water_level`). Do not change the time: many other values depend on it, and the program does not continue from such data. Use mode 1 or 2 to start at another time.

#changelog(
  ("371ffd2", "2026-12-23", [Checks of the hotstart file: error 1080]),
  ("3258d4f", "2026-12-23", [New file format; a simulation is continued exactly (water, snow)]),
  ("8a2ac66", "2026-12-23", [The same with sediment]),
  ("a2e9861", "2026-12-23", [The same with contaminants]),
  ("acdee08", "2026-12-23", [The same with nitrate]),
  ("b95f6de", "2026-12-23", [Added modes 1 and 2]),
)
