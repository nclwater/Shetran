#import "../../manual_common/boxes.typ": source-note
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

With a hotstart, a simulation continues from the state of an earlier one. This takes two stages, which are shown by the examples `examples/dunsop-hot1` and `examples/dunsop-hot2`.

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

In this case the data are written to `input_output_dunsop_hot.txt` every 168 hours.

Each output time starts with `time=`, and each variable is preceded by its name. @tab-hotstart-file lists the contents in their order.

#figure(
  table(columns: (3.4cm, 1fr), align: left,
    table.header([Name in the file], [Contents]),
    [`time=`], [current time (hours), next time (hours) and the number of the top cell],
    [`cstore=`], [canopy storage (mm)],
    [`HRF=`], [elevation of the surface water (m)],
    [`QSA=`], [surface water flow through each of the 4 faces of the elements, positive into the element (#box[m#super[3]/s])],
    [`QOC=`], [the same flow, but positive to the east and to the north],
    [`DQ0ST=`, `DQIST=`, `DQIST2=`], [derivatives of the flow],
    [`SD=`], [depth of the snowpack],
    [`TS=`], [temperature of the snow],
    [`NSMC=`], [number of slugs of meltwater that are still moving through the snowpack],
    [`SMELT=`], [water in each slug of meltwater (mm)],
    [`TMELT=`], [time at which each slug of meltwater reaches the bottom of the snowpack (hours)],
    [`vspsi=`], [soil water potentials],
  ),
  caption: [Contents of the hotstart file for each output time],
) <tab-hotstart-file>

=== Read the hotstart file

The file must also be in the rundata file of the second simulation, with the same entry. In the example it was copied from `dunsop-hot1`.

Switch on the reading in the frame file:

```
:FR26 - HOTSTART PARAMETERS
      T      F  500.0    0.0
```

In this case the data are read for the next output time after 500 hours, which is 504.77 hours. The meteorological data start from this time as well.

The results of `dunsop-hot2`, which only starts after 504 hours, should therefore be the same as those of `dunsop-hot1` from 504 hours on, which runs for 1460 hours. Tests show that they are very similar but not identical.

=== Edit the hotstart file

The hotstart file can be edited. For example, the data for one output time can be selected and their time changed: make a new hotstart file with only the data for the last time and change this time to 1 hour. If the hotstart is then set to start after 0.5 hours, these data are used for the entire simulation.
