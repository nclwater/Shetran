#import "../../manual_common/boxes.typ": source-note
#import "../../manual_common/links.typ": input-line, manual-ref

= Setup of the Standard Input Files <ch-standard-files>

#source-note(<shetran-standard-version>)[]

This chapter explains the standard input files with the example of the Cobres catchment, `examples/Cobres`. There is also a #link("https://youtu.be/ptimgTkRz0I")[video]. SHETRAN reads these files and the rundata file, runs the simulation and writes the output files.

== The rundata file and the input files <sec-standard-rundata>

The rundata file, here `rundata_cob.txt`, is the key file. It is selected at the start and contains the location of all other input and output files (#manual-ref("user", "sec-rundata")). For example, the first entry is

```
10: frame                               ---------- INPUT DATA
input_cob_frd.txt
```

As no folder is given, the file is in the same folder as the rundata file. @tab-cobres-files lists the input files of the example.

#figure(
  table(columns: (6.4cm, 1fr), align: (center, left),
    table.header([File], [Contents]),
    [`input_cob_frd.txt`], [frame: start and end times, size and shape of the catchment, location of the channels, grids of land use and weather stations],
    [`input_cob_etd.txt`], [evapotranspiration],
    [`input_cob_ocd.txt`], [overland flow and river channels],
    [`input_cob_vsd.txt`], [variably saturated subsurface: everything below ground],
    [`input_wet_prd.txt`], [time series of precipitation],
    [`input_wet_epd.txt`], [time series of potential evapotranspiration],
    [`input_cob_visualisation_plan.txt`], [specifies what is written to the HDF5 output file],
    [`input_cob_syd.txt`], [sediment yield, optional],
  ),
  caption: [Input files of the Cobres example],
) <tab-cobres-files>

== Format of the files <sec-standard-format>

All input files are text files. They are not intuitive, so read them together with the description of the formats in #manual-ref("user", "ch-input-formats").

In some lines the exact format matters, and one additional space can make all the difference. Avoid tabs too.
For example, the grid squares of Cobres are 2000 m wide. SHETRAN reads these widths in columns of 7 characters each (`F7.0` in the _User Guide_). These two lines are correct:

```
2000.002000.002000.002000.002000.00
2000.0 2000.0 2000.0 2000.0 2000.0
```

This line is wrong:

```
2000.00 2000.00 2000.00 2000.00 2000.00
```

SHETRAN always reads the next 7 characters, which are "`2000.00`", "` 2000.0`", "`0 2000.`", "`00 2000`" and "`.00 200`". The fifth value is then taken as 0.002, and the model crashes. This is very difficult to guess from the error messages.

== River channels <sec-standard-channels>

The river channels are the most difficult part to set up by hand. They run along the edges of the grid squares and are specified in the frame file, in one grid for the channels from north to south and in a similar one for those from east to west.
These are the first rows of the grid from north to south:

```
   EAST TO WEST FLOW CODES : NS links
     29 IIIIIIIIIIIIIIIIII
     28 IIIIIIIIIIIIIIIIII
     27 IIIIIIIIIIIIRIIIII
     26 IIIIIIIIIIIIRRIIII
     25 IIIIIIIIIII.RRIIII
     24 IIIIIIIIII..R.RIII
     23 IIIIIIIIIIR..RR.II
     22 IIIIIIIII.R....RII
     21 IIIIIIII.R...RRIII
     20 IIIII..R.R..R.IIII
```

/ `I`: outside the catchment
/ `.`: no channel
/ `R`: channel

== Run the simulation <sec-standard-run>

+ Double-click on the SHETRAN executable.
+ Select the rundata file of the example, `rundata_cob.txt`.

The simulation starts and shows its progress. When it has finished successfully, the window disappears.
Messages normally appear in the window, and the simulation pauses; press Enter to continue. The messages are also in the file `output_cob_pri.txt`.

If the simulation crashes and the window disappears too, open a command prompt, drag the executable from the File Explorer into it, start it there and select the rundata file. The window then stays open at the end. For the options of the command line see #manual-ref("user", "sec-command-line").
