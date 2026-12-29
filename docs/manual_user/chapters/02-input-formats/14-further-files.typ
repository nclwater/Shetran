#import "../../../manual_common/boxes.typ": changelog, code-warning
#import "../../../manual_common/links.typ": manual-ref
#import "../../../manual_common/records.typ": *

== Further Input Files <sec-further-files>

The files in this section are optional.
Their names are given in the rundata file (@tab-file-units).

=== Maximum and minimum temperature (units 45 and 46) <sec-temperature-files>

These two files give the daily maximum and minimum air temperature (°C) for each meteorological station.
They are used together with the precipitation and potential evaporation files, if BMETAL = .TRUE. (#line-ref("ET2")).
The program uses the mean of the two values as the air temperature, for example for snowmelt.
Each file has a title line, followed by one line with NM values (#line-ref("FR29")) for every interval DTMET3 (#line-ref("ET4")).
If BMETDATES = .TRUE. (#line-ref("ET2")), each line starts with the date (@sec-dated-files).
The files must reach the end of the simulation, otherwise the program stops with error 1075.

#changelog(
  ("f8d4fbc", "2026-12-23", [File that ends before the simulation: error 1075; 10 °C is no longer used]),
  ("0453c1e", "2026-12-23", [Dates determine when the values apply]),
)

=== Extra discharge points (unit 47) <sec-extra-discharge>

This file lists channel links for which the discharge is written in addition to that at the outlet.
The values appear as extra columns in the file with the regular discharge (unit 41).
The first line is a title.
The second line has a word without spaces (e.g. `Number_of_points`) and the number of points.
Each further line has the element number of a link and the number of a face (1 = east, 2 = north, 3 = west, 4 = south).
Element numbers that are not links are ignored.

=== Reservoir and weir tables (unit 51) <sec-zq-file>

This file is used by the reservoir module (ZQ).
It sets the discharge through one face of a channel link from a table of water level and discharge, for example at the outlet of a reservoir with sluices.
For the steps to set up such a model see #manual-ref("setup", "ch-reservoirs"), for the method #manual-ref("theory", "ch-reservoir").

@tab-zq-lines lists the lines of the file. Lines 3 to 14 and the rows of the table are repeated for each table. The example is from `examples/reservoir-ZQmodule-example`.

#figure(
  caption: [Lines of the file with the reservoir and weir tables],
  table(
    columns: (1.4cm, 1fr, 7cm),
    align: (center + horizon, left + horizon, left + horizon),
    table.header[Line][Contents][Example],
    [1], [title line], [`: NUMBER OF ZQ TABLES NEEDED`],
    [2], [number of tables], [`3`],
    [3], [title line], [`: ZQ TABLE REFERENCE NUMBER`],
    [4], [number of the table (only printed; the tables are counted in their order)], [`1`],
    [5], [title line], [`: ZQ TABLE LINK NUMBER`],
    [6], [element number of the channel link], [`37`],
    [7], [title line], [`: ZQ TABLE FACE NUMBER`],
    [8], [number of the face of this link (1 = east, 2 = north, 3 = west, 4 = south)], [`2`],
    [9], [title line], [`: ZQ TABLE OPERATION HOUR`],
    [10], [operation hour H (whole number)], [`12`],
    [11], [title line], [`: ZQ TABLE NUMBER OF ROWS`],
    [12], [number of rows], [`4001`],
    [13], [title line], [` ZQ TABLE1 Crummock`],
    [14], [headings of the columns], [`Z ZQ>96.00 ZQ>98.10 ZQ>98.50 ZQ>98.56`],
    [15 ff.], [rows: water level (metres above datum), and the discharge (m#super[3]/s) for each ZQ column], [`96.000 0.000 0.000 0.000 0.000`],
  ),
) <tab-zq-lines>

- The heading of each discharge column gives the water level above which the column is used, e.g. `ZQ>98.10`. A heading can have up to 32 characters, the whole line up to 256.
- Water levels and headings must be in ascending order (error 1074).
- The table must cover all water levels. If the level rises above the last row, the program stops with error 1074.
- Once a day the program selects the last column whose heading is below the current water level, and uses it until the next day. Until the first selection it uses the first ZQ column.
- The discharge is taken from the first row whose level is not below the current water level. There is no interpolation between rows, so the steps between them should be small.
- The tables are printed to the file `output_readZQTable.txt` in the current directory, so that they can be checked.

#code-warning(source: "ZQmod.f90, get_ZQTable_value", title: [Take care])[
  The operation hour is not the hour of the day. The column is selected when 24 − H hours of each day of the simulation have passed, counted from its start. For a simulation that starts at midnight, H = 0 stands for midnight and H = 12 for noon, but H = 6 for 18:00.
]

#changelog(
  ("cd2002e", "2026-12-23", [Level above the last row, or levels not in ascending order: error 1074; −999 is no longer used. Longer headings]),
)

=== Water table points (unit 52) <sec-water-table-points>

This file lists elements for which the depth of the water table below ground (m) is written to the file _output_CATCHMENT-NAME_water_table_depth.csv_.
Negative values are the depth of surface water.
The first line is a title.
The second line has a word without spaces (e.g. `Number_of_points`) and the number of elements.
Each further line has one element number.
