#import "../../../manual_common/records.typ": *

== Further Input Files <sec-further-files>

The files in this section are optional.
Their names are given in the rundata file (@tab-file-units).

=== Maximum and minimum temperature (units 45 and 46) <sec-temperature-files>

#to-be-done These two files give the daily maximum and minimum air temperature (°C) for each meteorological station.
They are used together with the precipitation and potential evaporation files, if BMETAL = .TRUE. (#line-ref("ET2")).
The program uses the mean of the two values as the air temperature, for example for snowmelt.
Each file has a title line, followed by one line with NM values (#line-ref("FR29")) for every interval DTMET3 (#line-ref("ET4")).
If BMETDATES = .TRUE. (#line-ref("ET2")), each line starts with the date.
After the end of a file, 10 °C is used.

=== Extra discharge points (unit 47) <sec-extra-discharge>

#to-be-done This file lists channel links for which the discharge is written in addition to that at the outlet.
The values appear as extra columns in the file with the regular discharge (unit 41).
The first line is a title.
The second line has a word without spaces (e.g. `Number_of_points`) and the number of points.
Each further line has the element number of a link and the number of a face (1 = east, 2 = north, 3 = west, 4 = south).
Element numbers that are not links are ignored.

=== Reservoir and weir tables (unit 51) <sec-zq-file>

#to-be-done This file is used by the reservoir module (ZQ).
It sets the discharge through one face of a channel link from a table of water level and discharge, for example at the outlet of a reservoir with sluices.
The file starts with a title line and the number of tables.
Each table then has, each after a title line: the table number, the element number of the link, the number of the face, the hour of the day at which the sluices are operated, and the number of rows.
After one more title line come the column headings and the rows of the table:

```
Z ZQ>96.00 ZQ>98.10 ZQ>98.50 ZQ>98.56
96.000 0.000 0.000 0.000 0.000
96.001 0.000 0.000 0.000 0.000
...
```

The first column is the water level (metres above datum) and the others are discharges (m#super[3]/s).
At the operation hour of each day, the program selects the last column whose heading is below the current water level, and uses it until the next day.
Water levels and column headings must be in ascending order.
There is no interpolation between rows.

=== Water table points (unit 52) <sec-water-table-points>

#to-be-done This file lists elements for which the depth of the water table below ground (m) is written to the file _output_CATCHMENT-NAME_water_table_depth.csv_.
Negative values are the depth of surface water.
The first line is a title.
The second line has a word without spaces (e.g. `Number_of_points`) and the number of elements.
Each further line has one element number.
