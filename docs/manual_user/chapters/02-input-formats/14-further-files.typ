#import "../../../manual_common/boxes.typ": changelog, long-table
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

=== ZQ connections (unit 51) <sec-zq-file>

A ZQ connection sets the discharge between two channel links from tables of water level and discharge, for example at the outlet of a lake or at a weir.
A gate can change between several tables during the simulation.
For the steps to set up such a model see #manual-ref("setup", "ch-reservoirs"), for the method #manual-ref("theory", "ch-reservoir").

There are two kinds of files:

- one *connection file* (unit 51) with all connections. Its name must end with `.yaml` or `.yml`;
- one *table file* for each state of a gate, named in the connection file.

All files are checked before the simulation starts. The program lists all errors it finds in the PRI file and then stops (errors 1083 to 1085).
Errors in the files themselves are listed first; when there are none, the values are compared with the model.

==== Table file <sec-zq-table>

```
# Loweswater, outlet open
2 3
          120.900  121.000  125.000
 119.400    0.000    4.000    4.000
 120.900    0.000    4.000    4.000
```

#figure(
  caption: [Contents of a table file],
  table(
    columns: (3.2cm, 1fr),
    align: (left + horizon, left + horizon),
    table.header[Lines][Contents],
    [Comments], [any number of lines that begin with `#`, only at the top],
    [Size], [number of rows (at least 2) and number of columns (at least 2)],
    [Column headers], [water levels on the side the water comes from (metres above datum), strictly increasing. There is no entry above the row titles],
    [Each row], [row title: water level on the other side (metres above datum), strictly increasing. Then one discharge (m#super[3]/s) for each column],
  ),
) <tab-zq-table>

- The discharge is at least 0. It must not fall along a row or down a column; equal neighbours are permitted. The first column is 0.
- If the level on the other side has no influence, all rows are equal.
- The entries are separated by spaces. A tab is an error. Numbers have a decimal point. Empty lines are permitted only at the end.
- Between the entries, the discharge is interpolated linearly in both directions.
- Below the first column header, the discharge is 0. Below the first row title, the first row is used.
- Above the last column header or row title, the last two entries are continued as a straight line, with warning 1087 (once for each table).
  If the discharge could fall there with a rising level, the program gives warning 1087 at the start.

*Start of a table.* No water may leave an empty element. Therefore a table must not start below the bed of the links (error 1083), with a tolerance of 0.001 m:

#table(
  columns: (3cm, 1fr, 1fr),
  align: (left + horizon, left + horizon, left + horizon),
  table.header[`mode`][First column header][First row title],
  [`symmetric`], [at or above the higher one of the two beds], [at or above the higher one of the two beds],
  [`asymmetric`], [at or above the bed of the link the water comes from], [at or above the bed of the other link],
)

==== Connection file <sec-zq-connections>

The file is a list with one entry for each connection. Names of table files are relative to the folder of this file.

```
# Outlet that closes when the lake falls to its crest
- name: Loweswater
  source: 38
  target: 36
  mode: symmetric
  replace_existing: true
  type: controlled
  check:
    element: 38
    quantity: water_level
    daily_at: 12:00
  full_travel_s: 1800
  opening_order: increasing
  states:
    - opening: 0.0
      value: 119.40
      table: zq_tables/loweswater_closed.txt
    - opening: 1.0
      value: 120.90              # opens above this level
      value_return: 120.85       # closes at or below this level
      table: zq_tables/loweswater_open.txt
```

#long-table[
#figure(
  caption: [Fields of a connection],
  table(
    columns: (3.4cm, 2.6cm, 1fr),
    align: (left + horizon, left + horizon, left + horizon),
    table.header[Field][Required][Contents],
    [`name`], [yes], [name for messages and output; unique, at most 60 characters],
    [`source`, `target`], [yes], [element numbers of two channel links that have a common face. A discharge from the source to the target is positive],
    [`mode`], [yes], [`symmetric`: the same table for both directions. `asymmetric`: one definition in the block `forward` (source to target) and one in `reverse`],
    [`replace_existing`], [yes], [`true`: the table replaces the normal flow between the two links],
    [`type`], [no; default `uncontrolled`], [`uncontrolled`: one table. `controlled`: a gate with several states],
    [`table`], [if uncontrolled], [table file],
    [`check`], [if controlled], [what is checked, and when; see @tab-zq-check],
    [`full_travel_s`], [if controlled], [time for a change of the opening by 1 (s), at least 60],
    [`opening_order`], [if controlled], [`increasing` or `decreasing`: change of `opening` from state to state],
    [`states`], [if controlled], [list of at least two states; see @tab-zq-states],
  ),
) <tab-zq-fields>
]

With `mode: asymmetric`, the fields `table`, or `check` to `states`, are not directly in the entry but in both blocks. The two directions are independent gates:

```
- name: Weir with flap
  source: 37
  target: 39
  mode: asymmetric
  replace_existing: true
  forward:
    table: tables/out.txt
  reverse:
    table: tables/in.txt
```

#figure(
  caption: [Fields of `check`],
  table(
    columns: (2.6cm, 3.6cm, 1fr),
    align: (left + horizon, left + horizon, left + horizon),
    table.header[Field][Required][Contents],
    [`element`], [yes], [number of the element that is checked; any element of the model],
    [`quantity`], [yes], [`water_level` (metres above datum) or `discharge` (m#super[3]/s): the sum of all outflows through the four faces of the element in the last timestep],
    [`daily_at`], [this or `interval_s`], [time of the day, `HH:MM`],
    [`interval_s`], [this or `daily_at`], [time between two checks (s), a whole number. The first check is one interval after the start of the simulation],
  ),
) <tab-zq-check>

#figure(
  caption: [Fields of a state],
  table(
    columns: (2.6cm, 3.6cm, 1fr),
    align: (left + horizon, left + horizon, left + horizon),
    table.header[Field][Required][Contents],
    [`opening`], [yes], [opening of the gate, at least 0, e.g. 0 for closed and 1 for open. Strictly increasing or decreasing from state to state, as `opening_order` says],
    [`value`], [yes], [threshold of the checked quantity: above it, this state is selected. Strictly increasing from state to state],
    [`value_return`], [no; not in the first state], [threshold for the way back, not above `value`: the state is kept as long as the quantity is above this value. Strictly increasing. Default: `value` − 0.001 m for a water level, `value` − 0.000001 m#super[3]/s for a discharge],
    [`table`], [yes], [table file for this opening. For a closed gate a table with zeros],
  ),
) <tab-zq-states>

- *Check.* The last state whose threshold is below the checked quantity is selected; if there is none, the first state. The threshold is `value_return` for the state selected at the last check and those below it, and `value` for the others.
- *Movement.* The opening moves to that of the selected state in |change of the opening| · `full_travel_s`. In the meantime, the discharge is interpolated between the tables of the two neighbouring states. The timestep is shorter than `full_travel_s` as long as a gate moves.
- *Start.* The first state follows from the initial value and `value`, without a movement. A discharge counts as 0 at the start.
- *Times.* The time from the start of the simulation to the first daily check, and 24 hours, must be multiples of TMAX (#line-ref("FR21")). `interval_s` must be a multiple of TMAX or fit a whole number of times into it. Otherwise the program stops with error 1085. If `interval_s` is shorter than TMAX, TMAX is reduced for the whole simulation (warning 1085).
- *Back and forth.* If a gate reverses its movement 10 times in a row, each time at most 2 checks after the last, the program gives warning 1086 once.
- *Equal levels.* If the two levels differ by less than 0.005 m, the discharge falls linearly to 0.
- *Change of direction.* If the levels of `source` and `target` cross within a timestep, the flow back is limited, with `mode: asymmetric`, to the discharge of the table for this direction. So no water flows back if this table contains only zeros.

Not available yet: `mode: one_way`, `replace_existing: false`, and grid elements as `source` or `target`.

*Form of the file.* The file is written in YAML, but only a part of YAML is permitted:

#table(
  columns: (1fr, 1fr),
  align: (left + horizon, left + horizon),
  table.header[Permitted][Not permitted],
  [`key: value`, blocks with indented lines, lists with `- `], [lists and blocks in one line: `[1, 2]`, `{a: 1}`],
  [texts and numbers without quotes; numbers with a decimal point], [quotes, decimal commas],
  [indentation with spaces], [tabs in the indentation],
  [`true`, `false`], [`yes`, `no`, `on`, `off`],
  [comments: `#` at the start of a line or after a space], [anchors (`&`, `*`), texts over several lines, several documents],
)

A field that is unknown, occurs twice, or does not belong to the `mode` or `type` is an error. In file names, `/` can be used on all systems; upper and lower case must match.

==== Output and messages <sec-zq-output>

The file _output_CATCHMENT-NAME_zq_connections.csv_ has one line for each output time of the regular discharge (TOUTPUT).
For each connection it contains the water levels of source and target and the opening at this time (two for `asymmetric`), and the mean discharge since the previous line, positive from the source to the target.
Note that a line has the time of the end of its interval, whereas the file with the regular discharge (unit 41) has that of the start.

The PRI file contains a summary of all connections at the start, and for each gate the number of movements and the time it moved at the end.

#figure(
  caption: [Messages about ZQ connections],
  table(
    columns: (1.6cm, 2cm, 1fr),
    align: (center + horizon, left + horizon, left + horizon),
    table.header[Number][Type][Reason],
    [1080], [error], [the hotstart file belongs to a model with other connections],
    [1081], [warning], [the hotstart file has no openings, or openings that do not fit the states],
    [1083], [error], [the connection file does not have the format above, or does not fit the model],
    [1084], [error], [a table file cannot be read, or its values break a rule],
    [1085], [error], [the times of the checks do not fit TMAX],
    [1085], [warning], [TMAX was reduced to the time between two checks],
    [1086], [warning], [a gate goes back and forth; change its thresholds, `value_return` or the time between checks],
    [1087], [warning], [a water level is above the end of a table, or the discharge can fall there],
  ),
) <tab-zq-messages>

#changelog(
  ("2b3505b", "2026-12-30", [Connection file and table files replace the file with the reservoir and weir tables]),
  ("b4b1ba6", "2026-12-31", [The old file is no longer read: error 1083]),
)

=== Water table points (unit 52) <sec-water-table-points>

This file lists elements for which the depth of the water table below ground (m) is written to the file _output_CATCHMENT-NAME_water_table_depth.csv_.
Negative values are the depth of surface water.
The first line is a title.
The second line has a word without spaces (e.g. `Number_of_points`) and the number of elements.
Each further line has one element number.
