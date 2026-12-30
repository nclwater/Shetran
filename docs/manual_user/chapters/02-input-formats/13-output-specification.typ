#import "../../../manual_common/records.typ": *

== Specification of Output Data <sec-output-specification>

The _visualisation_plan.txt_ file is used to specify what output is produced by SHETRAN.
An example of a file can be seen below

#figure(
  kind: image,
  caption: [Example visualisation plan],
  listing(read("../../figures/visualisation-plan-example.txt")),
) <fig-plan-example>

When a _visualisation_plan.txt_ file is read, its values are echoed in the file _check_visualisation_plan.txt_, the name of which is set in the rundata file (unit 49, @tab-file-units).
A _visualisation_plan.txt_ file is an ASCII file containing lines of information.
The plan lists items, each of which causes a pair of _time_ and _value_ datasets to be created in a _shegraph.h5_ file.
There can be any number of items.
The following special characters seen in @tab-plan-characters can be used in _visualisation_plan.txt_.
The special lines seen in @tab-plan-lines should be used

#figure(
  caption: [Special characters that can be used in visualisation_plan.txt],
  table(
    columns: (auto, auto),
    align: (center + horizon, left + horizon),
    table.header[Character][Meaning],
    [`!`], [ignore the rest of this line],
    [`:`], [line break],
    [`=`], [is off or does not exist],
    [`.`], [is off (applies in masks only)],
  ),
) <tab-plan-characters>

#figure(
  caption: [Special lines that can be used in visualisation_plan.txt],
  table(
    columns: (auto, 1fr),
    align: left + horizon,
    table.header[Line][Meaning],
    [`'visualisation plan'`], [*Essential* first line in every _visualisation_plan.txt_ file (the quotes are optional)],
    [`diag`], [*Optional* second line. It causes extra information to be output to the echo file, to help in diagnosing any problems that SV4 has in reading and interpreting the _visualisation_plan.txt_ file.],
    [`item`], [Introduces lines which define an item.],
    [`list`], [Introduces lines which define a list of SV4 elements.],
    [`mask`], [Introduces lines which define a rectangular grid mask.],
    [`time`], [Introduces lines which define a timing pattern for recording data.],
    [`kill`], [*Optional* second last line. This stops the run after the _visualisation_plan.txt_ file has been read and processed, but before the start of the first simulation timestep. It is useful when creating and editing a _visualisation_plan.txt_ file],
    [`stop`], [*Essential* last line in every _visualisation_plan.txt_ file.],
  ),
) <tab-plan-lines>

The following are rules for writing items:

- Tab characters are not allowed anywhere in the file
- Each item must start with "item" and end with "ENDITEM"
- Only one property (e.g. NAME) can appear on a line
- The value of a property is specified by ^_value_, where _value_ is the value assigned to the property
- The properties can be entered in any order
- SEDIMENT_NO and CONTAMINANT_NO must be left out for variables without an 'S' or 'C' in @fig-output-items
- Missing properties take the default values (@tab-plan-properties)
- The entry "as_above" clones the properties from the previous item.
  NAME and NUMBER are not cloned if they come before this entry.
  Any properties specified after an "as above" entry take precedence over the cloned values, but do not affect the properties of the previous item.

#[
#show figure.where(kind: table): set block(breakable: true)
#figure(
  caption: [Properties for items in _visualisation_plan.txt_],
  table(
    columns: (auto, 1.7cm, 1fr, 2.7cm),
    align: (center + horizon, center + horizon, left + horizon, center + horizon),
    table.header[Property][Format][Comments and _Allowable Values (in bold italics)_][Default Value],
    [BASIS], [word], [*_grid_as_grid_* - a grid has been entered and should be used \
      *_grid_as_list_* - a grid has been entered and should be used to create a list that holds all the elements in the grid \
      *_list_as_list_* - a list has been entered and should be used], [*_grid_as_grid_*],
    [CONTAMINANT_NO], [integer], [A simulation can have several contaminants, numbered 1,2,3, ... It is a limitation of the output that data for only one contaminant is recorded per item. The contaminant number must be specified when a variable with 'C' against its name in @fig-output-items is specified in an item.], [0],
    [EXTRA_DIMENSIONS], [word], [Can be left out: the program always uses the value of the variable (@fig-output-items) \
      *-*: 0 values \
      *_left_right_*: 2 values \
      *_faces_*: 4 values in compass order: N, E, S, W \
      *_X_Y_*: 2 values], [*-*],
    [GRID_OR_LIST_NO], [integer], [If, say, the basis is grid_as_grid and grid_or_list_no is set at 17, the file should contain a mask numbered 17 and this mask will be used.], [0],
    [LAYERS], [pair of integers], [Gives limits (in any order) of range of SV4 layer numbers - if layer numbers are not relevant for the variable, the layer numbers should be left at the default values.], [0 0],
    [NAME], [word], [variable name (@fig-output-items)], [null string],
    [NUMBER], [integer], [it is sensible (but not essential) to number the first item as 1, the second item as 2, etc.], [0],
    [SCOPE], [word], [*_all_*: i.e. squares, banks and rivers \
      *_squares_*: squares only \
      *_banks_*: banks only \
      *_rivers_*: rivers only], [*_all_*],
    [SEDIMENT_NO], [integer], [Sediment fraction number. Sediment is simulated as a set of fractions, numbered 1,2,3, ... It is a limitation of the output that data for only one fraction is recorded per item. The sediment number must be specified when a variable with 'S' against its name in @fig-output-items is specified in an item. Sediment variables in @fig-output-items which do not have 'S' against their name apply to the total sediment (i.e. all fractions combined).], [0],
    [TIMES], [integer], [If, say, times is set at 9, the file should contain a set of times numbered 9, and this set will be used to control when data are recorded to the item's _time_ and _value_ datasets.], [0],
  ),
) <tab-plan-properties>
]

As an aid when creating and editing _visualisation_plan.txt_ files, a full list of the constants and variables recognised by SV4 is automatically written to the echo file (i.e. _check_visualisation_plan.txt_). @fig-output-items has been copied from an echo file. The snow depth (`snow_dep`) is in mm. Versions before December 2026 write the unit m, but the values are in mm as well.
The constants are recorded automatically, every time SV4 is run.
The variables to be recorded must be specified in the items in the _visualisation_plan.txt_ file.

#figure(
  kind: image,
  caption: [Constants and variables recognised for SHETRAN output],
  listing(read("../../figures/output-constants-and-variables.txt")),
) <fig-output-items>

Against some of the names there are characters which show that there is variation with contaminant number (character C), elevation (E), or sediment number (S).
Next there are the units and extra dimensions, and finally the full title as it appears when the data is displayed.

Lists, masks and time sets can be entered in any order.

A mask is a logical array which covers a rectangular region of the catchment's SV4 grid (a mask may cover the whole grid).
It shows which grid squares in the region are to be switched on for data recording.
The rectangular region for a mask is specified by its lowest and highest row and column numbers.
All characters except '=' and '.' represent on.
For example, in @fig-plan-example, row 13 of mask 8 is `==11p...111111===`, so for this row of the catchment's grid, data will be recorded only for the 9 grid squares marked with the characters '1' or 'p'.

A list is simply a list of SHETRAN element numbers.

Full sets of lists and masks, including lists generated from masks for use when the basis is grid_as_list, is given in the echo file (unit 49, @tab-file-units).

Time sets comprise any number of pairs of timesteps and end times.
To give an example, the pairs 1 12 and 2 24 specify that data should be recorded every hour for 12 hours and then every second hour for the rest of the first day.
