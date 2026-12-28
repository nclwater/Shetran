#import "../../manual_common/records.typ": line-ref

= SHETRAN Results <ch-results>

== Introduction <sec-results-introduction>

During a simulation, SHETRAN records selected simulation results to an HDF5 file (Hierarchical Data Format 5 file) called _shegraph.h5_.
SHEGRAPH HDF5 files are self-contained and include all the information required to analyse and visualise the data they contain.
The HDF5 file is written in a compressed form.

ASCII data files are also written during or at the end of the simulation.

- Discharge at the outlet at regular intervals (set in line #line-ref("FR53"), default 24 hours)
- Daily mass balance data averaged over the entire catchment
- Phreatic surface levels and head data for each finite difference cell at the end of the simulation.
  This can be used for hot start data by copying the data to a vsi file, adding a line to the rundata file and changing INITYP in #line-ref("VS03") in the vsd file.
- Discharge at the outlet every timestep
- Sediment discharge (all sediment, and fine sediment) and the relative concentration of the first contaminant at the outlet at the same regular intervals, if these components are used
- Water table depth at selected elements, if these are given in the file with unit number 52 (@tab-file-units)

The main advantage of HDF5 is that it is an open and widely-used format, so there are dozens of applications which can open HDF5 files and display, edit and plot the data they contain.
Some of these applications are free to obtain and use, such as the Windows java-based application HDFView (available from http://www.hdfgroup.org/hdf-java-html/hdfview/) and it is assumed that HDFView is being used. *Note that HDFView comes with a built-in electronic manual which describes its full capabilities.*

Constants describing the catchment (e.g. ground surface elevation and the SV4 element numbering system) are automatically recorded in the HDF5 file.
What else is recorded is controlled by a file called _visualisation_plan.txt_ (see @sec-output-specification) which the user must write.
This specifies the items to be recorded, when they are to be recorded, and for which locations in the catchment.
Locations can be specified as the catchment grid, rectangular sections of the grid, or lists of SV4 element numbers.
It can also be specified that a list be created to contain all the elements in a grid section.
For each item, a limited scope can be specified, to limit the recording to gridsquares, streambanks or river sections.
The frequency of recording can vary through time, following complex patterns specified using pairs of time steps and end times.

== Catchment_Maps and Catchment_Spreadsheets <sec-catchment-map>

There are four parent directories: CATCHMENT_MAPS, CATCHMENT_SPREADSHEETS, CONSTANTS and VARIABLES in a shegraph.h5 file.

Double-clicking on _Catchment_maps_ brings up the _SV4_elevation_ heading.
Right clicking on the name and selecting _open as_ from the drop-down menu brings up a map of the elevations.

Double-clicking on _Catchment_spreadsheets_ brings up the _SV4_numbering_ heading.
Right clicking on the name and selecting _open as_ from the drop-down menu brings up a _Dataset Selection_ window.
The main choice to be made is then whether to view the data on a spreadsheet or as a 2-dimensional plot (clicking either the _spreadsheet_ or _image_ button).
Select the _image_ button and a _Rainbow_ palette and a Figure similar to #ref(<fig-catchment-map>, supplement: none) should be visible.
In the Image window selecting _image_ and _show_value_ from the drop down menu enables the SHETRAN element number to be seen using the mouse.

#figure(
  image("../figures/hdfview-catchment-map-numbering.png", width: 100%),
  caption: [Shegraph.h5 file showing the _SV4_numbering_ in _Catchment_Map_],
) <fig-catchment-map>

== Constants <sec-constants>

Constants are recorded for the data in @tab-constants.
Each grid square can have associated with it a bank element on each side and a channel link on each side.
So element type 1 is the grid square, types 2, 3, 4 and 5 are the banks on the north, east, south and west sides and types 6, 7, 8 and 9 are the river links on the north, east, south and west sides. *Note*, the difference between this and the faces in SHETRAN input files that are ordered east, north, west and south.

#figure(
  caption: [Constants recorded in shegraph.h5 file],
  table(
    columns: (auto, 1fr),
    align: left + horizon,
    table.header[Data Item][Meaning],
    [centroid], [Grid coordinate. i.e distance (m) of the centre of the grid square from the top-left of the catchment],
    [grid_dxy], [Grid size (m) in the x and y direction],
    [number], [SHETRAN element number],
    [r_span], [Length of grid square (m) from the grid centroid to the edge of the grid square. Takes into account link and bank elements],
    [soil_typ], [Soil type in each cell],
    [spatial1], [Not used; contains no data],
    [surf_elv], [Ground surface elevation],
    [vert_thk], [Vertical height of each cell],
  ),
) <tab-constants>

The Constant _number_ has been selected in @fig-element-numbers (by double-clicking), and the first two dimensions of this set can be seen in the table in the inset window.
Each dataset has general properties.
Right-clicking on the _number_ dataset and selecting _show properties_ brings up the _Properties_ window (@fig-number-properties).
The _number_ dataset is three-dimensional with an extent 29x17x9.
The dataset in the figure has been compressed to level 9; the current version uses level 6.
Chunking is to do with the way the data are stored, for efficiency of storage and retrieval.
The three dimensions are defined by the dataset's attributes (to see these, click the _attributes_ tab on the _Properties_ window).

#figure(
  image("../figures/hdfview-element-numbers.png", width: 100%),
  caption: [Shegraph.h5 file showing SHETRAN element numbers],
) <fig-element-numbers>

#figure(
  image("../figures/hdfview-number-general-properties.png", width: 70%),
  caption: [General properties for dataset _number_],
) <fig-number-properties>

@fig-number-attributes shows the attributes for dataset _number_.
The _Value_ entry (column 2) for _element types_ has been clicked so that its full contents are shown in the large box (squares are SV4 elements which are not banks and not river links).
The first two dimensions in the dataset are for the location in the catchment's grid and the third is for the element type.
To give an example, the value at location 1,3,5 in the dataset will be for the west bank (because element type 5 is W-bank) for the gridsquare at row 1 and column 3 in the catchment's grid.
Had, for example, the dataset been for a grid section, with, say, row and column limits of 4 29 and 5 17, then the value at location 1,3,5 would have been for the west bank for row 4 and column 7 in the catchment's grid.
Datasets for grids can have up to 6 dimensions and these can be seen in @tab-dimensions.
For lists, the maximum number of dimensions is 4: Element-list, Layer, Extra, and Time.

#figure(
  image("../figures/hdfview-number-attributes.png", width: 80%),
  caption: [Attributes for dataset _number_],
) <fig-number-attributes>

#figure(
  caption: [Data Types (dimensions) that can be recorded for grid datasets],
  table(
    columns: (auto, 1fr),
    align: left + horizon,
    table.header[Dimension][Meaning],
    [Row], [By convention, HDF5 rows are numbered top to bottom (i.e. North to South), starting at 1.],
    [Column], [Columns are numbered left to right (i.e. West to East), starting at 1.],
    [Element type], [This is relevant only if the scope is banks, rivers or all, in which cases it will, respectively, have extent 4, 4, or 9 (the 9 types are listed in @fig-number-attributes).],
    [Layer], [Subsurface layer. The layers correspond to the layers of subsurface finite-difference cells in SV4. Layer 1 corresponds to the topmost finite-difference cells, layer 2 the second topmost finite-difference cells, and so on. Limits 3 24, for example, therefore specify the inclusive range from the third topmost cells to the 24th topmost cells. Limits specified backwards, e.g. 24 3, will automatically be reversed when read. It can be useful to study the constants _vert_thk_ (vertical thickness) and _soil_typ_ (soil type) when creating a visualisation_plan.txt file. Whenever a simulation is run (even a preliminary simulation where the _visualisation_plan.txt_ file contains only the lines _'visualisation plan'_ and _'stop'_) these constants are automatically recorded for the entire extent of the finite-difference mesh, including any dummy layers of cells that SV4 add to the base of the mesh for computational purposes.],
    [Extra], [Extra dimensions. The available options can be seen in @tab-plan-properties.],
    [Time], [Time has its own dataset and attributes. The _time_ and _value_ datasets are related in that the 29th, say, element in the time dimension of a _value_ dataset applies at the time given in the 29th element of the corresponding _time_ dataset.],
  ),
) <tab-dimensions>

== Variables <sec-variables>

There can be several datasets for the same variable, so the VARIABLES datasets are labelled with both the variable name (e.g. psi) and the item number specified by the user in the _visualisation_plan.txt_ file.
Dataset _2 psi_ (@fig-psi-datasets) is for:

- Three by three SV4 grid (dimensions 0 and 1)
- layers 55 to 25 (dimension 2)
- 33 times (dimension 3)

#figure(
  image("../figures/hdfview-psi-time-and-attributes.png", width: 100%),
  caption: [Dataset for _time_ and attributes for _value_, both for item _2 psi_],
) <fig-psi-datasets>

For some contaminant and sediment variables, data are recorded for only one contaminant or one sediment fraction, so the contaminant or sediment fraction number is included at the end of the label for the corresponding VARIABLES dataset.
For example in @fig-psi-datasets, item 8 is for sediment fraction 3 for the sediment variable s_dis.

Double-clicking on a dataset's name brings up a spreadsheet showing the first two dimensions of the dataset.
What is more useful is to right click on the name and select _open as_ from the drop-down menu.
This brings up a _Dataset Selection_ window (@fig-psi-line-plot).
The main choice to be made is then whether to view the data on a spreadsheet or as a 2-dimensional plot (click either the _spreadsheet_ or _image_ button).
Both the spreadsheet and plot are 2-dimensional, so can only show a 2-dimensional slice through the dataset (e.g. for a 6-dimensional set it could, for example, show the slice for dimensions 3 and 5, with the values for all the other dimensions remaining constant).
The selected dimensions run along the height (vertical) and width (horizontal) edges of the spreadsheet or image.

In @fig-psi-line-plot, dimension 0 is for the vertical part of the three by three grid and this is shown as the height in the spreadsheet, dimension 3 is the time and this is shown as the width.
The depth can also be specified.
This works like a stack of paper.
For example, in @fig-psi-line-plot the depth has been set at dimension 2 (this is for the layer number) and there are data for 31 layers, so there are 31 sheets of paper in the stack.
Each sheet of paper shows a spreadsheet or image, but each sheet is for a different layer.
These pages can be leafed through using the arrows on the spreadsheet's or image's toolbar.
In @fig-psi-line-plot there is data for dimension 1, which is the horizontal part of the three by three grid.
The constant values for this dimension can be set by clicking _more_ in the _Dataset Selection_ window.

#figure(
  image("../figures/hdfview-psi-line-plot.png", width: 100%),
  caption: [A 1-D plot for dataset _2 psi_ in a _Lineplot_ window],
) <fig-psi-line-plot>

For @fig-psi-line-plot, the spreadsheet option was selected and the spreadsheet which appeared is shown in the _TableView_ window.
Alongside the arrows on the toolbar in this window there is a graph icon.
The 1-dimensional plot in the _Lineplot_ window was created by selecting columns 1-3 in _TableView_ and clicking this icon.
Several rows or columns can be selected for a single lineplot.
Also on the toolbar there is the word _Table_, clicking on this brings up a menu for various tasks such as saving selected table values to an ASCII file.

@fig-theta-image shows a 2-dimensional plot in an _ImageView_ window (make sure that _image_ is selected in the _Data Selection_ window if you want an image and not a spreadsheet).
Several options, including options for contouring, colour palettes and animation, can be accessed by clicking on the word _image_ on the toolbar in the _ImageView_ window.
The image size in HDFView depends on the size of the dataset (a big set gives a big image).
Magnification in HDFView has a limited range (x0.125 to x8), which is a bit annoying when looking at a small set, as it gives a small image even when x8 is used. *Note*, that this has nothing to do with the HDF5 files. _Catchment_map_ has a simple form of magnification, so that a big image is seen in HDFView.
Further datasets could be added in a similar manner.

#figure(
  image("../figures/hdfview-theta-image-view.png", width: 100%),
  caption: [A 2-D plot for dataset _theta_ in an _ImageView_ window],
) <fig-theta-image>
