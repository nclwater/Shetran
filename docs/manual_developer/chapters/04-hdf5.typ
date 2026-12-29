#import "../../manual_common/boxes.typ": changelog, code-warning, long-table
#import "../../manual_common/links.typ": manual-ref

= Structure of the HDF5 Output File <ch-hdf5>

This chapter describes the structure of the HDF5 output file for those who write programs that read it. #manual-ref("user", "ch-results") explains how to view the file, and #manual-ref("user", "sec-output-specification") how to select its contents with the visualisation plan.

The name of the file is given under number 50 of the rundata file and usually ends with `_shegraph.h5`. The file is written by the modules in `src/visualisation`. The FORD pages for this chapter are those of the modules `visualisation_hdf5`, `visualisation_metadata`, `visualisation_structure` and `visualisation_interface_centre`.

== Groups

#figure(
  table(columns: (5.6cm, 1fr, 4.6cm), align: (center, left, left),
    table.header([Group], [Contents], [Created]),
    [`CONSTANTS`], [data that do not change with time], [always],
    [`VARIABLES`], [data that change with time], [always],
    [`CATCHMENT_MAPS`], [map as an image], [when `surf_elv` is written],
    [`CATCHMENT_SPREADSHEETS`], [enlarged map of integers], [when `number` is written],
  ),
  caption: [Groups at the top level],
) <tab-hdf5-groups>

In normal simulations all four groups are present, because SHETRAN always writes the constants `surf_elv` and `number`.

=== `CONSTANTS`

The group contains one dataset for each constant (@tab-hdf5-constants). The name of the dataset is the name of the constant, for example `surf_elv`. There are no subgroups.

=== `VARIABLES`

The group contains one subgroup for each item in the visualisation plan. The name of the subgroup consists of

- the number of the item in the visualisation plan, with a width of 3 characters, i.e. with leading spaces,
- a space and the name of the variable (@tab-hdf5-variables),
- for some variables, the number of the sediment fraction or of the contaminant.

For example, `  8 s_dis 3` is item 8, the sediment discharge of fraction 3.

Each subgroup contains two datasets:

/ `time`: the times, as a one-dimensional array of real numbers that grows during the simulation. The attribute `units` is `hours`.
/ `value`: the values, as real numbers or integers. One dimension is the time, which grows during the simulation. The others are fixed (@sec-hdf5-dimensions).

=== `CATCHMENT_MAPS`

The group contains the dataset `SV<version>_elevation`, e.g. `SV4_elevation`, and its colour palette `palette1`. The dataset is an indexed image with the attributes `CLASS` = `IMAGE`, `IMAGE_VERSION` = `1.2`, `IMAGE_SUBCLASS` = `IMAGE_INDEXED` and `PALETTE`, a reference to `palette1`.

=== `CATCHMENT_SPREADSHEETS`

The group contains the dataset `SV<version>_numbering`, e.g. `SV4_numbering`, with the attributes `title` and `magnification`.

== Attributes

The datasets in `CONSTANTS` and the datasets `value` in `VARIABLES` have the attributes of @tab-hdf5-attributes.

#figure(
  table(columns: (4.4cm, 1fr), align: left,
    table.header([Attribute], [Contents]),
    table.cell(colspan: 2)[*Always present*],
    [`title`], [title (text)],
    [`units`], [unit (text)],
    [`basis`], [basis of the item in the visualisation plan (text)],
    [`scope`], [scope of the item (text)],
    [`names of dimensions`], [names of the dimensions (array of texts)],
    [`database type`], [type code (one character), @tab-hdf5-types],
    table.cell(colspan: 2)[*Only if the dimension exists*],
    [`time`], [the note `has its own dataset`],
    [`column limits`], [first and last column (2 integers)],
    [`row limits`], [first and last row (2 integers)],
    [`element nos.`], [table of integers with one row for each element: index in the list, and element number],
    [`element types`], [names of the element types (array of texts)],
    [`extra`], [names of the entries of the extra dimension (array of texts)],
  ),
  caption: [Attributes of the datasets],
) <tab-hdf5-attributes>

== Dimensions <sec-hdf5-dimensions>

The dimensions have a fixed order. Which of them are present depends on the item (@tab-hdf5-dimensions).
The table gives the order as it is seen in the file with `h5dump`, HDFView or `h5py` in Python. For example, `theta` in a grid with 29 rows, 20 columns, 10 layers and 53 times has the shape (29, 20, 10, 53). The attribute `names of dimensions` has the same order.

Fortran stores arrays the other way round. A program that uses the Fortran interface of HDF5 therefore sees the dimensions in the opposite order, with the time first, while the attribute remains the same.

#figure(
  table(columns: (1.4cm, 3.8cm, 1fr), align: (center, center, left),
    table.header([Order], [Name], [Present]),
    [1], [`row`], [for a grid],
    [2], [`column` or `el-lst`], [column for a grid, index in the list for a list of elements],
    [3], [`el_typ`], [if the item has more than one element type],
    [4], [`layer`], [if the item varies with the layer],
    [5], [`extra`], [if the extra dimension has more than one entry],
    [6], [`time`], [for variables, not for constants],
  ),
  caption: [Dimensions of the datasets],
) <tab-hdf5-dimensions>

A dimension with only one entry for `extra` or `el_typ` is left out.

The shape depends not only on the variable but also on the BASIS in the visualisation plan:

/ `grid_as_grid`: a series of two-dimensional grids, with the additional dimensions for layer, extra and element type
/ `grid_as_list`, `list_as_list`: a series of values for a list of elements

== Type codes

The attribute `database type` is one of the codes in @tab-hdf5-types. The elements in the table are those of items with the basis `grid_as_grid`.
For lists (`grid_as_list` and `list_as_list`) the code of the variables is always `M`, for example also for the discharge of a list of rivers. The kind of the elements is then given by the attribute `scope`.

#figure(
  table(columns: (1.4cm, 2.2cm, 1fr, 2.8cm), align: (center, center, left, center),
    table.header([Code], [Numbers], [Elements], [Element types]),
    [`B`], [real], [banks], [4],
    [`E`], [integer], [banks], [4],
    [`L`], [real], [rivers], [4],
    [`F`], [integer], [rivers], [4],
    [`M`], [real], [grid squares], [1],
    [`I`], [integer], [grid squares], [1],
    [`G`], [real], [grid squares, banks and rivers], [9],
    [`N`], [integer], [grid squares, banks and rivers], [9],
  ),
  caption: [Type codes],
) <tab-hdf5-types>

The names of the element types are

- for 1 type: square
- for 4 types: N-bank, E-bank, S-bank, W-bank, or N-link, E-link, S-link, W-link
- for 9 types: square, then the four banks, then the four links

== Extra dimensions

#figure(
  table(columns: (3cm, 6cm), align: (center, left),
    table.header([Value], [Names of the entries]),
    [`-`], [none],
    [`faces`], [North, East, South, West],
    [`left_right`], [left, right],
    [`X_Y`], [x, y],
  ),
  caption: [Values of EXTRA_DIMENSIONS],
) <tab-hdf5-extra>

== Constants and variables

@tab-hdf5-constants and @tab-hdf5-variables list everything that is registered in `visualisation_interface_centre`. All constants are always written. The variables are selected with the visualisation plan.
Some of the variables are registered but not implemented. If the visualisation plan contains one of these, SHETRAN stops with an error.

The tables show the units in the usual notation. In the file they are plain text, e.g. `deg C`, `m3/s`, `m3/m3`, `kg/m2/s` and `m2`. The titles of the relative concentrations begin with `Rel. conc.` in the file.

#code-warning(source: "visualisation_interface_left.f90, SNOW_DEP")[The depth of the snowpack, `snow_dep`, is written in millimetres of snow. The attribute `units` in the file says `m`, which is wrong.]

#figure(
  table(columns: (1.1cm, 2cm, 1fr, 1.4cm, 1.8cm, 2cm), align: (center, center, left, center, center, center),
    table.header([No.], [Name], [Title], [Unit], [Extra], [Varies with]),
    [−7], [`spatial1`], [Spatial1 (not used)], [-], [-], [-],
    [−6], [`soil_typ`], [Soil type], [-], [-], [layer],
    [−5], [`surf_elv`], [Elevation of surface], [m], [-], [-],
    [−4], [`vert_thk`], [Cell vertical thickness], [m], [-], [layer],
    [−3], [`r_span`], [Radial spans, measured along radial from grid square centroid], [m], [`faces`], [-],
    [−2], [`number`], [Index number], [-], [-], [-],
    [−1], [`centroid`], [Coordinates of cell centroid], [m], [`X_Y`], [-],
    [0], [`grid_dxy`], [Grid thicknesses], [m], [`X_Y`], [-],
  ),
  caption: [Constants],
) <tab-hdf5-constants>

#long-table[
#figure(
  table(columns: (1.1cm, 2cm, 1fr, 2.2cm, 2.1cm, 2.3cm, 2.6cm), align: (center, center, left, center, center, center, center),
    table.header([No.], [Name], [Title], [Unit], [Extra], [Varies with], [Implemented]),
    [1], [`net_rain`], [Net rainfall], [#box[mm/hour]], [-], [-], [yes],
    [2], [`pot_evap`], [Potential Evapotranspiration], [#box[mm/hour]], [-], [-], [yes],
    [3], [`trnsp`], [Transpiration], [#box[mm/hour]], [-], [-], [yes],
    [4], [`srf_evap`], [Evaporation from soil surface], [#box[mm/hour]], [-], [-], [yes],
    [5], [`int_evap`], [Evaporation from intercepted storage], [#box[mm/hour]], [-], [-], [yes],
    [6], [`drainage`], [Drainage from intercepted storage], [#box[mm/hour]], [-], [-], [yes],
    [7], [`can_stor`], [Canopy storage], [mm], [-], [-], [yes],
    [8], [`infilt`], [Infiltration], [#box[mm/hour]], [-], [-], [no],
    [9], [`v_flow`], [Vertical flows], [m/s], [-], [layer], [yes],
    [10], [`snow_dep`], [Snow pack depth], [mm (in the file: m)], [-], [-], [yes],
    [11], [`snow_tmp`], [Temperature of snow pack], [°C], [-], [-], [no],
    [12], [`ph_depth`], [Phreatic depth below surface], [m], [-], [-], [yes],
    [13], [`lat_flow`], [Lateral flows], [m#super[3]/s], [`faces`], [layer], [no],
    [14], [`ovr_flow`], [Overland flow], [m#super[3]/s], [`faces`], [-], [yes],
    [15], [`srf_dep`], [Surface water depth], [m], [-], [-], [yes],
    [16], [`recharge`], [Recharge], [m/s], [-], [layer], [no],
    [17], [`st_aq_fl`], [Stream-aquifer flow], [m#super[3]/s], [-], [-], [no],
    [18], [`sp_dis`], [Spring discharge], [m#super[3]/s], [-], [-], [no],
    [19], [`psi`], [Soil water potential], [m], [-], [layer], [yes],
    [20], [`theta`], [Soil water content], [m#super[3]/m#super[3]], [-], [layer], [yes],
    [21], [`s_t_dp`], [Total depth of sediment], [mm], [-], [-], [yes],
    [22], [`s_p_dp`], [Depth of sediment in particle size fraction], [mm], [-], [sediment], [no],
    [23], [`s_in_d`], [Sediment infiltration rate into deep bed layer], [kg/m#super[2]/s], [-], [sediment], [no],
    [24], [`s_if_s`], [Sediment infiltration rate into bed surface layer], [kg/m#super[2]/s], [-], [sediment], [no],
    [25], [`s_v_er`], [Rate of ground surface erosion], [mm/day], [-], [-], [yes],
    [26], [`s_l_er`], [Rate of lateral erosion of each stream bank], [m/s], [`left_right`], [-], [no],
    [27], [`s_dis`], [Sediment discharge rate], [kg/s], [`faces`], [sediment], [yes],
    [28], [`s_n_di`], [Net sediment discharge rate], [kg/s], [-], [sediment], [no],
    [29], [`s_dena`], [Density of sediments in the active layer], [-], [-], [sediment], [no],
    [30], [`s_conc`], [Concentration of sediment], [mg/l], [`faces`], [sediment], [no],
    [31], [`s_x_dp`], [Total cross-sectional area of net sed. deposition], [m#super[2]], [-], [-], [no],
    [32], [`c_c_dr`], [Relative concentration in soil dynamic region], [-], [-], [layer, contaminant], [yes],
    [33], [`c_c_ds`], [Relative concentration in soil dead-space], [-], [-], [layer, contaminant], [yes],
    [34], [`c_c_sw`], [Relative concentration in surface waters], [-], [-], [contaminant], [no],
    [35], [`c_c_sl`], [Relative concentration in stream bed surface layer], [-], [-], [contaminant], [no],
    [36], [`c_c_dl`], [Relative concentration in stream bed deep layer], [-], [-], [contaminant], [no],
    [37], [`c_c_bs`], [Relative concentration at base of columns], [-], [-], [contaminant], [no],
    [38], [`c_c_we`], [Relative concentration in well water], [-], [-], [contaminant], [no],
    [39], [`c_c_pp`], [Relative concentration in permanent plant material], [-], [-], [contaminant], [no],
    [40], [`c_c_tp`], [Relative concentration in non-permanent plant material], [-], [-], [contaminant], [no],
    [41], [`well_t_a`], [Total well abstraction rate], [m#super[3]/s], [-], [-], [no],
    [42], [`well_a_s`], [Well abstraction rate for well screen], [m#super[3]/s], [-], [layer], [no],
    [43], [`bal_err`], [Water mass balance error], [m], [-], [-], [yes],
    [44], [`sd_loss`], [Total soil loss], [mm], [-], [-], [no],
  ),
  caption: [Variables],
) <tab-hdf5-variables>
]

== Reading the file

- Do not assume a fixed number of dimensions. Read the attribute `names of dimensions` and the shape of the dataset.
- In the datasets `value` the time is the last dimension, but the first one in the Fortran interface of HDF5.
- The value −1 stands for missing data: grid squares outside the catchment or outside the mask of the item, and banks or links that do not exist. In some variables, such as `ph_depth`, −1 can also be a real value. The unused constant `spatial1` also contains the largest real number (about 3.4 · 10#super[38]).
- Use the attributes `basis`, `scope`, the limits, `element nos.`, `element types` and `extra` to reconstruct the geometry.
- The first time is not always 0. After a hotstart, the file starts at the time of the restart. The first record is then the state at this time, with flows of 0.
- Expect both grids and lists of elements.
- Expect the number of the sediment fraction or contaminant at the end of the names of some subgroups, and spaces at the start of all of them.

#changelog(
  ("8aa4982", "2026-12-23", [First record after a hotstart is the state at the restart]),
)
