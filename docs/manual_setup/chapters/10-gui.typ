#import "../../manual_common/boxes.typ": old-program, source-note
#import "../../manual_common/links.typ": input-line, manual-ref
#let shot(name, width, caption) = figure(image("../figures/gui-" + name + ".png", width: width), caption: caption)
#let icon(name) = box(baseline: 20%, image("../figures/gui-" + name + ".png", height: 1.1em))

= Windows GUI (Version of 2012) <ch-gui>

#source-note(<shetran-windows-userguide>, <shetran-windows-example>, <shetran-dem-mask>)[]

#old-program[
  This chapter describes a graphical user interface (GUI) for SHETRAN from 2012 and steps in ArcView 9. These programs are not part of this repository, and they have not been tested with the present version of SHETRAN. For a new model use SHETRAN-Prepare (@ch-prepare).
  The names of menus, folders and output files are those of that time.
]

== Overview

The program works in three main stages:

+ The data are entered in the front-end, which writes an XML file.
+ The standard SHETRAN input files are created from the XML file.
+ A standard SHETRAN simulation is run.

In an optional fourth stage the output file (e.g. `lise-shegraph.h5`) is viewed in the free software HDFView.

== Data requirements <sec-gui-data>

All maps (DEM, mask, vegetation and soil) must be in the ASCII format that comes directly from ArcView or QGIS, with 6 header lines followed by the data. This is the start of the file `lise-dem.asc`, with the 6 header lines and the first columns of the first 5 lines of data:

```
ncols 23
nrows 32
xllcorner 724581.3455
yllcorner 9742444.756
cellsize 80
NODATA_value -9999
-9999 -9999 -9999 -9999 -9999 -9999 -9999 -9999 -9999 -9999 ...
-9999 1680 1766.358 1816.239 1868.035 -9999 -9999 -9999 -9999 -9999 ...
-9999 1781.698 1780.171 1809.461 1860.54 1903.851 1946.618 1991.715 2045.857 ...
-9999 1817.787 1867.599 1828.057 1857.411 1943.774 2008.037 2032.258 2037.915 ...
-9999 1861.126 1927.323 1915.684 1947.049 1995.333 2060.783 2113.351 2119.139 ...
```

The files must also have the right cell size, here 80 m. If the DEM has a finer resolution, e.g. 10 m, this cannot be changed in SHETRAN but must be done in ArcView.

#figure(
  table(columns: (4.5cm, 1fr, 3.6cm), align: (left, left, center),
    table.header([Type of data], [Restrictions], [Example data available]),
    table.cell(colspan: 3)[*Essential data*],
    [DEM], [≤ 50 by 50], [yes],
    [Mask], [same dimensions as DEM], [yes],
    [Precipitation], [], [yes],
    [Potential evaporation], [], [yes],
    table.cell(colspan: 3)[*Optional data*],
    [Vegetation map], [same dimensions as DEM, maximum category number ≤ 9], [yes],
    [Soil categories map], [same dimensions as DEM, maximum category number ≤ 9], [yes],
    [Discharge data], [], [yes],
  ),
  caption: [Data for the GUI],
) <tab-gui-data>

The example data are in the installation folder, e.g. `c:\program files\shetran\shetran`. Those for precipitation (`input_test_prd.txt`) are hourly values for 1 year, and those for potential evaporation (`input_test_epd.txt`) daily values for 1 year.

The front-end checks that the parameters are within the ranges of @tab-gui-ranges.

#figure(
  table(columns: (1fr, 2.1cm, 2.1cm, 4.6cm), align: (left, center, center, left),
    table.header([Parameter], [Minimum], [Maximum], [Other restrictions]),
    [Canopy storage capacity (mm)], [≥ 0], [], [],
    [Leaf area index], [≥ 0], [], [],
    [Maximum rooting depth (m)], [≥ 0], [≤ 20], [not checked against the soil depth, see below],
    [AE/PE ratio at field capacity], [≥ 0], [], [],
    [Number of layers for each soil category], [1], [3], [],
    [Soil depth at bottom of layer (m)], [≥ 0.3], [≤ 20], [\> layer above and \< layer below],
    [Saturated water content], [≥ 0.05], [≤ 1], [],
    [Residual water content], [≥ 0], [≤ 0.8], [\< saturated water content],
    [Saturated conductivity (m/day)], [\> 0], [], [],
    [van Genuchten $alpha$ (cm#super[−1])], [\> 0], [], [],
    [van Genuchten $n$], [≥ 1.2], [], [],
    [Strickler coefficient for overland flow (m#super[1/3] s#super[−1])], [\> 0], [], [],
    [Initial water table depth (m below ground)], [≥ 0], [], [],
    [Precipitation data: timestep (h)], [\> 0], [≤ 24], [],
    [Potential evaporation data: timestep (h)], [\> 0], [], [],
    [Grid squares accumulated before a river is produced], [≥ 2.0], [≤ 100], [],
    [Drop from grid elevation to channel depth elevation (m)], [≥ 2.0], [≤ 100], [],
  ),
  caption: [Ranges for the parameters],
) <tab-gui-ranges>

If the rooting depth is greater than the soil depth, SHETRAN does not crash. However, the roots below the bottom of the soil do not transpire, and the simulated evaporation is less than expected.

== Create DEM and mask with ArcView <sec-gui-dem>

This section describes how a catchment (watershed) is delineated with ArcView 9, and how the DEM and the mask for SHETRAN are created from it.

=== Data

Either the ASTER DEM with a resolution of 30 m or the SRTM DEM with 90 m can be used. The #link("http://asterweb.jpl.nasa.gov/gdem.asp")[ASTER data] are free to download and cover nearly the whole of the Earth's land surface. The #link("http://srtm.csi.cgiar.org/")[SRTM data] are free to download as well. Both seem to be available from the Digital Elevation section of the #link("http://earthexplorer.usgs.gov/")[Earth Explorer].

The data are in GeoTIFF format, which ArcMap (within the ArcView package) reads directly. They have geographic coordinates (latitude/longitude) and refer to the WGS84/EGM96 geoid. The grid of the ASTER data is 1 arcsecond, approximately 30 m.

The procedure is similar for other DEMs. For example, Digimap offers DEMs with grids of 10 m or 50 m in the British National Grid (_ordnance survey map collection → data download services → data download → OS land-form profile DTM_, 1:10,000 or 1:50,000). This needs an additional step to convert the NTF data to ASCII data, e.g. with the software Map Manager. Then add the data with the ArcToolbox of ArcMap: _Conversion Tools → To Raster → ASCII to Raster_.

=== Load the DEM in ArcMap

- To show the ArcToolbox, click on _Window → ArcToolbox_.
- In _File → Add data_ select the file, e.g. `ASTGTM_N54W003_dem.tif`.
- The range of the DEM is shown with a strange scale. Double-click on the dataset in _Layers_, click on _classified_ and then _OK_.
- If the catchment is on several datasets, add them all to ArcMap. Then go to _Data Management tools → Raster → Mosaic to New raster_ in the ArcToolbox:
  - Add all input rasters, e.g. `ASTGTM_N54W003_dem.tif` and `ASTGTM_N54W002_dem.tif`.
  - Choose a folder in _Output Location_.
  - Choose a name in _Raster dataset name with extension_. Leave the extension blank for a grid.

=== Convert to a projected coordinate system

The GeoTIFF data are in latitude/longitude. To convert them to a projected system, i.e. a national grid, go to _Data Management tools → Projections and Transformations → raster → Project raster_ in the ArcToolbox:

- Select the DEM of the previous step.
- In _Output coordinate system_ select the national grid (_Coordinate system → Select…_), e.g. _projected coordinate system → National grids → British National grid.prj_.
- As _resampling technique_ choose _bilinear_ or _cubic_.
- The output cell size is set automatically, here to 30.822 m. It can be set to the size for the catchment boundary and the SHETRAN files, e.g. 100 m. The next step is then not necessary.

The display at the bottom right of the screen still shows latitude/longitude. To change it, go to _View → Data frame properties_ and select a coordinate system, e.g. _predefined → projected coordinate system → National grids → British National grid.prj_.

=== Change the grid size

Go to _Spatial Analyst Tools → Generalisation → Aggregate_ and select the DEM with the new coordinate system. The _cell factor_ is the factor for the cell size, i.e. 3 to convert from 30 m to 90 m. The _aggregation technique_ should be _median_.

=== Clip the DEM

If the DEM covers too large an area, it may need clipping. In _Data Management tools → raster → clip_ select the DEM and the new rectangle.

=== Create the catchment

+ *Fill the sinks:* _Spatial analyst tools → hydrology → Fill_. The _z-limit_ is generally left blank but may have to be altered.
+ *Determine flow direction and accumulation:* _Spatial analyst tools → hydrology → Flow Direction_ and _Flow Accumulation_. The flow accumulation shows the location of the river channels.
+ *Create a shapefile with the pour point:*
  - In ArcCatalog create a new shapefile with _File → New → Shapefile_, and call it `pour-point`.
  - Add it to ArcMap with _File → Add Data → pour-point.shp_.
  - Make sure that the editor toolbox is open (right-click on the grey screen at the top and select _editor_).
  - Start editing with _editor → start editing_. Click on the picture of the pencil (_Sketch tool_), and then at the exit of the channel. This is the pour point, which can be seen in the layer of the flow accumulation. It determines the extent of the basin.
  - Stop editing with _editor → stop editing_.
+ *Create the watershed:* _Spatial analyst tools → hydrology → Watershed_, with the flow direction of step 2 and the pour point of step 3.

The last step is very sensitive to the exact location of the pour point. If it does not work, try a very slightly different location: start editing, click on the arrow (_Edit tool_), move the pour point and stop editing.
There seem to be more problems if the catchment is north-east of the pour point, i.e. for rivers that flow to the south-west. In this case choose a section with a different direction, e.g. one that flows to the north-west.

=== Write the DEM and the mask for SHETRAN

- Zoom so that the entire catchment is just visible. It may be necessary to change the size of the window too.
- In _Conversion Tools → From Raster → Raster to ASCII_ select the catchment (watershed).
- Click on _Environments → General Settings → Output Extent_ (scroll down) _→ Same as Display_.
- Do the same for the DEM.

There may be better ways for some of these steps. The guide was written by Steve Birkinshaw (16 July 2009, updated 25 October 2013) and is based on a document by Isabella Bovolo.

== Worked example: Gais Gill <sec-gui-example>

This example goes through a simulation of the Gais Gill catchment (1 km#super[2]) in the south-west corner of the upper Eden, UK (@fig-gui-eden and @fig-gui-gais-gill). The catchment was monitored intensively in the CHASM project (Catchment Hydrology and Sustainable Management). The example uses 2 months of data, a DEM with a 50 m grid and a mask of the catchment.

#shot("upper-eden-map", 12cm)[Upper Eden. Gais Gill is in the south-west corner] <fig-gui-eden>

#shot("gais-gill-elevation", 9cm)[Gais Gill catchment] <fig-gui-gais-gill>

The example has four parts:

+ simulation of the forested catchment
+ change of the vegetation type
+ change of the soil layers and types
+ change of the river network

=== Part 1: simulation of the forested catchment

Start SHETRAN with _Start | All programs | shetran | Shetran_. The screen of @fig-gui-start appears. There are six tabs on the left: *Grid Module*, which is visible, *Vegetation*, *Soils 1*, *Soils 2*, *Met and other input* and *Results*. On the right are three tabs: *XML File Preview*, *Results Graph* and *Text File Preview*.

#shot("start", 14cm)[Start screen of the GUI] <fig-gui-start>

*Grid module.* Fill in the page as in @fig-gui-grid:

/ Project Filename: click on *Select*, go to a suitable drive and folder, e.g. `c:\Documents and Settings\Steve\My Documents\eden\shetran`, and type a file name, e.g. `gg1`
/ Catchment Name: type the name of the catchment
/ DEM Filename: click on *Select*, go to the right folder and choose the file, e.g. `c:\Program Files\shetran\shetran\gaisgill-dem.txt`. Change *Files of Type* to *Text Files (\*.txt)*
/ Mask Filename: click on *Select* and choose the file
/ Veg Map, Soil Map: tick *Use Mask*. For simplicity there is only one soil type and one vegetation type in the whole catchment

The tabs *DEM* and *Mask* show the data.

#shot("grid-module", 10cm)[Page *Grid Module*] <fig-gui-grid>

*Vegetation.* The default is _Grass_. Click on *Select* and choose *Deciduous Forest* from the list of vegetation types (@fig-gui-vegetation).

#shot("vegetation", 13cm)[Page *Vegetation*] <fig-gui-vegetation>

If a red warning symbol (#icon("warning-symbol")) appears on the left, move the mouse pointer over it to see the error message.

*Soils 1.* Up to 3 soil layers can be defined for each soil category. The default is a single layer (@fig-gui-soils-1). Leave it as it is for the moment.

#shot("soils-1", 13cm)[Page *Soils 1*] <fig-gui-soils-1>

*Soils 2.* The default is a silt loam (@fig-gui-soils-2). Leave it as it is for the moment.

#shot("soils-2", 13cm)[Page *Soils 2*] <fig-gui-soils-2>

*Met and other input.* Some of the defaults must be changed. Enter the *start time* and the *end time* of the simulation as in @fig-gui-met.
The dates can be in the format of the United Kingdom (day/month/year), as in this example, or in the American one (month/day/year). *Preview* shows the time series of precipitation and potential evaporation.

#shot("met-and-other-input", 10cm)[Page *Met and other input*] <fig-gui-met>

*Results.* Change the *Measured Discharge File* (@fig-gui-results). The *Simulated Discharge File* is filled in automatically. Under *Nash Sutcliffe Efficiency* tick *Use simulation start and end times*, so that the times are the same as on the page *Met and other input*.

#shot("results", 13cm)[Page *Results*] <fig-gui-results>

*Run SHETRAN.* Click on the icon *Run Shetran executable* (#icon("run-icon")). This prepares the SHETRAN input files and then runs SHETRAN. A command window shows the time in the simulation (hours).
At the end, after two months or 1416 hours, the text _Normal Completion of SHETRAN Run_ appears briefly. This should take a couple of minutes, depending on the computer. A box with the text _Run complete – SHETRAN exited normally_ appears; click on *OK*.

The graph then shows the time series of the simulated and the measured discharge at the outlet (m#super[3]/s, @fig-gui-graph-forest).

#shot("graph-forest", 9cm)[Simulated and measured discharge] <fig-gui-graph-forest>

The Nash-Sutcliffe efficiency also appears (@fig-gui-nash). It gives an idea of the quality of the simulation. A value of 1 is a perfect fit. A value of 0 means that the simulation is equivalent to the mean of the measured discharge.

#shot("nash-sutcliffe", 10cm)[Nash-Sutcliffe efficiency] <fig-gui-nash>

Go back to the page *Grid Module*. The tab *River channels* is now visible. It shows the channels, which were generated automatically from the flow accumulation (@fig-gui-channels).

#shot("river-channels", 10cm)[Tab *River channels*] <fig-gui-channels>

*View additional output.* Double-click on `output_gg1_shegraph.h5` in the folder of the project. This starts HDFView, if it is installed. Double-click on *CATCHMENT_MAPS* and on *SV4_elevation* (@fig-gui-elevation). This shows the DEM with the rivers, which are at the same location as in the tab *River channels*.

#shot("elevation", 9cm)[DEM and rivers in HDFView] <fig-gui-elevation>

Double-click on *Variables* and on *Theta*. Right-click on *Value* and select *Open As*. The data have four dimensions:

/ Dimension 0: rows of SHETRAN
/ Dimension 1: columns of SHETRAN
/ Dimension 2: layers of the soil column (z direction). Layer 0 is the top layer, which also includes the ground surface
/ Dimension 3: time. It is found by clicking on *Dims*

Select the values of @fig-gui-select-theta. The *Width*, the time in the simulation, starts at 1, because the values at time 0 are all zero. Click on *OK*. The spreadsheet shows the values for a vertical cross-section through the catchment (@fig-gui-cross-section) and how they change with time.

#shot("select-theta", 11cm)[*Dataset Selection* for the soil moisture] <fig-gui-select-theta>

#shot("cross-section", 10cm)[Location of the cross-section and of rows 5 to 14] <fig-gui-cross-section>

Select rows 5 to 14 in the spreadsheet. Click on the icon for the line plot (#icon("line-plot-icon")), on *Row* and on *OK*. @fig-gui-theta-forest shows the soil moisture content of the top layer in the 10 marked grid squares over the two months, with one value for every week.

#shot("theta-forest", 10cm)[Soil moisture content of the top layer in rows 5 to 14] <fig-gui-theta-forest>

Open the file `output_gg1_mb.txt` in a text editor or a spreadsheet. The final line is for the end of the simulation (@tab-gui-balance, part 1).

#figure(
  table(columns: (5cm, 3cm, 3cm), align: (left, center, center),
    table.header([], [Part 1], [Part 2]),
    [Time (hours)], [1416.625], [1440.573],
    [Precipitation], [86.700], [86.700],
    [Canopy evaporation], [21.505], [16.617],
    [Soil evaporation], [2.524], [3.874],
    [Transpiration], [4.786], [6.538],
    [Discharge], [58.397], [63.060],
    [Subsurface storage], [449.038], [449.119],
  ),
  caption: [Totals over the simulation (mm), averaged over the catchment],
) <tab-gui-balance>

=== Part 2: change of the vegetation

Run the simulation again with a different vegetation. On the page *Grid Module* enter the project name `gg2.xml` in the same folder and the catchment name `gg2`. Leave the other values.

On the page *Vegetation* change these values for deciduous forest:

- canopy storage capacity from 5 to 1.5 mm
- rooting depth from 1.5 m to 1 m
- AE/PE ratio at field capacity from 1 to 0.6

Leave the pages *Soils 1* and *Soils 2*. On the page *Results* select `output_gg1_discharge_sim_hourly.txt` as *Previous Sim Discharge File*. The graph then also shows the discharge of the first simulation, so that the effect of the change is easily seen.

Run SHETRAN as before. The graph shows the new simulation in red, the previous one in blue and the measured discharge in green. To see the details, select a rectangle with the first set of peaks (up to 250 hours) with the left mouse button (@fig-gui-graph-vegetation).
The simulated discharge for the first peak has increased, but the other peaks are similar. The Nash-Sutcliffe efficiency has decreased from 0.4960 to 0.2274.

#shot("graph-vegetation", 9cm)[Discharge after the change of the vegetation, up to 250 hours] <fig-gui-graph-vegetation>

The final line of the mass balance file is part 2 in @tab-gui-balance. The main difference is that the canopy evaporation has decreased and the discharge therefore increased. Some of the energy that evaporated water from the canopy is now used for transpiration and for evaporation from the soil surface, so these are slightly higher than before.

=== Part 3: change of the soil

Run the simulation again with different soils. On the page *Grid Module* enter the project name `gg3.xml` and the catchment name `gg3`. On the page *Soils 1* select 3 soil layers (@fig-gui-soils-1-three).

#shot("soils-1-three-layers", 13cm)[Three soil layers] <fig-gui-soils-1-three>

The defaults are a silt loam down to 1.0 m, another silt loam down to 2.0 m and bedrock down to 5.0 m. On the page *Soils 2* change the *Saturated Conductivity* of soil layer 1 from 0.163 to 0.5 m/day (@fig-gui-soils-2-three). This parameter is often hidden. If so, scroll to the right at the bottom of the page.

#shot("soils-2-three-layers", 13cm)[Properties of the three layers] <fig-gui-soils-2-three>

On the page *Results* select a new *Previous Sim Discharge File*: \ `output_gg2_discharge_sim_hourly.txt`. \ Run SHETRAN as before.

@fig-gui-graph-soils shows the discharge up to 250 hours. (To see the entire series, right-click on the graph and select *Undo All Zoom/Pan*.)
The new simulation (red) is much more similar to the measured discharge (green). The Nash-Sutcliffe efficiency is now 0.8860. In particular, the measured and simulated base flows are very close, as a result of the 3 soil layers down to 5 m below ground.

#shot("graph-soils", 9cm)[Discharge after the change of the soil] <fig-gui-graph-soils>

Open `output_gg3_shegraph.h5` as before to see the soil moisture. Overall the deeper soils have made the top layer much drier than before (@fig-gui-theta-soils).

#shot("theta-soils", 10cm)[Soil moisture content of the top layer after the change of the soil] <fig-gui-theta-soils>

=== Part 4: change of the river network

This part changes the number of river links. On the page *Grid Module* enter the project name `gg4.xml` and the catchment name `gg4`.

On the page *Met and other input*, under *Generation of River Links*, change *Grid Squares accumulated before river is produced* from 20 to 5. A river link is then produced where the upstream area is larger than 5 grid squares. This gives many more channels. The main ones are still in the same place, but there are more small ones further up in the catchment.

On the page *Results* select a new *Previous Sim Discharge File*: \ `output_gg3_discharge_sim_hourly.txt`. \ Run SHETRAN as before.

@fig-gui-graph-rivers shows a part of the graph, with the previous simulation with fewer channels in blue and the new one with more channels in red. The response is complex. More channels give a higher base flow, but some of the peaks are higher and some lower.

#shot("graph-rivers", 9cm)[Discharge after the change of the river network] <fig-gui-graph-rivers>

The additional channels are visible in the tab *River channels* of the page *Grid Module* (@fig-gui-channels-more) and in HDFView, if `output_gg4_shegraph.h5` is opened as before (@fig-gui-elevation-more).

#shot("river-channels-more", 10cm)[River channels with a limit of 5 grid squares] <fig-gui-channels-more>

#shot("elevation-more", 9cm)[DEM and rivers with a limit of 5 grid squares] <fig-gui-elevation-more>

== Questions and answers <sec-gui-faq>

*Why is the grid limited to 50 by 50?* With a larger grid the simulation takes considerably longer, and numerical instabilities are more likely. It is generally better to use larger grid squares, e.g. 200 m instead of 100 m, than a version of SHETRAN that accepts more of them. For experienced users there are versions of the standard SHETRAN without this limit, but not of the GUI.

*Why does a decimal comma cause problems?* The GUI and the standard version need a full stop as decimal mark. This matters mostly for the maps in ASCII format (DEM, mask, soil and vegetation). Replace the commas in a text editor.
If there are still problems, change the settings of the computer temporarily: in the _Control Panel_ select _Regional and Language options_, then _Regional Options_ and _English (United Kingdom)_.

*What is the best way to view the river channels and elevations?* Install HDFView and double-click on the file `output_catchmentname_shegraph.h5`, e.g. `output_lise_shegraph.h5`. Double-click on _Catchment_Maps_ and _SV4_elevation_. The channel network can also be viewed in the GUI.

*How are the positions and elevations of the river channels calculated?* The program analyses the DEM and counts the upstream grid squares that flow into each grid square. Where they reach a certain number (default 20), a river channel is produced. The channel elevations are based on the 2 adjacent grid squares, and are then modified so that there is always a downward flow path. For details see #cite(<birkinshaw2010>, form: "prose").

*The data of the Lise example are 23 by 32. Why are they 25 by 34 in the frame file?* For numerical reasons the whole catchment must be surrounded by blank elements in the frame file. Therefore a column is added on the left and on the right, and a row at the top and at the bottom.

*Why are the water flow and the sediment transport sometimes negative in HDFView?* For water, a flow to the north or east is positive, and a flow to the south or west negative. For sediment, transport out of a grid square is positive, and transport into it negative. This is consistent in the code and in the output.
If, for example, there is flow into a grid square from the south, i.e. to the north, this is positive for water, but negative for sediment because it is into the grid square. The same applies to flow into a grid square from the west, i.e. to the east.
In the file `output_catchmentname_discharge_sim_hourly.txt` the discharge is always positive.

*The data are not displayed correctly in HDFView.* On the page _Dataset Selection_ the dimensions for _Height_, _Width_ and _Depth_ are selected. If the dimension for the height is greater than that for the width, there is a choice between _reshape_, the default, and _transpose_. Select _transpose_.

*How can an earlier simulation be viewed in the GUI?* In the front-end go to _File | Open_ and select the project file, e.g. `lise.xml`.

*The simulated discharge at the start of the simulation is bad.* SHETRAN, like other hydrological models, needs a run-in period, so that the water stored in the catchment reaches an equilibrium. The deeper the soil, the longer this takes.
In the GUI one way is a run-in of, say, one year: repeat the precipitation and evaporation data of the first year, and compare the measured and simulated discharge only after one year of simulation. In the standard version the VSI file is normally used (@ch-initial-conditions).
