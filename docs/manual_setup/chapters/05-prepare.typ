#import "../../manual_common/boxes.typ": long-table, source-note
#import "../../manual_common/links.typ": input-line, manual-ref
#let tag(name) = raw("<" + name + ">")

= Setup with SHETRAN-Prepare <ch-prepare>

#source-note(<shetran-easy-setup>)[
  The parts on sediment and snow come from the guide "SHETRAN Easy Setup: Sediments and Snow" @shetran-sediment-snow. The table of all tags was made from the comments in the library files of the example models.
]

SHETRAN-Prepare creates the standard input files of SHETRAN from maps, time series and one file with parameters, the library file. This is called the Easy Setup, and it is the recommended way to start with a new catchment.
There are videos on the #link("https://youtu.be/zYrDnVq5iD8")[Easy Setup] and on its versions for #link("https://youtu.be/qyIjrUc3siQ")[sediment and snow].

The chapter uses the catchment of the River Aire at Kildwick Bridge, UK, as its example. The repository contains two models of it:

/ `examples/Aire_at_Kildwick_Bridge-simple`: only the compulsory entries, all other values are defaults
/ `examples/Aire_at_Kildwick_Bridge-AllOptions-withdates`: all options

In both, the folder `prepare_files` contains the library file and the maps, and `model` the input files that were created from them.

== Files <sec-prepare-files>

Three sorts of files are necessary:

- the library file, in XML format,
- ASCII grids with the maps, from a GIS,
- time series, for example of precipitation.

=== Library file

The library file can be opened in any text editor. It contains the names of the ASCII grids and of the time series, and the values of the parameters. For example, these lines name the grids:

```xml
<DEMMeanFileName>Map_Dem_Aire_at_Kildwick_Bridge.asc</DEMMeanFileName>
<DEMminFileName>Map_MinDem_Aire_at_Kildwick_Bridge.asc</DEMminFileName>
<MaskFileName>Map_Mask_Aire_at_Kildwick_Bridge.asc</MaskFileName>
<VegMap>Map_LandCover_Aire_at_Kildwick_Bridge.asc</VegMap>
<SoilMap>Map_SoilCateogory_Aire_at_Kildwick_Bridge.asc</SoilMap>
<LakeMap>Map_Lake_Aire_at_Kildwick_Bridge.asc</LakeMap>
<PrecipMap>Map_RainDist_Aire_at_Kildwick_Bridge.asc</PrecipMap>
<PeMap>Map_PETDist_Aire_at_Kildwick_Bridge.asc</PeMap>
```

The lake map is optional. If there are no lakes, put nothing between the start and the end tag: `<LakeMap></LakeMap>`.

=== ASCII grids

ASCII grids are text files. They start with 6 header lines, then the data follow. All grids of a model must have the same number of rows and columns. The catchment of the example has 18 columns and 27 rows, with grid squares of 1 km:

```
ncols	18
nrows	27
xllcorner	385000.0
yllcorner	442000.0
cellsize	1000
NODATA_value	-9999
439 573.75 465.25 403.75 449.75 468.25 499.5 477 490.5 461.75 380.5 336 ...
404.25 493.75 453 402.25 469.25 409.75 477.5 463.5 502 476.25 347.75 301 ...
...
```

== Parameters in the library file <sec-prepare-parameters>

=== Vegetation

The land cover map contains the number of the vegetation type for each grid square. The example has 7 types (@tab-prepare-vegetation). Each is one line:

```xml
<VegetationDetail>1, Arable, 1.5, 1, 0.8, 0.6, 1.5</VegetationDetail>
```

#figure(
  table(columns: (1.1cm, 3.2cm, 1fr, 1fr, 1fr, 1fr, 1fr), align: (center, center, center, center, center, center, center),
    table.header([No.], [Type], [Canopy storage capacity (mm)], [Leaf area index], [Maximum rooting depth (m)], [Actual / potential evaporation at field capacity], [Strickler coefficient for overland flow]),
    [1], [Arable], [1.5], [1], [0.8], [0.6], [1.5],
    [2], [BareGround], [0], [0], [0.1], [0.4], [2.0],
    [3], [Grass], [1.5], [1], [1.0], [0.6], [1.0],
    [4], [DeciduousForest], [5], [1], [1.6], [1.0], [0.5],
    [5], [EvergreenForest], [5], [1], [2.0], [1.0], [0.5],
    [6], [Shrub], [1.5], [1], [1.0], [0.4], [1.0],
    [7], [Urban], [0.3], [0.3], [0.5], [0.4], [5.0],
  ),
  caption: [Vegetation types of the example],
) <tab-prepare-vegetation>

=== Soils

The soil map contains the number of the soil category for each grid square. A category is a column of one or more soils. Each line of a category contains the number of the category, of the layer (1 is at the top) and of the soil, and the depth of the base of the layer (m). The example has five categories.
For example, category 3 has soil 3 down to a depth of 1.2 m, and below it another soil down to 6.2 m:

```xml
<SoilDetail>3, 1, 3, 1.2 </SoilDetail>
<SoilDetail>3, 2, 2, 6.2 </SoilDetail>
```

The properties of each soil are in further lines (@tab-prepare-soils):

```xml
<SoilProperty>3,MediumFine(35% clay and 15% sand), 0.430, 0.010, 2.272, 0.0083,
 1.2539, 0.0005</SoilProperty>
```

#figure(
  table(columns: (1cm, 1fr, 1.9cm, 1.7cm, 2.3cm, 2.1cm, 2.1cm, 1.7cm), align: (center, left, center, center, center, center, center, center),
    table.header([No.], [Type], [Saturated water content (porosity)], [Residual water content], [Saturated conductivity (m/day)], [van Genuchten $alpha$ (cm#super[−1])], [van Genuchten $n$], [Specific storage (m#super[−1])]),
    [1], [Coarse (18 % clay and 65 % sand)], [0.403], [0.025], [60.000], [0.0383], [1.3774], [0.0005],
    [2], [Low productivity aquifer through pores], [0.3], [0.2], [0.001], [0.01], [5], [0.0005],
    [3], [Medium fine (35 % clay and 15 % sand)], [0.430], [0.010], [2.272], [0.0083], [1.2539], [0.0005],
    [4], [Highly productive aquifer through cracks], [0.3], [0.2], [41.5], [0.001], [6], [0.0005],
  ),
  caption: [Soils of the example],
) <tab-prepare-soils>

=== Initial conditions, time series and duration

The library file also contains the initial depth of the water table, the names of the time series with their timestep, and the start and end of the simulation. Other parameters are at the end of the file. @tab-prepare-tags lists all of them.

== Run the simulation <sec-prepare-run>

The folder of the programs contains three executables:

/ SHETRAN-Prepare: reads the library file and its maps and time series, and creates the standard input files, e.g. `input_Aire_at_Kildwick_Bridge_frd.txt`
/ SHETRAN: reads these files and writes the output, e.g. `output_Aire_at_Kildwick_Bridge_pri.txt`
/ `start.exe`: runs both, first SHETRAN-Prepare, then SHETRAN. It comes with the download of the programs and is not part of the repository

To run the simulation, double-click on `start.exe` and select the library file in the folder of the example. The simulation ends after a few minutes.

== Sediment, snow and other components <sec-prepare-components>

The normal Easy Setup is for water flow only. Four further components can be added: sediment, contaminants (solutes), snow and banks. Each is switched on with a tag in the library file:

```xml
<Sediment>True</Sediment>
<Snow>True</Snow>
<Banks>True</Banks>
<Solute>True</Solute>
```

SHETRAN-Prepare then creates the additional input files. When the guides were written, there was a separate version of SHETRAN-Prepare for sediment and another one for snow. The following sections describe what these two components change.

=== Sediment <sec-prepare-sediment>

The library file, the maps and the time series are the same as for water flow. Among the files for SHETRAN, four are different or new:

/ Rundata file: names the input file for sediment and the output file, which contains details of any errors in the sediment component:

```
17: sediment yield input
input_Aire_at_Kildwick_Bridge_syd.txt
24: sediment yield print
output_Aire_at_Kildwick_Bridge_spr.txt
```

/ Frame file (`frd`): the sediment component (SY) is switched on, with `T` for true:

```
:FR24 - COMPONENT EXECUTION CONTROL PARAMETERS (SM,BK,SY,CM)
      F      F      T      F
```

/ Sediment file (`syd`), new: contains all parameters of the sediment component. If parameters need to be changed, the best ones are often GKR, GKF and BKB (line #input-line("SY22"), see #manual-ref("user", "sec-sediment")):

```
:SY22 - GKR(s),GKF(s),RHOSO(s),FPCLAY(s),BKB(s) for s=1 to NS : Soil properties
        2.5   1.0D-5   1.537D3   0.26    0.0
        2.5   1.0D-5   1.537D3   0.26    0.0
        2.5   1.0D-5   1.537D3   0.26    0.0
        2.5   1.0D-5   1.537D3   0.26    0.0
```

/ Visualisation plan: contains three additional variables (@tab-prepare-sediment-output).

#figure(
  table(columns: (2.2cm, 4.2cm, 1fr), align: (center, left, left),
    table.header([Variable], [Elements], [Meaning]),
    [`s_dis`], [rivers], [sediment discharge rate (kg/s), for each of the 7 sediment sizes],
    [`s_v_er`], [grid squares], [rate of ground surface erosion (mm/day)],
    [`s_t_dp`], [grid squares and rivers (two items)], [total depth of sediment (mm)],
  ),
  caption: [Variables for sediment in the visualisation plan],
) <tab-prepare-sediment-output>

Two output files are different or new: the HDF5 file `output_Aire_at_Kildwick_Bridge_shegraph.h5` contains the additional variables, and `output_Aire_at_Kildwick_Bridge_spr.txt` any errors of the sediment component.

=== Snow <sec-prepare-snow>

Snowmelt needs two additional time series, the maximum and the minimum air temperature. They must have the same spatial distribution and the same timestep as the potential evaporation. SHETRAN calculates the melt with the mean of the two.

The library file has three additional lines:

```xml
<SnowmeltDegreeDayFactor>0.0002</SnowmeltDegreeDayFactor>
<MaxTempTimeSeriesData>TimeSeries_MaxTemp_Aire_at_Kildwick_Bridge.csv
</MaxTempTimeSeriesData>
<MinTempTimeSeriesData>TimeSeries_MinTemp_Aire_at_Kildwick_Bridge.csv
</MinTempTimeSeriesData>
```

The unit of the degree-day factor is mm of snow (not of water) s#super[−1] °C#super[−1], see @sec-snowmelt-data.

Among the files for SHETRAN, these are different or new:

/ Rundata file: names the snowmelt file and the two temperature files:

```
15: snowmelt
input_Aire_at_Kildwick_Bridge_smd.txt
45: maximum air temperature
TimeSeries_MaxTemp_Aire_at_Kildwick_Bridge.csv
46: minimum air temperature
TimeSeries_MinTemp_Aire_at_Kildwick_Bridge.csv
```

/ Frame file (`frd`): the snow component (SM) is switched on:

```
:FR24 - COMPONENT EXECUTION CONTROL PARAMETERS (SM,BK,SY,CM)
      T      F      F      F
```

/ Snowmelt file (`smd`), new: contains all parameters of the snow component (#manual-ref("user", "sec-snowmelt")). It uses the degree-day method. SHETRAN also has a full energy budget method.
/ Visualisation plan: writes the snow depth to the HDF5 file:

```
item
NUMBER^6 : NAME^snow_dep : BASIS^grid_as_grid : SCOPE^squares :
EXTRA_DIMENSIONS^none
GRID_OR_LIST_NO^7 : TIMES^8 : ENDITEM
```

The HDF5 file then contains the variable `snow_dep`. The discharges and the mass balance differ from those of the simulation without snow. For example, the snow storage in the mass balance file is no longer always zero.

== All tags of the library file <sec-prepare-tags>

Only the tags marked with an asterisk (\*) are compulsory. For the others SHETRAN-Prepare uses a default.

#let group(body) = table.header(level: 2, repeat: false, table.cell(colspan: 2, strong(body)))
#long-table[
#figure(
  table(columns: (6.3cm, 1fr), align: left,
    table.header([Tag], [Meaning]),
    group[General],
    [#tag("CatchmentName") \*], [used in the names of the files that are created],
    group[Maps],
    [#tag("MaskFileName") \*], [mask: cells with the `NODATA_value` are outside the catchment, all others inside],
    [#tag("DEMMeanFileName") \*], [mean elevation, for the grid squares],
    tag("DEMminFileName"), [minimum elevation, for the location and elevation of the channels. If it is missing, the mean elevation is used],
    tag("VegMap"), [vegetation types; the numbers must correspond to those in #tag("VegetationDetail")],
    tag("SoilMap"), [soil categories; the numbers must correspond to those in #tag("SoilDetail")],
    tag("LakeMap"), [lakes have the value 1. There the Strickler coefficient of the channels is reduced],
    tag("PrecipMap"), [distribution of the precipitation stations],
    tag("PeMap"), [distribution of the stations for potential evaporation],
    group[Components (default: switched off)],
    tag("Sediment"), [sediment transport],
    tag("Snow"), [snowmelt; needs temperature data, which are ignored if the component is off],
    tag("Banks"), [banks: additional cells, 10 m wide, along the channels],
    tag("Solute"), [solute transport; includes banks automatically],
    group[Start and end],
    [#tag("StartYear") \*, #tag("StartMonth") \*, #tag("StartDay") \*, #tag("StartHour"), #tag("StartMinute")], [start of the simulation],
    [#tag("EndYear") \*, #tag("EndMonth") \*, #tag("EndDay") \*, #tag("EndHour"), #tag("EndMinute")], [end of the simulation],
    group[Vegetation and soil],
    tag("VegetationDetail"), [vegetation types, @tab-prepare-vegetation; any order, numbers may be missing],
    tag("SoilDetail"), [soil categories; categories and layers must be in numerical order, categories may be missing],
    tag("SoilProperty"), [soils, @tab-prepare-soils; any order, numbers may be missing],
    group[Initial conditions],
    tag("InitialConditions"), [initial depth of the water table below ground],
    tag("SpatialVariableInitCond"), [`True`: use the file `output_NAME_vsi.txt` of an earlier simulation with the same soil depths and channels. If the file is missing, #tag("InitialConditions") is used],
    group[Time series],
    tag("MeteorologicalDataIncludeDate"), [`True`: the first column of the files for precipitation and potential evaporation contains the date. `False`: the data begin at the start date],
    tag("PrecipitationTimeSeriesData"), [file with precipitation, in mm per timestep],
    tag("PrecipitationTimeStep"), [its timestep (hours)],
    tag("EvaporationTimeSeriesData"), [file with potential evaporation, in mm per timestep],
    tag("EvaporationTimeStep"), [its timestep (hours)],
    group[Channels],
    tag("RiverGridSquaresAccumulated"), [number of upstream grid squares that produce a channel. A larger number gives fewer channels],
    tag("DropFromGridToChannelDepth"), [standard and minimum value 2; can be increased if there are numerical problems with error 1060],
    tag("MinimumDropBetweenChannels"), [depends on the grid size and the slope of the catchment. A value of 1 is a sensible start; reduce it for gentle slopes],
    tag("StricklerChannelCoeff"), [Strickler coefficient of channels, usually 20 to 50],
    tag("StricklerLakeCoeff"), [Strickler coefficient where a channel coincides with a lake, usually 3 to 10],
    tag("ChannelWidthFactor"), [the width of the rectangular channel is calculated from the upstream area, this factor (default 15) and the following power],
    tag("ChannelWidthPower"), [default 0.5],
    tag("ChannelBankHeight"), [bank height, usually 1.5 to 2.0 m],
    group[Timesteps],
    tag("MaxRainfallTimestep"), [maximum precipitation in a timestep (mm), default 0.5. The timestep is reduced if there is more],
    tag("RegularTimestep"), [standard timestep, default 1 hour, maximum 2 hours. It is reduced automatically in rain],
    tag("IncreasingTimestep"), [speed at which the timestep returns to the standard after rainfall, default 0.05. With numerical problems (error 1060) it can be reduced to 0.01, but the simulation takes longer],
    tag("SimulatedDischargeTimestep"), [timestep of the simulated discharge at the outlet, usually 1 or 24 hours (default 24). Use that of the measured discharge],
    group[Snowmelt],
    tag("SnowmeltDegreeDayFactor"), [degree-day factor (mm s#super[−1] °C#super[−1])],
    [#tag("MaxTempTimeSeriesData"), #tag("MinTempTimeSeriesData")], [files with maximum and minimum temperature, @sec-prepare-snow],
    group[HDF5 output],
    tag("StandardH5Output"), [timestep (hours) for the depth of the water table, precipitation, depth and flow in the rivers etc., default 24],
    tag("ThreeDimensionalH5Output"), [timestep (hours) for three-dimensional output such as soil moisture, default 730, about a month. Small values can make the file extremely large],
    group[Boundary conditions and additional output],
    tag("BaseFlowBoundary"), [soil category and flow through the base of the catchment (mm/day), positive into the catchment. Missing categories are zero],
    tag("ExtraDischargePoints"), [number of a channel for which the discharge is also written to `output_NAME_discharge_sim_regulartimestep.csv`. The numbers are in `info_NAME_river_location.csv`; others are ignored],
    tag("WaterTableDepthPoint"), [number of an element for which the depth of the water table is written to `output_NAME_water_table_depth.csv`. The numbers are in `info_NAME_element_number.asc`; larger numbers are ignored],
  ),
  caption: [Tags of the library file. `NAME` is the name of the catchment],
) <tab-prepare-tags>
]

If #tag("RiverGridSquaresAccumulated") is changed, the numbers of the channels and elements change too, so that the points for additional output must be checked.
