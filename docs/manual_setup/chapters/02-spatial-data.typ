#import "../../manual_common/boxes.typ": source-note
#import "../../manual_common/links.typ": input-line, manual-ref
#let line(code) = [line #input-line(code)]

= Spatial Data <ch-spatial-data>

#source-note(<shetran-data-requirements>)[Section 2 of the report.]

This chapter explains how the spatial data can be prepared in general. Input lines refer to the #emph[User Guide].

== Catchment geometry <sec-geometry>

The catchment geometry is defined by a grid. Elements within the catchment have the value 1, those outside the boundary the value 0.

The word catchment is used here in the loosest sense. Often SHETRAN simulates an actual catchment with clearly defined borders.
Sometimes only part of a catchment is simulated, e.g. a hillslope, or the simulation focuses on the groundwater flow in part of a catchment.
There will then be surface and subsurface inflows and outflows, which must also be defined (see @sec-boundary-data).

=== Processing

If a digital elevation model (DEM) is available, the catchment geometry can easily be obtained with a GIS and then used directly in SHETRAN Windows. For example:

- If necessary, increase the grid size of the DEM to that of SHETRAN.
- Fill in the sinks (areas in the DEM that are surrounded by higher land, so that the water cannot drain) and calculate the flow direction.
- Obtain the catchment geometry from the flow direction and the position of the outlet.
- Convert it to ASCII format.
- Use the catchment geometry with DEM data of the same grid size in SHETRAN Windows.

See #cite(<jenson1988>, form: "prose") for details on removing sinks from a DEM and on processing the data to delineate catchments and drainage networks.

If only maps are available:

- Work out the catchment boundary by analysing the contours.
- Draw a grid with the SHETRAN grid size on the map.
- Give a grid square the value 1 if more than half of it is within the catchment boundary.
- Type in the data in SHETRAN format.

=== Input lines

The catchment grid is specified in #line("FR35"). The grid can have up to 500 squares in the x direction, because of the format of this line, and 1000 in the y direction (#manual-ref("user", "tab-array-sizes")). The distances between the centres of the squares are specified in #line("FR9") for the x direction and in #line("FR11") for the y direction; the program calculates the grid sizes from them.

== Ground surface elevations <sec-elevations>

Every grid square within the catchment boundary (@sec-geometry) needs a ground surface elevation (metres above Ordnance Datum).
Digital elevation models are usually available. For example, the web site of the USGS has data with a resolution of about 1 km for the entire world (GTOPO30).

=== Processing

If a DEM is available, it can easily be used with the catchment geometry in SHETRAN Windows:

- If necessary, increase the grid size of the DEM to that of SHETRAN and of the catchment geometry data.
- Convert it to ASCII format.
- Use it in SHETRAN Windows with the catchment geometry.

Flows in SHETRAN can only be in one of four directions (north, east, south and west), while flow in ARC/INFO can be in one of eight (N, NE, E, SE, S, SW, W, NW). There may therefore be no sinks in ARC/INFO but some in SHETRAN.

If only maps are available, use the map from @sec-geometry and then for the elements within the catchment boundary:

- For each grid square calculate the approximate mean elevation.
- Look for sinks (grid squares surrounded by higher land, so that the water cannot drain), in particular around the catchment boundary. Increase the elevation of any sinks.
- Type in the data in SHETRAN format.

=== Input lines

The ground surface elevation of each element is specified in #line("FR39").

== River network <sec-river-network>

The rivers or streams in SHETRAN flow along the edges of the grid squares.

=== Processing

If a vector map of the river network is available, the best method is:

- Print a map of the DEM with the grid spacing of the SHETRAN simulation, overlain with the vector map of the river network.
- Draw the SHETRAN river network by hand along the edges of the grid squares.
- Enter the position of these river links in SHETRAN format by hand (difficult).

If a DEM is available, SHETRAN Windows can work out the flow accumulation in each grid square and hence the approximate position of the rivers. It does this automatically with the catchment geometry (or mask) and the DEM.
A threshold for the accumulated flow determines the position of the rivers. For example, a river is present if the flow accumulation is bigger than 20 grid squares.
See #cite(<tarboton1991>, form: "prose") for this and other methods of extracting river networks from a DEM.

If only maps are available, use the map from @sec-geometry and then for the rivers within the catchment boundary:

- Draw the SHETRAN river network by hand along the edges of the grid squares.
- Enter the position of these river links in SHETRAN format by hand (difficult).

=== Input lines

River links that flow in a north-south direction and those that flow in an east-west direction are entered separately, the former in #line("FR35b") and the latter in #line("FR35d").

== Elevations of the river network <sec-river-elevations>

Every river or channel link within the catchment boundary (@sec-river-network) needs a bed elevation (metres above Ordnance Datum).
The channels flow between two grid squares, and the elevation of the channel bed plus the height of the channel cross-section is usually lower than the two adjacent grid squares.
This is not required, however, and it is not always the case; for example, the banks of meandering rivers are sometimes higher than the adjacent land.
But there must be a downward flow path along all river channels to the catchment outlet.

=== Processing

This can be done in SHETRAN Windows or by hand. SHETRAN Windows uses a parameter that defines the drop between the adjacent grid squares and the channel bed.

=== Input lines

The elevations of the channel beds are entered in #line("OC36"), by SHETRAN element number. The element numbers start with the river links, followed by the bank elements, if they are used, and the grid elements. River links are counted from the most southerly and, if there are several of these, from the most westerly.
For the channel cross-sections see @sec-cross-sections.

== Distribution of rainfall and meteorological stations <sec-stations>

Each element in a catchment uses the data of one rainfall station and one meteorological station, namely the one with data most similar to the element.
If little is known about the catchment, this is the nearest station (Thiessen polygons). However, the topography often has an important effect on the rainfall. More accurate data can then be obtained with lines of equal rainfall (isohyets) and the distance from a rain gauge. For details see #cite(<shaw1994>, form: "prose", supplement: [chapter 10]).

Each meteorological station is generally considered to contain a rain gauge, so the number of rainfall stations must be greater than or equal to the number of meteorological stations.

=== Processing

The spatial distribution of the stations is generally entered by hand.

=== Input lines

The numbers of rainfall and meteorological stations are entered in #line("FR29"). If the same station is used throughout the catchment, it is entered in #line("FR33"). For a spatial distribution a 0 is entered in #line("FR33"), and the distribution is entered in #line("FR44") for the meteorological stations and in #line("FR47") for the rainfall stations. The data of the stations can be entered in several formats, see @sec-meteorological-data.

== Land cover <sec-land-cover>

Each element is assigned a land cover, such as deciduous forest, arable land or grassland. Each land cover has its own parameter values, see @sec-cover-indices[Sections] to @sec-et-parameters[].

=== Processing

If a digital distribution is available:

- If necessary, increase its grid size to that of SHETRAN.
- Specify the land uses only within the catchment boundary defined in @sec-geometry.
- Convert it to ASCII format.

If aerial photography, satellite imagery or maps are available:

- Draw the SHETRAN grid squares that are within the catchment on the map or picture.
- Find the dominant land use in each grid square.
- Type in the data in SHETRAN format.

=== Input lines

The number of different land uses (or vegetation types) is specified in #line("FR29") and their spatial distribution in #line("FR50"). The parameter values of each vegetation type follow in lines #input-line("ET8") to #input-line("ET18"), see @sec-cover-indices[Sections] to @sec-et-parameters[].

== Soil types and depths <sec-soils>

Each element is a vertical column with horizontal layers of soil and rock. For example, an element may contain 1 m of loamy soil with 2 different horizons above 5 m of sandstone.
This section covers the distribution of the soils and @sec-geology that of the geology. @app-soil lists parameter values for each soil type. SHETRAN Windows can currently use only a single horizon (up to 10 m deep).

=== Processing

If a digital distribution of soil types and depths is available:

- If necessary, increase its grid size to that of SHETRAN.
- Specify the soils only within the catchment boundary defined in @sec-geometry.
- Convert it to ASCII format.

If soil maps are available:

- Draw the SHETRAN grid squares that are within the catchment on the map.
- Find the dominant soil type and depth in each grid square.
- Type in the data in SHETRAN format.

The soils must be considered together with the geology, see @sec-geology.

=== Input lines <sec-soil-lines>

The total number of soil and geology types is specified in #line("VS03"). The distribution of both for each element is specified in lines #input-line("VS08a") to #input-line("VS08d"), and the parameter values of each type in #line("VS05"), see @sec-porosity[Sections] to @sec-storativity[].

== Geology <sec-geology>

The geology forms the lower layers of the columns, see @sec-soils. For the parameter values of each rock type see @sec-porosity[Sections] to @sec-storativity[]. These data cannot currently be used in SHETRAN Windows.

=== Processing

If a digital distribution of the geology is available:

- If necessary, increase its grid size to that of SHETRAN.
- Specify the geology only within the catchment boundary defined in @sec-geometry.
- Convert it to ASCII format.
- Convert it to SHETRAN format with a spreadsheet, e.g. Excel.

If hydrogeological maps are available:

- Draw the SHETRAN grid squares that are within the catchment on the map.
- Find the dominant geology type and depth in each grid square.
- Type in the data in SHETRAN format.

The geology can, however, be considerably more complex, and it may be important to define the extent, thickness and connectivity of aquifers and aquitards. Borehole logs may give some information about these. They can only be processed by hand.

The input lines are the same as for the soils, see @sec-soil-lines.
