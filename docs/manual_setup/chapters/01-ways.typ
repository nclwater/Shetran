#import "../../manual_common/boxes.typ": long-table, source-note
#import "../../manual_common/links.typ": input-line, manual-ref

= Ways to Set up a Model <ch-ways>

There are three ways to create the input files of SHETRAN:

/ SHETRAN-Prepare (Easy Setup): creates all input files from maps, time series and a file with parameters (@ch-prepare). This is the best way to start with a new catchment.
/ Standard input files: written or changed directly (@ch-standard-files). It is very difficult and takes a lot of time to create them from nothing. However, some features, such as most boundary conditions, are only available in this way. It is usually best to create the files with SHETRAN-Prepare first and change them afterwards.
/ Windows GUI: an older program that describes a catchment in dialogs (@ch-gui).

== Overview of the data <sec-data-overview>

#source-note(<shetran-data-requirements>, part: "section")[
  Section 1 of the report. The report, which describes itself as not quite finished, also is the source of @ch-spatial-data, @ch-physical-properties and @ch-time-data, of parts of other chapters and of the appendices.
]

This section lists the data for a simulation, with possible sources and the ways to process them. The following chapters give the details. The Fortran programs called "available" belonged to the report and are not part of the SHETRAN repository.
Some of the steps can be done with the program SHETRAN Windows of that time (@ch-gui).

// Title within a table; as a second header it never stands alone at the end of a page.
#let group(body) = table.header(level: 2, repeat: false, table.cell(colspan: 4, strong(body)))

#long-table[
#figure(
  table(columns: (3.2cm, 4.1cm, 1fr, 3.2cm), align: left,
    table.header([Type of data], [Data sources], [Processing method], [References]),
    group[Catchment],
    table.cell(rowspan: 2)[Catchment geometry], [digital elevation models], [use GIS and position of outlet; can be used in SHETRAN Windows], [#cite(<jenson1988>, form: "prose")],
    [maps], [by hand, analysing the contours], [],
    table.cell(rowspan: 2)[Ground surface elevations], [digital elevation models, e.g. data with a resolution of about 1 km from the USGS web site], [GIS; can be used in SHETRAN Windows], [],
    [maps], [by hand], [],
    group[Rivers],
    table.cell(rowspan: 3)[River network], [vector maps of river network], [by hand], [],
    [digital elevation models], [use SHETRAN Windows to obtain an approximate river network from flow accumulation of the DEM], [#cite(<tarboton1991>, form: "prose")],
    [maps], [by hand], [],
    table.cell(rowspan: 2)[River network elevations], [digital elevation models], [SHETRAN Windows], [],
    [maps], [by hand], [],
    group[Distributions],
    [Rainfall and meteorological stations], [position of each station], [Thiessen polygons or isohyets to specify the distribution], [#cite(<shaw1994>, form: "prose")],
    table.cell(rowspan: 2)[Land cover], [digital distribution], [GIS and SHETRAN Windows], [],
    [aerial photography, satellite imagery, maps], [by hand], [],
    table.cell(rowspan: 2)[Soils and their depths], [digital distribution], [GIS and SHETRAN Windows], [],
    [soil maps], [by hand], [],
    table.cell(rowspan: 3)[Geology], [digital distribution], [GIS], [],
    [hydrogeological maps, borehole logs], [by hand], [],
    [geophysics to define extent, thickness and connectivity of aquifers and aquitards], [by hand], [],
  ),
  caption: [Spatial data, see @ch-spatial-data],
) <tab-spatial-data>
]

#long-table[
#figure(
  table(columns: (3.5cm, 4cm, 1fr, 3.2cm), align: left,
    table.header([Property], [Data sources], [Processing method], [References]),
    group[Soil],
    [Porosity], [measured, or estimated from the soil texture as below], [], [#cite(<freeze1979>, form: "prose")],
    table.cell(rowspan: 3)[Soil moisture characteristic function ($psi$, $theta$)], [more than 5 pairs of $psi$-$theta$ values], [use the values or convert them to van Genuchten parameters (Fortran program available)], [measuring: #cite(<ragab1990>, form: "prose")\; conversion: #cite(<vangenuchten1980>, form: "prose")],
    [soil texture (e.g. % sand, % silt, % clay)], [Saxton equation to obtain $psi$-$theta$ values (Fortran program available); use these or convert them to van Genuchten parameters], [#cite(<saxton1986>, form: "prose")],
    [descriptive soil classification (e.g. sandy loam)], [library of soil parameters, @app-soil], [],
    table.cell(rowspan: 2)[Saturated conductivity], [measured and literature values], [], [#cite(<freeze1979>, form: "prose")],
    [empirical methods based on the descriptive soil classification], [library of soil parameters, @app-soil], [#cite(<rawls1982>, form: "prose")],
    table.cell(rowspan: 3)[Conductivity function ($theta$, $K$)], [more than 5 pairs of $theta$-$K$ values], [use $theta$-$K$ values, van Genuchten parameters or the Averjanov function], [measuring: #cite(<ragab1990>, form: "prose")\; Averjanov: #cite(<mualem1978>, form: "prose")],
    [soil texture], [van Genuchten parameters or the Averjanov function], [],
    [descriptive soil classification], [library of soil parameters, @app-soil], [],
    [Specific storativity], [measured, or estimated from aquifer properties], [], [#cite(<younger1993>, form: "prose")],
    group[Vegetation],
    table.cell(rowspan: 2)[Vegetation cover indices], [measurement], [], [#cite(<burman1994>, form: "prose")],
    [standard vegetation types], [adapt the library, @sec-canopy-library], [],
    table.cell(rowspan: 3)[Canopy storage], [measurement], [], [#cite(<klaassen1998>, form: "prose")],
    [literature values], [], [#cite(<rutter1975cycle>, form: "prose")],
    [standard vegetation types], [adapt the library, @sec-canopy-library], [],
    table.cell(rowspan: 2)[Drainage parameters], [literature values for the Rutter model], [], [#cite(<dunn1995>, form: "prose")],
    [standard vegetation types], [adapt the library, @sec-canopy-library], [],
    table.cell(rowspan: 2)[Root density function], [measurement and literature values], [], [#cite(<gregory1988>, form: "prose")],
    [standard vegetation types], [adapt the library, @sec-root-library], [],
    table.cell(rowspan: 4)[Evapotranspiration parameters], [aerodynamic and canopy resistance: measurements and literature values], [], [#cite(<burman1994>, form: "prose")],
    [aerodynamic and canopy resistance: SHETRAN simulations], [], [#cite(<dunn1995>, form: "prose")],
    [actual/potential evapotranspiration ratio: literature values], [], [#cite(<shuttleworth1993>, form: "prose")],
    [the same: standard vegetation types], [adapt the library, @sec-et-library], [],
    group[Overland flow and channels],
    [Channel cross-sections], [measured], [], [],
    [Roughness in river channels], [literature values], [Strickler values (inverse of Manning's $n$)], [#cite(<chow1973>, form: "prose")],
    [Roughness on land], [literature values], [Strickler values (inverse of Manning's $n$)], [#cite(<engman1986>, form: "prose")],
  ),
  caption: [Physical properties, see @ch-physical-properties],
) <tab-physical-data>
]

#long-table[
#figure(
  table(columns: (5.2cm, 1fr, 3.4cm), align: left,
    table.header([Data], [Processing method], [References]),
    table.cell(rowspan: 2)[Full meteorological data at regular intervals: rainfall, net radiation, air temperature, humidity and wind speed], [use a meteorological data file (MED)], [],
    [calculate the potential evaporation with the Penman equation and use the rainfall file (PRD) and the evaporation file (EPD)], [],
    [Hourly rainfall and potential evapotranspiration], [use PRD and EPD files], [],
    [Daily rainfall and potential evapotranspiration], [disaggregate the rainfall; use PRD and EPD files], [],
    [Rainfall and air temperature], [calculate the potential evaporation for the EPD file from the air temperature with the Blaney-Criddle equation (Fortran program available); use a PRD file for rainfall], [#cite(<burman1994>, form: "prose")],
  ),
  caption: [Meteorological data, see @sec-meteorological-data],
) <tab-meteorological-data>
]

#long-table[
#figure(
  table(columns: (3.4cm, 3.8cm, 1fr, 3.4cm), align: left,
    table.header([Type of data], [Specific data], [Processing method], [References]),
    group[Individual parameters (@sec-individual-parameters)],
    [Basic timestep], [], [normally 1 or 2 hours], [],
    [Maximum river discharge], [], [set slightly larger than the largest possible flow], [],
    [Weirs: locations, sill elevations, coefficients], [weir design details], [], [],
    group[Calibration and validation (@sec-calibration-data)],
    [River and spring discharges], [water level measurements], [develop a stage/discharge relationship], [#cite(<parkin1996>, form: "prose")],
    [Water table and piezometric levels], [dip well measurements], [], [#cite(<parkin1999>, form: "prose"), #cite(<birkinshaw2000-slapton>, form: "prose")],
    [Soil moisture or tension], [], [], [#cite(<bathurst2004>, form: "prose")],
    group[Initial conditions (@ch-initial-conditions)],
    [Depth of water, grid squares and channels], [], [measured; normally set to zero], [],
    table.cell(rowspan: 3)[Subsurface], [equilibrium profile], [measured or estimated], [],
    [phreatic surface elevations], [measured, or from an initial simulation with an equilibrium profile], [],
    [potentials in every cell], [from an initial simulation with phreatic surface elevations or an equilibrium profile], [],
    group[Boundary data, optional (@sec-boundary-data)],
    [Wells, springs], [], [measured], [],
    [Overland flow in or out of the catchment], [flow, head or polynomial data], [measured], [],
    [Lateral subsurface flow in or out of the catchment], [flow, head or head gradient data], [measured], [],
    table.cell(rowspan: 2)[Flow in or out of the base of the catchment], [flow or head data], [measured], [],
    [free drainage], [], [],
    group[Snowmelt, optional (@sec-snowmelt-data)],
    table.cell(rowspan: 2)[Snowmelt data], [degree-day factor], [degree-day factor and specific gravity of the snow], [#cite(<morris1985>, form: "prose")],
    [energy budget data], [full meteorological data (@sec-full-meteorology)], [#cite(<kuusisto1986>, form: "prose")],
    [Initial snowpack depth and density], [], [measured], [],
    [Measured outlet discharge for calibration and validation], [see above], [], [#cite(<bathurst1996>, form: "prose")],
    [Measured snow depth for calibration and validation], [values that vary over the catchment], [measured], [],
  ),
  caption: [Other data],
) <tab-other-data>
]
