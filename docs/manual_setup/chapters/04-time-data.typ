#import "../../manual_common/boxes.typ": changelog, code-warning, source-note, symbols, unit, unnumbered
#import "../../manual_common/links.typ": input-line, manual-ref
#let line(code) = [line #input-line(code)]
#let Line(code) = [Line #input-line(code)]
#let breakpoint = [breakpoint format (#manual-ref("user", "sec-boundary-conditions"))]

= Meteorological, Boundary and Other Data <ch-time-data>

#source-note(<shetran-data-requirements>)[Sections 4, 5, 8 and 9 of the report.]

Input lines refer to the #emph[User Guide].

== Meteorological data <sec-meteorological-data>

=== Full meteorological data <sec-full-meteorology>

Full meteorological data are given at regular intervals, normally hourly. For each interval the following are required:

- rainfall rate during the interval (mm/h)
- net radiation (#unit("W m^-2"))
- wind speed (m/s)
- air temperature (°C)
- slope of the curve of saturation vapour pressure against temperature (mb/°C)
- vapour pressure deficit of the air (mb)

The measured potential evapotranspiration (mm/h) can also be entered but is not essential.

*Meteorological data file (MED).* This file can be used if full data at regular intervals are available for the whole simulation. The data must be in the correct format. A program (`met2fullshe.f`, not part of the repository) converts data from a weather station with a Campbell logger to this format.
With a MED file the actual evapotranspiration can be calculated with the Penman-Monteith equation, or with the ratio of actual to potential evapotranspiration (@sec-et-parameters).
However, missing data are difficult to fill in, and the file is considerably larger than the rainfall (PRD) and potential evaporation (EPD) files.

*Rainfall file (PRD) and potential evaporation file (EPD).* Full meteorological data can be converted to rainfall in a PRD file and potential evaporation in an EPD file. A program (`met2she.f`, not part of the repository) converts data from a weather station with a Campbell logger.
The actual evapotranspiration can then only be calculated with the ratio of actual to potential evapotranspiration, as the information is not sufficient for the Penman-Monteith equation (@sec-et-parameters).
However, missing rainfall or potential evaporation is easy to fill in, and the files are considerably smaller than the MED file.

*Input lines.* In the evapotranspiration data file (ETD), #line("ET2") specifies whether a MED file or PRD and EPD files are used, and #line("ET4") the timestep of the data. #Line("ET6") specifies whether the MED file includes the potential evapotranspiration.

=== Hourly rainfall and potential evapotranspiration <sec-hourly-data>

Rainfall (PRD file) and potential evaporation (EPD file) are both read at regular intervals. As described above, the actual evapotranspiration is then calculated with the ratio of actual to potential evapotranspiration.
In the ETD file, #line("ET2") specifies that PRD and EPD files are used and #line("ET4") the timestep of the data in them.

=== Daily rainfall and potential evapotranspiration

The resolution of daily rainfall is not sufficient for SHETRAN. It must be disaggregated to hourly data, for which there are two main methods:

- The program RAINSIM, developed at the University of Newcastle, is based on the generalised Neyman-Scott rainfall model. It uses statistics of the daily rainfall to generate rainfall events and hence hourly rainfall.
- If hourly data are available from nearby weather stations, the timing of the rainfall events can be taken from them and the rainfall volumes from the daily data.

The resolution of daily evapotranspiration is sufficient. The hourly rainfall and the daily potential evaporation are then used in PRD and EPD files as in @sec-hourly-data.

=== Rainfall and air temperature

Daily potential evaporation can be calculated from the mean daily air temperature with the Blaney-Criddle formula. This is an empirical formula that also needs the daily percentage of the total annual daytime hours, which can be found in tables.
It has been developed further over the years, for example with monthly crop coefficients and with sunshine and wind data. For details of some versions see #cite(<burman1994>, form: "prose", supplement: [pp. 94–97 and 143–146]).
A Fortran program is available to calculate the daily potential evaporation with the formula. It can also be calibrated with monthly coefficients if measured potential evaporation is known nearby.

With the potential evaporation the procedure is as in the two sections above.

== Individual parameters <sec-individual-parameters>

*Basic timestep.* It is usually 1 or 2 hours, at most 2 hours, and is reduced automatically, for example during rainfall. The time of the output should be a multiple of it. It is set in #line("FR21").

*Maximum river discharge.* This value (#unit("m^3 s^-1")) is set slightly larger than the largest possible flow. If problems with the numerical solution produce a larger flow, the timestep is calculated again with half its length. The simulation only stops if even very short timesteps do not help. An approximate value is the catchment area (km#super[2]) × the maximum rainfall rate (mm/h) × 0.28. It is set in #line("FR21").

*Weirs.* The locations, the sill elevations, the downstream water elevation (at the edge of the catchment) and the coefficients should all be known from the design of the weir. The submergence ratio is usually set to 0.7. The weir coefficient depends on the size of the catchment, with approximately 6 for 1 km#super[2], 10 for 50 km#super[2] and 50 for 100 km#super[2]. These values are set in #line("OC38").

#changelog(
  ("0e91689", "2026-12-23", [Basic timestep above 2 hours: error 1070]),
  ("cbff9d7", "2026-12-23", [Flow above the maximum river discharge: the timestep is repeated]),
)

== Boundary data (optional) <sec-boundary-data>

=== Wells

Wells extract water from the subsurface. The water can be applied to another part of the catchment, if there is irrigation.

The number of well categories is specified in #line("VS11") in the VSD file and the number of wells in #line("VS12"). For each well #line("VS12a") contains the number of the element with the well and that of the element to which the water is applied (0 if it leaves the catchment). #Line("VS12b") contains the depths of the bottom and the top of the well screen below the ground, in this order.
The extraction rate over time is given in a WLD file in #breakpoint.

#cite(<parkin1999>, form: "prose") used a well in their simulation of a hillslope. A negative extraction rate in the WLD file accounted for water with a solute that was pumped into the catchment.

=== Springs

Springs move water from the subsurface to the surface. The number of springs is specified in #line("VS11"). For each spring #line("VS13a") contains the number of the element with the spring and that of the element to which the water is applied (0 if it is not within the catchment). #Line("VS13b") contains the depth of the spring source, the elevation of the discharge point and the spring coefficient.

The water is only applied to the other element if the optional #line("VS13c") contains the value 1. Without this line it is taken out of the ground and lost from the simulated catchment, whatever element is given. To apply it to the surface of the element with the spring, give the number of this element as the target.

The source must be within the soil and rock layers of the element (#line("VS08a")). The program does not check this, and a deeper spring has no effect.

=== Overland flow in or out of the catchment

*Flow data.* SHETRAN is often used for a complete hydrological catchment, but in some cases only for a part of it. For example, in the NELUP simulation of the Tyne valley @adams1995 the catchment was split into 15 subcatchments. The simulations of the lower subcatchments need the river discharges from the upper ones, and these can be supplied as overland flow boundary data.
Such data can also represent irrigation with water from outside the catchment, or force SHETRAN to produce given flows out of rivers or given overland flows.

The number of categories of flow (or flux) boundary conditions is specified in #line("OC21") and the element numbers in each category in #line("OC25"). The flows over time (#unit("m^3 s^-1")) of each category are given in an OFB file in #breakpoint.

*Head data.* These specify the surface water head (metres above ground) at any element. With a head of 1 m above ground, the element has a surface water depth of 1 m. The head can vary with time.

The number of categories of head boundary conditions is specified in #line("OC21") and the element numbers in each category in #line("OC23"). The heads over time (m) of each category are given in an OHB file in #breakpoint.

*Polynomial data.* These specify the overland flow in an element from the depth of the surface water and five coefficients:

#unnumbered($ Q = A H^4 + B H^3 + C H^2 + D H + E $)

#symbols[
  / $A$ to $E$: coefficients
  / $H$: depth of the surface water (m)
  / $Q$: flow (#unit("m^3 s^-1")); a positive value is a flow *out of* the element, unlike in the flow data above
]

This was used in the simulation of a hillslope plot in West Cumbria, UK, for the surface flow out of the bottom of the plot @parkin1999.

The number of categories is specified in #line("OC21"), the element numbers in each category in #line("OC27") and the five coefficients of each category in #line("OC29").

=== Lateral subsurface flow in or out of the catchment

The conditions apply to any soil or aquifer layer of any element. There are three types:

/ Flow data (#unit("m^3 s^-1")): specify the flow to or from a layer, positive into the catchment.
/ Head data (m): specify the head in a layer. The values are elevations if BHELEV in #line("VS02") is true, otherwise depths below the ground. In the simulation of a hillslope plot in West Cumbria @parkin1999 the head in the sand layer at the bottom of the plot was known over time from borehole measurements and was included in the simulation.
/ Head gradient data: specify the head gradient in a layer. In the same simulation the gradients at the sides of the plot were estimated over time for the sand layer by interpolation from borehole measurements. This enabled water to flow in and out of the sides of the plot.

The number of categories of each type is specified in #line("VS11"). Elements with such a condition are given the number from @tab-lateral-types in #line("VS14") and their category in #line("VS15"). Normally the condition applies to all layers. For categories that are limited to some layers, #line("VS16") contains the number of these categories, #line("VS16a") the number of layers and #line("VS16b") the layer numbers. The data over time for each layer in each category are given in the file in the table, in #breakpoint.

#figure(
  table(columns: 3, align: (left, center, center),
    table.header([Type], [Number in #line("VS14")], [File]),
    [Flow], [3], [LFB],
    [Head], [4], [LHB],
    [Head gradient], [5], [LGB],
  ),
  caption: [Lateral boundary conditions of the subsurface],
) <tab-lateral-types>

#code-warning(source: "VSmod.f90, VSBC")[
  Head gradient data have no effect. The program gives warning 1082, and the boundary is treated as impermeable.
]

=== Flow in or out of the base of the catchment

*Flow data.* Normally there is no flow through the base of a catchment. In some cases, however, the base is not an impermeable layer, for example if there is flow to or from a deep aquifer. This flow (#unit("m s^-1"), positive into the catchment) can be specified for any element.

The number of categories of base flow conditions is specified in #line("VS11"). Elements with such a condition are given the number 6 in #line("VS17") and their category in #line("VS18"). The flows over time of each category are given in a BFB file in #breakpoint.

*Head data.* These specify the head at the base of any element. The values are always elevations (m above datum); BHELEV in #line("VS02") applies only to lateral heads. In the simulation of a hillslope plot in West Cumbria @parkin1999 the whole base had a head of −1 m.

The number of categories of head conditions at the base is specified in #line("VS11"). Elements with such a condition are given the number 7 in #line("VS17") and their category in #line("VS18"). The heads over time of each category are given in a BHB file in #breakpoint.

*Free drainage* can be specified for any element. The number of categories is specified in #line("VS11"). Elements with free drainage are given the number 8 in #line("VS17") and their category in #line("VS18").

#code-warning(source: "VSmod.f90, VSLOWR")[
  Free drainage has no effect; the program gives warning 1082, and the base is treated as impermeable. A small flow out of the base or a fixed head can be used instead.
]

== Snowmelt data (optional) <sec-snowmelt-data>

The accumulation and melting of a snowpack have an important effect on the hydrology of a catchment. If the snowmelt component is used, precipitation is considered to be snow when the air temperature is below 0~°C. There are two methods to simulate the melting: the degree-day factor and the energy budget. For the equations see #manual-ref("theory", "ch-snowmelt").

=== Degree-day factor

This is the simpler method. It relies on the fact that, of all meteorological variables, the air temperature is usually the most highly correlated with the rate of snowmelt @zuzel1975.
The snowmelt depends on the air temperature (the program lets snow melt only above 2~°C, see #manual-ref("theory", "ch-snowmelt")), on the degree-day factor and on the specific gravity of the snow, which is usually around 0.1 for new snow and increases as the snow gets older.

The degree-day factor is empirical and varies considerably between sites, depending for example on the vegetation, slope, aspect and weather patterns. #cite(<morris1985>, form: "prose", supplement: [p. 159]) gives values for several sites. #cite(<martinec1975>, form: "prose", supplement: [p. 91]) shows that the simulation can be improved by modifying the factor for the snow density.
Take care with the units:

- #cite(<morris1985>, form: "prose"): mm of water day#super[−1] °C#super[−1]
- #cite(<martinec1975>, form: "prose"): cm of water day#super[−1] °C#super[−1]
- SHETRAN: mm of snow s#super[−1] °C#super[−1]

The method needs the air temperature, either from a meteorological data file (MED, @sec-full-meteorology) or from the files of maximum and minimum temperature (#manual-ref("user", "sec-temperature-files")). The snowmelt component does not use the other data in a MED file, although the evapotranspiration component may need them.

=== Energy budget

This is the more complex method. It is intended for full meteorological data (@sec-full-meteorology), from which it calculates the fluxes to and from the snowpack: net radiation, heat gained by convection from the air, from condensed vapour, from precipitation and from the underlying ground. #cite(<kuusisto1986>, form: "prose") collected the contributions of these fluxes for several sites.

The snowpack needs an aerodynamic roughness (m), zero plane displacement and anemometer height, see #manual-ref("theory", "eq-resistance"). The meteorological data file (MED) must contain precipitation, net radiation, wind speed, air temperature, the slope of the curve of saturation vapour pressure against temperature and the vapour pressure deficit of the air. The default specific gravity of the snow and the initial snow temperature must also be specified.

=== Input lines

The method is chosen in #line("SM4") in the SMD file:

- For the degree-day factor, #line("SM4") also contains the factor and the specific gravity of the snow.
- For the energy budget, #line("SM4") also contains the initial snow temperature and the specific gravity of the snow. #Line("SM6") contains the aerodynamic roughness, zero plane displacement and anemometer height of the snowpack, and #line("SM6b") the element number of each meteorological station.

=== Initial snowpack

*Depth.* The depth of the snowpack at the start of the simulation should be measured. In many cases there is no snowpack and the depth is zero.
A depth that is zero or uniform is specified in #line("SM4") and its value (mm) entered in #line("SM8"). A depth that varies in space is specified in #line("SM4") and entered for every element (mm) in lines #input-line("SM10") and #input-line("SM11").

*Density.* SHETRAN needs the specific gravity of the snow. For a uniform snowpack it is specified in #line("SM4"), for one that varies in space in lines #input-line("SM13") and #input-line("SM14").

=== Calibration and validation of the snowmelt

To test the snowmelt component, the discharge at the outlet is needed for a period with snowmelt (for the normal procedures see @sec-calibration-data).
#cite(<bathurst1996>, form: "prose") used the component in simulations of the Reynolds Creek catchment, Idaho, USA, for two weeks with snowmelt. They considered both methods:

- For the energy budget they used measured values and calibrated the other parameters within physically realistic limits. The simulated and measured discharge at the outlet agreed well.
- With the degree-day factor, calibration also led to good agreement, but the calibrated factor was relatively large compared with measured values.

More detailed calibration and validation is possible with measured snow depths throughout a catchment.
