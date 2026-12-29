#import "../../manual_common/boxes.typ": code-warning, source-note, symbols, unit, unnumbered
#import "../../manual_common/links.typ": input-line, manual-ref
#let line(code) = [line #input-line(code)]
#let Line(code) = [Line #input-line(code)]

= Physical Properties <ch-physical-properties>

#source-note(<shetran-data-requirements>)[Section 3 of the report.]

#cite(<dhi1991>, form: "prose") describe in detail how to prepare the physical properties for a simulation. In that project the SHE modelling system, an earlier version of SHETRAN, was transferred to the National Institute of Hydrology, India, and applied to several catchments.
Their report focuses on obtaining soil data from field measurements and also has some information on vegetation, overland flow and channel parameters. It is not cited again in the sections below.

Input lines refer to the #emph[User Guide].

== Porosity <sec-porosity>

The porosity of a soil or rock is the volume fraction of water when it is saturated. The values for soils range from 0.3 for sand to 0.6 for clay, and for rocks from 0 for dense crystalline rock up to 0.5 for fractured karst limestone or basalt @freeze1979[pp. 37–39].

It is usually measured by drying a sample in an oven at 105~°C. The porosity is the difference between the density of the grains and the density of the dry soil or rock, divided by the density of the grains @freeze1979[p. 337].
It can also be estimated from the particle size distribution or the soil classification, see @sec-characteristic. Values for many aquifers in England and Wales are given by #cite(<bgs1997>, form: "prose").

The porosity of each soil is specified in #line("VS05").

== Soil moisture characteristic function <sec-characteristic>

The relationship between the soil water potential ($psi$) and the soil water content ($theta$) is known as the soil moisture characteristic function or the soil water retention curve.
The most important factor is the composition of the soil in texture and structure, although organic matter is sometimes important. With hysteresis there may be a family of curves instead of a single one, depending on the history of wetting and drying. This is not included in SHETRAN.

The $psi$-$theta$ relationship is also required for any rock in the catchment.

=== Pairs of $psi$-$theta$ values

Pairs of values for soils can be measured in the laboratory and in the field @ragab1990[pp. 6–18] @marshall1988[pp. 57–81]. Relationships have also been collected for a wide variety of soil types @case1983 @panian1987, and these curves could be adapted if something is known about the soils.

More than 5 pairs of $psi$-$theta$ values for a soil can be used directly. SHETRAN obtains the values in between with cubic splines.
The other method is to fit a curve with the van Genuchten parameters $alpha$ and $n$ @vangenuchten1980. Together with the saturated and the residual moisture content they fully describe the relationship. A Fortran program is available to convert $psi$-$theta$ values into van Genuchten parameters.
#cite(<panian1987>, form: "prose") contains fitted parameters for a wide variety of soil types.

There are few data for rocks. Van Genuchten parameters have been fitted for several sandstones in the United Kingdom @digges1998. They have also been used in SHETRAN simulations of coal aquifers @adams1999 and of a fractured slate at Slapton Wood, South Devon @bathurst2004.

=== Soil texture

The soil texture is the size distribution of the particles in a soil. The British Standards Institution defines sand as particles between 0.05 mm and 2.0 mm, silt between 0.002 mm and 0.05 mm, and clay less than 0.002 mm.

Many measurements relate soil texture to soil water potential. #cite(<saxton1986>, form: "prose") fitted equations to such data. If the percentages of clay and sand are known, the soil water potential can be estimated for a range of moisture contents (a Fortran program is available). This gives pairs of $psi$-$theta$ values.
They are statistical estimates that consider only the influence of texture, so they are less accurate than measured pairs. Without measurements, however, they are very useful.
Soils with particles bigger than 2 mm (gravel) or with more than 60 % clay are outside the range of the equation, and the results must be used with care.

The pairs of values can then be used directly or converted to van Genuchten parameters.

=== Descriptive soil classification

Soils are named after their proportions of clay, silt and sand. @fig-soil-triangle shows the British classification. For example, a soil with 65 % sand, 25 % silt and 10 % clay is a sandy loam.

In the field soils can easily be classified by feel and texture @wiesner1970[pp. 32–37]. They can also be classified by measuring the size distribution. The library of typical values can then be used (@app-soil).
This simplifies the true function in several ways. The size distribution is only similar to the one in the library, and the values in the library take only the texture into account, while other factors are important too.

=== Input lines

#Line("VS05") specifies for each soil or rock type whether van Genuchten parameters are used, and their values. If pairs of $psi$-$theta$ values are used instead, this is specified in #line("VS05") and the pairs are given in #line("VS05a"). For the spatial distribution see @sec-soils and @sec-geology.

=== Further reading

#cite(<ma1999>, form: "prose") consider the Brooks-Corey and van Genuchten functions and the conversion between them. #cite(<chen1999>, form: "prose") consider the variability and uncertainty in the use of the soil moisture characteristic function.

== Saturated conductivity <sec-saturated-conductivity>

The saturated conductivity ($K_"sat"$) is the discharge per unit area through a saturated medium at a unit hydraulic gradient. It varies considerably in soils, from less than 0.01 m/day for clay to over 100 m/day for gravel alluvium. The range is even larger in rocks, from less than 10#super[−6] m/day for unfractured igneous rock to over 10 m/day for karst limestone @freeze1979[pp. 26–30].

For measurements see #cite(<marshall1988>, form: "prose", supplement: [pp. 95–97]) and #cite(<ragab1990>, form: "prose", supplement: [pp. 18–31]).
Without them the conductivity can be estimated from the particle size distribution @ragab1990[pp. 52–55] @vukovic1992 or from the soil classification @rawls1982, see @app-soil. Values for many aquifers in England and Wales are given by #cite(<bgs1997>, form: "prose").

The saturated conductivity of each soil and rock is specified for the x, y and z directions in #line("VS05").

== Conductivity function <sec-conductivity-function>

The hydraulic conductivity ($K$) of a soil is greatest when the soil is saturated ($theta = theta_"sat"$), as water then flows through the whole pore space.
When the soil dries out, the larger pores no longer hold any water. The flow is confined to the smaller pores and the conductivity decreases, also because the path of the flow becomes more tortuous.
As for the characteristic function, the composition of the soil in texture and structure is the most important factor.

The conductivity function is also required for any rock in the catchment, but there are few data on $K$-$theta$ values for rocks.

#code-warning(source: "VSmod.f90, VSSOIL")[
  The program uses an Averjanov function with $n = 2$ for *all* soils and rocks. Pairs of $K$-$theta$ values, the van Genuchten parameters and other values of $n$ have no effect on the conductivity. Do not choose the Averjanov function in line #input-line("VS05") (number 4): the program then stops with an error message. The methods below are described as in the report.
]

=== Pairs of $K$-$theta$ values

#cite(<ragab1990>, form: "prose", supplement: [pp. 33–44 and 55–58]) describe measurements in the field and in the laboratory and methods to predict the values. The collection of #cite(<case1983>, form: "prose") also contains $K$-$theta$ values, which could be adapted.

More than 5 pairs of $K$-$theta$ values for a soil can be used directly if pairs of $psi$-$theta$ values are used as well. SHETRAN obtains the values in between with cubic splines.

It is also possible to fit an Averjanov function to the pairs. In this function the relative conductivity ($K \/ K_"sat"$) is the effective saturation of the soil to the power $n$, which depends on the soil type @mualem1978. Values of $n$ range from 1.0 to more than 20, normally from 2.5 to 4.0. This again requires pairs of $psi$-$theta$ values.

With van Genuchten parameters neither pairs of $K$-$theta$ values nor the Averjanov function can be used. The $K$-$theta$ relationship is then given by the parameters and the saturated conductivity.

For many rock types van Genuchten parameters were found not to describe the $K$-$theta$ relationship adequately. For simulations with rocks, an Averjanov function or pairs of $K$-$theta$ values allow the most flexibility. For example, in the chalk of the Kennet catchment van Genuchten parameters gave poor results, and an Averjanov function with $n$ of approximately 20 gave the best ones.

=== Soil texture or descriptive soil classification

If the soil texture or the soil classification is known, the parameter $n$ of the Averjanov function can be estimated from it @mualem1978[table 2]. Use this method together with pairs of $psi$-$theta$ values.
With van Genuchten parameters the $K$-$theta$ relationship is given by the parameters and the saturated conductivity.

=== Input lines

#Line("VS05") specifies for each soil or rock type which method is used, and the van Genuchten parameters or the exponent $n$ of the Averjanov function. Pairs of $K$-$theta$ values are given in #line("VS05a"). For the spatial distribution see @sec-soils and @sec-geology.

== Specific storativity <sec-storativity>

The specific storativity is important in confined aquifers. It is the volume of water released from an area of confined aquifer per unit decline in head. The pores of a confined aquifer are not drained. Water is released from "elastic storage" by the expansion of the water and the compaction of the aquifer.

According to #cite(<younger1993>, form: "prose") the most important factor is the compressibility of the aquifer. With typical values and an assumed porosity of 15 % the estimated specific storativity ranged from $9.8 times 10^(-3)$ #unit("m^-1") for clay aquifers, to $1.05 times 10^(-5)$ #unit("m^-1") for coarse sand, medium gravel or highly fissured rock, to $7.46 times 10^(-7)$ #unit("m^-1") for unfissured rock.

The specific storativity (#unit("m^-1")) of each soil is specified in #line("VS05").

== Vegetation cover indices <sec-cover-indices>

The vegetation cover indices define how the vegetation covers the land surface. SHETRAN uses two:

- The *plant area index* (PLAI) is the proportion of the ground that is covered by vegetation when it is in leaf. The rest is always bare.
- The *canopy leaf area index* (CLAI) is the ratio of the total leaf area to the area of ground covered by vegetation. For some vegetation types, e.g. deciduous forest or arable land, it varies with the time of year. This can be included in the model.

The indices are used in a model of the type of #cite(<rutter1971>, form: "prose") that divides the precipitation between the land surface and the canopy (see #manual-ref("theory", "sec-interception")). SHETRAN is not very sensitive to them.

=== Measurements

The plant area index can be measured by analysing each vegetation type in the catchment. It ranges from 0 without vegetation to 1 when the vegetation covers the land surface completely.

The canopy leaf area index can be measured in a similar way, although it often varies with the seasons, for example from around 0.1 for forests in winter to up to 6 in summer. Values greater than 1 mean that some leaves lie under others. If the value is greater than one, SHETRAN uses the value one.
Measured seasonal values for several crops are given by #cite(<burman1994>, form: "prose", supplement: [pp. 155–157]).

=== Standard vegetation types

@sec-canopy-library gives values for standard vegetation types. The plant area index ranges from 0.3 for urban areas to 1.0 for forests, and the canopy leaf area index at its seasonal maximum from 1 to 6.
For some vegetation types, particularly arable and deciduous land, the value can be considerably smaller at certain times of the year, and values that vary with time should be used.

=== Input lines

The values of each vegetation type are entered in #line("ET8"). Plant area indices and canopy leaf area indices that vary with time are entered in lines #input-line("ET10"), #input-line("ET12") and #input-line("ET14").

== Canopy storage <sec-canopy-storage>

The canopy storage capacity is the largest quantity of water that the parts of the vegetation above the ground can hold. It is usually expressed as an average depth of water (often in mm). Further intercepted water drips from the canopy or runs down the stems.
The capacity depends on the surface area of the leaves, their roughness, orientation and arrangement, and the forces of wind and gravity that dislodge them.

The value is used in the Rutter model together with the vegetation cover indices (@sec-cover-indices) and the drainage parameters (@sec-drainage-parameters) to calculate the water on the canopy at any time, and from this the evaporation of intercepted rainfall. SHETRAN is not very sensitive to the canopy storage capacity.

It is generally higher for forest than for other vegetation. This and the lower aerodynamic resistance of forests (@sec-resistance-literature) are the reasons for the high evaporation of intercepted water in forests.
#cite(<zinke1967>, form: "prose") found that interception losses commonly are 15 to 40 % of the annual precipitation in coniferous forests and 10 to 25 % in deciduous forests (see also #manual-ref("theory", "sec-tall-vegetation")).

=== Measurements

Traditionally the canopy storage is measured indirectly. Rainfall is measured inside and outside the vegetation, and the storage is calculated with some assumptions on the process of interception.
#cite(<klaassen1998>, form: "prose") consider direct measurements with microwave transmission and compare the results with those of other methods, such as weighing trees and the attenuation of gamma rays.

=== Literature values

#cite(<zinke1967>, form: "prose") compiled values of the canopy storage capacity for forests. They range from 0.1 to 2.0 mm for deciduous forest and from 0.3 to 8.0 mm for coniferous forest. #cite(<klaassen1998>, form: "prose") have similar values for forests.
#cite(<leyton1967>, form: "prose") compiled values for several types of vegetation, which range from 0.007 to 0.026 for grassland and from 0.036 to 0.090 for bracken (the report does not give the unit, which is probably inches). The values compiled by #cite(<rutter1975cycle>, form: "prose") for several vegetation types are in the same range.
@sec-canopy-library gives values for seven standard vegetation types.

=== Input lines

The value of each vegetation type is entered in #line("ET8"). Canopy storage that varies with time is entered in lines #input-line("ET10"), #input-line("ET12") and #input-line("ET14").

== Drainage parameters <sec-drainage-parameters>

The drainage parameters define how water drains from the canopy to the ground. The equation of #cite(<rutter1971>, form: "prose") has two parameters. The Rutter $k$ (drainage rate) is the rate of drainage when the canopy is at its storage capacity. The Rutter $b$ is used in an exponential function and describes how the drainage falls as the canopy dries.
SHETRAN is not very sensitive to them.

Literature values for both parameters are given by #cite(<rutter1971>, form: "prose"), #cite(<rutter1975>, form: "prose"), #cite(<calder1990>, form: "prose", supplement: [p. 11]) and #cite(<dunn1995>, form: "prose"). Values for $k$ range from $3.3 times 10^(-5)$ to $4.6 times 10^(-6)$ mm/s and those for $b$ from 1.76 to 5.1 #unit("mm^-1").

@sec-canopy-library gives values for standard vegetation types. The Rutter $k$ (CK in SHETRAN) is $1.4 times 10^(-5)$ mm/s and the Rutter $b$ (CB in SHETRAN) 5.1 #unit("mm^-1").

Both parameters are entered for each vegetation type in #line("ET8").

== Root density function <sec-root-density>

The root density function defines the total rooting depth and the proportion of roots in each cell. The sum of the root densities should therefore be equal to one.
The function is used to estimate how much water transpiration removes at each depth: the more roots, the greater the transpiration. SHETRAN is not very sensitive to it, and an approximate function is generally satisfactory.

=== Measurements and literature values

Root density functions can be measured by digging soil pits for different vegetation types in different parts of the catchment and analysing the rooting depth and the proportion of roots at several depths.

Literature values can also be used:

- #cite(<gregory1988>, form: "prose", supplement: [pp. 119–141]) summarises experiments that measured the maximum rooting depth and the root density function of several crops.
- #cite(<burman1994>, form: "prose", supplement: [pp. 115–117]) describe several experiments on the root density function. They also give a simple rule of thumb: the rooting depth is divided into quarters from the surface, which have 40 %, 30 %, 20 % and 10 % of the roots.
- #cite(<dunn1995>, form: "prose") estimated the rooting depth of eight vegetation types for a SHETRAN simulation. The maximum was 3 m for forest. The roots decreased exponentially from the ground surface to this depth.

Literature values must be used with care, because the roots depend strongly on the physical conditions and the nutrients in the soil @gregory1988[pp. 119–141].

=== Standard vegetation types

@sec-root-library gives values for standard vegetation types. The maximum rooting depth must be less than or equal to the maximum depth of the soil column.

=== Input lines

The root density function is entered as the proportion of roots in each cell, starting at the ground surface, and not by depth. The number of cells with roots is entered for each vegetation type in #line("ET8"). For each of these cells there is a #line("ET18") with the depth of the cell below the ground surface (which is read but not used) and the proportion of roots in the cell.

== Evapotranspiration parameters <sec-et-parameters>

Evapotranspiration is based on the model of #cite(<rutter1971>, form: "prose"). #cite(<gash1978>, form: "prose") applied this model to a forest canopy.
The rainfall intercepted by the canopy, the drainage from the canopy and the rainfall that reaches bare ground are calculated with the vegetation cover indices (@sec-cover-indices), the canopy storage capacity (@sec-canopy-storage) and the drainage parameters (@sec-drainage-parameters).
Water can then evaporate from the canopy and from bare soil, and plants can transpire.

This evapotranspiration can be calculated in two ways:

- with the *Penman-Monteith equation* @monteith1965, which uses full meteorological data (@sec-full-meteorology) and aerodynamic and canopy (or surface) resistances (@sec-resistance-literature and @sec-resistance-simulations[]);
- with a *given potential evaporation* (@sec-hourly-data), e.g. the reference crop evaporation of Penman, which is modified for the soil moisture (@sec-ratio-literature and @sec-ratio-standard[]).

Both methods give satisfactory results. The main problem is that a given potential evaporation underestimates the evaporation of intercepted water from tall vegetation, see #manual-ref("theory", "sec-tall-vegetation").

The potential evaporation $E_"p"$ is that of an open water surface, the reference crop evaporation $E_"rc"$ that of short grass which is not short of water. For the exact definitions see the same section.

=== Aerodynamic and canopy resistance: measurements and literature values <sec-resistance-literature>

The Penman-Monteith equation needs aerodynamic and canopy resistances and is very sensitive to them @beven1979. SHETRAN simulations are sensitive to them as well.

The *aerodynamic resistance* $r_"a"$ depends on the friction of air flowing over the vegetation. There are several methods to calculate the value @burman1994[pp. 87–90], but all are to a large part empirical.
One method can be used directly in SHETRAN. It calculates the value from the profile of the wind velocity with the logarithmic boundary layer equation. Besides the wind speed it needs the zero plane displacement and the roughness height of the vegetation, see #manual-ref("theory", "eq-resistance").

The *canopy resistance* $r_"c"$ here is the bulk stomatal resistance of the whole plant canopy. It also takes into account how dry the soil is.
Equations for wet soils have been developed that depend on the leaf area index @burman1994[pp. 89–90].
#cite(<thompson1981>, form: "prose") calculate evapotranspiration with the Penman-Monteith equation in the model MORECS. They recommend values for several types of vegetation, from 40 s/m for cereals to 120 s/m for upland vegetation. #cite(<burman1994>, form: "prose", supplement: [pp. 147–148]) summarise these values and those of #cite(<szeicz1969>, form: "prose").

The same pages summarise how canopy resistances respond to changes in soil water. The resistance often increases dramatically. For example, #cite(<szeicz1969>, form: "prose") found an increase from 26 s/m to 400 s/m for a grass-clover crop in Denmark, and #cite(<russell1980>, form: "prose") one from 30 s/m to 180 s/m for a barley plot.

=== Aerodynamic and canopy resistance: SHETRAN simulations <sec-resistance-simulations>

#cite(<dunn1995>, form: "prose") used aerodynamic and canopy resistances for eight vegetation types in the Tyne valley, northern England.
The aerodynamic resistances were calculated with the logarithmic boundary layer equation for average wind speeds and then kept fixed. They ranged from 6 s/m for evergreen forests to 150 s/m for urban areas.
The canopy resistances were taken from the literature, and the evapotranspiration was checked against field measurements. The values in wet soils ranged from 90 s/m for arable land to 500 s/m for felled areas. They were increased as the soils dried out.

=== Ratio of actual to potential evapotranspiration: literature values <sec-ratio-literature>

Without full meteorological data the reference crop evaporation ($E_"rc"$) can be calculated with the Penman equation or with simpler methods, see @sec-meteorological-data. Generally these give the value for short grass that is freely supplied with water, although care should be taken about what exactly has been measured.
In SHETRAN intercepted water evaporates at this rate, which is too low for taller vegetation, such as forests (#manual-ref("theory", "sec-tall-vegetation")).
Transpiration and evaporation from bare soil can also occur at this rate but are modified with a function that is entered into SHETRAN, the ratio of actual to potential evapotranspiration. It can take into account a crop coefficient and a soil water coefficient:

#unnumbered($ E_"a" = K_"c" K_"s" (theta) thin E_"rc" $)

#symbols[
  / $K_"c"$: crop coefficient
  / $K_"s" (theta)$: soil water coefficient
  / $K_"c" K_"s" (theta)$: ratio of actual to potential evapotranspiration ($E_"a" \/ E_"rc"$), which is entered into SHETRAN
]

The *crop coefficient* depends on many factors, especially on the stage of growth. #cite(<wallace1995>, form: "prose") gives details on other factors.
#cite(<shuttleworth1993>, form: "prose", supplement: [pp. 4.41–4.44]) gives values for a wide variety of agricultural crops at different stages of their growth and in different climates. They typically range from 0.3 at the start of the growing season to 1.2 in mid-season. Grassland changes less over the year, from around 0.9 to 1.05.
For forest the coefficient is generally around 0.8, less than for grassland, so there is less transpiration. In SHETRAN a higher value is generally used for forests, see @sec-et-library.

Several relationships have been suggested for the *soil water coefficient* @rutter1975cycle @calder1983, although it depends on the plant, the climate and the soil. #cite(<feddes1976extraction>, form: "prose") found that a function that falls linearly as the soil moisture drops from field capacity to wilting point worked well.

A number of experiments have tried to find the function, e.g. for alfalfa in Arizona, USA @vanbavel1967, a grass-clover crop in Denmark @szeicz1969, saltbush and upland cotton in Australia @palmer1964 and barley in the UK @russell1980. Generally the coefficient was 1 from saturation to about 50 to 80 % of the field capacity and then fell to 0 at wilting point.

=== Ratio of actual to potential evapotranspiration: standard vegetation types <sec-ratio-standard>

@sec-et-library gives the ratio $E_"a" \/ E_"rc"$ for a number of standard vegetation types. The values were developed from the measurements and literature values in @sec-ratio-literature and from previous SHETRAN simulations @parkin1996 @lukey1995-mediterranean. They had to be modified for different climates, and the simulation is sensitive to them.

=== Input lines

MODE in #line("ET8") specifies for each vegetation type which method is used:

- With aerodynamic and canopy resistances, #line("ET8") also contains the aerodynamic resistance (or the anemometer height, zero plane displacement and roughness height of the vegetation). The canopy resistance is specified in #line("ET8") if it does not depend on the wetness of the soil, and in #line("ET16") if it does.
- The ratio of actual to potential evapotranspiration is specified in #line("ET16").

== Channel cross-sections <sec-cross-sections>

Every link needs a channel cross-section. It is defined by pairs of the width of the channel and the height above its bed. The first pair is the width of the bottom at a height of zero, the last pair the width and depth of the full channel. Pairs in between can define the shape, so any symmetrical cross-section of straight lines is possible.

Channel cross-sections can easily be measured. Although the size of the channel is important, an approximate cross-section is accurate enough for SHETRAN.

Categories of similar shapes are defined in lines #input-line("OC31"), #input-line("OC33") and #input-line("OC34"), with the category of each link in #line("OC36"). Individual cross-sections are defined in lines #input-line("OC31"), #input-line("OC36") and #input-line("OC37").

== Roughness in river channels <sec-channel-roughness>

Water in the channels is routed with the diffusive wave approximation of the St. Venant equations. This needs a roughness coefficient, which in SHETRAN is the Strickler coefficient, the inverse of Manning's $n$. The higher the Strickler coefficient, the smaller the roughness and the faster the flow.

Values are fairly well defined for flow in open channels. For example, #cite(<chow1973>, form: "prose", supplement: [pp. 116–123]) has pictures of several open channels with their Manning coefficients.

The Strickler coefficient of each channel link is specified in #line("OC36").

== Roughness on land <sec-land-roughness>

Water arises at the surface when the rainfall exceeds the infiltration (infiltration excess) or when the groundwater table rises to the surface (saturation excess).
It is routed overland in the x and y directions with the diffusive wave approximation of the St. Venant equations.

These equations need one parameter, an effective roughness coefficient. According to #cite(<engman1986>, form: "prose") it includes the effects of "raindrop impact, channelization of flow, obstacles such as litter, crop ridges, rocks, and roughness from tillage, the frictional drag over the surface, and erosion and transport of sediment".
In SHETRAN it is the Strickler coefficient, as for the channels (@sec-channel-roughness).

=== Literature values

#cite(<engman1986>, form: "prose") gives Manning coefficients for overland flow on several types of soil surface, and #cite(<mohamoud1992>, form: "prose") more values for tilled soils. The inverse of these values is the Strickler coefficient. It ranges from 2 for deep grassland to 100 for concrete.

However, these values come from small erosion plots and have their limits, in particular for very high or low rainfall intensities, for overland flow that gathers in channels, and for long slopes with deep surface water.

=== Input lines

The same value for the whole catchment is specified with lines #input-line("OC1a") and #input-line("OC3a"). Categories of similar vegetation or soil types are specified with lines #input-line("OC1a"), #input-line("OC3a") (CDRS = 0), #input-line("OC4") for the values, #input-line("OC16") for the x direction and #input-line("OC19") for the y direction. Values for each grid square are specified with lines #input-line("OC1a"), #input-line("OC3a"), #input-line("OC16") for the x direction and #input-line("OC19") for the y direction.
