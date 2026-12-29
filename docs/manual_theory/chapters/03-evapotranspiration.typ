#import "../../manual_common/boxes.typ": code-warning, source-note, symbols, unit
#import "../../manual_common/links.typ": manual-ref
#import "../figures/evapotranspiration.typ": canopy-cover, et-processes, et-ratio, transpiration-model

= Evapotranspiration and Interception <ch-evapotranspiration>

#source-note(<shetran-water-flow>)[Section 3 of the report. The equation numbers are the same.]

== Introduction

The evapotranspiration/interception (ET) module calculates (see @fig-et-processes):
- potential evapotranspiration from vegetation, soil, and free water surfaces;
- evaporation from a wetted canopy;
- evaporation from bare soil and from dry channels (for the latter see the box in @ch-bank-elements);
- evaporation from a free water surface;
- plant transpiration;
- plant uptake from soil in the root zone;
- canopy storage;
- drainage from a canopy;
- net precipitation beneath a canopy.

It is assumed that the temperature is above 0~°C and that there is no snowpack.
Otherwise, responsibility for modelling the processes is devolved to the snowmelt (SM) module (@ch-snowmelt).

Depending on the availability of data several different versions of the model can be applied, involving finer or coarser representations of the processes and requiring more or fewer data.

#figure(et-processes,
  caption: [Processes modelled in the evapotranspiration/interception module],
) <fig-et-processes>

== Evapotranspiration <sec-et>

The evapotranspiration model calculates actual evapotranspiration and translates it into a loss term describing uptake of water by plant roots and its transpiration for dry, partially wet, and fully wet conditions.
The loss term is then used in the calculation of soil moisture changes by the variably saturated subsurface module.

Both actual and potential evapotranspirations are calculated.
Potential evapotranspiration is that which occurs when the supply of water to the plant/soil system with a dry canopy is unlimited.
It is assumed to depend only on meteorological conditions and the radiational and aerodynamic properties of the soil and plant cover, and to be independent of flow conditions within the soil and of the physiological restrictions on evapotranspiration within the root/plant system.
It is calculated using Penman's combined energy balance/turbulent transfer equation @penman1948 as:

$ E_p = (R_n Delta + display((rho c_p delta e) / r_a)) / (lambda (Delta + gamma)) $ <eq-penman>

where:

#symbols[
  / $E_p$: potential evapotranspiration
  / $R_n$: net radiation
  / $Delta$: rate of increase with temperature of the saturation vapour pressure of water at air temperature
  / $rho$: density of air
  / $c_p$: specific heat of air at constant pressure
  / $delta e$: vapour pressure deficit of the air
  / $r_a$: aerodynamic resistance to transport of water vapour from the canopy to a plane 2 m above it
  / $lambda$: latent heat of vaporization of water
  / $gamma$: psychrometric constant given by
]

$ gamma = (p c_p) / (sigma lambda) $ <eq-psychrometric>

where:

#symbols[
  / $p$: atmospheric pressure
  / $sigma$: ratio of density of water vapour to density of air (approximately 0.622)
]

The program does not calculate $gamma$ but uses fixed values: $gamma = 0.659$ mb/°C, $lambda = 2465000$ J/kg, $rho = 1.2$ kg/m#super[3] and $c_p = 1003$ J/kg/°C.

The value of the aerodynamic resistance $r_a$ can be given as a constant, or else calculated from the wind velocity profile if the necessary data are available.
In the latter case, $r_a$ is defined by

$ r_a = (rho u) / tau_0 $ <eq-resistance-definition>

where $tau_0$ = the shear stress between the air flow and the boundary and $u$ = the windspeed 2 m above the canopy.
If the standard logarithmic boundary layer equation is used to represent the velocity profile of the wind @asce1976 then

$ r_a = 1 / (kappa^2 u) [ln((z - d) / z_0)]^2 $ <eq-resistance>

where $d$ = zero plane displacement (assumed to be $0.75 h$); $z_0$ = roughness height (assumed to be $0.1 h$); $h$ = the vegetation stand height; $z$ = the height of the anemometer ($z = h + 2$ m for the windspeed measured 2 m above the canopy); $kappa$ = von Kármán constant (= 0.41).

The zero plane displacement is a mathematical correction introduced to ensure that the relationship between velocity and the logarithm of (corrected) height is linear.
It is required because the velocity may not be zero at the datum level $z = z_0$, owing to the effects of boundary roughness and flow turbulence.
Thus velocity is assumed to be zero at the level $z = d + z_0$.

Actual evapotranspiration should have the potential rate as an upper limit and otherwise be reduced by restrictions in the supply of water from the soil to the roots or by physiological controls (such as stomatal resistance) within the plants.
However, even with an unlimited water supply the factors affecting evapotranspiration are not well understood and an operational model of the process must inevitably contain simplifications.
Two approaches are used in SHETRAN, giving flexibility and allowing the model to be adapted to whatever is known of local conditions.
In the first (Penman-Monteith model, @sec-penman-monteith), actual evapotranspiration at subpotential rates is assumed to be limited by vegetational factors, particularly the stomatal resistance to movement of water.
In the second (@sec-soil-control), the limitation is assumed to be due only to the resistance of the unsaturated soil to water movement.

=== Model based on vegetative control of actual evapotranspiration (Penman-Monteith model) <sec-penman-monteith>

#cite(<monteith1965>, form: "prose") modified Penman's combined energy balance/turbulent transfer equation (@eq-penman) for predicting potential evapotranspiration by including a factor accounting for the resistance to water movement of the evaporating surface.
The resistance can be thought of as a physiological resistance, closely related to the average stomatal resistance to vapour flux, and is described by a canopy resistance factor.
The equation used in the model is @monteith1965:

$ E_a = (R_n Delta + display((rho c_p delta e) / r_a)) / (lambda [Delta + gamma (1 + display(r_c / r_a))]) $ <eq-penman-monteith>

where

#symbols[
  / $E_a$: actual evapotranspiration
  / $r_c$: canopy resistance to water transport from some region within or below the transpiring surface to the surface itself, being zero for a wet canopy (evaporation is already occurring at the potential rate) and equal to average stomatal resistance in dry conditions
]

The other terms are as defined for @eq-penman.
In the model, $r_c$ can be defined as a constant or as a function of soil moisture tension.

=== Model based on soil moisture control of actual evapotranspiration <sec-soil-control>

For this alternative to the Penman-Monteith equation it is assumed that the conditions of unsaturated flow through the soil limit the losses from the soil to the roots and from the ground surface.
A simplified approach to the calculation of evapotranspiration is presented by #cite(<feddes1976>, form: "prose") in which the complexities of the soil/plant/atmosphere system are represented by the following lumped analogue.

Under conditions drier than some wilting point $psi_w$ and wetter than some anaerobiosis point $psi_s$ (where $psi$ = soil moisture tension), plants do not take up water from the soil so actual evapotranspiration is zero.
Between $psi_s$ and some arbitrary pressure head $psi_L$ at which soil water begins to limit plant growth, water uptake is considered to take place at the potential rate, i.e. actual evapotranspiration equals potential evapotranspiration calculated by @eq-penman.
For $psi_w < psi < psi_L$ it is assumed that actual evapotranspiration varies linearly as a proportion of the potential evapotranspiration according to soil moisture tension $psi$ (@fig-et-ratio).

The relationship between the ratio of actual to potential evapotranspiration and soil tension is specified in SHETRAN as a table of $E_a\/E_p$ against $psi$, allowing a more flexible functional relationship than that shown in @fig-et-ratio to be used if required.

#figure(et-ratio,
  caption: [Dependency of ratio of actual to potential evapotranspiration on soil moisture tension @feddes1976],
) <fig-et-ratio>

=== Calculating soil loss rate

Soil evaporation and plant transpiration are calculated as sink terms for the three-dimensional subsurface flow equation (@eq-flow).
These terms depend on the proportion of ground covered by vegetation, the total leaf area of the vegetation, the vertical root density distribution function and the amount of water storage on the canopy.
Several of these parameters vary seasonally.

It is assumed that transpiration occurs at the actual rate and from the total leaf area.
However, if the canopy is totally wetted (i.e. the canopy storage $C$ exceeds the canopy storage capacity $S$, which is the amount of moisture needed to wet the canopy totally) evaporation of intercepted water occurs at the potential rate so transpiration must be zero.
Evaporation from bare soil is assumed to occur at the actual rate weighted according to the proportion of ground which is not covered by vegetation.

#code-warning(source: "ETmod.f90, ET (evaporation of soil and plants)")[
  - Evaporation from bare soil is multiplied by an additional fixed factor of *0.5*.
  - There is no transpiration while water stands on the surface.
  - The actual evapotranspiration is not reduced near saturation, i.e. above the anaerobiosis point. Where the soil water potential is zero or positive it equals the potential value; if the canopy resistance is taken from a table (MODE 2), @eq-penman-monteith is used with the last value of the table.
]

== Interception of rainfall <sec-interception>

The interception model calculates net rainfall reaching the ground through the canopy, amount of water stored on the canopy, and evaporation from the canopy.
Interception of liquid precipitation only (i.e. no snow or fog drip) is considered.
Interception of snow is calculated in the snowmelt model.

The model is based on that developed by Rutter @rutter1971 @rutter1975 and is essentially an accounting procedure for the amount of water stored on the canopy, $C$.
Although developed initially for trees it is used here for all vegetations (trees and grass) since the physical principles are the same.
The canopy is considered to have a surface storage of capacity $S$ which is filled by rainfall and emptied by evaporation and drainage.
$S$ may be interpreted as the minimum depth of water required to wet all canopy surfaces.
Intercepted rainfall depends on the proportion of the ground which, in plan view, is hidden by vegetation, i.e. hidden by branches and leaves.
This varies seasonally but has a maximum value $p$ where $(1 - p)$ is the proportion of ground consisting of bare soil or rock which is never covered by vegetation.
Evaporation of intercepted water on the other hand is assumed to occur from the total leaf area (including leaves which lie below other leaves) and therefore depends on the ratio $p'$ of total leaf area to area of ground covered by vegetation.
(Thus $p p'$ is the ratio of leaf area to total ground area.)

However, since the maximum volume rate of evaporation which can be sustained by the air is equal to the depth rate of evaporation multiplied by the plan area of ground covered by vegetation, the dependency on $p'$ is valid only while the ratio is less than unity.
Thus, in effect, both rainfall interception and evaporation of intercepted rainfall vary in the same way since for $p' < 1$ they both vary with $p p'$, while for $p' > 1$ they are both constrained by the limiting value of $p$.
The division of ground between that covered by vegetation and that consisting of bare soil is illustrated in @fig-canopy-cover.

#figure(canopy-cover,
  caption: [Definition diagram for $p$ and $p'$],
) <fig-canopy-cover>

When the depth of water $C$ on the canopy equals or exceeds $S$, the evaporation from the canopy is assumed to occur at the potential rate, $E_p$.
When $C$ is less than $S$ the rate is assumed to be $E_p C\/S$.
The rate of change of storage is then given by

$ (partial C) / (partial t) = Q - k e^(b (C - S)) $ <eq-rutter>

The last term, the drainage from the canopy, is only calculated in the program when $C > S$.

where

#math.equation(block: true, numbering: none, $
Q &= p p' P - p p' E_p C \/ S quad &&"when" C <= S \
Q &= p p' P - p p' E_p &&"when" C > S \
p p' &= p p' &&"when" p' <= 1 \
p p' &= p &&"when" p' > 1
$)

and

#symbols[
  / $C$: depth of water on the canopy
  / $S$: canopy storage capacity
  / $P$: rainfall rate
  / $p$: proportion of ground in plan view hidden by vegetation at its maximum extent
  / $p'$: ratio of total leaf area to area of ground covered by vegetation
  / $E_p$: potential evaporation rate
  / $k$ and $b$: drainage parameters
  / $t$: time
]

== Numerical algorithms

The algorithms for the ET module are straightforward; the equations in this section are evaluated in the appropriate sequence, for each element in the catchment (there is no interaction between elements).
The sequence of calculations is as follows.

+ Call the snowmelt module, if required. If the temperature is below zero, no further ET calculations are performed. If the temperature is above zero, and a snowpack exists, there is no evaporation from the soil, but the canopy and transpiration are calculated.
+ Calculate potential evapotranspiration.
+ Calculate evaporation from intercepted storage, canopy storage, and drainage from the canopy.
+ Calculate net precipitation as precipitation falling directly onto bare soil plus drainage from the canopy, weighted according to the proportion of ground covered by vegetation.
+ Calculate soil moisture loss from each cell in the root zone, based on one of the optional methods for calculating actual evapotranspiration. Sum the losses from all cells to give total transpiration. @fig-transpiration gives a diagrammatic representation of the transpiration model.
+ Calculate evaporation from the soil surface.

#figure(transpiration-model,
  caption: [Diagrammatic representation of the transpiration model],
) <fig-transpiration>

== Potential evaporation and tall vegetation <sec-tall-vegetation>

#source-note(<shetran-data-requirements>, part: "section")[Appendix C of the report. Its equations C1 to C4 are the same as @eq-penman-monteith[Equations], @eq-psychrometric[], @eq-resistance[] and @eq-penman[], but $E$ is here the potential evapotranspiration of a particular crop.]

=== Definitions

There appears to be no standard for the definitions of evaporation, so care must be taken when reading any book or paper about it. The following definitions are from #cite(<shuttleworth1993>, form: "prose"):

#symbols[
  / $E_"p"$: potential evaporation: water evaporated from an idealised, extensive free water surface under existing atmospheric conditions
  / $E_"rc"$: reference crop evaporation: evaporation from an idealised grass crop with a fixed crop height of 0.12 m, an albedo of 0.23 and a surface resistance of 69 s/m (equivalent to a crop of short grass that is not short of water)
]

Equal care must be taken with the units. In the Penman-Monteith equation (@eq-penman-monteith) they are:

#symbols[
  / $E$: potential evapotranspiration of a particular crop, #unit("kg m^-2 s^-1"), which is equal to mm/s
  / $R_n$: #unit("W m^-2")
  / $Delta$, $gamma$: mb/°C
  / $rho$: #unit("kg m^-3")
  / $c_p$: J #unit("kg^-1") °C#super[−1]
  / $delta e$, $p$: mb
  / $r_a$, $r_c$: s/m
  / $u$: m/s, in @eq-resistance, measured 2 m above the vegetation
  / $lambda$: J/kg
]

With $c_p$ = 1003 J #unit("kg^-1") °C#super[−1], $lambda$ = $25 times 10^5$ J/kg and $p$ = 1016 mb the psychrometric constant $gamma$ is 0.655 mb/°C.

=== Penman-Monteith equation

The equation has been developed from first principles, based on the physics of the processes @monteith1965. The potential evapotranspiration is very sensitive to the aerodynamic and canopy resistances @beven1979.

#manual-ref("setup", "sec-resistance-literature") explains the two resistances, with typical values and methods to find them. For the aerodynamic resistance $r_a$ SHETRAN can use @eq-resistance.
The zero plane displacement (0.75 of the height of the vegetation) and the roughness height (0.1 of this height) are those suggested by #cite(<rutter1971>, form: "prose").

*Wet canopy.* When the canopy is wet, water evaporates from the surface of the plants, instead of transpiring from inside the leaves. The stomata then offer no resistance, so $r_c = 0$, and @eq-penman-monteith turns into @eq-penman.
The evaporation of intercepted water therefore depends only on the aerodynamic resistance of the vegetation. Taller vegetation has a larger roughness height and a lower aerodynamic resistance, from approximately 50 s/m for grass to 5 s/m for forests. Much more intercepted water thus evaporates in forests than in grassland.

*Open water.* Above open water there is no canopy resistance either. @eq-penman then gives the potential evaporation $E_"p"$ @shuttleworth1993, if the net radiation includes the energy advected to the water and an appropriate form of the aerodynamic resistance is used, with standard heights for the measurements of wind speed, temperature and humidity and for the roughness. The result has the same form as the Penman equation below.

*Comparison.* The evaporation from a wet canopy (@eq-penman) can be compared with the transpiration for a typical canopy resistance (@eq-penman-monteith), see #cite(<rutter1975cycle>, form: "prose").
For grassland $r_c$ and $r_a$ are of similar size, and so are the two rates. In forests $r_c$ is an order of magnitude greater than $r_a$, and water evaporates from the wet canopy at 3 to 5 times the rate of transpiration.

=== Penman equation

The Penman equation is a special case of the Penman-Monteith equation. Parts of it have the same physical basis, other parts are empirical. Its basic form is:

$ E = (R_n Delta + gamma f(u) (e_s - e)) / (lambda (Delta + gamma)) $ <eq-penman-wind>

#symbols[
  / $e_s$: saturated vapour pressure (mb)
  / $e$: vapour pressure (mb)
  / $f(u)$: empirical function of the wind speed $u$ at 2 m above the vegetation, $f(u) = a + b u$ with constants $a$ and $b$
]

A wide variety of values for $a$ and $b$ has been introduced to take into account the climate and the time of year. This has made the exact definition of the Penman equation somewhat uncertain. For some values see #cite(<burman1994>, form: "prose", supplement: [pp. 80–86]).

With a suitable wind function @shuttleworth1993[p. 4.15] the equation gives:

- the potential evaporation $E_"p"$, if $R_n$ is measured over open water (including the energy advected to the water body);
- the reference crop evaporation $E_"rc"$, if $R_n$ is measured over grass (including the measured soil heat flux).

*Limits.* #cite(<thom1977>, form: "prose") showed that the Penman equation implicitly contains a roughness length ($z_0$) of 1.4 mm. Its errors cancel out for crops with $r_c \/ r_a$ of about 1.4, that is with a smooth surface such as short grass.
In forests this ratio is considerably larger, and the Penman equation is not valid. If the reference crop evaporation is used for tall vegetation, it considerably underestimates the evaporation of the water intercepted by the canopy.
