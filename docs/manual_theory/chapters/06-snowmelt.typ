#import "../../manual_common/boxes.typ": changelog, code-warning, source-note, unnumbered
#import "../../manual_common/links.typ": input-line, manual-ref
#import "../figures/snowmelt.typ": snowmelt-processes, snowpack-energy-fluxes

// (c_p)_i and (D_h)_n, with the outer index at normal height
#let cp(index) = $\(c_p\)_index$
#let Dh(index) = $\(D_h\)_index$

= Snowmelt <ch-snowmelt>

#source-note(<shetran-water-flow>)[
  Section 6 of the report, which is based on report WRSRU/TR/9510/61.0 and the PhD thesis of G. Parkin (1995). The equation numbers are the same, except that the report has the number 6.1 twice; the second one is 6.2 here.
]

== Introduction

The snowmelt (SM) module calculates:
- snowpack depths;
- snowpack temperatures;
- snowmelt rates;
- interception of snowfall by vegetation;
- sublimation from the snowpack.

In the basic model the processes are modelled as follows.
When rain falls, a proportion is intercepted by the vegetation canopy, a proportion falls through the canopy onto the snowpack (if a snowpack exists) and a proportion falls directly on the snowpack covering ground where there is no vegetation.
If the air temperature falls below 0~°C, any previously intercepted rain remains on the canopy and there is no drainage, i.e. the intercepted water is assumed to be frozen and there is no evapotranspiration.
If the air temperature remains above 0~°C, intercepted rain drains from the canopy and evapotranspiration can occur.
When snow falls, there is no interception and all the snowfall is added to the snowpack.
Melting of the snowpack may occur and the resulting meltwater and any rainfall trickle through the snowpack, eventually reaching the soil surface.
This combined meltwater and rainfall delivery replaces the net precipitation at the soil surface referred to in the description of the ET module in @ch-evapotranspiration (see @fig-snowmelt-processes).

There are two methods available for calculating snowmelt, the degree-day method and the energy budget method.

#figure(snowmelt-processes,
  caption: [Processes modelled in the snowmelt module for air temperatures not exceeding 0~°C],
) <fig-snowmelt-processes>

== Interception

The purpose of the interception model is as described for the ET module in @sec-interception, namely to calculate net precipitation below the canopy, amount of water stored on the canopy and evaporation from the canopy.

Different processes are assumed to be in operation depending on whether the air temperature is above 0~°C or not.
The processes are also affected by the degree to which the vegetation may be buried by snow.

=== Air temperature ≤ 0~°C

It is assumed that all precipitation is in the form of snow and that all the snow passes directly to the snowpack (or ground if there is no snowpack) without any interception.

This is an approximation since snow can accumulate to large depths on vegetation during a snowstorm, generally falling off or being blown off subsequently.
However, the error involved in routing the snowfall directly to the snowpack is probably acceptable since: (a) for a thick snowpack, the delivery of meltwater to the ground is not greatly affected by a delay of two or three days in the supply of intercepted snow to the top of the snowpack, so therefore the delay can be neglected; and (b) if the snowpack is thin and melting occurs, the intercepted snow (which cannot be deeper than the snowpack) is also melting and contributing to the meltwater of the snowpack so the delivery to the ground should be similar to that which would result from a thin snowpack composed of all the snowfall, again allowing the interception process to be neglected.

=== Air temperature > 0~°C

It is assumed that all precipitation is in the form of rainfall and that its interception, storage, evaporation and drainage are described by the Rutter model (@ch-evapotranspiration).
However, if the air temperature falls below 0~°C while there is still intercepted water on the canopy, that water is assumed to freeze so that there is no drainage or evaporation.

Evaporation of intercepted water is assumed to occur only from the total leaf area above the snowpack.
As noted in @sec-interception, when the depth of water, $C$, on the canopy equals or exceeds the storage capacity, $S$, the evaporation is assumed to occur at the potential rate, $E_p$.
When $C$ is less than $S$ the rate is assumed to be $E_p C\/S$.

=== Snowpack depth exceeds vegetation height

This situation is unlikely to apply to trees but is important for grass, scrub and other short vegetation.
As the canopy is covered there is no canopy interception and all the precipitation is added to the snowpack.
Evaporation or sublimation from the snowpack is modelled only in the energy budget method.

== Evapotranspiration

It is assumed quite simply that, if the air temperature is less than 0~°C, all moisture is frozen and there is no evapotranspiration.
However, sublimation from the snowpack can be modelled using the energy budget method.

If the air temperature is above freezing, evapotranspiration from the canopy is calculated in the ET module (unless the canopy is entirely covered by snowpack).
However, as long as a snowpack exists, soil evaporation is assumed to be zero.

== Snowmelt

The purpose of the snowmelt module is to model the snowpack thickness as it is affected by precipitation and melting, and to model the rate of delivery of meltwater from the snowpack to the soil surface.
Snowmelt can be modelled using either the degree-day method or the energy budget method.
In each case, vertical variations in snowpack parameters are neglected and conditions are assumed to be uniform with depth.
The method is chosen with the variable MSM (#manual-ref("user", "line-SM4")).

=== Snowmelt by degree-day method <sec-degree-day>

This method relies on the fact that, of all the meteorological variables, air temperature is usually the most highly correlated with snowmelt rate @zuzel1975.
In the traditional form of the method, the approximate snowmelt is calculated directly as @usace1956

$ M = K (T_a - T_0) "SG" $ <eq-degree-day>

where $M$ = melt rate; $K$ = the degree-day factor; $T_a$ = air temperature; $T_0$ = the melting point temperature in~°C; and SG = specific gravity of snow.
$T_0$ is often set to 0~°C so that

$ M = K T_a "SG" $ <eq-degree-day-zero>

and if the air temperature is less than 0~°C there is no melting.

#code-warning(source: "SMmod.f90, subroutine SM")[
  The program uses @eq-degree-day with $T_0 =$ *2~°C*, not @eq-degree-day-zero.
  There is no melting below 2~°C, and the melt rate is $K (T_a - 2) "SG"$ above it.
  The value of 2~°C is fixed and cannot be changed in the input files.
]

=== Heat flux by energy budget method

This method is intended for use when full meteorological data are available.
Total heat flux to the snow is derived by calculating the contributions from all component fluxes for the pack as a whole (@fig-snowpack-energy).
At the upper boundary of the pack these are (in units of energy per unit time per unit area): $R_n$, the net radiation; $C$, the heat gained by convection from the air; $I$, the heat gained from precipitation; and $V$, the heat gained from condensed vapour.
$V$ is negative when the snow melts and evaporates or sublimes directly into the atmosphere.
The inputs of energy per unit time per unit area at the lower boundary are: $G$, the heat conducted from the underlying rock or soil; and MH, the latent heat lost through movement of water out of the pack.
The fluxes are calculated by the following methods.

#figure(snowpack-energy-fluxes,
  caption: [Energy fluxes to the snowpack considered in the energy budget model],
) <fig-snowpack-energy>

Heat input from net radiation is given by meteorological data.
Heat input from the ground is assumed to be constant at 2 J/m#super[2]/s.

Heat gained from precipitation depends on whether the precipitation is rain (air temperature > 0~°C) or snow (air temperature ≤ 0~°C).
For rain

$ I = rho_w P cp(w) T_a $ <eq-heat-rain>

and for snow

$ I = rho_w P cp(i) [T_a - macron(T)] $ <eq-heat-snow>

where $P$ = precipitation rate (in water equivalent); $cp(w)$ = specific heat of water at constant pressure; $cp(i)$ = specific heat of ice at constant pressure; and $macron(T)$ = the calculated average temperature of the snowpack.
In each case the falling precipitation is assumed to be at air temperature $T_a$.
For @eq-heat-rain, it is assumed that $T_a$ is in~°C, the melting point is 0~°C and that, on reaching the snowpack, the rain is cooled to 0~°C but remains liquid and joins the snowmelt.

Heat input from convection (i.e. sensible heat transferred by turbulent exchange from the atmosphere) may be estimated as

$ C = rho_a cp(a) D_h (T_a - T_s) $ <eq-heat-convection>

where $rho_a$ = the density and $cp(a)$ = specific heat of air; $T_s$ = the temperature of the snow surface; and $D_h$ = a turbulent transfer coefficient.
Similarly the evaporation or sublimation rate may be estimated as

$ E = rho_a D_h [q_s (T_s) - q_a] $ <eq-sublimation>

where $q_s (T_s)$ = specific humidity of the snow surface, which is saturated at temperature $T_s$; and $q_a$ = humidity of the atmosphere.
In the energy budget method the temperature $T_s$ is not known and must therefore be replaced in @eq-heat-convection and @eq-sublimation by $macron(T)$, the calculated average temperature of the snowpack.
It is also assumed that the turbulent transfer coefficient for water vapour is the same as that for sensible heat.
The heat flux from this phase change (condensation or evaporation of vapour) is given by

$ V = [L_(v w) + L_(w i) - cp(i) macron(T)] E $ <eq-heat-phase-change>

where $L_(v w)$ = latent heat of vaporisation of water and $L_(w i)$ = latent heat of fusion of ice.
With $E$ from @eq-sublimation, which is positive for evaporation, this is a loss of heat; the program therefore subtracts it in @eq-heat-total.

Finally the total heat flux HFT (apart from the contribution MH) is calculated as

$ "HFT" = C + I + V + G + R_n $ <eq-heat-total>

For neutral conditions in the boundary air layer (no gradient in air temperature from the snow surface) the turbulent transfer coefficient $D_h$ used in @eq-heat-convection and @eq-sublimation is taken to be equal to the momentum transfer coefficient obtained from the logarithmic wind velocity profile, i.e.

$ D_h = (kappa^2 u) / [ln((z' - Z - d) / z_o)]^2 $ <eq-transfer-neutral>

where $kappa$ = von Karman's constant (= 0.4 in the program); $u$ = wind speed, measured at $z'$, the height of the anemometer above the solid ground surface; $Z$ = snowpack thickness at the anemometer site; $d$ = zero plane displacement; and $z_o$ = the aerodynamic roughness of the snow surface.

For stable or unstable conditions, a correction to @eq-transfer-neutral is implemented, following a method by #cite(<price1976>, form: "prose").
For stable conditions ($T_a > T_s$), $D_h$ is replaced by

$ Dh(s) = Dh(n) / ((1 + 10 "Ri")) $ <eq-transfer-stable>

and for unstable conditions ($T_a <= T_s$), $D_h$ is replaced by

$ Dh(u) = Dh(n) (1 - 10 "Ri") $ <eq-transfer-unstable>

where $Dh(n)$ is the value of $D_h$ for neutral conditions (@eq-transfer-neutral).

The Richardson number is

$ "Ri" = g (z' - Z - d) ((T_a - T_s) / u^2) 1 / ((T_a + 273)) $ <eq-richardson>

where $g$ = acceleration due to gravity and the temperatures are in~°C.

#code-warning(source: "SMmod.f90, SM")[
  The thickness $Z$ of the snowpack is not subtracted in @eq-transfer-neutral and @eq-richardson: the program uses $z' - d$.
]

Meteorological data used in the energy budget method consist of: precipitation, $P$; wind speed, $u$; air temperature, $T_a$; specific humidity, $q_a$; and net radiation, $R_n$; all measured at a height $z'$ above the ground.

=== Snowmelt by energy budget method

Once the total heat flux HFT has been calculated by @eq-heat-total the resulting snowmelt (if any) can be derived.
First an energy balance equation

$ "HFT" - "MH" = cp(i) (partial macron(T)) / (partial t) macron(rho)_s Z $ <eq-snowpack-balance>

is defined for the snowpack as a whole, where the right hand term of the equation represents the change in the heat content of the pack; $macron(T)$ = average temperature of the snow; $macron(rho)_s$ = average density of the snow in the pack; $Z$ = snowpack thickness; $t$ = time; and MH = energy available to melt snow.
Then, @eq-snowpack-balance is used to find out whether the input of energy is sufficient to raise the snowpack temperature to above 0~°C.
If it is, any energy in excess of the amount required to produce that state is directed to produce snowmelt.

In the method the average snowpack temperature is constrained by the inequality $macron(T) <= 0$~°C.
For melting to occur, the snowpack must be isothermal at 0~°C: there can then be no change in heat storage, so the right hand side of @eq-snowpack-balance becomes zero.
When the snowpack temperature drops below 0~°C, there is no melting, so MH becomes zero.
Thus either MH or the right hand side of @eq-snowpack-balance must be zero at all times.
It is also assumed that the only movement of water across the lower boundary is that of water leaving a melting pack.

As a first step in the calculations, it is assumed that MH = 0 and, knowing an average value of HFT over a time period $Delta t$ (from time $t$ to $t + 1$), the average temperature at time $t + 1$ is calculated from the temperature and depth of the pack at time $t$, based on the hypothesis that all the heat flux is directed towards changing the snowpack temperature and not towards causing melting.
Then, via @eq-snowpack-balance

$ macron(T)^(t+1) = macron(T)^t + (Delta t) / (cp(i) macron(rho)_s Z^t) "HFT" $ <eq-snowpack-temperature>

where $Z^t$ = depth of the pack at time $t$.
The program has two limits for this: the heat loss of a pack of up to 100~mm is limited so that it does not become colder than the air, and no pack becomes colder than −50~°C.

#changelog(
  ("f06dfd5", "2026-12-23", [The limit for thin packs can no longer add heat]),
)

If this calculation produces a value of $macron(T)^(t+1)$ which is less than 0~°C, the assumption that MH = 0 is correct.
There is no snowmelt and the hypothesis that the heat flux contributes only to a temperature change is also correct.
However, should the calculation produce a value of $macron(T)^(t+1)$ which is greater than 0~°C (which is physically unrealistic) the assumption that MH = 0 is false.
Then, as a second step, the heat flux has to be divided into the amount which brings the snowpack temperature up to 0~°C and the remainder which is devoted to melting.
MH is calculated from @eq-snowpack-balance with $macron(T)^(t+1)$ set to 0~°C

$ "MH" = "HFT" - [-cp(i) macron(rho)_s (Z^t macron(T)^t) / (Delta t)] $ <eq-melt-energy>

Melting occurs and the loss of water from the pack per unit area per unit time (i.e. the depth rate of loss) is

$ M = "MH" / (rho_w L_(w i)) $ <eq-melt-rate>

where $rho_w$ = the density of water; and $L_(w i)$ = latent heat of fusion of ice.
Whether or not there is enough snow to satisfy this rate depends of course on the thickness of the snowpack and any losses due to sublimation (which are catered for before those due to melting).

=== Meltwater routing

Melting is assumed to occur at the top of the snowpack rather than at the bottom (heat input from the ground being of minor influence), so the meltwater, together with any rainfall, has to be routed through the snowpack.
The time which it takes to trickle through the snowpack is calculated using the equation @anderson1968

$ t_m = 0.745 Z^2 + 1.429 Z $ <eq-meltwater-time>

where $t_m$ = the time of travel from the top to the bottom of the snowpack in hours; and $Z$ = snowpack thickness at the beginning of the passage of the meltwater, in metres of snow.
@eq-meltwater-time was derived empirically from experimental data.
There is no facility for refreezing or absorption of meltwater in the snowpack and all rainfall is equally assumed to remain in the fluid state and to be routed through the pack without loss.

=== Snowpack thickness

If the air temperature does not exceed 0~°C, any precipitation is in the form of snow.
This is added directly to the snowpack.
If the air temperature is above 0~°C, precipitation is in the form of rain and is added directly to the meltwater in the snowpack, i.e. it does not affect snowpack depth.
All rainfall reaching the snowpack is net rainfall after interception in the canopy (unless the canopy is buried by the snowpack).

The snowpack thickness can increase only as a result of snowfall and can decrease only as a result of melting or sublimation. (In the energy budget method condensation on a pack below 0~°C also increases it.)
No allowance is made for settling of the snow or effects due to ageing.

== Numerical algorithms

The algorithms for the SM module are straightforward, involving the calculation of snowpack depth, heat budget for the snowpack, and snowmelt, for each element individually.
The sequence of calculations is as follows.

+ If the air temperature, $T_a$, is less than zero, add net precipitation to the snowpack as snowfall.
+ For the degree-day method, calculate snowmelt.
+ For the energy budget method, calculate heat input to the snowpack, and the resulting change in the temperature of the snowpack. If the new temperature is greater than zero, set the temperature to zero and calculate snowmelt resulting from excess heat.
+ Calculate the new snowpack depth.
+ Calculate the time for any new meltwater slugs to move through the snowpack.
+ Calculate if any meltwater slugs from previous timesteps have reached the bottom of the snowpack, and add into net snowmelt at the bottom of the snowpack.
