#import "../../manual_common/boxes.typ": code-warning, source-note, symbols, unnumbered
#import "../../manual_common/links.typ": manual-ref
#import "../figures/subsurface.typ": soil-characteristics, subsurface-processes

// vector x and tensor K, underlined in the report
#let xv = $bold(x)$

= Variably Saturated Subsurface <ch-subsurface>

#source-note(<shetran-water-flow>)[
  Section 5 of the report. The equation numbers are the same.
  @eq-spring is missing in the published report and has been taken from the program.
]

== Model functional specification

The processes modelled in the variably saturated subsurface module can be seen in @fig-subsurface-processes.
A descriptive functional specification for the model is given below.

#[
#set enum(numbering: "i)")
+ The model simulates fully three-dimensional flow in saturated and unsaturated single porosity / single permeability porous media. (Flow through fractured media can be represented for conditions where an equivalent porous medium (EPM) model is appropriate.)
+ Flow through multiple layers of porous media of differing characteristics can be simulated; the layers can be laterally extensive, discontinuous, or of limited lateral extent (for example, clay lenses).
+ Confined, semi-confined, and unconfined aquifers can be represented.
+ Groundwater perching above low permeability lenses can be represented.
+ The lower boundary conditions are either a) a prescribed (time-varying) flux into the model, or b) a free drainage flux out of the model. The default is a no-flow boundary condition.
+ The edge boundary conditions are either a) a prescribed (time-varying) head, or b) a prescribed (time-varying) flux, for each layer. The default is a no-flow boundary condition.
+ The upper boundary conditions are either a) a prescribed (time-varying) head, when ponded surface water is present, or b) a mixed type boundary condition, when no surface water is present, and there is precipitation and evaporation at the ground surface. Evaporative fluxes are calculated in the SHETRAN evapotranspiration/interception module, and are a function of pressure potential. The model automatically switches between the two types of boundary condition.
+ The boundary conditions at a stream channel bed are identical to those at the ground surface (either a prescribed head, when stream water is present, or a flux representing precipitation and evaporation, when the channel is dry).
+ Seepage faces can be generated both at the intersection of layers with a stream channel, and at the ground surface.
+ A distributed sink term in the upper soil layers is included for plant transpiration. The (time-varying) flux is calculated in the SHETRAN evapotranspiration/interception component, and is a function of pressure potential.
+ A distributed sink term is included for well abstraction, as a prescribed (time-varying) flux. Simple control mechanisms are included to prevent unphysical abstraction from dry wells.
+ Springs are represented as point discharges of groundwater directly into a stream channel.
]

#figure(subsurface-processes,
  caption: [Processes modelled in the variably saturated subsurface module],
) <fig-subsurface-processes>

== Variables and parameters

The dependent variable for the model is:

#symbols[
  / $psi(xv, t)$: pressure potential [L].
]

The independent variables are:

#symbols(width: 2.4cm)[
  / $xv = (x, y, z)$: space co-ordinates [L], where $z$ is increasing positive upwards;
  / $t$: time [T].
]

Note that hydraulic head, $h(xv, t)$ [L], is used for defining some of the boundary conditions.
Hydraulic head and pressure potential are related by

$ h = psi + z $ <eq-head>

A list of the parameters which must be defined by the user is given in @tab-subsurface-parameters.
A list of the model variables used for initial and boundary conditions is given in @tab-subsurface-variables.

#figure(
  table(columns: (3.5cm, 1fr, 2.4cm), align: (center, left, center),
    table.header([Parameter], [Description], [Varies with]),
    [$d_B$], [thickness of stream bed sediments [L]], [$x, y$ #super[1]],
    [$C_s$], [spring discharge coefficient [L#super[2]~T#super[−1]]], [-],
    [$bold(K) = (K_x, K_y, K_z)$], [saturated hydraulic conductivity [L~T#super[−1]]], [$xv$],
    [$K_B$], [saturated hydraulic conductivity of stream bed sediments [L~T#super[−1]]], [$x, y$ #super[1]],
    [$k_r$], [relative hydraulic conductivity [-]], [$psi$],
    [$n$], [porosity [-]], [$xv$],
    [$S_s$], [specific storage [L#super[−1]]], [$xv$],
    [$z_b$], [elevation of the model lower boundary above datum [L]], [$x, y$],
    [$z_g$], [elevation of the ground surface above datum [L]], [$x, y$],
    [$z_(g s)$], [elevation of the stream channel bed above datum [L]], [$x, y$ #super[1]],
    [$z_r$], [elevation of the bottom of the root zone above datum [L]], [$x, y$],
    [$z_(s p)$], [elevation of spring discharge point above datum [L]], [$x, y$],
    [$Delta x, Delta y, Delta z$], [dimensions of a column cell [L]], [-],
    [$theta$], [volumetric soil water content [-]], [$psi$],
  ) + align(left, text(size: 9.5pt)[#super[1] only defined for stream elements]),
  kind: table,
  caption: [Model parameters],
) <tab-subsurface-parameters>

#figure(
  table(columns: (1.7cm, 1fr, 1.7cm, 1.7cm, 2.8cm), align: (center, left, center, center, center),
    table.header([Variable], [Description], [Varies with], [Source #super[1]], [Non-zero range #super[2,3]]),
    [$d_w$], [depth of ponded or stream water [L]], [$x, y, t$], [OC], [-],
    [$e_s$], [evaporation rate at the ground surface [L~T#super[−1]]], [$x, y, t$], [ET], [-],
    [$h_0$], [initial hydraulic head [L]], [$xv$], [ic], [-],
    [$h_b$], [prescribed head at the model bottom boundary [L]], [$x, y, t$], [bc], [-],
    [$h_l$], [prescribed head at the model boundary [L]], [$xv, t$], [bc], [boundary only],
    [$q_b$], [rate of upflow from the deeper regional aquifer [L~T#super[−1]]], [$x, y, t$], [bc], [-],
    [$q_l$], [prescribed lateral flux at the model boundary [L~T#super[−1]]], [$xv, t$], [bc], [boundary only],
    [$q_p$], [net precipitation at the ground surface [L~T#super[−1]]], [$x, y, t$], [ET], [-],
    [$q_t$], [specific volumetric sink term for plant extraction [T#super[−1]]], [$xv, t$], [ET], [$z_r <= z <= z_g$],
    [$q_w$], [specific volumetric flux out of an abstraction well [T#super[−1]]], [$x, y, t$], [bc], [well elements only],
    [$z_p$], [elevation of the top of the stream channel seepage face above datum [L]], [$x, y, t$], [OC #super[4]], [channel only],
    [$z_s$], [elevation of stream water surface above datum [L]], [$x, y, t$], [OC], [channel only],
  ) + align(left, text(size: 9.5pt)[
    #super[1] ic = initial condition; bc = boundary condition or source/sink; ET = evapotranspiration component; OC = overland/channel component. \
    #super[2] default non-zero range is the whole applicable model domain. \
    #super[3] $z_r$ = elevation of bottom of root zone; $z_g$ = elevation of ground surface (see @tab-subsurface-parameters). \
    #super[4] $z_p$ is calculated within the VSS model using OC data.
  ]),
  kind: table,
  caption: [Model variables],
) <tab-subsurface-variables>

== Three-dimensional flow equation

The basic equation governing three-dimensional flow through a heterogeneous, anisotropic medium is

$ eta (partial psi) / (partial t) = partial / (partial x) [K_x k_r (partial psi) / (partial x)]
  + partial / (partial y) [K_y k_r (partial psi) / (partial y)]
  + partial / (partial z) [K_z k_r (partial psi) / (partial z)]
  + (partial (k_r K_z)) / (partial z) - q $ <eq-flow>

where the storage coefficient, $eta$, is defined as

$ eta = (theta S_s) / n + (d theta) / (d psi) $ <eq-storage>

and $q$ is a specific volumetric flow rate (volumetric flow rate per unit volume of medium) out of the medium, given by

$ q = q_w + q_(s p) + q_t $ <eq-sinks>

where $q_w$ accounts for well abstraction (@sec-wells), $q_(s p)$ accounts for spring discharges (@sec-springs), and $q_t$ accounts for transpiration losses (@sec-plant-sink).

The relationship between $theta$ and $psi$ is usually termed the water retention curve or the soil moisture characteristic (an example is given in @fig-soil-characteristics).
SHETRAN allows for any shape of a single-valued retention curve, and does not take hysteresis into account.
A table of $theta$ and $psi$ values is required and intermediate values are then calculated, using a cubic spline method, and tabulated.
Instead of a table, the curve can also be given by the van Genuchten parameters or by an exponential function (#manual-ref("user", "sec-subsurface")).

#figure(soil-characteristics,
  caption: [Example of soil characteristics for variably saturated subsurface module],
) <fig-soil-characteristics>

#code-warning(source: "VSmod.f90, VSSOIL")[
  The relative conductivity is the same function for *all* soils, whatever the input file contains:
  #unnumbered($ k_r = ((theta - theta_r) / (theta_s - theta_r))^2 $)
  with $theta_s$ the saturated and $theta_r$ the residual water content. Values from a table, from the van Genuchten parameters or from the exponential function are replaced by it.
]

== Initial and boundary conditions

=== Initial conditions

The initial conditions for a simulation are

$ h(xv, 0) = h_0 (xv) $ <eq-initial>

where $h_0 (xv)$ is a prescribed hydraulic head field.

=== Stream-aquifer interaction <sec-stream-aquifer>

The exchange flows between an aquifer and a stream channel are composed of two parts: flow through the channel bed, and flow through the channel sides (including a seepage face).

Flow through the channel bed (which may be into or out of the channel) is handled in exactly the same way as flows at the ground surface, with a flowing stream channel corresponding to a ponded boundary condition at the ground surface (@sec-ponded), and a dry channel corresponding to a flux boundary condition (@sec-surface-flux).
Low permeability sediments are handled by assigning appropriate values to the column cells at the stream bed.

For the channel sides, a pressure distribution is prescribed as a (time-varying) lateral head boundary condition, given by

$ h = cases(z_s quad &z_(g s) < z < z_s, z &z_s < z < z_p) $ <eq-channel-side-head>

The specific volumetric flow rate, $q_(e x)$, into the stream channel through the channel sides is then given by

$ q_(e x) = K_(e x)^"eff" k_r Delta h $ <eq-channel-side-flow>

where $K_(e x)^"eff"$ is the effective hydraulic conductivity, defined as the weighted harmonic mean of the conductivities in the adjacent element and in the stream sediments, given by

$ K_(e x)^"eff" = ((d_x + d_B) K_a K_B) / (d_x K_B + d_B K_a) $ <eq-effective-conductivity>

where $d_x$ is the distance from the stream channel side to the adjacent computational node, and $K_a$ is the saturated hydraulic conductivity of the aquifer (= $K_x$ or $K_y$, depending upon the channel orientation).

#code-warning(source: "VSmod.f90, VSSAI")[
  - The head at the channel side is the water level $z_s$ for all cells above the bed, also for those above the water level, where @eq-channel-side-head gives $h = z$.
  - The bed sediments ($d_B$, $K_B$) are not included. The conductivity is that of the adjacent element alone, not @eq-effective-conductivity. For flow out of the channel the area is reduced where the water is less deep than the cell.
]

=== Precipitation/evaporation <sec-surface-flux>

During periods of the simulation when no ponded water exists at the ground surface, the flux boundary condition is given by

$ k_r K_z ((partial psi) / (partial z) + 1) = q_p - e_s $ <eq-surface-flux>

=== Plant transpiration <sec-plant-sink>

Plant transpiration rates are controlled by a driving potential governed by atmospheric conditions, a resistance of the vegetation material to the passage of water, and the availability of soil water.
In SHETRAN, the transpiration rates are calculated in the evapotranspiration/interception (ET) component, and are extracted from the subsurface as a sink term, $q_t$.

=== Interaction with ponded ground surface water <sec-ponded>

During periods of the simulation when ponded water exists at the ground surface (including stream water for stream elements), the head boundary condition is given by

$ psi|_(z = z_g) = d_w $ <eq-ponded-head>

The flux through the ground surface (negative for infiltration, positive for exfiltration) is then

$ I = -K_z ((partial psi) / (partial z) + 1) $ <eq-infiltration>

=== Well abstraction <sec-wells>

For a well whose screen intersects $n_c$ cells, the specific volumetric rate of flow from each cell, $q_(w i)$, is given by

$ q_(w i) = (q_w macron(K)_i Delta z_i) / (sum_(j=1)^(n_c) macron(K)_j Delta z_j) $ <eq-well>

where $macron(K)_i$ is the mean saturated lateral hydraulic conductivity of cell $i$.

=== Springs <sec-springs>

In the VSS model it is assumed that water discharging from a spring flows into a stream channel (this may be into the top of a stream channel, or into a channel reach if the spring discharge point is located along a valley side).
The specific volumetric spring discharge, $q_(s p)$, is given by

$ q_(s p) = cases((C_s k_r (psi_c + z_c - z_(s p))) / (Delta x Delta y Delta z) quad &psi_c + z_c >= z_(s p), 0 &psi_c + z_c < z_(s p)) $ <eq-spring>

where $psi_c$ is the pressure potential at the aquifer cell from which discharge takes place, and $z_c$ is the elevation of the cell node (above datum).

The published report has no equation at this place.
@eq-spring is what the program does (`VSmod.f90`, subroutine VSSPR), divided by the volume of the cell to give a specific discharge as in @eq-sinks.

#code-warning(source: "VSmod.f90, apply_springs")[
  By default the water of a spring does not reach a stream channel or any other element. It is taken out of the cell and is then *lost from the simulated catchment*, also if a target element is given. With the value 1 in the optional line VS13c of the input file, it is added to the net rain of the target element: in the same time step for a channel link, in the next one for other elements.
]

=== Bottom boundary conditions <sec-bottom-boundary>

The lower boundary of the model should normally be located at a depth where substantial flows do not occur over the timescale of a simulation.
To allow a small contribution of a deeper regional aquifer to the modelled region, a prescribed rate of inflow can be defined along the lower boundary by

$ -k_r K_z ((partial psi) / (partial z) + 1) = q_b $ <eq-bottom-flux>

where the regional aquifer flow, $q_b$, is positive into the model.
The default case is for the lower boundary to be an impermeable bed, so that $q_b = 0$.

To allow for the possible use of the model to simulate freely draining soil in a column, a free drainage flux lower boundary condition is included, given as a unit head gradient

$ (partial h) / (partial z)|_(z = z_b) = 1 $ <eq-free-drainage>

#code-warning(source: "VSmod.f90, VSLOWR")[
  Free drainage has no effect. The program reads this type of boundary (number 8), but treats it as an impermeable bed and gives warning 1082.
]

Alternatively, a prescribed time-varying spatially-varying head boundary condition can be defined, as

$ h|_(z = z_b) = h_b (x, y, t) $ <eq-bottom-head>

=== Lateral boundary conditions <sec-lateral-boundary>

For some uses of the model, prescribed boundary conditions need to be given at the edge boundaries of a region, where a full catchment is not being modelled.
These may be required, for example, in simulating experimental plots, sub-regions of a catchment (to define a locally finer grid for contaminant simulations), or catchments where the groundwater divide does not coincide with the surface water divide.

A head boundary condition can be defined along a part of the model boundary $B_1$, given by

$ h(xv, t) = h_l (xv, t) quad "for" xv "on" B_1 $ <eq-lateral-head>

A flux boundary condition can be defined along a part of the model boundary $B_2$ as

$ bold(n) dot (k_r bold(K) dot nabla h) = q_l $ <eq-lateral-flux>

where $bold(n)$ is the unit outward normal to the model boundary.

Note that, to maintain full flexibility, flux boundary conditions are allowed both into and out of the modelled region.
No feedback is provided for specified fluxes out of the model (which could lead to unphysical dewatering of the aquifer), so particular care should be taken if this type of boundary condition is used.
