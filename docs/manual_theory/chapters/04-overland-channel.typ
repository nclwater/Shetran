#import "../../manual_common/boxes.typ": code-warning, source-note
#import "../figures/overland-channel.typ": flow-type-key, flow-types, overbank-cases, overland-processes

= Overland and Channel Flow <ch-overland-channel>

#source-note(<shetran-water-flow>)[Section 4 of the report. The equation numbers are the same.]

== Introduction

The overland/channel (OC) module calculates:
- the depth of surface water on the ground surface and in stream channel networks;
- the flow of surface water across the ground surface, along stream channel networks, and into or out of stream channels (including overbank flooding).

Both the overland and channel phases of the OC module are based on the diffusive wave approximation of the full St. Venant equations, allowing backwater effects to be modelled (the water surface slope is not neglected).
The basic types of flows between elements are represented in @fig-flow-types.
They are flows between any two overland flow elements (grid-grid, grid-bank, or bank-bank along the direction of the channel), between a channel link and the adjacent element (grid or bank), between two channel links (including flow at channel tributaries), and at catchment boundaries (grids or channel links).
@fig-overland-processes shows the processes modelled in the OC component.

#figure(flow-types + flow-type-key,
  caption: [Overland and channel flows],
) <fig-flow-types>

#figure(overland-processes,
  caption: [Processes modelled in the overland flow/channel module],
) <fig-overland-processes>

== Basic equations

The continuity equation for a general element (grid square, bank element, or channel link) can be written

$ (partial h_o) / (partial t) = 1 / A [sum_(i=1)^4 Q_i + Q_R] $ <eq-continuity>

where $h_o$ is the water depth above ground in the element, $A$ is the surface area of the element, $Q_i$ ($i = 1, 4$) are the lateral influxes (assumed to be positive into the element), and $Q_R$ is the net vertical input to the element (net precipitation plus saturated flows to the surface less infiltration and evaporation).
Note that, if more than two channel links join at a point (where two river tributaries join, or where a river channel splits into two), the flow into or out of the end of a channel link will be made up of a sum of two or more flows.

For each direction of overland flow (in the cartesian grid system used in SHETRAN), and for a linear channel reach, we have an equation derived from conservation of momentum, which can be written

(overland flow -- $x$ direction)
$ S_(f x) + (partial (z_g + h_o)) / (partial x) = 0 $ <eq-momentum-x>

(overland flow -- $y$ direction)
$ S_(f y) + (partial (z_g + h_o)) / (partial y) = 0 $ <eq-momentum-y>

(channel flow)
$ S_(f l) + (partial (z_g + h_o)) / (partial l) = 0 $ <eq-momentum-l>

where $x$, $y$ are cartesian coordinates, $l$ is the distance along the channel (in the $x$ or $y$ direction), $z_g$ is ground or channel bed level (metres above datum), and $S_(f x)$, $S_(f y)$, $S_(f l)$ are the friction slopes @henderson1966 in the $x$, $y$ and $l$ directions respectively.

Assuming a Manning-type law @henderson1966 for the friction slopes we have

$ S_(f x) = u_x^2 / (K_x^2 h_o^(4\/3)) $ <eq-friction-x>

$ S_(f y) = u_y^2 / (K_y^2 h_o^(4\/3)) $ <eq-friction-y>

$ S_(f l) = u_l^2 / (K_l^2 h_o^(4\/3)) $ <eq-friction-l>

where $u_x$, $u_y$ and $u_l$ are the flow velocities in the $x$, $y$ and $l$ directions, and $K_x$, $K_y$ and $K_l$ are the respective Strickler coefficients (the Strickler coefficient being the inverse of the Manning coefficient).

Combining @eq-momentum-x[Equations] to @eq-momentum-l[] and @eq-friction-x[] to @eq-friction-l[], the flow across an element boundary (between two elements of the same type, or between a grid square and a bank element) can be written

$ Q_x = u_x h_o w_x &= K_x [-(partial (z_g + h_o)) / (partial x)]^(1\/2) w_x h_o^(5\/3) \
  &= (K_x w_x h_o^(5\/3)) / L_x^(1\/2) [z_u - z_d]^(1\/2) $ <eq-flow-x>

$ Q_y = u_y h_o w_y &= K_y [-(partial (z_g + h_o)) / (partial y)]^(1\/2) w_y h_o^(5\/3) \
  &= (K_y w_y h_o^(5\/3)) / L_y^(1\/2) [z_u - z_d]^(1\/2) $ <eq-flow-y>

$ Q_l = u_l A_l &= K_l A_l [-(partial (z_g + h_o)) / (partial l)]^(1\/2) h_o^(2\/3) \
  &= (K_l A_l h_o^(2\/3)) / L_l^(1\/2) [z_u - z_d]^(1\/2) $ <eq-flow-l>

where $w_x$ and $w_y$ are the widths of the elements across the $x$ and $y$ directions respectively, $L_x$, $L_y$ and $L_l$ are the distances between the centres of the two elements, $A_l$ is the cross-sectional area of the channel (a function of $h_o$), and $z_u$ and $z_d$ are the water surface elevations in the upstream and downstream elements respectively.
$Q_x$ and $Q_y$ are represented by $Q_"GRD"$ in @fig-flow-types, and $Q_l$ is represented by $Q_"LNK"$.

The terms relating to fixed channel characteristics in @eq-flow-l are written as a single variable, known as the conveyance of a channel section, a function of depth:

$ C = K_l A_l h_o^(2\/3) $ <eq-conveyance>

Since the value of conveyance is required for each reach of channel between two computational points (centres of channel links), whereas the values of $K_l$ and $A_l$ are given separately for each channel link, a weighted mean conveyance is used:

$ macron(C) = alpha C_u + (1 - alpha) C_d $ <eq-mean-conveyance>

where $C_u$ and $C_d$ are the values of conveyance at the upstream and downstream channel links and $alpha$ is a weighting coefficient between 0 and 1.
Similarly, weighted means for the values of $K_x h_o^(5\/3)$ and $K_y h_o^(5\/3)$ between two adjacent grid squares or bank elements are used in @eq-flow-x and @eq-flow-y.

#code-warning(source: "OCmod2.f90, OCQGRD and OCQLNK")[
  No weighting coefficient can be set. The conveyance is calculated with the water depth of the *upstream* element only, i.e. $alpha = 1$.
  Between two grid squares the Strickler coefficient is the mean of both, weighted with the distances. For water depths below 1~mm the conveyance is smoothed towards zero.
]

== Overbank flow <sec-overbank>

@eq-flow-x[Equations] to @eq-flow-l[] describe flows between similar elements (i.e. overland flow elements or channel elements).
In addition, flows may occur between overland flow elements and channel elements, or vice versa (overbank flooding).
This can take one of a number of forms: inflow to the channel from adjacent grid elements or bank elements when the water depth in the channel is low and the adjacent element ground level is higher than the bank-full elevation of the channel link (@fig-overbank (a)); zero flow when the adjacent element ground level is lower than the bank-full elevation of the channel link, and the channel does not overflow (@fig-overbank (b)); and overbank flow, when the water surface elevation in the channel is greater than in the adjacent elements (@fig-overbank (c)).
Control of the flow between a grid element and the channel (allowing ponded water on the grid) can be imposed by setting either the channel bank-full elevation or the bank element ground surface elevation higher than the grid ground surface elevation.

#figure(overbank-cases,
  caption: [Examples of flow configurations between grid/bank and channel],
) <fig-overbank>

The flow of water between a bank element (or a grid element if bank elements are not included in a simulation) and a channel link is described using a resistance equation for inflow into the channel.
For overbank flow a resistance equation is also used if the adjacent ground level is higher than the channel bank elevation, while the standard flow equation for a broad-crested weir is used if the adjacent ground level is less than the channel bank elevation.
This formulation allows the possibilities of non-drowned flow (when the channel water level is low compared with the bank elevation), and of drowned flow (when the channel water level is comparable with the bank elevation).

For the overbank flooding case, the flow is considered to be drowned if the downstream stage is greater than the critical depth @henderson1966; i.e. if

$ (z_d - z_b) > 2 / 3 (z_u - z_b) $ <eq-drowned>

where $z_b$ is the bank elevation and $z_u$ and $z_d$ refer to the upstream and downstream water surface elevations (i.e. in the channel and the adjacent element).
The bank is considered flooded, therefore, if

$ z_d > (2 z_u + z_b) / 3 $ <eq-bank-flooded>

For the drowned case, the flow between the bank element (or the grid element if no bank elements are present) and the channel link, is given by a broad-crested weir equation @henderson1966 as

$ Q = sqrt(2 g) w (z_u - z_d)^(1\/2) (z_d - z_b) $ <eq-weir-drowned>

where $w$ is the width of the 'weir' (i.e. the length of the channel link), and $g$ is the acceleration due to gravity.

For the undrowned case, the flow is given by @henderson1966

$ Q = 0.386 sqrt(2 g) w (z_u - z_b)^(3\/2) $ <eq-weir-undrowned>

In each of the above cases, the bank elevation $z_b$ is defined by the channel-full elevation.

== Boundary conditions <sec-channel-boundary>

Boundary conditions for overland flow can be specified as either prescribed head or prescribed flow.
Head boundary data are given as a function of time, and can be defined for any grid or bank element, internal or on the catchment boundary.
Flow boundary data are given as a function of time for grid elements on the catchment boundary only.
The flow boundary data are given for the element adjacent to the boundary, and are assumed to be through one arbitrary boundary face of the element.
Any boundary grid elements with no prescribed lateral fluxes, and all boundary bank elements, have a default zero flux boundary condition.

Boundary conditions for the channel system can either be given as a prescribed flux, or described by a weir equation (including a river and weir in parallel).
All boundary data for the channel are given at the ends of a channel link.
The upstream ends of a channel system wholly within a catchment are not hydraulically connected to any other element (grid, bank or link), and thus default to being a no-flow boundary.
The downstream (outflow) boundary condition can be described as a prescribed flux, but normally a weir equation is used.
Many different weir equations have been developed for different types of weir geometry (see #cite(<herschy1978>, form: "prose")).
The implementation in SHETRAN uses equations representing a flat-crested type of weir.
Flow across the weir is considered to be drowned if the downstream stage is greater than the critical depth; i.e. if

$ (z_d - z_s) > s (z_u - z_s) $ <eq-outlet-drowned>

where $z_d$, $z_s$ and $z_u$ are the downstream, weir sill, and upstream water surface elevations respectively, and $s$ is a submergence coefficient between 0 and 1.
The flow over a drowned weir is then

$ Q = K (z_u - z_d)^(1\/2) (z_d - z_s) $ <eq-outlet-drowned-flow>

For an undrowned weir, where $(z_d - z_s) <= s (z_u - z_s)$, the flow is given by

$ Q = K (z_u - z_s)^(3\/2) $ <eq-outlet-undrowned-flow>

== Numerical algorithms

An implicit finite difference formulation is obtained by expanding the first term on the right hand side of @eq-continuity as a Taylor series (to first order) at time level $n + 1$.
Substituting the expressions in @eq-flow-x[Equations] to @eq-flow-l[] gives a linearised set of equations in $Delta h$, where $Delta h$ is the increment in water depths in each element over the computational timestep.

For the OC module (only), the elements are ordered by scanning a catchment grid from left to right along each row, including link and bank elements.
Each row is represented by a submatrix in the coefficient matrix of the system of linear equations.
The coefficient matrix then comprises a block tri-diagonal system (the system is block tri-diagonal since each row is adjacent to only the rows immediately above and below).
The block tri-diagonal system is solved using a standard Thomas algorithm @press1992.
The $Delta h$'s are then added to the water depths at time level $n$ to give the final water depths at time level $n + 1$.
