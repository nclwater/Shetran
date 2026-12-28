#import "../../manual_common/boxes.typ": long-table, source-note, symbols, unit
#import "../../manual_common/links.typ": input-line, manual-ref

= Sediment Transport <ch-sediment>

#source-note(<lukey1995>)[
  Sections 1 to 5 of the report, in new wording. Equation 8.1 is equation 1 of the report, and so on up to 49.
]

== Overview

The sediment (SY) component calculates how sediment is eroded, moved and deposited on the ground surface and in the channels.
It has two parts:

- The *hillslope* part covers the ground surface, including that of the bank elements. It moves soil about within the catchment and delivers sediment to the channels.
- The *channel* part covers the channel network. Besides the supply from the hillslopes it accounts for erosion and deposition in the channel and for sediment that is deposited when the banks are overtopped.

Discharge, velocity and water depth come from the flow component at every step.
The exchange is in one direction only: neither the sediment concentration nor the changed shape of the ground or the bed affects the flow.
The contaminant component (@ch-contaminants), however, uses the sediment load.
Most of the parameters needed are already part of the data of the flow component.

The component goes back to SHESED-UK, the erosion and sediment yield component of the SHE @wicks1988 @wicks1996 @bathurst1995, and was revised on the basis of the literature review by #cite(<purnama1991a>, form: "prose").
All symbols are listed with their units in @sec-sediment-symbols.

== Hillslopes

The processes considered are

+ erosion by raindrops and by drips from leaves,
+ erosion by overland flow, and
+ transport of the eroded material with the overland flow in two dimensions. The total load is routed and then divided among the size groups.

"Erosion" here means only that particles are detached from the soil.
Whether they move is decided afterwards, when the detached material is routed over the grid with the calculated overland flow.

=== Raindrop and leaf drip erosion <sec-sediment-raindrop>

The rate at which raindrops and leaf drips detach soil follows from an empirical equation derived from the one by #cite(<wicks1988>, form: "prose"):

$ D_r = k_r F_w (1 - C_g - C_r)(M_r + M_d) $ <eq-sed-raindrop>

#symbols[
  / $D_r$: rate of detachment (#unit("kg m^-2 s^-1"))
  / $k_r$: erodibility of the soil by raindrop impact (#unit("J^-1"))
  / $F_w$: factor for the protection by surface water (-)
  / $C_g$: fraction of the ground protected by cover close to the ground (-)
  / $C_r$: fraction of the ground protected by cover on the ground itself, such as rock (-)
  / $M_r$: momentum squared of the raindrops that reach the ground, per unit time and area (#unit("kg^2 s^-3"))
  / $M_d$: the same for leaf drips (#unit("kg^2 s^-3"))
]

The covers are explained in @sec-sediment-cover.

A layer of water on the surface absorbs part of the impact. This is expressed by $F_w$ @park1982:

$ F_w = cases(
  1 & "if" h <= d_m,
  exp(1 - display(h / d_m)) quad & "if" h > d_m,
) $ <eq-sed-water-layer>

where $h$ is the water depth (m). The effective diameter of drops and drips, $d_m$ (m), is

$ d_m = max[d_"min", med d_l ("DRAINA" / "PNETTO"), med 0.01935 "PNETTO"^0.182] $ <eq-sed-drop-diameter>

#symbols(width: 2cm)[
  / $d_"min"$: smallest value allowed, #unit("10^-4 m"), for computational reasons
  / $d_l$: diameter of leaf drips (m)
  / DRAINA: rate of drainage from the canopy, from the flow component (#unit("m s^-1"))
  / PNETTO: rate of net precipitation including the drainage from the canopy, from the flow component (#unit("m s^-1"))
]

The third term is the effective size of raindrops after #cite(<laws1943>, form: "prose").
The second makes leaf drips more important, the larger the share of canopy drainage in the water that reaches the ground.
Without net precipitation $d_m$ equals $d_"min"$.

Loose sediment protects the soil beneath it. Once its depth reaches DLSMAX (m; #manual-ref("user", "line-SY12")), $D_r$ is zero, so that erosion does not go on without limit.
Detached soil at first has the size distribution of the soil it comes from, as suggested by #cite(<simons1982>, form: "prose").

==== Momentum of raindrops

The momentum depends on the sizes of the drops and on the rainfall intensity during the storm.
As in the work of #cite(<wicks1988>, form: "prose"), the drop sizes are taken to be distributed as described by #cite(<marshall1948>, form: "prose").
The mean raindrop momentum squared per unit time, $M_"av"$ (#unit("kg^2 m^2 s^-3")), is then

$ M_"av" = A_1 a_1 I^(b_1) $ <eq-sed-momentum-mean>

where $A_1$ is the area over which the mean is taken (#unit("m^2")), $I$ the mean rainfall intensity on that area (#unit("mm h^-1")), and $a_1$ and $b_1$ are given in @tab-sed-rain.

#figure(
  table(columns: (4cm, 4cm, 4cm), align: center,
    table.header([$I$ (#unit("mm h^-1"))], [$a_1$], [$b_1$]),
    [0 – 10], [$2.6893 times 10^(-8)$], [1.6896],
    [10 – 50], [$3.7514 times 10^(-8)$], [1.5545],
    [50 – 100], [$6.1192 times 10^(-8)$], [1.4242],
    [≥ 100], [$11.737 times 10^(-8)$], [1.2821],
  ),
  caption: [Coefficients for the raindrop momentum],
) <tab-sed-rain>

Per unit area of hillslope, and counting only rain that falls through directly, this becomes

$ M_r = (1 - C_c) a_1 I^(b_1) $ <eq-sed-momentum-rain>

$C_c$ is the fraction of the ground below the canopy of the dominant vegetation (@sec-sediment-cover).
The factor $(1 - C_c)$ is needed because $M_r$ refers to the whole area $A_1$, whereas raindrops hit only $A_1 (1 - C_c)$ of it.

The distribution of Marshall and Palmer does not hold everywhere. In particular, the agreement with observations can be poor at high intensities.
The program is written so that another distribution could be added.

==== Momentum of leaf drips

For leaf drips the momentum squared per unit time and area follows from three equations @wicks1988:

$ M_d = pi / 6 V_d^2 rho^2 d_l^3 times L_d times "DRAINA" $ <eq-sed-momentum-drip>

$ V_d = sqrt(M / beta g (1 - e^(-(2 X beta) / M))) $ <eq-sed-drip-speed>

$ M / beta = a_2 + b_2 d_l $ <eq-sed-drip-mass>

#symbols[
  / $V_d$: speed at which the drips reach the ground (#unit("m s^-1"))
  / $rho$: density of water (#unit("kg m^-3"))
  / $L_d$: fraction of the canopy drainage that falls as drips (-)
  / $M$: mean mass of a drip (kg)
  / $beta$: friction constant (#unit("kg m^-1"))
  / $g$: acceleration due to gravity (#unit("m s^-2"))
  / $X$: mean fall height (m)
]

#figure(
  table(columns: (3.2cm, 3.2cm, 3.2cm, 3.2cm), align: center,
    table.header([$d_l$ (m)], [$X$ (m)], [$a_2$], [$b_2$]),
    [< 0.0033], [all], [0], [2200],
    [≥ 0.0033], [< 7.5], [1.93], [1640],
    [≥ 0.0033], [≥ 7.5], [5.14], [660],
  ),
  caption: [Coefficients for the fall speed of leaf drips],
) <tab-sed-drip>

=== Erosion by overland flow <sec-sediment-overland>

Overland flow is taken to erode the ground evenly, as a sheet. The rate is that of #cite(<ariathurai1978>, form: "prose"):

$ D_q = cases(
  k_f (1 - C_r) [display(tau / tau_"ec") - 1] quad & "if" tau > tau_"ec",
  0 & "otherwise",
) $ <eq-sed-overland>

#symbols[
  / $D_q$: rate of detachment per unit area (#unit("kg m^-2 s^-1"))
  / $k_f$: erodibility of the soil by overland flow (#unit("kg m^-2 s^-1"))
  / $tau$: shear stress of the overland flow (#unit("N m^-2"))
  / $tau_"ec"$: critical shear stress, at which sediment begins to move (#unit("N m^-2"))
]

As with raindrop erosion, $D_q$ is zero when the loose sediment is DLSMAX deep or deeper, and the detached soil at first has the size distribution of the soil.

The shear stress is

$ tau = rho g h S $ <eq-sed-shear>

where $S$ is the slope of the water surface in the direction of flow (#unit("m m^-1")).

==== Critical shear stress <sec-sediment-critical>

There are two ways to calculate $tau_"ec"$; ISTEC in line #input-line("SY11") of the #emph[User Guide] selects one.
The first is the curve by #cite(<shields1936>, form: "prose") as extended to small particles by #cite(<mantz1977>, form: "prose"):

$ tau_"ec" = (rho_s - rho) g D_50 a_3 R_*^(b_3) $ <eq-sed-shields>

where $rho_s$ is the density of the sediment particles (#unit("kg m^-3")), $D_50$ the diameter that 50% of the particles do not reach (m), and $a_3$ and $b_3$ depend on the particle Reynolds number $R_*$ (@tab-sed-shields).

#figure(
  table(columns: (4cm, 4cm, 4cm), align: center,
    table.header([$R_*$], [$a_3$], [$b_3$]),
    [0.03 – 1], [0.1], [−0.3],
    [1 – 6], [0.1], [−0.62],
    [6 – 30], [0.033], [0],
    [30 – 135], [0.013], [0.28],
    [135 – 400], [0.03], [0.1],
    [> 400], [0.056], [0],
  ),
  caption: [Coefficients for the Shields curve],
) <tab-sed-shields>

$ R_* = max[0.03, med (D_50 (tau \/ rho)^0.5) / nu] $ <eq-sed-reynolds>

with $nu$ the kinematic viscosity of water (#unit("m^2 s^-1")). The value 0.03 is a lower limit.

The Shields curve was made for sediment without cohesion.
For other soils there is the relation that #cite(<smerdon1961>, form: "prose") found in experiments:

$ tau_"ec" = 0.493 times 10^(1.83 F_c) $ <eq-sed-clay>

$F_c$ is the clay content as a fraction by weight. Clay here means particles smaller than 0.002 mm.

==== Procedure

Erosion in a grid element is calculated for the flow through one of its four faces only, the one with the largest flow into or out of the element.
This was found to be the best estimate of the erosion in the whole element.
(The eroded sediment, on the other hand, leaves through all faces with outflow, in proportion to the discharge.) The steps are:

+ Find the face with the largest flow.
+ Calculate the slope $S$ across it. Between hillslope elements this is the slope of the water surface. For flow from the hillslope into a channel the water level in the channel is taken to be at bank-full height.
+ Calculate the erosion for this direction with the equations above.
+ Use the result as the erosion by overland flow of the whole element.

=== Ground, rock and canopy cover <sec-sediment-cover>

Three kinds of cover are distinguished:

/ Ground cover, $C_g$: cover close to the ground that keeps off drops and drips but does not prevent erosion by overland flow: low vegetation, litter, snow.
/ Rock cover, $C_r$: cover that protects against drops and drips as well as against overland flow, for example litter, mulch, stones, rock or concrete. It is given independently of $C_g$. Where $C_g + C_r = 1$, $D_r$ is zero.
/ Canopy cover, $C_c$: fraction of the ground below the dominant vegetation. It is calculated from the parameters PLAI and CLAI of the flow component:

$ C_c = "PLAI" times min["CLAI", 1] $ <eq-sed-canopy>

PLAI is called the plant leaf area index and CLAI the canopy leaf area index (see $p$ and $p'$ in @sec-interception).
The canopy keeps the raindrops off the soil, but water collects on the leaves and falls as larger drips, which can erode considerably.
Low dominant vegetation such as grass (below 0.5 m) is also described by $C_c$; $C_g$ is then only what else protects the ground from drips.

=== Transport capacity of overland flow <sec-sediment-overland-capacity>

The volume of sediment particles that overland flow can carry is calculated with one of two equations, chosen with ISGSED (line #input-line("SY11") of the #emph[User Guide]).
Both were recommended by #cite(<julien1985>, form: "prose") and #cite(<park1982>, form: "prose").
The first is by #cite(<yalin1963>, form: "prose"):

$ G_"tot" = 0.635 sqrt(tau / rho) l D_50 delta [1 - 1 / (a delta) ln(1 + a delta)] $ <eq-sed-yalin>

The second is by #cite(<engelund1967>, form: "prose"):

$ G_"tot" = cases(
  display((0.05 Q^2 S^(3 \/ 2)) / (sqrt(g h) (rho_s / rho - 1)^2 D_50 l)) quad & "if" h > 0,
  0 & "otherwise",
) $ <eq-sed-engelund-overland>

$G_"tot"$ is the capacity for all size groups together (#unit("m^3 s^-1")), $l$ the width of the flow (m), and $Q$ the discharge (#unit("m^3 s^-1")).
Multiplied by the density of the particles, $G_"tot"$ gives the mass flux.
The two terms in the Yalin equation are

$ delta = max[0, med tau / tau_"ec" - 1] $ <eq-sed-yalin-delta>

$ a = 2.45 sqrt(tau_"ec" / ((rho_s - rho) g D_50)) dot (rho_s / rho)^(-0.4) $ <eq-sed-yalin-a>

Here $tau_"ec"$ always comes from the Shields curve (@eq-sed-shields), never from @eq-sed-clay.

Both equations were made for channels and mainly for sediment without cohesion.
How well they describe overland flow or cohesive sediment is not really known.
To rule out unrealistically high loads, the user therefore sets an upper limit:

$ G = min[G_"tot", med Q times "FPCRIT"] $ <eq-sed-overland-limit>

FPCRIT is the highest concentration that the flow can sustain, as the ratio of the volume of the particles to that of the water (-).
One value holds for overland flow and for channels.

The capacity of an element is found as follows:

+ Calculate the capacity for every face with outflow, at most four.
+ Add them up.
+ Limit the sum to FPCRIT times the total outflow of water.

=== Routing on the hillslopes

Mass is conserved for every size group $i$ separately:

$ (partial (c_i h)) / (partial t) + (1 - lambda) (partial z_i) / (partial t) + (partial g_(x i)) / (partial x) + (partial g_(y i)) / (partial y) = 0 $ <eq-sed-overland-routing>

#symbols[
  / $c$: concentration of sediment (#unit("m^3 m^-3"))
  / $lambda$: porosity of the loose sediment (-)
  / $z$: depth of the loose sediment (m)
  / $g_x$, $g_y$: volume of sediment transported per unit width in the directions $x$ and $y$ (#unit("m^3 s^-1 m^-1"))
  / $t$: time (s)
]

Dispersion is left out, since it is small compared with the other processes @bennett1974.
The particles move at the speed of the water. What exceeds the capacity (@sec-sediment-overland-capacity) stays behind as loose sediment.

For each element and time step:

+ The sediment is regarded as incompressible, so that the balance of mass is also one of volume.
  @eq-sed-overland-routing in discrete form gives the volume available in each size group, $"VDSED"_i$: what was in the element at the start, moving or loose, plus what is eroded in it and what flows in from other elements.
  The sum over all groups is $sum "VDSED"_i$.
  With the volume of water that can leave the element and the rate at which it does, this gives the outflow of sediment $G_"sum"$ (#unit("m^3 s^-1")) that would be possible with the sediment available.
+ This is compared with the capacity $G$ from @eq-sed-overland-limit:
  - If $G > G_"sum"$, the flow can carry everything, and the outflow is $G_"sum"$.
  - If $G <= G_"sum"$, the flow is saturated. The outflow is $G$, and the rest stays in the element.
+ Both the outflow and the remainder are divided among the size groups in the proportions of the available sediment.
  The outflow is divided among the faces in proportion to the discharge.
  (Sediment discharge is not necessarily proportional to water discharge, but the error is probably small compared with others.)
+ The water that remains in the element has the same concentration as the water that flows out. Sediment beyond that settles as loose sediment. Steps 2 and 4 thus decide whether the amount of loose sediment grows or shrinks.

== Channels

=== Processes

The processes considered are

+ erosion of the banks by the flow,
+ deposition on the bed and mobilisation from it,
+ transport along the channel in one dimension, for each size group,
+ infiltration of fine sediment into the bed,
+ armouring of the bed, and
+ supply of sediment with the overland flow.

The possible amounts of erosion, deposition and exchange are calculated first, then the load is routed along the channels.

Sediment is divided into size groups. There can be one group of *fine* sediment, cohesive or not, with a diameter below 0.25 mm, and up to six groups of coarser, *non-fine* sediment.
Erosion and deposition would change the height of the bed. The change is regarded as too small to matter for the flow, and is not passed on to the flow component.

=== The channel bed <sec-sediment-bed>

There is no equation for the erosion of the bed like the one for overland flow.
Soil is cohesive, and its particles have to be detached before they can move. The bed of a river is mostly loose already.
Erosion is therefore limited only by the thickness of the bed material within reach, the ability of the flow to move the sizes present, and its transport capacity.

The bed has two layers, following the principle of #cite(<park1987>, form: "prose").
The flow can take sediment only from the upper, "active" layer. The thickness of this layer, for all size groups together, is

$ d_c = cases(
  delta_0 & "if DLS" > delta_0,
  "DLS" quad & "otherwise",
) $ <eq-sed-active-layer>

where DLS is the depth of all loose sediment on the bed (m), which the model calculates, and $delta_0$ the greatest thickness of the upper layer (m), given by the user as DCBEDO (line #input-line("SY12") of the #emph[User Guide]).
For rivers with a gravel bed the initial $D_99$ of the bed material is a typical value @wicks1988.

The exchange between the layers and the change of the bed level result from the routing, which includes armouring and infiltration (@sec-sediment-channel-procedure).

=== Bank erosion

The rate of erosion of _one_ of the two banks follows #cite(<osman1988>, form: "prose"):

$ E_b = cases(
  k_b [display(tau_b / tau_"bc") - 1] quad & "if" tau_b > tau_"bc",
  0 & "otherwise",
) $ <eq-sed-bank>

#symbols[
  / $E_b$: rate of detachment per unit area of bank (#unit("kg m^-2 s^-1"))
  / $k_b$: erodibility of the bank (#unit("kg m^-2 s^-1"))
  / $tau_b$: shear stress on the bank (#unit("N m^-2"))
  / $tau_"bc"$: critical shear stress of the bank material (#unit("N m^-2"))
]

A channel has two banks, so the total is $2 E_b$.
The shear stress on the bank is related to that on the bed, $tau$ @osman1988:

$ tau_b = K tau $ <eq-sed-bank-shear>

$ tau = rho g H S $ <eq-sed-bed-shear>

$ K = a_4 + b_4 B / H $ <eq-sed-bank-factor>

where $H$ is the depth of flow (m), $S$ the slope of the water surface along the channel (#unit("m m^-1")) and $B$ the effective width of the channel (m).
$K$ is valid for a rectangular channel, with the coefficients of @tab-sed-bank.

#figure(
  table(columns: (4cm, 4cm, 4cm), align: center,
    table.header([$B \/ H$], [$a_4$], [$b_4$]),
    [< 1], [0.05], [0.41],
    [1 – 2], [0.24], [0.22],
    [2 – 4], [0.61], [0.035],
    [≥ 4], [0.75], [0.0],
  ),
  caption: [Coefficients for the shear stress on the banks],
) <tab-sed-bank>

$tau_"bc"$ is calculated like the critical shear stress for overland flow (@sec-sediment-critical), either from the Shields curve or from the clay content of the bank.

@eq-sed-bank describes erosion by shear stress only. If banks also collapse, this has to be covered by the value of $k_b$.
The detached material at first has the size distribution of the bank material.

As on the hillslopes, the erosion in a channel link is calculated for one face only, the one with the largest outflow. Flow through other faces adds nothing.
The eroded sediment leaves through all faces with outflow in proportion to the discharge.

=== Transport capacity of channel flow <sec-sediment-channel-capacity>

The routing needs the highest possible transport rate for each size group.

*Fine sediment* (below 0.25 mm) moves at the speed of the water, and the flow can usually carry all that is available, as if the capacity were infinite @wicks1988.
Mud flows are beyond the equations used here, though. The concentration is therefore limited to FPCRIT, the same value as for overland flow, and the capacity follows from this concentration and the speed.

*Non-fine sediment*: for each size group the capacity is calculated with one of three equations @wicks1988, chosen with ISACKW (line #input-line("SY11") of the #emph[User Guide]).

==== Engelund-Hansen

The equation for the total load by #cite(<engelund1967>, form: "prose") is

$ G_i = (0.05 B U^2 H^1.5 S^1.5) / ((s - 1)^2 D_i g^0.5) $ <eq-sed-engelund-channel>

#symbols[
  / $G_i$: volume of particles of size group $i$ transported (#unit("m^3 s^-1"))
  / $B$: width of the flow, taken as the bank-full width (m)
  / $U$: velocity of the water (#unit("m s^-1"))
  / $s$: specific gravity of the sediment (-)
  / $D_i$: representative diameter of the size group (m)
]

It is recommended for $(D_75 \/ D_25)^0.5 < 1.6$ and a mean fall diameter above 0.15 mm.

==== Ackers-White <sec-sediment-ackers>

The equation for the total load by #cite(<ackers1973>, form: "prose") is

$ G_i = Q D_i / H (U / u_*)^(n_i) G_("gr",i) $ <eq-sed-ackers>

where $Q$ is the discharge (#unit("m^3 s^-1")), $n_i$ the transition exponent and $G_("gr",i)$ the dimensionless transport rate of the size group.
The shear velocity (#unit("m s^-1")) is

$ u_* = sqrt(g H S) $ <eq-sed-shear-velocity>

The steps are:

+ Dimensionless diameter:

  $ D_("gr",i) = D_i [(g (s - 1)) / nu^2]^(1 \/ 3) $ <eq-sed-dimensionless-diameter>

+ Transition exponent $n_i$, parameter of initial motion $A'_i$, and coefficient $k_i$ and exponent $m_i$ of the transport function, from @tab-sed-ackers.

+ Mobility of the particles:

  $ F_("gr",i) = u_*^(n_i) / [g D_i (s - 1)]^0.5 times [U / (5.657 log_10 (display((10 H) / D_i)))]^((1 - n_i)) $ <eq-sed-mobility>

+ Dimensionless transport rate:

  $ G_("gr",i) = cases(
    k_i [display(F_("gr",i) / A'_i) - 1]^(m_i) quad & "if" A'_i < F_("gr",i),
    0 & "otherwise",
  ) $ <eq-sed-dimensionless-rate>

+ Transport rate from @eq-sed-ackers.

#figure(
  table(columns: (1.8cm, 3cm, 6.4cm, 3cm), align: center,
    table.header([], [fine \ $D_("gr",i) < 1$], [intermediate \ $1 <= D_("gr",i) <= 60$], [coarse \ $D_("gr",i) > 60$]),
    [$n_i$], [1], [$1 - 0.56 log D_("gr",i)$], [0],
    [$A'_i$], [0.37], [$0.23 \/ sqrt(D_("gr",i)) + 0.14$], [0.17],
    [$m_i$], [11], [$9.66 \/ D_("gr",i) + 1.34$], [1.5],
    [$k_i$], [$2.95 times 10^(-4)$], [$log k_i = 2.86 log D_("gr",i) - (log D_("gr",i))^2 - 3.53$], [0.025],
  ),
  caption: [Parameters of the Ackers-White equation],
) <tab-sed-ackers>

It is recommended for $D_("gr",i) >= 1$ and Froude numbers below 0.8.

==== Ackers-White with the modification by Day <sec-sediment-day>

On a bed of mixed sizes, small particles are hidden behind large ones, and large ones are more exposed.
The modification by #cite(<day1980>, form: "prose") allows for the effect of this on the start of motion. It matters for gravel beds. The steps are:

+ Find $D_16$, $D_50$ and $D_84$ of the bed material in the active layer.

+ Calculate the critical diameter $D_a$, the size that begins to move in the mixture at the same flow as in uniform material. Hiding and exposure have no effect on it.

  $ D_a = 1.62 D_50 (D_84 / D_16)^(-0.28) $ <eq-sed-critical-diameter>

+ Calculate its dimensionless diameter, as in @eq-sed-dimensionless-diameter:

  $ D_"gra" = D_a [(g (s - 1)) / nu^2]^(1 \/ 3) $ <eq-sed-critical-dimensionless>

+ Calculate its parameter of initial motion:

  $ A' = cases(
    display(0.23 / sqrt(D_"gra")) + 0.14 quad & "if" 60 >= D_"gra" >= 1,
    0.17 & "otherwise",
  ) $ <eq-sed-critical-motion>

The following is repeated for every size group:

#[
#set enum(start: 5)
+ Parameter of initial motion:

  $ A'_i = A' [0.4 (D_i / D_a)^(-0.5) + 0.6] $ <eq-sed-day-motion>

+ $n_i$, $m_i$ and $k_i$ from $D_("gr",i)$ and @tab-sed-ackers.
+ $F_("gr",i)$ from @eq-sed-mobility, $G_("gr",i)$ from @eq-sed-dimensionless-rate and $G_i$ from @eq-sed-ackers.
]

The modification should not be used for $(D_84 \/ D_16)^0.5$ below about 1.4, since $D_a$ from @eq-sed-critical-diameter does not approach $D_50$ as the ratio approaches 1, nor for values above about 5.

==== Several size groups

All three equations were derived for sediment of one size. For a size group they give the rate as if the whole load consisted of it.
The effective capacity in a mixture is obtained by weighting @wicks1988:

$ G_("eff",i) = f_i G_i $ <eq-sed-effective>

$f_i$ is the share of the group in the non-fine sediment available to the flow, that is, in the water and in the active layer:

$ f_i = max[0.05, med "FDEL"_i / (sum "FDEL"_i), med d_(c,i) / d_c] $ <eq-sed-share>

#symbols[
  / $"FDEL"_i$: concentration by volume of the moving sediment of non-fine group $i$; the sum is over all non-fine groups (-)
  / $d_(c,i)$: notional depth of group $i$ in the active layer (m)
  / $d_c$: notional depth of all non-fine sediment in the active layer (m)
]

(It simplifies the calculation to assign a notional depth to each group. The depths of all groups add up to that of the bed sediment.)

FPCRIT also limits the concentration of each non-fine group. As the speed of the particles is known (@eq-sed-speed-fine, @eq-sed-speed-coarse), this puts a limit on $G_("eff",i)$.
FPCRIT thus has two uses: for overland flow it limits the total concentration, for channel flow that of each group separately. For fine sediment in channels it is the only limit.

=== Deposition and resuspension of fine sediment <sec-sediment-fine>

Fine sediment is normally carried in suspension. It can settle when the shear stress is below a critical value for deposition, $tau_("dc",f)$. The rate is that of #cite(<ariathurai1976>, form: "prose"):

$ E_"df" = cases(
  B W_f c_f rho_s [1 - display(tau / tau_("dc",f))] quad & "if" tau < tau_("dc",f),
  0 & "otherwise",
) $ <eq-sed-deposition>

$ W_f = (D_f^2 g) / (18 nu) [rho_s / rho - 1] $ <eq-sed-settling>

#symbols[
  / $E_"df"$: rate of deposition per unit length of channel (#unit("kg s^-1 m^-1"))
  / $W_f$: settling velocity (#unit("m s^-1"))
  / $c_f$: concentration of fine particles in suspension (#unit("m^3 m^-3"))
  / $D_f$: size of the fine particles (m)
]

No equation is known for $tau_("dc",f)$, so it has to be calibrated. It is given relative to the critical shear stress for resuspension, $tau_("ec",f)$:

$ tau_("dc",f) = alpha tau_("ec",f) $ <eq-sed-deposition-stress>

$alpha$ is set by the user and is at most 1. $tau_("ec",f)$ is calculated from @eq-sed-shields with $D_f$ in place of $D_50$.

Fine sediment in the upper layer of the bed that neither infiltrates (@sec-sediment-infiltration) nor is held in the layer (@sec-sediment-held) is picked up by the flow, up to the concentration FPCRIT.
Infiltrating sediment goes to the lower layer. What is held, and what the flow cannot carry, remains in the upper layer.

=== Infiltration of fine sediment into the bed <sec-sediment-infiltration>

Fine sediment can enter the lower layer of the bed, in a single stage.
According to #cite(<einstein1968>, form: "prose") the rate is limited by the settling of the particles and proportional to the concentration of suspended fine sediment.
The equation used is based on this, but has a threshold set by the user, FICRIT, below which nothing infiltrates (ratio of particle volume to water volume):

$ (dif c_"df") / (dif t) = cases(
  display(W_f / d_d) (c_f - "FICRIT") quad & "if" c_f > "FICRIT",
  0 & "otherwise",
) $ <eq-sed-infiltration>

where $c_"df"$ is the concentration of fine sediment in the lower layer (volume of fine particles per bulk volume) and $d_d$ the depth of that layer (m).

Infiltration ends when the pores of the bed are clogged @frostick1984. In the model it takes place only as long as

$ "FBETA"_f < "FBICRIT" $ <eq-sed-clogging>

with $"FBETA"_f$ the fraction of fine sediment in the bed (both layers) and FBICRIT a limit set by the user (FBIC in line #input-line("SY12") of the #emph[User Guide]).

The infiltration cannot exceed the rate at which fine sediment settles (@eq-sed-settling), and this in turn is limited by the fine sediment available from inflow and erosion.

=== Mobilisation of bed sediment

==== Armouring <sec-sediment-armouring>

As described in @sec-sediment-bed, only the upper layer is available to the flow @bennett1977 @park1987. This makes it possible to simulate armouring: coarse particles protect the finer ones from the flow.
It is important for beds with gravel or coarser material, but not for beds of sand or finer material @park1987.

Armouring develops when a flow can carry the finer sizes of a mixed bed but not the coarser ones.
Take a bed with the same mixture throughout, the parent material.
The flow removes fine sizes from the upper layer, and an equal thickness of parent material moves up from the lower layer to replace them (@sec-sediment-channel-procedure, bed sediment).
Coarse sizes thus make up more and more of the upper layer, and less is transported.
In the end nothing moves any more, and the upper layer has become the armour layer.
As it consists of parent material, it cannot contain larger particles than that. How far armouring goes therefore depends on the sizes in the parent material.

The armour protects the lower layer until a flow comes that moves larger sizes or all of them.
In the latter case the armour is destroyed and forms anew as the discharge falls.
Until then all sizes are available in proportion to their share in the bed, and fine sediment that had infiltrated into the lower layer is released as well.

==== Fine sediment held in the upper layer <sec-sediment-held>

If the shear stress exceeds $tau_("ec",f)$, all fine sediment of the upper layer is suspended.
Below this value none would be. To avoid a sudden change from all to nothing, the fraction that can be mobilised below the critical value is linked to the mobilisation of the non-fine sediment.
For a period from $n$ to $n + delta t$ in which the shear stress is below critical, the fraction $f_"dc"$ of the fine sediment in the upper layer is protected:

$ f_"dc" = cases(
  min[1, med display((sum d'_(c,i)) / (sum d_(c,i)))] quad & "if" sum d_(c,i) > 0,
  0 & "otherwise",
) $ <eq-sed-held>

where $d_(c,i)$ is the depth of group $i$ in the upper layer at the start and $d'_(c,i)$ that at the end of the period, after the exchange between bed and flow. The sums are over the non-fine groups.

=== Routing in the channels

The sediment in the channels is divided into size groups @simons1982.
The fine group (below 0.25 mm: cohesive sediment and the finest part of the rest) is routed as cohesive sediment, each of the others by itself as sediment without cohesion.
Dispersion is regarded as insignificant, and bed load and suspended load are not separated.
For fine and non-fine groups alike, the conservation of mass in one dimension is @bennett1974

$ (partial (A c_i)) / (partial t) + (1 - phi.alt) B (partial z_i) / (partial t) + (partial G_i) / (partial x) = q_(s i) $ <eq-sed-channel-routing>

#symbols[
  / $A$: cross-sectional area of the flow (#unit("m^2"))
  / $phi.alt$: porosity of the bed sediment (-)
  / $B$: width of the bed on which sediment moves (m)
  / $z$: depth of the bed sediment (m)
  / $q_(s i)$: supply from the banks and from overland flow, per unit length of channel (#unit("m^3 s^-1 m^-1"))
]

Fine and non-fine sediment differ in three points: the capacity $G_i$, the speed of the particles, and the change of depth $partial z_i \/ partial t$.
Fine sediment can be held in the upper layer (@sec-sediment-held) or infiltrate into the lower one (@sec-sediment-infiltration), which changes the composition of the bed. Non-fine sediment does neither.

Transport rate and concentration are related by @wicks1988

$ G_i = c_i U_(s i) A $ <eq-sed-rate>

where $U_(s i)$ is the speed of the particles (#unit("m s^-1")).
Fine sediment moves with the water @wicks1988:

$ U_(s f) = U $ <eq-sed-speed-fine>

For non-fine sediment the user can choose the same (ISUSED, line #input-line("SY11") of the #emph[User Guide]) or the equation by #cite(<phillips1985>, form: "prose"):

$ U_(s i) = 8.5 u_* [1 - u_(* c i) / u_*]^0.5 $ <eq-sed-speed-coarse>

with the shear velocity on the bed and its critical value for size $i$ (both in #unit("m s^-1"))

$ u_* = [tau / rho]^0.5 = (g H S)^0.5 $ <eq-sed-bed-shear-velocity>

$ u_(* c i) = [tau_("ec",i) / rho]^0.5 $ <eq-sed-critical-velocity>

$tau_("ec",i)$ comes from the Shields curve (@eq-sed-shields) with $D_i$ in place of $D_50$.
@eq-sed-speed-coarse is empirical and rests on few data. Outside the conditions it was derived for it may not be accurate, but it should still be better than the speed of the water. The result is limited to $U$.

=== Procedure for the channels <sec-sediment-channel-procedure>

The links are calculated from the upstream end downwards. For each link the inflow of the time step is therefore known, and the outflow can be calculated.
Non-fine sediment comes first, because the amount of fine sediment held in the upper layer depends on it.

==== Non-fine sediment

For each size group:

+ @eq-sed-channel-routing gives the available volume: what is in the link, in the water and in the upper layer, plus bank erosion and inflow from other links and from grid elements.
  If the flow, which is already known, could carry all of it, this would be the potential concentration.
+ The capacity (@sec-sediment-channel-capacity), the speed of the particles and @eq-sed-rate give the capacity concentration. The smaller of the two is the actual concentration.
  - If the flow cannot carry everything, the rest is added to the upper layer. This is deposition, and sediment passes from the upper to the lower layer.
  - If it could carry more, the bed can be eroded, and sediment passes from the lower to the upper layer.
+ The volume that leaves the link follows from @eq-sed-rate: speed times concentration times cross-sectional area.

==== Fine sediment

Fine sediment, too, is routed as total load, although in reality all of it is suspended.

+ The available volume and the potential concentration are calculated as for non-fine sediment.
+ The infiltration into the bed (@eq-sed-infiltration) is subtracted.
+ The volume held in the upper layer (@eq-sed-held) is subtracted.
+ The actual concentration is the smaller one of the result and FPCRIT. What the flow cannot carry is added to the upper layer.
  Whether fine sediment is eroded or deposited therefore depends on the capacity and on the amounts that infiltrate or are held.
+ The volume that leaves the link follows from @eq-sed-rate with the speed of the water.

==== Bed sediment

The model takes the bulk density of the bed sediment as constant, so that the depths of the size groups add up to the depth of the bed.
In reality the density changes, for instance when fine particles fill the pores between larger ones.
The depth of a size group is therefore a notional quantity, proportional to its mass, and a change of density appears as a change of depth.

+ The depth of each non-fine group in the upper layer grows or shrinks according to the capacity of the flow. Fine sediment in the upper layer is what is held there plus what could not be carried. The sum is the depth of the layer.
+ Infiltration adds fine sediment to the lower layer (@sec-sediment-infiltration), and its depth grows.
+ If the upper layer is deeper than $delta_0$ (@sec-sediment-bed), the surplus passes to the lower layer.
+ If it is less deep, it is filled up from the lower layer to $delta_0$, as far as there is sediment.

== Data needed

The quantities in the equations come from the flow component, from the sediment input file, or are calculated by the sediment component.
The input file is described in the #manual-ref("user", "sec-sediment").

=== From the flow component

/ Rainfall: intensity $I$. For good results rainfall is probably needed at intervals of 10 minutes or less.
/ Catchment: elevations of ground and channel bed, geometry and network of the channels, porosity of the soil.
/ Flow: depth, discharge and slope of overland flow; cross-sectional area, width, depth, discharge, slope and velocity in the channels; drainage from the canopy.

=== From the user <sec-sediment-data>

The table gives the main parameters with likely values as in the report.
The density of the particles (#unit("2650 kg m^-3")), the density and viscosity of water and the acceleration due to gravity are fixed in the program.

#long-table[
#figure(
  table(columns: (1fr, 1.35fr), align: left,
    table.header([Parameter], [Values and remarks]),
    table.cell(colspan: 2)[*General*],
    [Particle diameters $D_i$, $i = 1, 2 ... 7$], [One set for soil and sediment. Silt, clay and fine sand ($D < 0.25$ mm) can form one group; coarser sand and gravel are divided as the user sees fit. Only the smallest group can be treated as fine],
    [Choice of the transport equations], [@sec-sediment-overland-capacity, @sec-sediment-channel-capacity],
    [Upper limit of the concentration by volume, FPCRIT], [1.0 stands for an unlimited capacity for fine sediment in channels; lower values keep the model away from mud flows],
    table.cell(colspan: 2)[*Same for all channel links*],
    [Threshold concentrations for infiltration and overbank flow], [-],
    [Greatest thickness of the active layer, $delta_0$], [gravel beds: once or twice $D_99$; sand beds: in the order of 10 mm],
    [Critical shear stress for deposition relative to that for motion, $alpha$], [$< 1$; likely range 0.25 – 0.75; 0.3 has been measured for coarse (gravel) sediment],
    table.cell(colspan: 2)[*For each channel link*],
    [Initial size distribution of the bed], [same size groups as for the soil],
    [Soil type of the banks], [-],
    [Porosity of the bed sediment], [coarse sand 0.3 – 0.35; sand and gravel 0.2 – 0.3; gravel 0.15 – 0.4],
    [Initial thickness of the bed material], [0.5 – 5 m, more for large rivers; 0 for a bed that cannot be eroded],
    [Boundary conditions], [-],
    table.cell(colspan: 2)[*For each grid square*],
    [Ground cover $C_g$, rock cover $C_r$], [$C_g + C_r <= 1$],
    [Initial depth of loose soil], [probably 0, hardly more than a few centimetres],
    [Initial composition of loose soil], [probably that of the soil],
    [Boundary conditions], [-],
    table.cell(colspan: 2)[*For each soil type*],
    [Size distribution], [fraction in each size group],
    [Clay content $F_c$], [fraction by weight of particles below 0.002 mm],
    [Erodibility $k_r$], [to be calibrated; 0.1 – #unit("70 J^-1") have been found],
    [Erodibility $k_f$], [to be calibrated; 0.5 – #unit("20 mg m^-2 s^-1") have been found],
    [Erodibility of the banks $k_b$], [as $k_f$],
    [Porosity], [not in the sediment file: it is taken to equal the saturated water content (typically 0.3 – 0.55) in the flow component],
    table.cell(colspan: 2)[*For each vegetation type*],
    [Leaf drip diameter $d_l$], [typically 5 mm (table 4.2 in #cite(<wicks1988>, form: "prose"))],
    [Fraction of the drainage that falls as drips, $L_d$], [values for some crops: the same table],
    [Fall height of the drips $X$], [typically the height of the base of the canopy above the ground],
  ),
  caption: [Sediment parameters given by the user],
) <tab-sed-data>
]

== Symbols <sec-sediment-symbols>

#long-table[
#figure(
  table(columns: (2.3cm, 2.7cm, 1fr), align: left,
    table.header([Symbol], [Unit], [Meaning]),
    [$a$], [-], [coefficient of the Yalin equation],
    [$a_1$, $b_1$], [-], [coefficients for the raindrop momentum (@tab-sed-rain)],
    [$a_2$, $b_2$], [-], [coefficients for the fall speed of leaf drips (@tab-sed-drip)],
    [$a_3$, $b_3$], [-], [coefficients of the Shields curve (@tab-sed-shields)],
    [$a_4$, $b_4$], [-], [coefficients for $K$ in a rectangular channel (@tab-sed-bank)],
    [$A$], [#unit("m^2")], [cross-sectional area of the channel flow],
    [$A'_i$, $A'$], [-], [parameter of initial motion (Ackers-White); $A'$: for $D_a$],
    [$A_1$], [#unit("m^2")], [area for which the raindrop momentum is averaged],
    [$B$], [m], [effective width of the channel, or width of the bed on which sediment moves],
    [$c$, $c_i$], [#unit("m^3 m^-3")], [concentration of sediment (particle volume per water volume), in size group $i$],
    [$c_"df"$], [-], [concentration of fine sediment in the lower bed layer (particle volume per bulk volume)],
    [$c_f$], [#unit("m^3 m^-3")], [concentration of fine sediment in the channel flow],
    [$C_c$], [-], [canopy cover],
    [$C_g$], [-], [ground cover],
    [$C_r$], [-], [rock cover],
    [CLAI], [-], [canopy leaf area index],
    [$d_c$], [m], [thickness of the upper bed layer, all size groups],
    [$d_(c,i)$, $d'_(c,i)$], [m], [notional depth of group $i$ in the upper bed layer, before and after the exchange with the flow],
    [$d_d$], [m], [depth of the lower bed layer],
    [$d_l$], [m], [diameter of leaf drips],
    [$d_m$, $d_"min"$], [m], [effective diameter of drops and drips, and its smallest value],
    [$D_a$], [m], [critical diameter in a mixture (Day)],
    [$D_f$], [m], [size of the fine particles],
    [$D_("gr",i)$, $D_"gra"$], [-], [dimensionless diameter, of size group $i$ and for $D_a$],
    [$D_i$], [m], [representative diameter of size group $i$],
    [$D_x$], [m], [diameter that $x$% of the sediment do not reach],
    [$D_q$], [#unit("kg m^-2 s^-1")], [rate of detachment by overland flow],
    [$D_r$], [#unit("kg m^-2 s^-1")], [rate of detachment by raindrops and leaf drips],
    [DLS], [m], [depth of loose sediment on the hillslope, or of bed sediment],
    [DLSMAX], [m], [depth of loose sediment at which erosion ends],
    [DRAINA], [#unit("m s^-1")], [drainage from the canopy],
    [$E_b$], [#unit("kg m^-2 s^-1")], [rate of detachment from a bank],
    [$E_"df"$], [#unit("kg s^-1 m^-1")], [rate of deposition of fine sediment per unit length of channel],
    [$f_"dc"$], [-], [fraction of the fine sediment that is held in the upper bed layer],
    [$f_i$], [-], [share of group $i$ in the available non-fine sediment],
    [$F_c$], [-], [clay content of the soil],
    [$F_("gr",i)$], [-], [mobility of the particles (Ackers-White)],
    [$F_w$], [-], [factor for the protection by surface water],
    [$"FBETA"_f$], [-], [fraction of fine sediment in the bed, both layers],
    [FBICRIT], [-], [$"FBETA"_f$ above which nothing infiltrates],
    [$"FDEL"_i$], [-], [concentration by volume of the moving sediment in group $i$],
    [FICRIT], [-], [concentration of suspended fine sediment below which nothing infiltrates],
    [FPCRIT], [-], [highest concentration: in total for overland flow, of each size group for channel flow],
    [$g$], [#unit("m s^-2")], [acceleration due to gravity],
    [$g_x$, $g_y$], [#unit("m^2 s^-1")], [volume of sediment transported by overland flow per unit width],
    [$G$], [#unit("m^3 s^-1")], [transport capacity of overland flow after limitation],
    [$G_("eff",i)$], [#unit("m^3 s^-1")], [effective capacity for non-fine group $i$ in a mixture],
    [$G_("gr",i)$], [-], [dimensionless transport rate (Ackers-White)],
    [$G_i$], [#unit("m^3 s^-1")], [transport rate of the particles of size group $i$],
    [$G_"sum"$], [#unit("m^3 s^-1")], [outflow of sediment possible with the sediment available],
    [$G_"tot"$], [#unit("m^3 s^-1")], [transport capacity of overland flow, all size groups],
    [$h$], [m], [depth of surface water],
    [$H$], [m], [depth of the channel flow],
    [$i$], [-], [index of the size group],
    [$I$], [#unit("mm h^-1")], [rainfall intensity],
    [$k_b$], [#unit("kg m^-2 s^-1")], [erodibility of the banks],
    [$k_f$], [#unit("kg m^-2 s^-1")], [erodibility of the soil by overland flow],
    [$k_i$], [-], [coefficient of the Ackers-White equation],
    [$k_r$], [#unit("J^-1")], [erodibility of the soil by raindrop impact],
    [$K$], [-], [ratio of the shear stresses on bank and bed],
    [$l$], [m], [width of the overland flow],
    [$L_d$], [-], [fraction of the canopy drainage that falls as drips],
    [$m_i$], [-], [exponent of the Ackers-White equation],
    [$M$], [kg], [mean mass of a leaf drip],
    [$M_"av"$], [#unit("kg^2 m^2 s^-3")], [mean raindrop momentum squared per unit time],
    [$M_d$], [#unit("kg^2 s^-3")], [momentum squared of leaf drips per unit time and area],
    [$M_r$], [#unit("kg^2 s^-3")], [momentum squared of raindrops per unit time and area],
    [$n_i$], [-], [transition exponent (Ackers-White)],
    [PLAI], [-], [plant leaf area index],
    [PNETTO], [#unit("m s^-1")], [net precipitation including drainage from the canopy],
    [$q_(s i)$], [#unit("m^3 s^-1 m^-1")], [supply of sediment to the channel per unit length],
    [$Q$], [#unit("m^3 s^-1")], [discharge],
    [$R_*$], [-], [particle Reynolds number],
    [$s$], [-], [specific gravity of the sediment],
    [$S$], [#unit("m m^-1")], [slope of the water surface in the direction of flow],
    [$t$], [s], [time],
    [$u_*$], [#unit("m s^-1")], [shear velocity in the channel],
    [$u_(* c i)$], [#unit("m s^-1")], [critical shear velocity for size group $i$],
    [$U$], [#unit("m s^-1")], [mean velocity of the water],
    [$U_(s i)$, $U_(s f)$], [#unit("m s^-1")], [speed of the particles of size group $i$, of fine particles],
    [$V_d$], [#unit("m s^-1")], [fall speed of leaf drips],
    [$"VDSED"_i$], [#unit("m^3")], [volume of size group $i$ available for transport],
    [$W_f$], [#unit("m s^-1")], [settling velocity of fine sediment],
    [$x$, $y$], [m], [Cartesian coordinates],
    [$X$], [m], [mean fall height of leaf drips],
    [$z$], [m], [depth of loose or bed sediment],
    [$alpha$], [-], [critical shear stress for deposition relative to that for motion, fine sediment (≤ 1)],
    [$beta$], [#unit("kg m^-1")], [friction constant for leaf drips],
    [$delta$], [-], [term of the Yalin equation],
    [$delta_0$], [m], [greatest thickness of the upper bed layer],
    [$lambda$], [-], [porosity of the loose sediment],
    [$nu$], [#unit("m^2 s^-1")], [kinematic viscosity of water],
    [$rho$, $rho_s$], [#unit("kg m^-3")], [density of water, of the sediment particles],
    [$tau$], [#unit("N m^-2")], [shear stress on the ground or on the channel bed],
    [$tau_b$], [#unit("N m^-2")], [shear stress on the bank],
    [$tau_"bc"$], [#unit("N m^-2")], [critical shear stress of the bank material],
    [$tau_("dc",f)$], [#unit("N m^-2")], [critical shear stress for the deposition of fine sediment],
    [$tau_"ec"$], [#unit("N m^-2")], [critical shear stress for erosion by overland flow],
    [$tau_("ec",f)$, $tau_("ec",i)$], [#unit("N m^-2")], [critical shear stress for the motion of fine sediment, of size group $i$, on the bed],
    [$phi.alt$], [-], [porosity of the bed sediment],
  ),
  caption: [Symbols of the sediment component],
) <tab-sed-symbols>
]
