#import "../../manual_common/boxes.typ": long-table, source-note, symbols, unit
#import "../../manual_common/links.typ": input-line, manual-ref

// abbreviations for the many upright indices
#let sw = $"sw"$
#let ls = $"ls"$
#let gs = $"gs"$
#let bs = $"bs"$
#let bd = $"bd"$
#let bk = $"bk"$
#let sb = $"sb"$
#let sd = $"sd"$
#let ph = $phi.alt$
#let kd = $K_"d"$
#let kds = $K_"d"^(\#)$

= Contaminant Transport <ch-contaminants>

#source-note(<ewen1995-contaminant>)[
  In new wording. Equation 9.1 is equation 1 of the publication, and so on up to 30. It was written for version 3.4.
]

== Overview

The contaminant component (CM) calculates how dissolved and adsorbed substances move through the catchment with water and sediment.
Its scientific basis was laid by #cite(<ewen1990>, form: "prose") and #cite(<purnama1991a>, form: "prose").

Like the rest of SHETRAN, it follows the idea of the SHE @abbott1986a @abbott1986b: the processes are described by equations of physics and vary in space, so that the parameters are properties that can be measured or found in the literature.
Such a model can in principle predict what happens when climate or land use change, as long as the effect of the change on these properties is known or can be estimated.

The convection-dispersion equation was chosen because it is the only well established transport equation that meets these requirements (for soils see the review by #cite(<addiscott1985>, form: "prose")).
For soil and rock the form by #cite(<kasten1952>, form: "prose") is used, with the extensions by #cite(<coats1964>, form: "prose") and #cite(<vangenuchten1976>, form: "prose")\; for channels the approach of #cite(<shih1969>, form: "prose") and #cite(<onishi1981>, form: "prose").

Some general points:

- The catchment consists of columns and river links (@sec-elements). A column covers a rectangular piece of ground with its vegetation and everything below it, and is divided into cells by horizontal planes. A link has three cells, one for the water and two for the bed. Narrow columns along the links, typically 10 m wide, represent the banks, so that the more complicated conditions near the channel are shown in some detail.
- Several contaminants can be calculated at the same time. The only conversion between them described here is radioactive decay, including chains of parent and daughter. The conversions of nitrogen are described in @ch-nitrate.
- Contaminants affect neither the water flow nor the sediment. Nothing is passed back to these components.

== Transport processes

Three processes move a contaminant: convection, molecular diffusion and mechanical dispersion. Adsorption and absorption hold it back. Radioactive decay and uptake by plants are also included.
In this section each process is introduced in the simplest case, a steady flow in one dimension. The full equations follow in @sec-cm-columns and @sec-cm-channels.
Dimensions are given in square brackets, with [1] for quantities without dimension. All symbols are listed in @sec-cm-symbols.

=== Convection

Without dispersion the concentration on a hillslope, in a channel or in a column of soil follows from the conservation of mass alone:

$ (partial c) / (partial t) = - (partial (u c)) / (partial x) $ <eq-cm-convection>

with the concentration in solution $c$ [M~L#super[−3]], time $t$ [T], mean velocity of the water $u$ [L~T#super[−1]] and distance $x$ [L].

=== Diffusion and dispersion

Diffusion is caused by collisions of molecules and needs no flow.
Mechanical dispersion is mixing by the flow.
In soil and rock, water moves faster in the middle of a pore than at its wall, and separates and joins again on the winding paths from pore to pore.
In surface water, mixing is due to turbulence and to differences of velocity over the cross-section.
As the two processes can rarely be told apart, they are treated together as dispersion.

#cite(<taylor1953>, form: "prose") showed that a diffusion equation describes the dispersion in a tube well. Strictly, dispersion is something else, and the equation holds only after some distance, when most molecules have experienced all velocities that occur in the flow.
With such a term the convection-dispersion equation is

$ (partial c) / (partial t) = partial / (partial x) (D (partial c) / (partial x)) - (partial (u c)) / (partial x) $ <eq-cm-dispersion>

with the effective longitudinal dispersion coefficient $D$ [L#super[2]~T#super[−1]].

Dispersion also occurs on larger scales. An example is the flow through a network of fractures in rock, for which the volume considered must be large enough to represent the whole network @jefferies1993.
As the equations for columns and links use a diffusion term, the dispersion coefficient must fit the size of the columns and links.

=== Adsorption

Dissolved contaminants can gather on the surfaces of soil, rock and sediment, or be repelled by them; adsorption can thus be positive or negative.
Its rate depends in general on the concentration and on the amount already adsorbed @kasten1952, but the kinetics are hardly ever known.
It is therefore assumed that the adsorbed and the dissolved contaminant are in equilibrium.
For low concentrations, as expected near and at the surface, the Freundlich equation is probably the most suitable @bohn1985:

$ s = kd c $ <eq-cm-adsorption>

where $s$ [M~L#super[−3]] is the adsorbed mass per volume of the medium. The distribution coefficient $kd$ [1] depends on the concentration:

$ kd = K'_"d" (c \/ c')^(n - 1) $ <eq-cm-freundlich>

$K'_"d"$ is its value at a reference concentration $c'$, which can be chosen freely, and $n$ [1] an empirical constant.
With $n = 1$ adsorption is linear. This is usually the better choice, since data on non-linear adsorption are often missing or uncertain and the results often depend little on the form of the equation.

Following #cite(<hashimoto1964>, form: "prose"), adsorption can be included in the transport equation in a compact way.
With the volumetric water content $theta$ [1], the total effective concentration is $c + s \/ theta$, but only $c$ moves with the water:

$ (partial (c + s \/ theta)) / (partial t) = partial / (partial x) (D (partial c) / (partial x)) - (partial (u c)) / (partial x) $ <eq-cm-total>

or

$ (partial (R c)) / (partial t) = partial / (partial x) (D (partial c) / (partial x)) - (partial (u c)) / (partial x) $ <eq-cm-retarded>

$ R = 1 + kd \/ theta $ <eq-cm-retardation>

In soil and rock, adsorption makes the contaminant move more slowly than the water, and $R$ [1] is called the retardation factor.
The same form applies to surface water above soil and sediment that do not move.

If the sediment moves with the water, it carries the adsorbed contaminant along and nothing is retarded. $R$ then also appears in the convection term, and $D$ describes the dispersion of both phases:

$ (partial (R c)) / (partial t) = partial / (partial x) (D (partial c) / (partial x)) - (partial (R u c)) / (partial x) $ <eq-cm-suspended>

=== Absorption in soil and rock

Dry soil and rock draw solution into their pores.
But also in wet material a change of concentration does not reach all of the water at once.
There are dead spaces with little or no flow, which a contaminant enters only by diffusion, at least while the flow is steady @nielsen1961.
This transfer into the dead space is a kind of absorption.

A successful way to model it is to divide the pore water in two.
The _mobile_ water is in the _dynamic region_; only there convection and mechanical dispersion take place. The _immobile_ water is in the _dead space_.
This is a simplification. However, the mobile fraction has been measured in the field @gvirtzman1986, and where water flows through macropores in the soil @beven1982 or fractures in the rock @jefferies1993 the division really exists.

For steady flow in a saturated medium without adsorption, the equations in the form by #cite(<deans1963>, form: "prose") and #cite(<coats1964>, form: "prose") are

$ (partial (ph c)) / (partial t) + (partial [(1 - ph) c^*]) / (partial t) = partial / (partial x) (ph D (partial c) / (partial x)) - (partial (ph u c)) / (partial x) $ <eq-cm-mobile>

$ (partial [(1 - ph) c^*]) / (partial t) = alpha (c - c^*) $ <eq-cm-immobile>

#symbols[
  / $ph$: fraction of the pore water that is mobile [1]
  / $c^*$: concentration in the dead space [M~L#super[−3]]
  / $alpha$: coefficient for the exchange between the dynamic region and the dead space [T#super[−1]]
]

=== Sources and sinks

What is added or removed directly appears as a source term on the right hand side. For a source of strength $B$ [M~L#super[−3]~T#super[−1]] that varies in space and time, @eq-cm-dispersion becomes

$ (partial c) / (partial t) = partial / (partial x) (D (partial c) / (partial x)) - (partial (u c)) / (partial x) + B(x, t) $ <eq-cm-source>

There are three important sources:

- *Radioactive decay.* For the parent contaminant

  $ B = - lambda c $ <eq-cm-decay>

  where $lambda$ [T#super[−1]] follows from the half-life. The daughter products are generated at the same rate, so that mass is conserved.
- *Plants.* They take up contaminants in the root zone and return part of them with dead material. The net effect comes from a separate plant model.
- *Lateral convection.* When a river or a column is described in one dimension, water that enters or leaves at the sides is a source or sink. Its strength is proportional to the rate of flow times the concentration in that flow.

== Columns <sec-cm-columns>

=== Soil and rock

The equation with adsorption and dead space was adapted to unsteady flow in unsaturated media by #cite(<vangenuchten1976>, form: "prose"):

$ &(partial (ph theta c)) / (partial t) + (partial [(1 - ph) theta c^*]) / (partial t) + (partial (f s)) / (partial t) + (partial [(1 - f) s^*]) / (partial t) \
  &quad = partial / (partial x) (ph theta D (partial c) / (partial x)) - (partial (ph theta u c)) / (partial x) $ <eq-cm-unsaturated>

The asterisk stands for the dead space. The adsorption sites are divided between the two regions; the fraction $f$ [1] belongs to the dynamic region.

They did not give the corresponding equation for the dead space.
To describe the exchange both by diffusion and by moving water it must have the form

$ &(partial [(1 - ph) theta c^*]) / (partial t) + (partial [(1 - f) s^*]) / (partial t) = alpha (c - c^*) \
  &quad "" + 0.5 (partial [(1 - ph) theta]) / (partial t) (c + c^*) + 0.5 abs((partial [(1 - ph) theta]) / (partial t)) (c - c^*) $ <eq-cm-dead-space>

The last two terms describe the contaminant carried by water that moves between the regions.
How much water moves depends on the change of the water content in the dead space. Water that enters the dead space has the concentration $c$, water that leaves it $c^*$.

For SHETRAN these equations were rewritten with the retardation factors $R$ and $R^*$, and terms were added for radioactive decay, plants, and the lateral flow to and from the four neighbouring columns.
The complete equations for one contaminant are

$ partial / (partial t) {theta [ph R c + (1 - ph) R^* c^*]} = &partial / (partial z) (ph theta D (partial c) / (partial z)) - (partial (ph theta u c)) / (partial z) \
  &"" - lambda theta [ph R c + (1 - ph) R^* c^*] \
  &"" + e_"d" + e_"ds" + sum_(j=1)^4 (v overline(c))_j \/ A $ <eq-cm-column>

$ partial / (partial t) [(1 - ph) theta R^* c^*] = &alpha (c - c^*) - lambda (1 - ph) theta R^* c^* + e_"ds" \
  &"" + (gamma + abs(gamma)) c \/ 2 + (gamma - abs(gamma)) c^* \/ 2 $ <eq-cm-column-dead>

with

$ R = 1 + f kd \/ (ph theta) $ <eq-cm-r>

$ kd = K'_"d" (c \/ c')^(n - 1) $ <eq-cm-kd>

$ R^* = 1 + (1 - f) K_"d"^* \/ [(1 - ph) theta] $ <eq-cm-r-dead>

$ K_"d"^* = K_"d"^(* ') (c^* \/ c')^(n - 1) $ <eq-cm-kd-dead>

$ gamma = (partial [(1 - ph) theta]) / (partial t) + (1 - zeta ph) eta $ <eq-cm-gamma>

#symbols(width: 2cm)[
  / $z$: elevation in the column [L]
  / $e_"d"$, $e_"ds"$: input from plants (uptake and recycling) and from the decay of parent contaminants, in the dynamic region and in the dead space [M~L#super[−3]~T#super[−1]]
  / $v$: lateral flow into one face of the column, per unit depth [L#super[2]~T#super[−1]]
  / $overline(c)$: concentration at that face; a bar always marks a value at a face
  / $j$: number of the face, 1 to 4
  / $A$: area of the column in plan [L#super[2]]
  / $zeta$: efficiency with which plants take water from the dynamic region, between 0 and 1 [1]
  / $eta$: uptake of water by plants, per volume of soil [T#super[−1]]
]

The boundary conditions are based on #cite(<danckwerts1953>, form: "prose"). At the bottom of the column

$ c = c_"b" (t) quad "or" quad Q_"b" (t) = ph theta (u c - D (partial c) / (partial z)) quad "at" z = 0 $ <eq-cm-bottom>

and at the ground surface

$ &c = c_gs (t) &quad &"at" z = z_gs "if" (d_sw + d_ls) > 0 \
  &Q_gs (t) = ph theta (u c - D (partial c) / (partial z)) &quad &"at" z = z_gs "if" (d_sw + d_ls) = 0 $ <eq-cm-surface>

$Q$ [M~L#super[−2]~T#super[−1]] is the transfer of contaminant, positive upwards, with rain, irrigation, direct application, dry deposition or regional groundwater flow.
$d_sw$ and $d_ls$ [L] are the depths of the free water and the loose sediment on the ground.
The index b stands for the bottom of the column and gs for the ground surface.

=== Overland transport <sec-cm-overland>

Contaminants are exchanged between the subsurface and the surface water, so that Equations #ref(<eq-cm-column>, supplement: none) to #ref(<eq-cm-surface>, supplement: none) have to be coupled with an equation for overland transport at $z = z_gs$.
This is a convection-dispersion equation in two dimensions.
Water, sediment and contaminants on the surface are taken to be in direct contact with the ground. The equation is therefore written for the top of a column, as an equation for $c_gs$ in @eq-cm-surface:

$ dif / (dif t) [(d_sw R_sw + d_ls theta_ls R_ls) c_gs] = &[ph theta (u c - D (partial c) / (partial z))]_(z = z_gs) - lambda (d_sw R_sw + d_ls theta_ls R_ls) c_gs \
  &"" + upsilon [theta (ph R c + (1 - ph) R^* c^*)]_(z = z_gs) \
  &"" - Q_gs + e_"ss" + sum_(j=1)^4 (overline(q)_sw overline(R)_sw overline(c)_gs + overline(b))_j \/ A $ <eq-cm-overland>

$ R_sw = 1 + sum_(l=1)^"ns" (delta kds)_l $ <eq-cm-r-water>

$ R_ls = 1 + sum_(l=1)^"ns" (beta kds)_l \/ theta_ls $ <eq-cm-r-loose>

$ K_("d"l)^(\#) = K_("d"l)^(\#') (c_gs \/ c')^(n - 1) $ <eq-cm-kd-sediment>

The terms of @eq-cm-overland are, one after the other: change of storage; exchange with the soil or rock below; radioactive decay; erosion of soil; loss to the atmosphere; input from plants and from the decay of parent contaminants; and lateral input by convection and dispersion with surface water and sediment from the four neighbouring columns or links.

#symbols[
  / $upsilon$: rate at which the ground surface is eroded, vertically [L~T#super[−1]]
  / $q$: rate of flow [L#super[3]~T#super[−1]]
  / $b$: rate of dispersion into the column with surface water [M~T#super[−1]]
  / $l$: index of the sediment class; there are ns classes, for example 3 for clay, silt and sand
  / $delta_l$: relative density of the suspended sediment of class $l$ [1]
  / $beta_l$: fraction of the loose sediment that belongs to class $l$ [1]
]

The index ss refers to surface water and suspended sediment together.
Only two further parameters are needed: the reference distribution coefficients of the sediment classes, $K_("d"l)^(\#')$ [1], and the Freundlich exponent $n$ for sediment.

Erosion and the compaction of loose sediment do not change the amount of soil and rock in a column. This is why @eq-cm-column has no term that corresponds to the erosion term in @eq-cm-overland.

=== Plants

A plant model for uptake, storage and recycling of contaminants is part of the component, but the publication does not describe it in detail.
Uptake follows a linear form of the Michaelis-Menten equation @barber1984. Each type of plant in a column has two stores, and the size of one of them follows the canopy leaf area index given for the plant.

=== Several contaminants

The complete set of equations for columns and links is solved for each contaminant.

== Channels <sec-cm-channels>

Transport in the channels is described with three layers:

- the *river water* (index s), with the suspended load and the bed load,
- the *bed surface layer* (index bs), the part of the bed that is in contact with the water, with a small constant thickness, and
- the *bed deep layer* (index bd), the rest of the bed, with deposited sediment and possibly also parent material.

In this way both quick and slow exchange between water and bed can be represented, and storage in the bed for short as well as long times.
(In a single link, the two bed layers act like the cells of a one-dimensional model of transport down through the bed.)

The equations are for one contaminant; tributaries and distributaries are included as a source term. For a river network and several contaminants, one such set is solved for each link and contaminant.
As there are three unknown concentrations, there are three equations: the mass balance of all layers together, of the bed surface layer, and of the bed deep layer.

The balance of all three layers is

#[
#show math.equation: set block(breakable: true)
$ partial / (partial t) &(a_"s" R_"s" c_"s" + a_bs theta_bs R_bs c_bs + a_bd theta_bd R_bd c_bd) = partial / (partial x) (a_"s" D_"s" (partial c_"s") / (partial x)) \
  &"" - partial / (partial x) [(q_"s" + q_"D") R_"s" - q_"D"] c_"s" \
  &"" - lambda (a_"s" R_"s" c_"s" + a_bs theta_bs R_bs c_bs + a_bd theta_bd R_bd c_bd) \
  &"" + sum_"nk=1"^2 [integral_0^(z_gs) upsilon_bk (F c + G c^*)_bk dif z]_"nk" \
  &"" + hat(Q)_"s" + hat(e)_"s" + hat(e)_bs + hat(e)_bd + psi_"s" \
  &"" + 0.5 sum_"nk=1"^2 lr(\{, size: #2.4em) integral_0^(z_gs) [(hat(q)_bk + abs(hat(q)_bk)) c + (hat(q)_bk - abs(hat(q)_bk)) c_"s"] dif z \
  &quad "" + (hat(q)_sw + abs(hat(q)_sw)) R_sw c_gs + (hat(q)_sw - abs(hat(q)_sw)) R_"s" c_"s" \
  &quad "" + (hat(q)_sb + abs(hat(q)_sb)) c + (hat(q)_sb - abs(hat(q)_sb)) c_bd lr(\}, size: #2.4em)_"nk" $ <eq-cm-river>
]

Its terms are: change of storage; dispersion; convection along the channel with water and sediment; radioactive decay; erosion of the banks; input with rain, irrigation and dry deposition; input from plants and from the decay of parent contaminants (the three terms with $hat(e)$); input with water and sediment from tributaries and to distributaries; and convection with the water that flows through the banks, over the banks, and through the bed.

For the bed surface layer

$ dif / (dif t) [a_bs theta_bs R_bs c_bs] = &alpha_bs g U (c_"s" - c_bs) - alpha_bd g (c_bs - c_bd) - lambda (a_bs theta_bs R_bs c_bs) \
  &"" + 0.5 [(a_bd)_"t" + abs((a_bd)_"t")] (theta_sd R_sd c_"s" - theta_bs R_bs c_bs) \
  &"" + 0.5 [(a_bd)_"t" - abs((a_bd)_"t")] (theta_bs R_bs c_bs - theta_bd R_bd c_bd) \
  &"" + (1 - U) hat(Q)_"s" + i_bs - i_bd + hat(e)_bs \
  &"" + 0.5 sum_"nk=1"^2 [(hat(q)_sb + abs(hat(q)_sb)) (c_bd - c_bs) + (hat(q)_sb - abs(hat(q)_sb)) (c_bs - c_"s")]_"nk" $ <eq-cm-bed-surface>

and for the bed deep layer

$ dif / (dif t) [a_bd theta_bd R_bd c_bd] = &alpha_bd g (c_bs - c_bd) - lambda (a_bd theta_bd R_bd c_bd) \
  &"" + 0.5 [(a_bd)_"t" + abs((a_bd)_"t")] theta_bs R_bs c_bs \
  &"" + 0.5 [(a_bd)_"t" - abs((a_bd)_"t")] theta_bd R_bd c_bd + i_bd + hat(e)_bd \
  &"" + 0.5 sum_"nk=1"^2 [(hat(q)_sb + abs(hat(q)_sb)) (c - c_bd) + (hat(q)_sb - abs(hat(q)_sb)) (c_bd - c_bs)]_"nk" $ <eq-cm-bed-deep>

The terms of these two equations are: change of storage; exchange between the layers by diffusion (the terms with $alpha$); radioactive decay; movement of bed material by deposition and erosion (two terms, which take into account that the surface layer has a constant thickness); input from the atmosphere (surface layer only); infiltration with fine sediment (terms with $i$); input from plants and decay of parent contaminants; and convection with water that flows through the bed.

All factors $R$ are calculated like $R_sw$ and $R_ls$.

#symbols(width: 2cm)[
  / $a$: cross-sectional area of a layer, at right angles to the river [L#super[2]]; $(a)_"t"$ is its derivative with respect to time
  / $hat(e)$: input from plants and decay of parent contaminants, per unit length [M~L#super[−1]~T#super[−1]]
  / $F$, $G$: factors for the contaminant adsorbed to eroded bank material [1]
  / $g$: effective width of the bed surface layer, measured along its contour [L]
  / $i$: infiltration of contaminant with sediment from the river water, per unit length [M~L#super[−1]~T#super[−1]]
  / nk: number of the bank, 1 or 2
  / $hat(q)$: lateral flow of water per unit length [L#super[2]~T#super[−1]]
  / $hat(Q)$: input at the surface with rain, irrigation or dry deposition, per unit length [M~L#super[−1]~T#super[−1]]
  / $U$: 1 if there is water in the river, 0 if not
  / $psi$: input from tributaries and to distributaries, per unit length [M~L#super[−1]~T#super[−1]]
]

Further indices are bk for river bank, D for sediment dispersion, sb for river bed, and sd for newly deposited sediment.

== Numerical solution

The two main routines are COLM, for one contaminant in one column including the water and sediment on it, and LINK, for one contaminant in one river link.
In both, the equations are written without dimensions. Users do not notice this, but it was of help in the development and testing.
The finite difference equations are fully implicit.
This keeps the solution stable even in extreme storms, but very large time steps would give damped, unphysical results. In practice, steps much above two hours are already ruled out by the accuracy of the water flow.

=== COLM

Properties and concentrations are uniform over the area of a column at every depth, and vary only from cell to cell.
The cells are the same as for the water flow, with boundaries halfway between the nodes; no staggered grid is needed.
Their thickness can vary, so that the root zone and thin layers that conduct water well or adsorb strongly can have a finer resolution.

The top cell contains the uppermost centimetres of the soil as well as all water and sediment above, because these are closely linked in reality too. Its equation fulfils both the equations for the column (#ref(<eq-cm-column>, supplement: none) to #ref(<eq-cm-surface>, supplement: none)) and those for overland transport (#ref(<eq-cm-overland>, supplement: none) to #ref(<eq-cm-kd-sediment>, supplement: none)).
Where there is water on the surface, the solution in the top few centimetres of the soil therefore always has the same concentration as the surface water.

For vertical convection and dispersion a hybrid scheme is used (upwind or central differences, with the harmonic mean of the dispersion coefficients).
It is stable, and very accurate as long as the Peclet number of all cells is below 2, in saturated and unsaturated soil.

Horizontal convection, also along the channels, is calculated with upwind differences.
They cause a numerical dispersion that is usually larger than the real one. For this reason the terms for horizontal dispersion are deliberately left out.

With linear adsorption, the equations for the dynamic region of a column form a tridiagonal system, which is solved with the Thomas algorithm #cite(<ames1977>, supplement: [p. 52]). The equations for the dead space are independent of each other and solved directly afterwards.
With non-linear adsorption both steps are repeated until the solution converges.

=== LINK

A link has one cell each for the water, the bed surface layer and the bed deep layer.
The surface layer has a constant thickness. It should be a few centimetres at most, so that its concentration follows that of the river quickly.
The thickness of the water cell changes with the water level, that of the deep layer with erosion and deposition.

The three equations are non-linear and are solved together at every step with an iterative method based on #cite(<demidovich1987>, form: "prose").

=== The whole catchment <sec-cm-catchment>

In each time step, contaminants are calculated last. Water and sediment are then known for the new time level $m + 1$ and are used for the concentrations at $m + 1$.

All columns and links are treated once per time step, without repetition: each call of COLM or LINK gives the final concentrations. Mass is conserved and the solution is stable because of the order:

+ Columns and links are treated in the order of decreasing water level. (There is a second criterion for columns without surface water.)
+ For each of them, the first contaminant is calculated before the second, and so on.

As a result of the first rule, the concentration of all surface water that flows into a column or link is already known for the new time level, and convection with surface water and sediment can be calculated with a fully implicit upwind scheme. This is stable in the most extreme storms, at the price of the numerical dispersion mentioned above.
The second rule makes sure that daughter products receive exactly what their parents lose.

== Tests

COLM and LINK were first tested outside SHETRAN, with artificial data for water and sediment. Each process was tested alone and together with others, over a total of one person-year.
For COLM many tests used the analytical solution by #cite(<vangenuchten1976>, form: "prose") with adsorption and dead space; for LINK solutions were derived specially.
Both were stable in all conditions, and accurate with a reasonable time step.
Errors in the mass balance were typically some hundredths of a percent, and results well within 1% of the analytical solutions.
For a typical catchment, time steps of two hours in quiet periods and of 15 minutes during storms were recommended.

The complete system has no analytical solution and can only be tested for consistency and plausibility.
This was done with simple imaginary catchments, mainly a V-shaped one of 14 km by 3 km with a river in the middle and layered deposits of 20 m over sandstone, with meteorological data from Finland. The results included:

- When strongly adsorbing soil is eroded, contaminants reach the river in pulses during storms. Between storms the concentration in the river is negligible.
- When the initial concentration and that of all incoming water equal the reference concentration, only evaporation can change the concentration. In the test it stayed at exactly that value until evaporation began in spring. This test of the mass balance was made for every new catchment data set.
- When contaminated groundwater rises from below, the concentrations on the banks and in the river still increase after nine years. It takes years or decades to reach nearly steady conditions.

All processes were tested in this way except the infiltration of fine sediment into the bed.

For the comparison with field data, #cite(<ewen1996>, form: "prose") developed a method with "blind" predictions: bounds for selected quantities, such as the weekly runoff, are predicted before the modellers see any measurements, and it is stated in advance how often the measurements must lie within the bounds.
The method suits models that are used for catchments without measurements or for changed climate and land use, where calibration is not possible.
A complex model cannot be validated once and for all. A record of its performance in many tests lets users judge whether it is suitable for their purpose.

== Parameters

#figure(
  table(columns: (2cm, 1fr, 4.3cm, 2.1cm), align: (left, left, left, left),
    table.header([Symbol], [Parameter], [Varies with], [Input line]),
    [$D$], [dispersion coefficient of soil and rock], [contaminant, soil, flow velocity], [#input-line("CM61")],
    [$D_"s"$], [dispersion coefficient of river channels. Dispersion with surface water and with horizontal subsurface flow is not represented accurately (@sec-cm-catchment)], [type and size of the river, discharge], [-],
    [$f$], [fraction of the adsorption sites in the dynamic region], [contaminant, soil], [#input-line("CM55")],
    [$K'_"d"$], [reference distribution coefficient of soil and rock], [contaminant, soil], [-],
    [$K_"d"^(\#')$], [reference distribution coefficient of sediment], [contaminant, type and size of sediment], [#input-line("CM51")],
    [$n$], [exponent of the Freundlich equation for soil, rock and sediment], [contaminant, soil, type and size of sediment], [#input-line("CM43")],
    [$alpha$], [coefficient for the exchange between mobile and immobile water], [contaminant, soil], [#input-line("CM53")],
    [$alpha_bd$, $alpha_bs$], [coefficients for the exchange between the two bed layers, and between the river water and the bed surface layer], [contaminant, type of river], [#input-line("CM47"), #input-line("CM49")],
    [$lambda$], [radioactive decay constant], [contaminant], [#input-line("CM45")],
    [$ph$], [fraction of the pore water that is mobile], [contaminant, soil], [#input-line("CM57")],
    [$zeta$], [efficiency of the uptake of mobile water by plants], [type of plant], [-],
  ),
  caption: [Parameters of the contaminant component. Input lines: #manual-ref("user", "sec-contaminants")],
) <tab-cm-parameters>

== Symbols <sec-cm-symbols>

#long-table[
#figure(
  table(columns: (2.3cm, 2.6cm, 1fr), align: left,
    table.header([Symbol], [Dimension], [Meaning]),
    [$a$], [L#super[2]], [cross-sectional area of a layer in the channel],
    [$A$], [L#super[2]], [area of a column in plan],
    [$b$], [M T#super[−1]], [rate of dispersion into a column],
    [$B$], [M L#super[−3] T#super[−1]], [strength of a source],
    [$c$], [M L#super[−3]], [concentration in solution; without an index: in a column],
    [$d$], [L], [depth],
    [$D$], [L#super[2] T#super[−1]], [dispersion coefficient],
    [$e$], [M L#super[−3] T#super[−1]], [input from plants and from the decay of parent contaminants],
    [$hat(e)$], [M L#super[−1] T#super[−1]], [the same for channels, per unit length],
    [$f$], [-], [fraction of the adsorption sites in the dynamic region],
    [$F$, $G$], [-], [factors for the contaminant adsorbed to eroded bank material],
    [$g$], [L], [effective width of the bed surface layer],
    [$i$], [M L#super[−1] T#super[−1]], [infiltration of contaminant into the bed with fine sediment, per unit length],
    [$j$], [-], [index of the vertical faces of a column (1 to 4)],
    [$kd$], [-], [distribution coefficient: adsorbed mass per volume of the medium or of the surface water, divided by the concentration in solution],
    [$l$], [-], [index of the sediment class],
    [$n$], [-], [exponent of the Freundlich equation],
    [nk], [-], [number of the river bank (1 or 2)],
    [ns], [-], [number of sediment classes],
    [$q$], [L#super[3] T#super[−1]], [rate of flow],
    [$hat(q)$], [L#super[2] T#super[−1]], [lateral rate of flow per unit length of channel],
    [$Q$], [M L#super[−2] T#super[−1]], [vertical transfer of contaminant at the ground surface or the bottom of a column, positive upwards],
    [$hat(Q)$], [M L#super[−1] T#super[−1]], [input of contaminant at the surface of a channel, per unit length],
    [$R$], [-], [factor for the adsorbed contaminant; for soil and rock the retardation factor],
    [$s$], [M L#super[−3]], [concentration of adsorbed contaminant],
    [$t$], [T], [time],
    [$u$], [L T#super[−1]], [velocity of flow; in columns the velocity of the pore water],
    [$U$], [-], [1 if there is water in the channel, otherwise 0],
    [$v$], [L#super[2] T#super[−1]], [lateral flow into a face of a column, per unit depth],
    [$x$], [L], [distance],
    [$z$], [L], [elevation in a column],
    [$alpha$], [T#super[−1]], [coefficient for the exchange between dynamic region and dead space, and between the layers in a channel],
    [$beta$], [-], [fraction of the loose sediment in a class],
    [$gamma$], [T#super[−1]], [flow of water into the dead space, per volume of the medium],
    [$delta$], [-], [relative density of the suspended sediment of a class],
    [$zeta$], [-], [efficiency of the uptake of water by plants from the dynamic region (0 to 1)],
    [$eta$], [T#super[−1]], [uptake of water by plants, per volume of the medium],
    [$theta$], [-], [volumetric water content],
    [$lambda$], [T#super[−1]], [radioactive decay constant],
    [$upsilon$], [L T#super[−1]], [rate of erosion],
    [$ph$], [-], [fraction of the pore water that is mobile (in the dynamic region)],
    [$psi$], [M L#super[−1] T#super[−1]], [input from tributaries and to distributaries, per unit length],
    table.cell(colspan: 3)[*Marks*],
    [$*$], [], [dead space],
    [$'$], [], [reference value],
    [$\#$], [], [sediment],
    [bar], [], [value at a face of a column],
    table.cell(colspan: 3)[*Indices*],
    [b], [], [bottom of a column],
    [bd, bs], [], [bed deep layer, bed surface layer],
    [bk], [], [river bank],
    [d, ds], [], [dynamic region, dead space],
    [D], [], [sediment dispersion],
    [gs], [], [ground surface],
    [ls], [], [loose sediment on the ground],
    [s], [], [river water],
    [sb, sd], [], [river bed, newly deposited sediment],
    [ss], [], [surface water with sediment on the ground],
    [sw], [], [free water on the ground],
    [t], [], [derivative with respect to time],
  ),
  caption: [Symbols of the contaminant component],
) <tab-cm-symbols>
]
