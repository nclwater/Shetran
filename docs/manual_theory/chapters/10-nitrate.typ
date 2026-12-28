#import "../../manual_common/boxes.typ": long-table, source-note, symbols, unit
#import "../../manual_common/links.typ": input-line, manual-ref
#import "../figures/nitrate.typ": carbon-nitrogen-pools, nitrogen-cycle

// abbreviations for the many upright indices
#let NH4 = $"NH"_4$
#let NO3 = $"NO"_3$
#let CO2 = $"CO"_2$
#let CN(index) = $("C/N")_#index$
#let eo = $e_"o"^T e_"o"^psi$
#let dy = $"dy"$
#let ds = $"ds"$
#let ph = $phi.alt$
#let branches(..rows) = $lr(\{, size: #(1.25em * rows.pos().len()))
  #grid(columns: rows.pos().first().len(), column-gutter: 1.2em, row-gutter: 0.75em, align: left + horizon, ..rows.pos().flatten())$

= Nitrogen Transformation <ch-nitrate>

#source-note(<birkinshaw2000-nits>)[
  In new wording. Equation 10.1 is equation 1 of the publication, and so on up to 30.
  The plant model (@sec-mn-plants) comes from a description of the subroutine `mnplant` in the code of version 4.
]

== Overview

The nitrate component (MN) calculates how nitrogen changes its form in soil and rock, and so how much nitrate is available for transport.
Its model is called NITS (Nitrate Integrated Transformation component for SHETRAN) @birkinshaw2000-nits.
The contaminant component (@ch-contaminants) then moves the nitrate through the ground, over the surface and along the channels.
In this way fertiliser that is spread on a field can be followed until it reaches the river as nitrate.
It has also been applied to a whole catchment, Slapton Wood @birkinshaw2000-slapton.

#figure(nitrogen-cycle, caption: [The nitrogen cycle in SHETRAN]) <fig-nitrogen-cycle>

@fig-nitrogen-cycle shows the nitrogen cycle as it is modelled. Some general points:

- Organic matter is divided into three pools that decompose at different speeds: *manure* (animal waste, very fast), *litter* (leaves, dead roots and the microbes, fast) and *humus* (stable products of decomposition, slow).
- Carbon is modelled together with nitrogen, because the decomposition of carbon controls how fast organic nitrogen is converted, released as ammonium (mineralisation) or bound again from ammonium and nitrate (immobilisation) @harris1988.
- There are eight pools: carbon and nitrogen in litter, manure and humus, and ammonium and nitrate. Seven of them have a differential equation for their mass balance. Humus nitrogen needs none, because the ratio of carbon to nitrogen in the humus of a soil hardly changes @jenkinson1988.
- The model is also used below the root zone, because denitrification takes place in groundwater as well.
- The equations apply to a point. SHETRAN solves them for every cell with the parameters of this cell. As with other parameters, measured values belong to a much smaller scale than a grid square.

The three pools of organic matter follow the models SOILN @johnsson1987, LEACHN @wagenet1989 and WAVE @vanclooster1995. There are two differences:

- In those models all decomposed humus is lost: the carbon as carbon dioxide and the nitrogen as ammonium. Here humus is treated like the other pools. Microbes use the fraction $f_"e"$ of the carbon for growth and the rest for energy, and take up part of the nitrogen; only the remainder can be mineralised.
- All microbes belong to the litter pool, and not partly to the manure pool.

#figure(carbon-nitrogen-pools, caption: [Transformations of carbon (left) and nitrogen (right) between the pools]) <fig-cn-pools>

== Transformations

All rates in this section refer to a unit volume and one day. The symbols are listed in @tab-mn-symbols.

=== Carbon and nitrogen in organic matter <sec-mn-organic>

Each pool decomposes at a rate that is proportional to its concentration. For the carbon in litter ($c_"l"$), humus ($c_"h"$) and manure ($c_"m"$) this gives:

$ (dif c_"l") / (dif t) = &-k_"l" eo c_"l" + f_"e" k_"l" eo c_"l" + f_"e" k_"h" eo c_"h" \
  &"" + f_"e" k_"m" eo c_"m" + c_"al" $ <eq-mn-c-litter>

$ (dif c_"h") / (dif t) = (1 - f_"e") f_"h" k_"l" eo c_"l" - k_"h" eo c_"h" + c_"ah" $ <eq-mn-c-humus>

$ (dif c_"m") / (dif t) = -k_"m" eo c_"m" + c_"am" $ <eq-mn-c-manure>

#symbols[
  / $k$: decomposition rate of the pool
  / $e_"o"^T$, $e_"o"^psi$: reduction by temperature and by the matric potential, see @eq-mn-temperature[Equations] and @eq-mn-potential[]
  / $f_"e"$: efficiency fraction, the part of the decomposed carbon that is used for the growth of microbes
  / $f_"h"$: humification fraction, the part of the remaining litter carbon that becomes humus
  / $c_"al"$, $c_"ah"$, $c_"am"$: carbon added to litter, humus and manure
]

The part of the carbon that enters neither biomass nor humus leaves as carbon dioxide (@fig-cn-pools).

Nitrogen follows the carbon. For the nitrogen in litter ($n_"l"$) and manure ($n_"m"$):

$ (dif n_"l") / (dif t) = &-k_"l" eo n_"l" + f_"e" k_"l" eo c_"l" / CN("b") \
  &"" + f_"e" k_"h" eo c_"h" / CN("b") + f_"e" k_"m" eo c_"m" / CN("b") + c_"al" / CN("al") $ <eq-mn-n-litter>

$ (dif n_"m") / (dif t) = -k_"m" eo n_"m" + c_"am" / CN("am") $ <eq-mn-n-manure>

#symbols(width: 2.8cm)[
  / $CN("b")$: ratio of carbon to nitrogen in the microbial biomass (constant)
  / $CN("al")$, $CN("am")$: ratio of carbon to nitrogen in the added litter and manure; it depends on the material
]

=== Ammonium and nitrate <sec-mn-mineral>

The balances of ammonium and nitrate resemble those in SOILN and WAVE:

$ (dif (R_NH4 n_NH4)) / (dif t) = xi_"min" - xi_"ia" - xi_"n" - xi_"v" + a_NH4 - p_NH4 $ <eq-mn-ammonium>

$ (dif n_NO3) / (dif t) = -xi_"in" + xi_"n" - xi_"d" + a_NO3 - p_NO3 - xi_"lch" $ <eq-mn-nitrate>

#symbols[
  / $R_NH4$: retardation factor for adsorbed ammonium, see @eq-mn-retardation
  / $xi_"min"$: mineralisation
  / $xi_"ia"$, $xi_"in"$: immobilisation of ammonium and of nitrate
  / $xi_"n"$: nitrification, from ammonium to nitrate
  / $xi_"v"$: volatilisation of ammonia
  / $xi_"d"$: denitrification
  / $xi_"lch"$: leaching of nitrate
  / $a$: input from the atmosphere and from fertiliser
  / $p$: uptake by plants
]

The input consists of dry deposition ($d$), wet deposition with the rain ($w$) and fertiliser ($mu$):

$ a_NH4 = d_NH4 / z + (P w_NH4) / (d_"a" d_"b" z) + mu_NH4 / z $ <eq-mn-input-ammonium>

$ a_NO3 = d_NO3 / z + (P w_NO3) / (d_"a" d_"b" z) + mu_NO3 / z $ <eq-mn-input-nitrate>

#symbols[
  / $P$: rainfall
  / $d_"a"$, $d_"b"$: width of the column in both directions
  / $z$: length of the soil column that receives the input
]

*Uptake by plants* depends on what the plants need and on what the soil can supply @haynes1986 @wild1988. As in other models, for example SOILN and NTRM @shaffer1983, the smaller of the two counts:

$ p_NH4 = min #branches(
  ($P^* n_NH4 \/ (n_NO3 + n_NH4)$,), ($k_(p,NH4) n_NH4$,)) $ <eq-mn-uptake-ammonium>

$ p_NO3 = min #branches(
  ($P^* n_NO3 \/ (n_NO3 + n_NH4)$,), ($k_(p,NO3) n_NO3$,)) $ <eq-mn-uptake-nitrate>

#symbols(width: 2.6cm)[
  / $P^*$: potential uptake, that is what the plants need (@sec-mn-plants)
  / $k_(p,NH4)$, $k_(p,NO3)$: largest fraction that plants can take up per day
]

With enough mineral nitrogen in the soil, plants therefore take ammonium and nitrate in proportion to their concentrations in solution. Otherwise the supply sets the limit.

*Leaching* is only needed when NITS is used alone:

$ xi_"lch" = -K_"lch" L n_NO3 $ <eq-mn-leaching>

#symbols[
  / $K_"lch"$: distribution coefficient for leaching
  / $L$: leaching rate
]

In SHETRAN the transport equations take the place of @eq-mn-leaching, see @sec-mn-shetran.

=== Influence of temperature and moisture <sec-mn-environment>

Low temperature and unfavourable moisture slow down the microbes. The factor for temperature is:

$ e_"o"^T = Q_(10,"o")^((T - 30) \/ 10) $ <eq-mn-temperature>

#symbols[
  / $T$: soil temperature (#sym.degree\C)
  / $Q_(10,"o")$: factor by which decomposition speeds up for a warming of 10 #sym.degree\C
]

The factor for the matric potential $psi$ (in m) is 1 for moist soil and becomes smaller towards both the saturated and the dry state (log to the base 10):

$ e_"o"^psi = #branches(
  ($0.6$, $psi >= -0.01 "m"$),
  ($1.05 + 0.225 log(-psi)$, $-0.01 "m" >= psi >= -0.6 "m"$),
  ($1$, $-0.6 "m" >= psi >= -3 "m"$),
  ($1.136 - 0.284 log(-psi)$, $-3 "m" >= psi >= -10#h(0.15em)000 "m"$),
  ($0$, $-10#h(0.15em)000 "m" >= psi$)) $ <eq-mn-potential>

SHETRAN calculates $psi$ with the water flow in the subsurface (@ch-subsurface).

Nitrification and volatilisation have factors of the same kind @rijtema1991 @vanclooster1994:

$ xi_"n" = k_"n" e_"n"^T e_"n"^psi n_NH4 $ <eq-mn-nitrification>

$ xi_"v" = k_"v" e_"v"^T n_NH4 $ <eq-mn-volatilisation>

=== Mineralisation and immobilisation <sec-mn-mineralisation>

When organic matter decomposes, it sets nitrogen free, while new biomass and new humus need nitrogen. The difference between the two is @harris1988:

$ gamma = &k_"l" eo (n_"l" - (c_"l" (1 - f_"e") f_"h") / CN("h") - (c_"l" f_"e") / CN("b")) \
  &"" + k_"h" eo c_"h" (1 / CN("h") - f_"e" / CN("b"))
  + k_"m" eo (n_"m" - (c_"m" f_"e") / CN("b")) $ <eq-mn-net-mineralisation>

#symbols[
  / $CN("h")$: ratio of carbon to nitrogen in humus
]

A surplus ($gamma > 0$) is mineralised to ammonium. A deficit ($gamma < 0$) must be covered from the mineral nitrogen in the soil; $xi_"i"^*$ is the potential rate of this immobilisation:

$ xi_"min" = 1/2 (gamma + abs(gamma)) $ <eq-mn-mineralisation>

$ xi_"i"^* = 1/2 (-gamma + abs(gamma)) $ <eq-mn-immobilisation>

Microbes use ammonium first and then nitrate, both within the limits of the supply:

$ xi_"ia" = min #branches(($1/2 (-gamma + abs(gamma))$,), ($k_(u,NH4) n_NH4$,)) $ <eq-mn-immobilisation-ammonium>

$ xi_"in" = min #branches(($1/2 (-gamma + abs(gamma)) - xi_"ia"$,), ($k_(u,NO3) n_NO3$,)) $ <eq-mn-immobilisation-nitrate>

#symbols(width: 2.6cm)[
  / $k_(u,NH4)$, $k_(u,NO3)$: largest fraction that can be immobilised per day
]

The total is $xi_"i" = xi_"ia" + xi_"in"$. If it is smaller than $xi_"i"^*$, litter and manure stop decomposing until the humus has released the missing nitrogen.

=== Denitrification <sec-mn-denitrification>

Without oxygen, microbes convert nitrate to gases. Models of the root zone usually assume that there is always enough organic matter for this. In saturated ground the organic matter may be the limit @korom1992. NITS therefore follows DAISY @hansen1990 and takes the smaller of two limits, one set by organic matter that can be decomposed and one by nitrate:

$ xi_"d" = min(alpha e_"d"^T e_"d"^theta xi_CO2, beta n_NO3) $ <eq-mn-denitrification>

#symbols[
  / $alpha$: denitrification factor
  / $beta$: diffusion constant of nitrate
  / $e_"d"^T$, $e_"d"^theta$: reduction by temperature and by moisture
]

The amount of organic matter that can be decomposed is measured by the production of carbon dioxide:

$ xi_CO2 = &(1 - f_"e") (1 - f_"h") k_"l" eo c_"l" + (1 - f_"e") k_"h" eo c_"h" \
  &"" + (1 - f_"e") k_"m" eo c_"m" $ <eq-mn-carbon-dioxide>

Denitrification needs wet soil. The factor depends on the degree of saturation $S$, the water content divided by the porosity:

$ e_"d"^theta = #branches(
  ($0$, $S <= 0.8$),
  ($-1.6 + 2 S$, $0.8 < S <= 0.9$),
  ($-7 + 8 S$, $0.9 < S <= 1$)) $ <eq-mn-saturation>

Denitrification by chemical reactions with metals in groundwater is not included.

=== Adsorption of ammonium <sec-mn-adsorption>

Ammonium is easily adsorbed to soil, rock and sediment. In this state it hardly takes part in the transformations, and plants can hardly use it @wild1988. A linear relation is assumed between the adsorbed amount $b$ and the concentration in solution:

$ b_NH4 = K_NH4 n_NH4 $ <eq-mn-adsorption>

With a constant distribution coefficient $K_NH4$ the total amount becomes:

$ n_NH4 + b_NH4 = (1 + K_NH4) n_NH4 = R_NH4 n_NH4 $ <eq-mn-retardation>

== Coupling with transport <sec-mn-shetran>

For transport, the pore water in each cell consists of a dynamic region, in which it moves, and of dead space, in which it is at rest (@ch-contaminants). There are thus two concentrations of nitrate in each cell. In @eq-mn-uptake-ammonium[Equations], @eq-mn-uptake-nitrate[], @eq-mn-immobilisation-nitrate[] and @eq-mn-denitrification[] each of the two enters with its share of the pore water.

@eq-mn-nitrate then turns into a source of nitrate for each region:

$ s_dy = &-xi_"in"^dy + theta k_"n" e_"n"^T e_"n"^psi n_NH4 \
  &"" - theta min(alpha e_"d"^T e_"d"^theta xi_CO2, beta n_NO3^dy) - p_NO3^dy + a_NO3 $ <eq-mn-source-dynamic>

$ s_ds = &-xi_"in"^ds + theta k_"n" e_"n"^T e_"n"^psi n_NH4 \
  &"" - theta min(alpha e_"d"^T e_"d"^theta xi_CO2, beta n_NO3^ds) - p_NO3^ds + a_NO3 $ <eq-mn-source-dead-space>

These sources enter the transport equations of the contaminant component, which read for nitrate:

$ partial / (partial t) {theta [ph R n_NO3^dy + (1 - ph) R^* n_NO3^ds]} = &partial / (partial z) (ph theta D (partial n_NO3^dy) / (partial z)) - (partial (ph theta u n_NO3^dy)) / (partial z) \
  &"" + sum_(j=1)^4 (v macron(n)_NO3^dy)_j \/ A + ph s_dy + (1 - ph) s_ds $ <eq-mn-transport-dynamic>

$ partial / (partial t) [(1 - ph) R^* n_NO3^ds] = &delta (n_NO3^dy - n_NO3^ds) + (chi + abs(chi)) n_NO3^dy \/ 2 \
  &"" + (chi - abs(chi)) n_NO3^ds \/ 2 + (1 - ph) s_ds $ <eq-mn-transport-dead-space>

The right side of @eq-mn-transport-dynamic contains, in this order, vertical dispersion, vertical flow, lateral transport through the four faces, and the sources in both regions. In @eq-mn-transport-dead-space these are the exchange between the regions, the gain and the loss of nitrate with water that moves from one region to the other, and the source in the dead space.

*Soil temperature* follows from the equation of heat conduction, with the air temperature at the surface and no heat flux at a given depth.

*Order of the solution.* In each time step the transformations are calculated after the water flow and before the transport of nitrate, with an implicit finite difference scheme and iterations:

+ carbon in manure
+ carbon in litter and humus, which depend on each other, together
+ nitrogen in manure
+ nitrogen in litter
+ mineralisation or immobilisation
+ ammonium
+ sources of nitrate

== Nitrogen demand of plants <sec-mn-plants>

What plants need depends on how fast they grow and on how much nitrogen the new material contains. The approach resembles that of #cite(<shaffer1983>, form: "prose"). The calculation is made for each type of plant in each soil layer of each column.

Plant material has two parts, of which only one changes with the canopy leaf area index. The mass of this part per unit area is:

$ M = L_"p" / L_"max" F_"pl" G rho $ <eq-mn-plant-mass>

#symbols[
  / $L_"p"$: leaf area index of the canopy
  / $L_"max"$: its largest value
  / $F_"pl"$: fraction of the grid square covered by this plant
  / $G$: growth function; with it, plants can be described that are eaten by animals as they grow, such as grass (lines #input-line("MNP10") and #input-line("MNP11") of the #emph[User Guide])
  / $rho$: density of the growing plant material at its maximum (#unit("kg m^-2"))
]

The increase in mass from the time $t - 1$ to $t$ gives the potential uptake from a layer:

$ P^* = ((M^t - M^(t-1)) N F_"r") / (Delta t thin D_"l") $ <eq-mn-plant-uptake>

#symbols[
  / $N$: fraction of nitrogen in new plant material (@tab-mn-plant-nitrogen); the values are fixed in the program
  / $F_"r"$: fraction of the roots that are in this layer
  / $Delta t$: length of the time step (s)
  / $D_"l"$: thickness of the layer (m)
  / $P^*$: potential uptake of nitrogen (#unit("kg m^-3 s^-1"))
]

If the mass decreases, the plants have been harvested or have lost their leaves for the winter. The uptake is then zero.

#figure(
  table(columns: (auto, auto), align: (left, center),
    table.header([Time since the start of growth], [$N$]),
    [less than 15 days], [0.022],
    [15 to 30 days], [0.017],
    [30 to 45 days], [0.015],
    [more than 45 days], [0.012],
  ),
  caption: [Fraction of nitrogen in new plant material. The time counts from the last harvest or loss of leaves],
) <tab-mn-plant-nitrogen>

== Tests <sec-mn-tests>

The equations were first solved with a general simulation package, and then built into SHETRAN and tested there.

*Verification.* Simulations over one year with typical values for topsoil (@tab-mn-parameters) showed whether the model is consistent and plausible. They started with #unit("500 g m^-3") of carbon in humus, #unit("100 g m^-3") of carbon in litter with a carbon to nitrogen ratio of 10, no manure, #unit("10 g m^-3") of nitrogen in nitrate and #unit("1 g m^-3") in ammonium. The time step was one day. On day 100 up to #unit("4 t ha^-1") of manure or straw were added:

- After manure, which is rich in nitrogen, ammonium rises quickly and nitrate follows. The litter pool grows as microbes multiply, and shrinks when the manure is used up. This shows the risk of leaching when slurry is spread in autumn.
- After straw, with a carbon to nitrogen ratio of 80, nitrate falls strongly because it is immobilised. In the long term there is more humus and hence more mineralisation. Field data show the same behaviour @powlson1987.

The error in the mass balance always stayed below 0.01 % of the nitrogen added.

*Validation.* The model was compared with measurements from a plot of fertilised barley (0.54 ha) at Kjettslinge in Sweden for the years 1981 to 1983 @johnsson1987. The plot received #unit("120 kg ha^-1") of nitrogen each year. A single cell, 1 m thick, represented the soil. The rates for humus, litter and nitrification and the adsorption of ammonium had been calibrated for a neighbouring plot without fertiliser.
The model reproduced the differences between the years, such as the fall of nitrate in a wet autumn and its rise in dry ones. The calculated leaching was #unit("14.8 kg ha^-1") of nitrogen per year, against #unit("13.7 kg ha^-1") measured.
The differences in spring 1981 probably come from the single cell and the simple equation for leaching (@eq-mn-leaching): the plot had been fallow in 1980, so the deeper soil contained much nitrate at the start.

*Sensitivity.* Two parameters had a strong effect on the final nitrate concentration: the decomposition rate of humus ($k_"h"$) and the limit for the uptake of nitrate by plants ($k_(p,NO3)$).

== Parameters <sec-mn-parameters>

@tab-mn-parameters contains the values used in the tests and the input lines. The input files use other units than the publication; see @sec-mn-symbols for those used here and #manual-ref("user", "sec-nitrate") for the input.

#let day = unit("day^-1")
#long-table[
#figure(
  table(columns: (auto, 1fr, auto, auto, auto, auto), align: (left, left, right, right, left, left),
    table.header([Symbol], [Meaning], [Verifi-\ cation], [Kjetts-\ linge], [Unit], [Input line]),
    [$a_NH4$], [input of ammonium], [0.0011], [0.0011], unit("g m^-3 day^-1"), [#input-line("MN13"), #input-line("MNFN11")],
    [$a_NO3$], [input of nitrate], [0.0011], [0.0011 #super[a]], unit("g m^-3 day^-1"), [#input-line("MN13"), #input-line("MNFN11")],
    [$CN("b")$], [carbon to nitrogen ratio in biomass], [8.0], [8.0], [-], input-line("MN12"),
    [$CN("h")$], [carbon to nitrogen ratio in humus], [12.0], [12.0], [-], input-line("MN12"),
    [$f_"e"$], [efficiency fraction], [0.5], [0.5], [-], input-line("MN12"),
    [$f_"h"$], [humification fraction], [0.2], [0.2], [-], input-line("MN12"),
    [$k_"h"$], [decomposition of humus], [0.003], [0.003], day, input-line("MN16b"),
    [$k_"l"$], [decomposition of litter], [0.25], [0.25], day, input-line("MN18b"),
    [$k_"m"$], [decomposition of manure], [0.11], [0.11], day, input-line("MN20b"),
    [$k_"n"$], [nitrification], [0.6], [30.0], day, input-line("MN22b"),
    [$k_"v"$], [volatilisation of ammonia], [0.1], [0.001], day, input-line("MN24b"),
    [$K_"lch"$], [distribution coefficient for leaching], [0.00003], [1.8], [-], [-],
    [$K_NH4$], [distribution coefficient of ammonium], [20.0], [60.0], [-], input-line("MN30"),
    [$k_(p,NH4)$], [limit for uptake of ammonium by plants], [0.1], [0.1], day, input-line("MN11"),
    [$k_(p,NO3)$], [limit for uptake of nitrate by plants], [0.1], [0.05], day, input-line("MN11"),
    [$k_(u,NH4)$], [limit for immobilisation of ammonium], [0.1], [0.1], day, input-line("MN11"),
    [$k_(u,NO3)$], [limit for immobilisation of nitrate], [0.1], [0.1], day, input-line("MN11"),
    [$alpha$], [denitrification factor], [0.05], [0.05], [-], input-line("MN26b"),
    [$beta$], [diffusion constant of nitrate], [0.1], [0.1], day, input-line("MN28b"),
  ),
  caption: [Parameters of the nitrate component with the values of the tests. #super[a] without fertiliser],
) <tab-mn-parameters>
]

At Kjettslinge the need of the plants, added up from 3 June, was taken as $20 \/ (1 + 19 e^(-0.12 t))$ #unit("g m^-3") of nitrogen, with $t$ in days. (The paper calls this expression a daily rate, but it only fits the values given there as a sum.) The daily uptake then grows from 0.11 to its maximum of #unit("0.6 g m^-3 day^-1") on 28 June and ends with the harvest on 25 August.

== Symbols <sec-mn-symbols>

#long-table[
#figure(
  table(columns: (2.3cm, 3cm, 1fr), align: left,
    table.header([Symbol], [Unit], [Meaning]),
    [$a$], unit("g m^-3 day^-1"), [input of nitrogen from outside],
    [$A$], unit("m^2"), [area of a column in plan],
    [$b$], unit("g m^-3"), [adsorbed mass per volume of soil],
    [$c$], unit("g m^-3"), [concentration of carbon; with the index a…: carbon added per day],
    [C/N], [-], [ratio of carbon to nitrogen],
    [$d$], unit("g m^-2 day^-1"), [dry deposition],
    [$d_"a"$, $d_"b"$], [m], [width of a column],
    [$D$], unit("m^2 day^-1"), [dispersion coefficient],
    [$e$], [-], [reduction factor for environmental conditions],
    [$f_"e"$, $f_"h"$], [-], [efficiency fraction, humification fraction],
    [$k$], day, [rate parameter],
    [$K$], [-], [distribution coefficient],
    [$L$], day, [leaching rate],
    [$n$], unit("g m^-3"), [concentration of nitrogen],
    [$p$], unit("g m^-3 day^-1"), [uptake of mineral nitrogen by plants],
    [$P$], unit("mm day^-1"), [rainfall],
    [$P^*$], unit("g m^-3 day^-1"), [potential uptake of nitrogen by plants],
    [$Q_10$], [-], [temperature factor],
    [$R$], [-], [retardation factor],
    [$s$], unit("g m^-3 day^-1"), [source of nitrate from the transformations],
    [$S$], [-], [degree of saturation],
    [$t$], [day], [time],
    [$u$], unit("m day^-1"), [velocity of flow],
    [$v$], unit("m^2 day^-1"), [lateral flow into a face of a column, per unit depth],
    [$w$], unit("g mm^-1"), [wet deposition per depth of rain],
    [$z$], [m], [length of a soil column; elevation],
    [$alpha$], [-], [denitrification factor],
    [$beta$], day, [diffusion constant of nitrate],
    [$gamma$], unit("g m^-3 day^-1"), [net mineralisation],
    [$delta$], day, [coefficient for the exchange between dynamic region and dead space],
    [$theta$], [-], [volumetric water content],
    [$mu$], unit("g m^-2 day^-1"), [application of fertiliser],
    [$xi$], unit("g m^-3 day^-1"), [rate of a process],
    [$ph$], [-], [fraction of the pore water that is in the dynamic region],
    [$chi$], day, [flow of water into the dead space],
    [$psi$], [m], [matric potential],
    table.cell(colspan: 3)[*Marks and indices*],
    [$*$], [], [dead space (with $R$); potential value (with $P$ and $xi_"i"$)],
    [bar], [], [value at a face of a column],
    [ah, al, am], [], [added to humus, litter, manure],
    [b], [], [microbial biomass],
    [#CO2], [], [production of carbon dioxide],
    [d], [], [denitrification],
    [ds, dy], [], [dead space, dynamic region],
    [h, l, m], [], [humus, litter, manure],
    [i, ia, in], [], [immobilisation: total, of ammonium, of nitrate],
    [lch], [], [leaching of nitrate],
    [min], [], [mineralisation],
    [n], [], [nitrification],
    [#NH4, #NO3], [], [ammonium, nitrate],
    [o], [], [turnover of organic matter],
    [$p$], [], [largest uptake by plants],
    [$T$, $theta$, $psi$], [], [effect of temperature, moisture, matric potential],
    [$u$], [], [largest uptake for immobilisation],
    [v], [], [volatilisation of ammonia],
  ),
  caption: [Symbols of the nitrate component. Masses are those of nitrogen (N) or carbon (C). Symbols of @sec-mn-plants are explained there],
) <tab-mn-symbols>
]
