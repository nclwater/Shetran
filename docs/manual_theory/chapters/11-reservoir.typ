#import "../../manual_common/boxes.typ": changelog, source-note, symbols
#import "../../manual_common/links.typ": input-line, manual-ref
#import "../figures/reservoir.typ": lake-boundaries

= Reservoir Outflow <ch-reservoir>

#source-note(<hughes2020-technical>)[
  The guide was written for version 4.5, in which the first reservoir module was introduced; the method has changed since. The original method and an application to the Upper Cocker catchment, UK, are published in #cite(<hughes2021>, form: "prose").
]

This chapter describes how SHETRAN calculates the outflow from lakes and reservoirs. For the steps to include them in a model see #manual-ref("setup", "ch-reservoirs").

== Lakes without a table

Lakes can be represented by grid elements with a ground surface below that of the surrounding elements (@fig-lake-boundaries):

- *Inflow* occurs when water flows from a connecting upstream channel link into the lake element, that is when the water level in the channel exceeds the height of the bank and spills over it. This assumes that the lake level is lower than the channel level.
- *Outflow* occurs when the water level of the lake exceeds the height of the bank and spills over it into the downstream channel link.

For this to work properly, the bed elevations of the upstream lake elements and of the downstream channel must be appropriate.
For some natural lakes a reasonable simulation may be obtained by calibrating the Strickler value of the channel link. However, this has no physical basis and may not hold. For reservoirs it is very unlikely to be reasonable, since their structures are complex and often have moving parts.

#figure(lake-boundaries,
  caption: [Flow between a lake and a channel. a) and b) are the standard methods, in which water spills over the bank; c) is the method with an elevation-discharge table],
) <fig-lake-boundaries>

== Lakes and reservoirs with a table <sec-zq-method>

A ZQ connection is a more flexible method. A relationship between water level and discharge given by the user replaces the flow between two channel links, for example between the outlet link of a lake and the next link downstream. The discharge is a function of three variables:

$ Q = f(Z_"u", Z_"d", omega) $ <eq-zq>

#symbols[
  / $Q$: discharge (m#super[3] s#super[−1]), from the higher to the lower water level
  / $Z_"u"$: water level in the link the water comes from (m)
  / $Z_"d"$: water level in the other link (m)
  / $omega$: opening of the gate (−)
]

The relationship can be a measured rating curve or be calculated from the geometry of the structure beforehand. $Z_"u"$ and $Z_"d"$ are the levels of the two links, not that of the lake element.

*Tables.* For each state $k$ of the gate there is one table $Q_k$ with $Z_"u"$ along the columns and $Z_"d"$ along the rows. An outlet without a gate has a single table. Between the entries, the discharge is interpolated linearly in both directions:

$ Q_k = (1 - v) [(1 - u) q_(i,j) + u thin q_(i+1,j)] + v [(1 - u) q_(i,j+1) + u thin q_(i+1,j+1)] $ <eq-zq-bilinear>

$ u = (Z_"u" - Z_i) / (Z_(i+1) - Z_i), quad v = (Z_"d" - Y_j) / (Y_(j+1) - Y_j) $

where $q_(i,j)$ is the entry in column $i$ and row $j$, and $Z_i$ and $Y_j$ are the levels of this column and row. Below the first column the discharge is zero, below the first row the first row is used. Above the last column or row, $Q$ is continued as a straight line.

*Opening.* If the opening lies between those of two neighbouring states, $omega_k$ and $omega_(k+1)$, the discharge is interpolated linearly between their tables:

$ Q = (1 - w) Q_k + w Q_(k+1), quad w = (omega - omega_k) / (omega_(k+1) - omega_k) $ <eq-zq-opening>

Together this is a linear interpolation in three dimensions. The discharge therefore changes gradually while a gate moves.

*Equal levels.* At equal levels the direction of the flow changes, and the discharge would jump from $Q$ to $-Q$. It is therefore reduced over the last $d = 0.005$ m of the difference:

$ Q' = Q min(1, (Z_"u" - Z_"d") / d) $ <eq-zq-equal>

*Limits.* The discharge must not fall if one of the two levels rises. A relationship that falls with $Z_"d"$, for an outlet that drowns, can only be approximated by a gate that is controlled by $Z_"d"$, see #manual-ref("setup", "sec-reservoir-structures").

== Control of a gate

The user gives an element, a quantity (water level or discharge), the times at which it is checked, and for each state $k$ two thresholds $a_k$ and $b_k <= a_k$. Let $m$ be the state selected at the last check. At a check with the value $x$, the last state $k$ is selected for which

$ x > cases(b_k "if" k <= m, a_k "if" k > m) $ <eq-zq-choice>

If there is none, the first state is selected. The two thresholds keep a gate from moving back and forth while $x$ stays near a threshold.

The opening moves towards that of the selected state at the constant rate $1 slash T$, where $T$ is the time for a change of the opening by 1. In a timestep $Delta t$, the discharge is calculated with the mean opening of the step. As long as a gate moves, $Delta t < T$.

== Procedure

The files are read and checked at the start of the simulation (see #manual-ref("user", "sec-zq-file")). In each timestep:

+ If the timestep starts at the time of a check, the state is selected (@eq-zq-choice).
+ The gates move, and their mean opening in the step is calculated.
+ The discharge and its derivatives with respect to both water levels are calculated from @eq-zq-bilinear to @eq-zq-equal. The implicit solution for the water levels of all links and surface elements uses them in the same way as those of the channel flow.
+ If the timestep is repeated with a shorter length, the movement of the gates is undone. The selected state remains.

As the solution is linearised in each step, the discharge that is applied can differ a little from that of the table at the levels at the end of the step.

#changelog(
  ("2b3505b", "2026-12-30", [Tables with two water levels, linear interpolation, gates with a travel time; levels above a table no longer stop the program]),
  ("b4b1ba6", "2026-12-31", [Single daily column selection of the old tables removed]),
)

== Tests

- *Table in the place of a channel.* In a simulation of one year, the flow between two links was replaced by a table calculated from the channel equation. The hourly discharge agrees with that of the normal model (1 − NSE = 8 · 10#super[−9]), and the levels differ by less than 0.5 mm.
- *Upper Cocker catchment.* In a simulation of 7.75 years with three lakes, the results of gfortran and ifx agree within 1 − NSE = 5 · 10#super[−5] for the hourly discharge of each lake outlet, and 0.3 mm for the lake levels. The applied discharge differs from that of the tables by 0.03 to 0.3 % on average.
- *Water balance.* The levels of a link and its inflows and outflows agree within the rounding of the output.
- *Flow in both directions, gates that move often, and restarts* are covered by the examples `zq-*` and the script `check_hotstart.py`.
