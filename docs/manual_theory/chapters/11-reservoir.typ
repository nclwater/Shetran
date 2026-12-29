#import "../../manual_common/boxes.typ": changelog, code-warning, source-note
#import "../../manual_common/links.typ": input-line, manual-ref
#import "../figures/reservoir.typ": lake-boundaries

= Reservoir Outflow <ch-reservoir>

#source-note(<hughes2020-technical>)[
  The guide was written for version 4.5, in which the reservoir module was introduced. The method and an application to the Upper Cocker catchment, UK, are published in #cite(<hughes2021>, form: "prose").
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

The reservoir module (ZQ) has a more flexible method. An elevation-discharge (ZQ) relationship given by the user replaces the spilling over the bank. The discharge is a function of the water level in the lake:

$ Q = f(Z_"u") $ <eq-zq>

where $Q$ is the discharge and $Z_"u"$ the water level on the upstream side.

Each outlet of a lake and each reservoir structure has its own relationship. It can be a measured rating curve or be calculated from the geometry of the channel beforehand.

Several relationships can be given for one outlet. This makes it possible to simulate the operation of a reservoir, such as the opening and closing of sluices.

As the relationship does not depend on the water level downstream, backwater effects are neglected. They may occur in channels with a low gradient when the downstream water level is high.

== Procedure

The tables are read at the start of the simulation, together with the number of the link and of its face, and the hour of operation (see #manual-ref("user", "sec-zq-file")). The face of the link is given a boundary condition of its own type. In each timestep:

+ The water level of the lake $Z_"u"$ is calculated.
+ If the hour of operation is reached, the column of the table is chosen that belongs to this water level. Otherwise the previous column remains active. At the start of the simulation this is the column for the lowest level.
+ The discharge $Q$ is looked up in the active column for the current water level.
+ The discharge is used as the flow between the two channel links.

There is a single operation per day, so a column stays active for 24 hours.

#code-warning(source: "ZQmod.f90, get_ZQTable_value")[
  - The column is chosen when 24 − H hours of each day of the simulation have passed, with H the hour of operation in the file. Only for H = 0 and H = 12, in a simulation that starts at midnight, this is the hour of the day.
  - The discharge is not interpolated but taken from the first row whose level is not below $Z_"u"$. Above the last row the program stops with an error (1074).
  - If $Z_"u"$ is below the lowest level of the columns at the hour of operation, the program writes a warning and keeps the previous column.
  - $Z_"u"$ is the water level in the upstream channel link, not that of the lake element.
]

#changelog(
  ("cd2002e", "2026-12-23", [Water level above the last row: error 1074; −999~m#super[3]/s is no longer used]),
)

== Tests

The module was tested when it was introduced. The tables were read and the columns selected correctly, the simulations were numerically stable, and the water balance was the same as in previous versions.
In a simulation of Crummock Water with constant rainfall, the water level rose until the outflow was in balance. As expected, the active column changed with the level (which represents the gradual closing of the gate), and the flow changed when the level passed the sluice, the fish pass and the crest of the weir.
