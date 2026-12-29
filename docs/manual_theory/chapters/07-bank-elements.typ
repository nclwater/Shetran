#import "../../manual_common/boxes.typ": code-warning, source-note
#import "../../manual_common/links.typ": input-line
#import "../figures/banks.typ": bank-exchange-key, bank-exchanges

= Bank Elements <ch-bank-elements>

#source-note(<shetran-water-flow>)[Section 7 of the report.]

The bank element (BK) module exists only to establish data for bank elements.
All numerical calculations for bank elements take place within the other SHETRAN flow modules.

The subsurface flow exchanges between a bank element and its adjacent elements are shown in @fig-bank-exchanges.
The element is represented by an L-shaped cross-section for subsurface flows, where the effective channel cross-section (the dotted line in @fig-bank-exchanges) taken out of the bank element has the same area as the actual channel cross-section.

#figure(bank-exchanges + v(0.4em) + bank-exchange-key,
  caption: [Bank element and channel link flow exchanges],
) <fig-bank-exchanges>

The computation for each hydrological process takes place within the relevant SHETRAN flow modules.
Lateral saturated zone flows between the bank element and the adjacent grid element ($Q_(S 2)$) and beneath the channel ($Q_(S 1)$) are computed in the variably saturated subsurface module.
Exchange flows between the saturated zone and the channel through the channel bed ($Q_B$) and the channel face ($Q_F$) are also computed in the variably saturated subsurface module.
Recharge to the saturated part of the aquifer ($Q_R$) is part of the variably saturated subsurface module.
If the channel link is dry, infiltration into the channel bed ($Q_I$) is computed in the evapotranspiration module as precipitation minus evaporation (based on the moisture content of the unsaturated cell adjacent to the channel bed).
In this case, $Q_I$ is transferred to the variably saturated subsurface module as a source term in the flow equation.

A further flow is calculated for bank elements (compared with grid elements) to allow for the direct extraction of channel water by plants in the bank elements ($Q_E$).
This is computed in the evapotranspiration module, based on an extension to the root density function for bank elements only.

#code-warning(source: "FRmod.f90 (RDL); ETmod.f90, ETSIM and ET; VSmod.f90, VSSIM and VSUPPR; run_sim.f90")[
  - Plants cannot take water from the channel ($Q_E$). The root density for this (RDL, #input-line("ET8")) is read but has no effect.
  - Below the channel bed, the water uptake of plants in bank elements is divided by $1 + W \/ (2 B)$, with the channel width $W$ and the width of the bank element $B$ (10~m), as if the roots also reached under half of the channel. The result is multiplied by the area of the bank element alone. Plants on banks therefore take up less water from these cells than calculated from their potential evapotranspiration; the rest is not taken from anywhere else.
  - The infiltration into a dry channel bed ($Q_I$) is calculated in the variably saturated subsurface module, with net rainfall as the boundary condition. There is no evaporation from a dry channel bed, as the evaporation is limited to the water present.
]
