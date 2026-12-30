# Check against the code

Reference: V4.7.5 on the branch `manual_to_typst`. Result: **agrees**, **differs** (with file and line), or **not found**.
"Box" means that the manual has a warning box. Doubts about the sources themselves are listed at the end.

The reading was done by hand, term by term. "Definition" means that the equation explains the method and has no counterpart of its own in the program.
Paths: `ETmod.f90`, `OCmod.f90`, `VSmod.f90` and so on are in the folders of `src/`; numbers are line numbers.

## Theory manual

### Chapter 2, Frame

| Item | Result | Evidence |
|:--|:--|:--|
| Order of the modules | agrees | `run_sim.f90:264-404`: ET (with SM), VSS, OC, SY, CM |
| Length of the timestep | rewritten after the merge | `mod_time_control.f90`: steps TMAX/2^k, repeats, doubling. Small steps at the start (5 % of the largest, growing by 3 %) and at most 0.5 h with melting snow are as before |

### Chapter 3, Evapotranspiration

| Item | Result | Evidence |
|:--|:--|:--|
| 3.1 Penman | agrees | `ETmod.f90:437-447` and `BOTTOM` before; a negative numerator is set to 0 |
| 3.2 psychrometric constant | not calculated | fixed values in `ETmod.f90`: γ = 0.659, λ = 2465000, ρ = 1.2, c_p = 1003 |
| 3.3 definition of the resistance | definition | used through 3.4 |
| 3.4 aerodynamic resistance | agrees | `FRmod.f90:5234` (RTOP = ln²/κ²), divided by the wind speed in `ETmod.f90`; 1e10 without wind |
| 3.5 Penman-Monteith | **differs**, box | `ETmod.f90:571-575, 611-612` equation agrees; AE = PE for ψ ≥ 0 in MODE 1 and 3, last canopy resistance of the table in MODE 2 (584-585) |
| Soil evaporation | **differs**, box | `ETmod.f90:651`: `ESOIL = 0.5D0*AE*(1.0D0 - CPLAI)` |
| Transpiration | **differs**, box | `ETmod.f90:637`: only without surface water |
| 3.6 Rutter | agrees | `ETmod.f90:465-530`, integrated exactly over the timestep; drainage only for C > S |
| 3.7 Penman with wind function | not in the program | describes the preparation of input data |

### Chapter 4, Overland and channel flow

| Item | Result | Evidence |
|:--|:--|:--|
| 4.1 continuity | agrees | `OCmod.f90:531-557` (OCABC) |
| 4.2–4.4 momentum | definition | diffusive wave: only slope and friction are kept |
| 4.5–4.7 friction | definition | used in the form 4.8–4.10 |
| 4.8, 4.9 flow between grid squares | agrees | `OCmod2.f90:1032-1062` (OCQGRD) |
| 4.10 flow between links | agrees | `OCmod2.f90:1213-1229` (OCQLNK) |
| 4.11 conveyance | agrees | `OCmod2.f90:1422` (CONVEYAN); smoothed below 1 mm, table with linear interpolation for channels |
| 4.12 mean conveyance | **differs**, box | `OCmod2.f90:1038-1041`: depth of the upstream element only, Strickler coefficient weighted by length |
| 4.13–4.16 bank, drowned and undrowned | agrees | `OCmod2.f90:833-902` (OCQBNK): factors 2/3 and 0.386 |
| 4.17–4.19 outlet weir | agrees | `OCmod2.f90:1555` (QWEIR) |

### Chapter 5, Variably saturated subsurface

| Item | Result | Evidence |
|:--|:--|:--|
| 5.1 head | agrees | e.g. `VSmod.f90:2900`: `CBH - CZ - CPSI` |
| 5.2 flow equation | agrees | `VSmod.f90:680` (VSCOEF), `989` (VSCOLM) |
| 5.3 storage coefficient | agrees | `VSmod.f90:4769, 4816, 4844` (VSSOIL) |
| Relative conductivity | **differs**, box | `VSmod.f90:4891-4895`: ((θ − θ_r)/(θ_s − θ_r))² for every soil; the derivative dk_r/dψ is not calculated again |
| 5.4 sinks | agrees | VSCOLM: wells, springs, transpiration |
| Water from springs | **differs**, box | `VSmod.f90:3870, 4528`: NVSSPT and QVSSPR are only written to the result and restart files (`FRmod.f90:3258, 3573`); for wells the water is added (`run_sim.f90:289`, `ETmod.f90:825`) |
| 5.5 initial head | agrees | `VSmod.f90:2396` (VSIN) |
| 5.6 head at the channel side | **differs**, box | `VSmod.f90:4115`: `DH = CZS - CZ - CPSI` for all cells above the bed |
| 5.7 flow through the channel side | agrees | `VSmod.f90:4115-4134` (VSSAI) |
| 5.8 effective conductivity | **differs**, box | `VSmod.f90:4121-4124`: conductivity of the adjacent element only; area times min(1, depth/Δz) for outflow |
| 5.9–5.11 surface flux, ponding, infiltration | agrees | `VSmod.f90:5075` (VSUPPR); limited by the water available |
| 5.12 wells | agrees | `VSmod.f90:5176` (VSWELL); reduced when the cell dries out |
| 5.13 springs | agrees | `VSmod.f90:4977` (VSSPR), source of the equation |
| 5.14 flux at the base | agrees | `VSmod.f90:2894-2897`, type 6 |
| 5.15 free drainage | **differs**, box | `VSmod.f90:2906-2909`: type 8 falls into the branch with zero flux |
| 5.16 head at the base | agrees | `VSmod.f90:2899-2904`, type 7 |
| 5.17 lateral head | agrees | `VSmod.f90:471` (VSBC), type 4 |
| 5.18 lateral flux | agrees | VSBC, type 3; distributed over the layers by K Δz |

### Chapter 6, Snowmelt

| Item | Result | Evidence |
|:--|:--|:--|
| 6.1, 6.2 degree-day melt | **differs**, box | `SMmod.f90:346-347`: `USM = ddf*(TA - 2)*dtuz`, zero below 2 °C; report: 0 °C |
| 6.3, 6.4 heat of precipitation | agrees | `SMmod.f90:376-379` |
| 6.5 convection | agrees | `SMmod.f90:370` |
| 6.6 sublimation | agrees | `SMmod.f90:384-396` |
| 6.7 heat of phase change | agrees, sign explained in the text | `SMmod.f90:399`, subtracted in 402 |
| 6.8 total heat flux | agrees | `SMmod.f90:402`; packs of up to 100 mm that lose heat take the air temperature (406-408), said in the text |
| 6.9 transfer, neutral | **differs**, box | `SMmod.f90:357`: thickness of the pack not subtracted; κ = 0.4 (corrected in the text, report 0.41) |
| 6.10, 6.11 stable, unstable | agrees | `SMmod.f90:363-367` |
| 6.12 Richardson number | **differs**, box | `SMmod.f90:320, 360`: EFFDEP = 0 |
| 6.13, 6.14 heat balance, temperature | agrees | `SMmod.f90:417`; not below −50 °C (418) |
| 6.15, 6.16 melt | agrees | `SMmod.f90:425-427` |
| 6.17 travel time | agrees | `SMmod.f90`, `tmelt`: 0.7448 Z² + 1.429 Z |

### Chapter 7, Bank elements

| Item | Result | Evidence |
|:--|:--|:--|
| Extraction of channel water by plants, Q_E | **differs**, box | RDL is read (`FRmod.f90:5058-5069`) but not used; ETCHK2 (`ETmod.f90:691`) is never called |
| Infiltration into a dry bed, Q_I | **differs**, box | `VSmod.f90:5075` (VSUPPR), not in the ET module; evaporation limited to the water present, `run_sim.f90:286-287` |
| Uptake by plants below the channel bed | **differs**, box | `ETmod.f90:637, 940-945`: divided by 1 + UZALFA; `VSmod.f90:4400, 4413` multiplies by `cellarea`, which is the bank alone (`FRmod.f90:299-303, 383`); no uptake in links (`VSmod.f90:4402-4404`) |
| Other flows | agrees | `VSmod.f90:4261` (VSSIM) |

### Chapter 8, Sediment

| Item | Result | Evidence |
|:--|:--|:--|
| 8.1, 8.2 raindrop erosion, water layer | agrees | `SYmod.f90:3792` (SYOVER) |
| 8.3 drop diameter | agrees | `SYmod.f90:4489-4493` (SYWAT), smallest value 1e-4 m |
| 8.4–8.8 momentum of drops and drips, tables 8.1, 8.2 | agrees | `SYmod.f90:3776, 4496`; coefficients converted to m/s |
| 8.9 overland erosion | agrees | `SYmod.f90:3797` |
| 8.10 shear stress | agrees | `SYmod.f90:4632` |
| 8.11, 8.12 Shields | **differs**, box | `SYmod.f90:1368, 1393` (SYCRIT): R* at most 400; the other classes of table 8.3 agree |
| 8.13 clay | agrees | SYCRIT and `SYREAD`: 0.493·exp(K3·clay) |
| 8.14 canopy | agrees | `SYmod.f90:4476` |
| 8.15, 8.17, 8.18 Yalin | agrees | `SYmod.f90:3956-3958` (SYOVTR); D_50 is that of the sediment available |
| 8.16 Engelund-Hansen, overland | agrees | `SYmod.f90:3933` |
| 8.19 limit | agrees | `SYmod.f90:1245` |
| 8.20 routing | agrees | `SYmod.f90:1190-1294` (SYCOLM) |
| 8.21 active layer | agrees | `SYmod.f90:626` (SYBED) |
| 8.22–8.25 bank erosion | agrees | `SYmod.f90:745-758` (SYBKER) |
| 8.26 Engelund-Hansen, channel | agrees | `SYmod.f90:1607` (SYENGH) |
| 8.27–8.36 Ackers-White and Day | agrees | `SYmod.f90:407-493` (SYACKW); D_gr limited to 1 … 61.05 |
| 8.37, 8.38 share, deposition | agrees | `SYmod.f90:999-1009` (SYCLTR), `2796-2798`; the layer depth includes fine sediment, corrected in the text |
| 8.39–8.41 settling, infiltration | agrees | `SYmod.f90:2781-2799` (SYFINE) |
| 8.42, 8.43 clogging, held sediment | agrees | `SYmod.f90:2805-2809, 3188-3190` |
| 8.44 routing in channels | agrees | `SYmod.f90:3150-3223` (SYLINK) |
| 8.45–8.49 rate and speed of particles | agrees | `SYmod.f90:962-969` |
| Boundary conditions | no effect; said in the user manual (SY62–64) | `SYmod.f90:528` (SYBC) is empty |

### Chapter 9, Contaminants

| Item | Result | Evidence |
|:--|:--|:--|
| 9.1–9.14 derivation | definition | used in the form of 9.15 to 9.30; decay 9.12 in the coefficients of COLM and LINK |
| 9.15, 9.16 column, both regions | agrees | `CMmod.f90:816-1031` (COLM); horizontal dispersion left out, as the text says |
| 9.17–9.20 retardation | agrees | `CMmod.f90:2924` (RET) |
| 9.21 exchange with moving water | agrees, ζ see below | `CMmod.f90:1589-1590` (COLMW) |
| 9.22, 9.23 boundaries | agrees | COLM |
| 9.24–9.27 overland transport | agrees | COLM, top cell; `3144` (FRET). Water in the loose sediment fixed at 1e-4 (1627) |
| 9.28–9.30 channel and bed layers | agrees | `CMmod.f90:2502-2621` (LINK) |
| φ and D | **differs**, box | `CMmod.f90:2657` (PHI = 0.5), `1815` (DISP = 3e-8) |
| K'_d of the soil | added to the text | `FRmod.f90:4510-4513`: from CM51 and the size fractions of the soil |
| Decay chain | added to the text | `CMmod.f90` (COLM, LINK): contaminant n is always the parent of n + 1 |
| Uptake by plants, ζ | **differs**, box | `is_cc.f90:47` (ISPLT) and `plant_cc.f90:106` (XXI) are never assigned |

### Chapter 10, Nitrate

| Item | Result | Evidence |
|:--|:--|:--|
| 10.1, 10.2 carbon in litter and humus | agrees | `MNmod.f90:3113-3122` |
| 10.3, 10.5 manure | agrees | `MNmod.f90:3555-3559` |
| 10.4 nitrogen in litter | agrees | `MNmod.f90:3275-3279` |
| 10.6 ammonium | agrees | `MNmod.f90:260-300`; Freundlich exponent possible |
| 10.7 nitrate | agrees | `MNmod.f90:3739-3787` |
| 10.8, 10.9 inputs | agrees | `MNmod.f90:3008`; deposition only in the top cell |
| 10.10, 10.11 limits of uptake | agrees | `MNmod.f90:289-295, 3752-3768` |
| 10.12 leaching | not in the program | sign corrected; replaced by the transport component, as the text says |
| 10.13 temperature | agrees, table of fixed values added to the text | `MNmod.f90:1087-1097, 1251-1261` |
| 10.14 matric potential | agrees | `MNmod.f90:1004-1014` |
| 10.15 nitrification | agrees | `MNmod.f90:282` |
| 10.16 volatilisation | agrees, text added | `MNmod.f90:285`: uses the temperature factor of decomposition |
| 10.17 net mineralisation | agrees | `MNmod.f90:2484-2503` (MNGAM) |
| 10.18–10.21 mineralisation, immobilisation | agrees | `MNmod.f90:278, 3739`; without the factor θ, see the possible errors |
| 10.22, 10.23 denitrification | agrees | `MNmod.f90:3744, 420-422` |
| 10.24 saturation | agrees | `MNmod.f90:931-939` |
| 10.25, 10.26 adsorption | agrees | `MNmod.f90:260, 269`: 1 + K/θ: K has another definition in the input, said in the text |
| 10.27, 10.28 sources of both regions | agrees | `MNmod.f90:3774-3787` |
| 10.29, 10.30 transport | agrees | `CMmod.f90:870-875`; the missing θ of the publication in 10.30 is added |
| Soil temperature | **differs**, box | `MNmod.f90:839-841`: `TA(I) = 10.0D0`; surface + 2 °C, start 12 °C (`5057`) |
| 10.31 plant mass | agrees | `MNmod.f90:4235` (MNPLANT); L_max = 2, ρ from RHOPL |
| Growth function G | fixed after the merge, box removed | before: `MNmod.f90:4194-4195`: stored under NV instead of the current type; used in `4275-4286` |
| 10.32 uptake, table 10.1 | agrees, factor 0.5 (DELONE) added to the text | `MNmod.f90:4305-4312` |

### Chapter 11, Reservoir

| Item | Result | Evidence |
|:--|:--|:--|
| 11.1 and procedure | **differs**, box | `ZQmod.f90` (get_ZQTable_value), `OCmod2.f90:1197-1206`: hour of operation, next higher row, level of the upstream link. −999 above the table is now error 1074 |

## Setup manual

| Item | Result | Evidence |
|:--|:--|:--|
| 2.x size of the grid | corrected | 500 squares in x (format of FR35, `FRmod.f90:5593`), 1000 in y (NYEE), not 72 |
| 3.4 conductivity function | **differs**, box | `VSmod.f90:4891-4895` |
| 4.3 wells, VS12b | corrected | `VSmod.f90` (VSREAD): bottom of the screen first, then top |
| 4.3 springs | **differs**, box | see theory manual, chapter 5 |
| 4.3 polynomial flow | sign added | `OCmod2.f90:697`: FROMQ = −Q, so a positive Q leaves the element |
| 4.3 lateral head, base head | meaning added | `VSmod.f90:545-556` (VSBC, BHELEV); `2899-2904` (VSLOWR, always an elevation) |
| 4.3 lateral head gradient | **differs**, box | `VSmod.f90:584-587` (VSBC): only a message |
| 4.3 flow at the base | corrected | number 6, file BFB, unit m/s (`VSmod.f90:2894`); the report had 7, BHB and m³/s |
| 4.3 free drainage | **differs**, box | `VSmod.f90:2906-2909` |
| 4.4 melting above 0 °C | corrected | 2 °C, `SMmod.f90:346` |
| 5 `start.exe` | note | not in the repository |
| 6 end of the simulation | corrected | `mod_error.f90` (ERR_STOP) waits for Enter after a start with the dialog |
| 7 hotstart file | rewritten after the merge | from `docs/Hotstart.md` (new format, modes 1 and 2) |
| 9 PPD file, SHEGRAPH | corrected | unit 14 is no longer used |
| Programs of the report | note | Saxton, van Genuchten fit, Blaney-Criddle, `met2fullshe.f`, `met2she.f`, stage/discharge are not in the repository |

## User manual

| Item | Result | Evidence |
|:--|:--|:--|
| VS13a target of springs | corrected in the notes | see theory manual, chapter 5 |
| Input lines | agrees | every label CM, MN, SY and VS that the program reads is described (compared by script). Lines without a label were checked earlier (commits 33dc0b5, 7a7ea41) |
| 1.1 end of the program | corrected | see setup manual, chapter 6 |
| 1.2 command line | agrees | `getdirqq.f90`; the FORD warning there about the manual is out of date |
| CM17, DBDI | corrected | "2\*DBI" meant 2\*DBS: `FRmod.f90:4682` has already subtracted DBS, `FRmod.f90:4770` and `CMmod.f90:2039` subtract it again. The initial depth of loose sediment must be added to 2·DBS (`docs/time_control/questions_01/14_bed_layers.md`) |
| Input lines FR, ET, OC, SM, SY, BK | agrees | read against the READ statements (`FRmod.f90`, `ETmod.f90`, `OCmod.f90`, `SYmod.f90`): order, formats, conditions. Added at ET14: order of the time-varying tables, `FRmod.f90:5089-5170` |
| 2.14.3 ZQ file | **differs**, box | see theory manual, chapter 11 |
| Snow depth in line BK (array 10) | agrees | mm, as in SM8 and SM11; `FRmod.f90:4171` |

## Developer manual

| Item | Result | Evidence |
|:--|:--|:--|
| 4.6 unit of `snow_dep` | **differs**, box | `visualisation_interface_left.f90:921`: mm, attribute says m |
| Groups, codes, dimensions | agrees | compared with the HDF5 files of the examples |
| Magnification of the map | agrees | 20, `visualisation_hdf5.f90:489, 881` |

## Possible errors in the code

For the user and Steve Birkinshaw. Nothing was changed. "Fixed" refers to the branch `time_step_fac2`, judged by its commit messages; the fixes were not tested here.
Line numbers are those before the merge (`5acf588`), unless the text says "now". "Question" refers to `docs/time_control/questions_01`.

| Place | Remark | `time_step_fac2` |
|:--|:--|:--|
| `VSmod.f90:3870, 4528` | **Water from springs is lost**: it is taken out of the ground but not added to the target element | option since 2026-12-30: VS13c = 1 applies it; the default is as before |
| `VSmod.f90:578` | Derivative at a lateral head boundary has `+ KDUM*AOL`; it should be minus, as in VSSAI and VSLOWR. The flow itself is right, so it probably affects only the convergence. Now `VSmod.f90:605` | open, question 11 |
| `VSmod.f90:4820` | Averjanov function (type 4) stops the program as unfinished | open |
| `CMmod.f90:1911, 2620` | Uncertain: water rising through the channel bed gets the concentration of cell 1 of the bank column | not looked at |
| `VSmod.f90:4891-4895` | k_r of every soil is overwritten, the derivative is not. Now `VSmod.f90:5004` | open; comment in the code (`da04f01`) |
| `VSmod.f90:2906` | Free drainage (type 8) is read but has no effect; lateral gradient (type 5) only prints a message | open; since 2026-12-30 one warning (1082) for each. Plan in `docs/time_control/questions_02` |
| `VSmod.f90:4115` | Head z_s also for bank cells above the water level | open |
| `ETmod.f90:637` | Uptake of bank elements below the channel bed divided by 1 + UZALFA, but multiplied by the area of the bank only (`VSmod.f90:4413`); the rest is not taken from anywhere | not looked at |
| `ETmod.f90:651` | Fixed factor 0.5 for soil evaporation; a comment of 2015 says that it should be less than that of short grass. Intended, but not an input | open |
| `MNmod.f90:839-841` | TA is overwritten with 10 °C in the nitrate component | changed (3.1): the global TA is no longer overwritten; the nitrate component still uses 10 °C |
| `MNmod.f90:4194` | Growth table kept only for the last vegetation type | fixed (3.11) |
| `MNmod.f90:278, 3739` | Immobilisation limit without θ, other rates with θ | open |
| `MNmod.f90` (Q10M, Q10N) | Undefined if the Q10 option is off | open |
| `CMmod.f90:1815, 2657` | DISP and PHI ignore the input | open |
| `CMmod.f90:2081` | the second index of CCPBK is the cell and must be NCETOP, not NCONT; matters with non-linear adsorption only | open |
| `CMmod.f90:2030` | SUMD is used where SUMS is meant; no effect at present, as both are equal | open |
| `FRmod.f90:4770` (INCM), `CMmod.f90:2039` (LINKSM) | DBS is subtracted twice from the depth of the bed deep layer. With DBDI = 2·DBS and no loose sediment there is a division by zero; with DBDI < 2·DBS the area of the parent material is negative and the size fractions are wrong if there is loose sediment. Tested with one month of the Slapton example, DBS = 0.1: DBDI = 0.2 gives NaN concentrations from the first hours, yet "Normal completion"; 0.5 and 0.15 run normally (no loose sediment there). DBDI > 2·DBS is not sufficient with loose sediment. Now `FRmod.f90:4721, 4809`, `CMmod.f90:2171` | open, question 14 |
| `is_cc.f90:47`, `plant_cc.f90:106` | ISPLT and XXI never assigned: undefined values | open |
| `CMmod.f90:655`, `MNmod.f90:839` | With a MED file and timesteps shorter than its interval, snowmelt also gets the 10 °C of the nitrate component (found by reading, not by a run) | fixed (3.1) |
| `FRmod.f90:4628-4654` (INCM) | The overlap fraction FOLDUM is calculated but never used; FNOLBD gets FNDUM, the fraction of the *cell*. The two are equal only if a cell has one overlap. Affects the bed layers of the contaminant component: the bed is one cell too thin. Now `FRmod.f90:4667` | confirmed, open, question 14 |
| `ETmod.f90:691` | ETCHK2 is never called, so RDL is not checked | open |
| `visualisation_interface_centre.f90:335` | The y coordinate of `centroid` uses `GRID_DY(ix)` instead of `iy`; matters if the grid sizes differ | open |
| `SYmod.f90:1393` | R* limited to 400, so the last Shields class is never reached | open |
| `SYmod.f90:528, 4668` | SYBC and BALSED are empty | open |
| `OCmod.f90:149` | Local TDC/TFC hide the module variables, so the print times are never set | open |
| `ZQmod.f90` | Hour of operation counts as 24 − H; −999 m³/s above the table | −999 fixed (1.3), hour open |
| `visualisation_interface_left.f90` | `snow_dep` in mm with the unit m | fixed 2026-12-30, the attribute is now mm |
| `VSmod.f90:2874` now (VSINTC) | The storage term η·Δψ does not agree with the table of θ. The solver creates or loses water, 180 mm in `foston100m` | open, question 11 |
| `VSmod.f90:5090, 5289` now (VSSPR, VSWELL) | Derivatives of springs and wells incomplete or missing; affects only the convergence | open, question 11 |
| `run_sim.f90:372` now | The limit of the evaporation from channels uses the cross-section without the length of the link | open, question 13 |

## Doubts and corrections in the sources

| Source | Place | Remark |
|:--|:--|:--|
| Water flow | 6.4.1 | Equation number 6.1 used twice; the second is now 6.2 |
| Water flow | 6.4.2 | "the temperature T, is not known" read as T_s, as in equations 6.5 and 6.6 |
| Water flow | 6.4.3 | Reference to "Eq. 7.13" read as 6.13 |
| Water flow | references | Anderson (1968): "431, 19-37" corrected to volume 4, number 1 |
| Water flow | 2.6 | A line with only "**** ." left out |
| Water flow | 3.2 | Equation 3.5: the image does not show clearly whether R_n or R_a; read as R_n as in 3.1. "anaerobis point" read as anaerobiosis point |
| Water flow | fig. 3.4 | Label "E_aE_t" shown as E_a |
| Water flow | 4.2 | "h,," and "Q;" read as h_o and Q_i; h_0 and h_o are the same quantity, now always h_o; "a is a weighting coefficient" read as α |
| Water flow | 4.3 | The text mentions figure 4.3 (d) and (e), which the report does not have; the text now refers to (a) to (c) only |
| Water flow | fig. 5.2 | Curves read off the printed figure |
| Water flow | 5.4.7 | Equation 5.13 is missing in the PDF ("Install Equation Editor"). Taken from `VSSPR` (`VSmod.f90`) and divided by the cell volume |
| Water flow | 5.4.9 | Equation 5.18: "Δh" read as ∇h |
| Water flow | 6.2.2 | Reference to section 3.3.1, which does not exist, read as 3.3 |
| Water flow | 7 | Reference to "Fig. 9.1" read as 7.1 |
| Sediment | 2.6.1 | "carrying capacity (see Section 2.4)" is in section 2.5; reference changed |
| Sediment | 3.8.2 c | Infiltration "(see Section 3.5)" is in section 3.6; reference changed |
| Sediment | 5 | Units in the list of symbols corrected: c_i and c_df "m m⁻¹" (volume ratios), D_gra "m" and m_i "m" (dimensionless), d'_c,i "-" (m), G_eff,i "-" (m³ s⁻¹) |
| Sediment | 3.6 | Text has FBETA_i, equation 42 FBETA_f; now always FBETA_f. FBICRIT is FBIC in the user manual, δ_0 is DCBEDO |
| Sediment | 6 | Ariathurai and Arulanandan (1978) appeared in the journal of the ASCE, not "Am. Soc. Agric. Engrs."; Wicks and Bathurst "in press" is now J. Hydrology 175 (1996); report number "PHW-141" is PNW-141 |
| Contaminants | 16.2.3 | Equations 5 and 7 and the text have a handwritten correction from sθ and K_dθ to s/θ and K_d/θ; the corrected form is used. It agrees with equation 17 |
| Contaminants | eq. 28 | The symbol for bank erosion in the integral looks like ν; read as the rate of erosion υ of the symbol list |
| Contaminants | 16.6 | Purnama and Bathurst (1991): "NSS/R233, 136 pp." here, NSS/R232 in the sediment report with the same title and number of pages; R232 used |
| Nitrate | eq. 7, 12 | Leaching has a minus sign in both equations, so that it would increase nitrate. Corrected in step 7: 10.12 now without the minus sign |
| Nitrate | eq. 30 | θ is missing on the left side, compared with equation 29 and with equation 9.16 of the contaminant component. Corrected in step 7: θ added in 10.30 |
| Nitrate | tables 1, 3, 4 | Unit of time is given as day⁻¹; now day |
| Nitrate | 3.2 | Potential plant uptake "20/(1 + 19 e^(−0.12 t)) g N m⁻³ day⁻¹": only its derivative gives the 0.11 and 0.6 of the text, so the formula is the accumulated demand in g N m⁻³. Text written accordingly |
| Nitrate | 3.1 | Initial nitrate is 10 g N m⁻³ in the text, but figures 5b and 6b start at 8. Text value used |
| Nitrate | References | Vanclooster et al. (1995): fourth author is Feyen, not Christiaens (checked in library catalogues); Hutson is J. L., Molina J. A. E., Larson not Larsen; Nielsen and Svendsen in Hansen et al. (1990) |
| Plant uptake | formula document | Equation has F_t, table has F_r (fraction of roots); F_r used |
| Plant uptake | formula document | Density ρ is described as read from a file in kg m⁻². The code has the fixed values RHOPL = 500 and DELONE = 0.5 (`plant_cc.f90`), and L_max is fixed at 2 (`MNmod.f90`). Confirmed; said in the text |
| Data Requirements | 2.1.3 | "A maximum of 72 elements in the x direction": now 1000 (array sizes of the user manual) |
| Data Requirements | several | Programs named as available (Saxton equation, fit of van Genuchten parameters, Blaney-Criddle, stage/discharge, `met2fullshe.f`, `met2she.f`, RAINSIM, SHEGRAPH) are not in this repository. SHEGRAPH and the PPD file are no longer used; text corrected |
| Data Requirements | 3.2.2 | Limit between silt and sand given as 0.05 mm of the British Standards Institution; figure in appendix A has 0.06 mm |
| Data Requirements | 3.6.3 | Says PLAI is 0.9 for forests and CLAI at most 4; the library in appendix B has 1.0 and 6.0 |
| Data Requirements | 3.7.3 | Values for grassland (0.007 to 0.026) and bracken (0.036 to 0.090) have no unit; probably inches |
| Data Requirements | 3.8.3 | Rutter k "1.4e-5 to 1.9e-5" and b "3.7 to 5.1": the library in appendix B has only 1.4e-5 and 5.1 |
| Data Requirements | 3.2.3, 3.4.3 | Refers to 2.2.7 and 2.2.8, which do not exist; 2.7 and 2.8 are meant |
| Data Requirements | 8 | Refers to "Section 10" and "Section 11" for the breakpoint format, which the report does not contain; now refers to the user manual |
| Data Requirements | 8.5 | Flow at the base: number 7 in VS17, the same as for the head, and the file BHB. Confirmed: number 6 and file BFB; corrected |
| Data Requirements | 9.1.1 | Snow below 0 °C, melting above 0 °C: the program uses 2 °C; corrected |
| Data Requirements | 3.10.1 | Potential and reference crop evaporation are called PE and E_rc; the ratio in the user manual is Ea/Ep |
| Data Requirements | App. A | Line between loam and clay loam classes is drawn at 19 % clay; the British classification has 18 %. Drawn as in the report |
| Data Requirements | App. B2 | Urban, 0.2 m: "03" is 0.3 (sum is then 1) |
| Data Requirements | App. C3 | Page "4.150" of Shuttleworth (1993) is 4.15; E_o and E_p both stand for potential evaporation, now E_p |
| Data Requirements | References | Title of Ma et al. (1999) completed ("and water-balance predictions") |
| Data Requirements | References | Names corrected: Klaassen, Tarboton, Mualem (title "macroscopic"), Beven, Russell, O'Donnell, Neyman-Scott, Campbell |
| Reservoir guide | User Guide 2, 3 | Elevations "in FR37" and links "in OC35/OC37, FR35": these are the title lines used in the files. The user manual calls the data lines FR39, OC36, FR35b and FR35d. Both now named |
| Reservoir guide | User Guide 5 | Text says the abstraction is at element 241, the example file has 247; 247 used |
| Reservoir guide | example of step 1 | `TIMES^9` for daily output: check with the visualisation plan of the example **Checked:** list 9 of the plan is every 24 hours |
| Reservoir guide | "Used as the flow between the two channel links" | The text speaks of the lake level, the code uses the water level in the upstream link; check in step 6 **Checked:** level of the upstream link, `OCmod2.f90:1200`; in the box of theory 11 |
| Standard Version | 1 to 4 | Program names (`sv4.4.5x64.exe`), folders ("standard version") and the link to the V4 User Guide are outdated; left out |
| Standard Version | 4 | "The window disappears", "press Enter to continue" and starting from the command prompt: check with the present program **Checked:** see setup manual, chapter 6, above |
| Easy Setup | 4 | Soil category 3 has the aquifer soil 4 in the guide, soil 2 in the present library file. Present file used |
| Easy Setup | library file | SHETRAN-Prepare is not in this repository. Tags and defaults are taken from the comments of the example library file |
| Easy Setup | library file | The comments name `input_NAME_river_location.txt` and `input_NAME_element_number.asc`. The examples contain `info_NAME_river_location.csv` and `info_NAME_element_number.asc`; these names are used |
| Easy Setup | 5 | `start.exe` and "a few minutes": check whether `start.exe` is still distributed |
| Sediment and Snow | 5 | Lists the file with the maximum temperature twice; the second is the minimum |
| Sediment and Snow | 5 | "Average temperature from the mean of min and max": check in the code. Degree-day factor in mm s⁻¹ °C⁻¹: of water or of snow (see Data Requirements 9)? **Checked:** mean of the two, `rest.f90:850`; the factor is in mm of snow, `SMmod.f90:346, 442-449, 474` (multiplied by RHOS afterwards). Now said in setup 5.4 and in line SM4 |
| Shetran Outputs | file names | `_mb.txt`, `_log.txt` and `.txt` for the discharges; the present example writes `_mass_balance.csv`, `info_NAME_SHETRAN_log.txt` and `.csv`. Column layout and date format have changed too (header line, ISO date); check all listings of section 3.2 **Corrected** (U2, U3, F26) |
| Shetran Outputs | 3 | Timestep of the discharge "FR52": title line in the file; the user manual calls the data line FR53 |
| HDF5 Outputs | 1 | "Each grid square 20 grid points, channels 4, gaps 2": check in `visualisation_map.f90` **Checked:** 20, `visualisation_hdf5.f90:489, 881` |
| HDF5 Outputs | Phreatic depth | "Values at the first time are all zero": check **Checked** in the output of `Aire_at_Kildwick_Bridge-simple`: zero in all grid squares at time 0, not at 24 h |
| Hotstart | file contents | Compare the list with the `WRITE` statement of the present code; order, titles and additional variables may have changed. "Similar but not identical": check, as the hotstart was corrected since **Checked:** contents as in table 7.1. Hourly discharge of `dunsop-hot1` and `dunsop-hot2` (`output_should`): at most 1.1 % apart in the first hours, at most 0.4 % after 10 hours, so "very similar but not identical" is right |
| Good simulation | step 3 | `output_CATCHMENT_mb.txt`: now `_mass_balance.csv`, name set in the rundata file |
| GUI Userguide | FAQ | Signs: water positive to the north and east; sediment positive out of the grid square. Check for the HDF5 output **Checked:** `ovr_flow` is QOC, positive to the north and east (`OCmod.f90:2370-2378`); `s_dis` is QSED, positive outwards |
| GUI Userguide | FAQ | "Flow from a grid square is from the west … into the grid square": wording corrected |
| GUI worked example | Part 2 | Mass balance file is called `outut\pej2-mb.txt`; means the file of project gg2 |
| GUI worked example | Figure 10.1 | The map of the upper Eden seems to come from a publication of the CHASM project ("Fig. 1"). The source is not named: ask Steve Birkinshaw whether it may be used |
| format_hdf5 | 5, 10 | "Time is the first stored axis", dimension 1. Read with h5py or HDFView the order is the reverse: row, column, element type, layer, extra, time (example `Aire_at_Kildwick_Bridge-AllOptions-withdates`). `element nos.` is then N by 2. Correct in developer, 4.3 |
| format_hdf5 | 3.1 | `centroid`: the FORD page mentions a wrong unit of `snow_dep` and wrong indexing of the y centroid; look at these |
| Nitrate Component | interface | Document says MNCONT is called from the start; now `MNINITIALISE` the first time. Written accordingly |
| Developer manual | FORD pages | Names of modules are those of the present branch. They change with the planned renaming (`docs/rename/`) |
| `ford_project.md` | header | Version 4.6.4; the program is 4.7.5. File not changed; mention at the hand over |
