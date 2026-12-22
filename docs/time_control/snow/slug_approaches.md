# Meltwater routing through the snowpack: approaches and evidence

[`proposal.md`](proposal.md) replaces the slug store with either a delay line
(F7, a pure delay of `T(SD)`) or a linear reservoir (F7b, `k = T`), and asks
which one to use (D3). This file compares both with field observations, with
the routing used in other snow models, and with the land surface models
(Noah-MP, CLM, JULES, ISBA-ES, ECLand, VIC, CLASS, SUMMA).

## Status and sources

* **Literature review only.** No code was changed and no model was run. The
  rows marked "computed here" use the published formulas; the numbers do not
  come from the papers.
* **How much of each source was read:**

  | Level | Sources |
  |:------|:--------|
  | Source code (current versions, read December 2026) | Noah-MP v5 (`SnowpackHydrologyMod.F90`, `NoahmpTable.TBL`, git history); CLM/CTSM (`SnowHydrologyMod.F90`); VIC 5 (`snow_melt.c`, `initialize_parameters.c`); SUMMA (`snowLiqFlux.f90`, a `localParamInfo.txt`); CLASSIC (`snowInfiltrateRipen.f90`, `model_parameters.json`) |
  | Model documentation | CLM5 technical note (Snow Hydrology); IFS CY49R1 Part IV, ch. 8 (ECLand); JULES namelist documentation (`snowliqcap`) |
  | Full text | Anderson (2006, SNOW-17); Wever et al. (2014); Tarboton & Luce (1996, UEB); Jansson et al. (2003); Essery (2015, FSM); Morris (1983); Best et al. (2011, JULES); Decharme et al. (2016, ISBA-ES) |
  | Partial text | Hock & Noetzli (1997): text only, the equations and Table 1 are images |
  | Abstract or catalogue entry | Colbeck (1972, 1974); Dunne et al. (1976); Lundquist & Dettinger (2005); Lundquist et al. (2005); Würzer et al. (2017); D'Amboise et al. (2017) |
  | Only as cited by another source | Singh et al. (1997, 2000) and Schneider (2000), as reported by Jansson et al. (2003); USACE EM 1110-2-1406 (search excerpt); HBV (Wflow.jl documentation) |

* **The origin of SHETRAN's travel time was not found.**
  `T = (0.7448·d + 1.429)·d` h, with `d` the pack depth in m
  (`SMmod.f90:483`), is not in Morris (1983). That paper describes the SHE
  snow model as a finite-difference solution of mass and energy equations
  with Darcy flow and a conductivity from Shimizu's formula, following
  Colbeck (1972). The `SMmod` history credits the 1981 routine to JCB/EMM.
  Morris & Godfrey (1979, "The European Hydrological System snow routine")
  is the likely source, but it could not be accessed.

## Conclusion up front

1. **Neither option matches the observations on its own.** Lysimeter and
   catchment data show four features:
   * (a) the diurnal outflow peak lags the melt by 0.5–5 h at a point, and
     the lag grows with pack depth;
   * (b) the diurnal wave is damped, and outflow continues through the
     evening and night (a recession);
   * (c) the lag shrinks as the input rate grows: rain passes through faster
     than melt water;
   * (d) in cold snow, a few percent of the seasonal runoff arrives early
     through preferential flow.

   A pure delay reproduces (a) only. A linear reservoir reproduces (b), but
   its response starts at once (no onset delay), its diurnal phase lag can
   never exceed 6 h, and it has no (c).
2. **For packs up to about 1 m the choice hardly matters.** With `k = T`,
   the reservoir lags the diurnal cycle by 0.3–2.0 h for `d` ≤ 1 m, almost
   the same as the delay, and keeps at least 87 % of the amplitude
   ([section 4](#4-pure-delay-against-linear-reservoir)). The two differ for
   deep packs and in the shape of rain-on-snow event responses.
3. **For deep packs, a reservoir with `k = T` damps too much.** At 3 m
   (`T` = 11 h) it keeps 33 % of the diurnal amplitude and lags by 4.7 h.
   The scheme fitted to lysimeter data (SNOW-17) instead uses a lag of at
   most 5.33 h, followed by a storage whose damping **weakens** as the
   input grows.
   It does not use a single reservoir with a residence time of 11 h.
4. **The empirical standard is lag plus attenuation, and both depend on
   the input rate.** SNOW-17 is NWS's operational model, fitted to lysimeter
   data from the Central Sierra Snow Laboratory (CSSL). It applies a lag
   that depends on SWE/input, then a nonlinear storage. Physically based
   schemes (kinematic wave, Richards equation) produce the same features.
   In SNOWPACK, Richards gives the best hourly runoff (NSE 0.49 at
   Weissfluhjoch, against 0.17 for a bucket). Water released without travel
   time arrives 0.5–4 h early.
5. **Land surface models mostly have no travel time at all**
   ([section 2.1](#21-land-surface-models)). Six of the eight models
   reviewed use bucket schemes: liquid water up to a holding capacity of
   3–10 % stays in the pack, and the excess leaves within the step or moves
   down one layer per step. The other two:
   * **Noah-MP** is the only one with a linear reservoir. Since 2020 the
     excess water in its bottom snow layer drains with a fixed time constant
     of 5.6 h (`SNOW_RET_FAC` = 5·10⁻⁵ s⁻¹). The constant does not depend on
     depth, and no rationale or evaluation was found for its value;
   * **SUMMA** uses Colbeck-type gravity drainage, `q = k·S_e³`, in each
     layer.

   None uses a pure delay. These models are tuned for snow mass and energy
   at daily or longer scales, not for hourly outflow, so they set no
   standard for SHETRAN's routing. They do agree on one thing that SHETRAN
   lacks: every one of them holds back liquid water in the pack (JULES only
   in its multi-layer mode). JULES, ISBA-ES, VIC and CLASS are documented to
   refreeze it; refreezing was not checked for the others.
6. **Recommendation for D3.** Keep the F7 delay line as the data structure.
   It is a discrete convolution, so its box kernel can become a dispersive
   kernel at almost no cost. The preferred extension is a lag followed by a
   linear reservoir (the SNOW-17 structure):
   * a parameter sets the share of `T` that is storage; the rest is lag;
   * a share of 0 reproduces F7 exactly;
   * the reservoir uses the analytical solution, so it stays independent of
     the step;
   * it adds one state per element.

   Making the travel time depend on the input rate needs a new `T` formula
   and data to fit it. That is a physics change, so it belongs with the
   snow-physics review (stage 4), not with F7.

## 1. Observed behaviour

| # | Observation | Value | Source |
|:--|:------------|:------|:-------|
| O1 | Lag between modelled surface water production and measured lysimeter outflow (hourly lag correlation) | Weissfluhjoch (WFJ): 0.5–4 h, 14 seasons. Col de Porte (CDP): 0–1 h (shallower, less stratified pack) | Wever et al. (2014), Table 2 ("Avg. LWC prod.") |
| O2 | Delay caused by storage in a moderately deep pack | 3–4 h | USACE EM 1110-2-1406, ch. 7 |
| O3 | Empirical lag fitted to CSSL lysimeter data | ≤ 5.33 h; longer with more SWE, shorter with more input | Anderson (2006), eq. 21 |
| O4 | Qualitative controls | "The larger the snowpack, the greater is the delay and the more dampening … The larger the amount of excess water, the quicker the water will move … and the less dampening." Fresh snow increases lag and attenuation. "Very little detailed data are available on this phenomenon" | Anderson (2006), p. 26 |
| O5 | Speed of the wetting front in temperate firn | 0.1–0.3 m/h | Schneider (2000), via Jansson et al. (2003) |
| O6 | Rain moves through snow several times faster than melt water without rain | – | Singh et al. (1997), via Jansson et al. (2003) |
| O7 | Recession is slower when much snow is stored and speeds up as the pack thins | – | Singh et al. (2000), via Jansson et al. (2003) |
| O8 | Outflow continues in the evening and at night | Hourly lysimeter, WFJ 1998 | Wever et al. (2014), Fig. 2b; Tarboton & Luce (1996) model outflow that continues under a negative energy balance |
| O9 | The first surface melt is followed almost at once by runoff. Matrix-flow models are up to 18 days late for the first few percent of the seasonal runoff. This early water is about 5 % of the seasonal runoff | WFJ | Wever et al. (2014), sect. 4.2 |
| O10 | Preferential flow improves the simulated onset of runoff, mostly for cold packs | More than 100 rain-on-snow events | Würzer et al. (2017) |
| O11 | Wave fronts in lysimeters are more diffuse than gravity flow predicts; capillarity does not explain the difference | – | Colbeck (1974) |
| O12 | Transit time from the snow surface to the gauge ranges from a few hours to nearly a day and grows with snow depth. Spatial heterogeneity fixes the hour of peak flow in large basins | Sierra Nevada | Lundquist & Dettinger (2005) |
| O13 | In basins smaller than 30 km², travel time through the snowpack controls the timing of streamflow | Tuolumne sub-basins, 6–775 km² | Lundquist et al. (2005) |
| O14 | A kinematic-wave hydrograph model predicts peak runoff well and slightly overestimates the lag; snow depth and melt rate are the most critical controls | Subarctic hillside plots | Dunne et al. (1976) |

The point-scale lag (O1–O5) is in the range of SHETRAN's `T(d)`
([section 3](#3-shetrans-td-against-the-observations)). Lag alone is not
enough, however. Damping and recession (O4, O7, O8), dependence on the
input rate (O4, O6) and early preferential flow (O9, O10) are robust
findings too.

At the scale of a SHETRAN element (hundreds of metres or more), depth and
flow paths vary within the element. That widens the distribution of travel
times beyond what a lysimeter sees (O12). This is an inference from the
basin-scale results, not a measurement; it argues for some dispersion even
where a point shows a sharp front.

## 2. Approaches in use

| Approach | Response to a pulse of input | Lag | Damping, night recession | Depends on input rate | Depends on the step | State per element | Used in | Evidence against observations |
|:---------|:-----------------------------|:----|:-------------------------|:----------------------|:--------------------|:------------------|:--------|:------------------------------|
| **Instant release** | Released in the same step | None | None | No | No | None | FSM with liquid water switched off: "rain and meltwater at the snow surface drain immediately to the base" (Essery 2015) | Released 0.5–4 h early at WFJ (O1); hourly NSE "strongly" lower (Wever et al. 2014) |
| **Bucket** (holding capacity) | Nothing until the holding capacity is full, then the excess leaves within the step (layer by layer in multi-layer models) | Seasonal onset only (filling) | None once the pack is ripe | No | Yes (one layer per step in multi-layer form) | Liquid water content | HBV (`whc`, fraction of SWE); FSM (`W_irr` = 0.03 of the pore volume); SNOWPACK; Crocus (Vionnet et al. 2012); SNOW-17 before routing (`PLWHC`); land surface models CLM, JULES, ISBA-ES, ECLand, VIC, CLASS, and Noah-MP above its bottom layer (section 2.1) | Wever et al. (2014): daily NSE ≈ Richards; hourly NSE 0.17 (WFJ) and 0.39 (CDP) against 0.49/0.47; 0–3 h early at WFJ; 20 % of seasonal runoff 4 days late |
| **Pure delay** `T(depth)` | A spike after `T` | `T(SD)` | None | No | Today `dt·⌈T/dt⌉`; none with F7 | Slug store / delay line | SHETRAN (`SMmod.f90:456-519`) | Lag of the right order (section 3); no damping, no recession, no rate dependence |
| **Linear reservoir** (`k`) | Exponential decay that peaks at once | No onset delay; diurnal phase lag `atan(ωk)/ω` < 6 h | Yes | No (unless `k` varies) | None with the analytical solution | 1 | Glacier runoff models: Baker et al. (1982); Hock & Noetzli (1997): `k` = 30 h for snow, 350 h for firn, 16 h for ice. Noah-MP, bottom snow layer only, after a bucket cascade: `k` = 5.6 h, explicit (section 2.1) | Storglaciären: "the timing and the amplitudes of diurnal discharge cycles could be well modelled", peaks underestimated. Here `k` lumps routing through the snow **and** over and through the glacier at catchment scale; it is not percolation through the pack alone |
| **Nonlinear reservoir** (Darcy, bulk) | Outflow `M_r = K_sat·S*³` of the liquid water above capillary retention | Small | Yes; outflow continues after melt stops | Yes (a wetter pack drains faster) | Needs an implicit or sub-stepped solution | 1 (liquid content) | UEB: `K_sat` = 20 m/h, `L_c` = 0.05 (Tarboton & Luce 1996, eqs. 47–48) | `K_sat` fitted to the mean of eight CSSL melt lysimeters |
| **Lag + attenuation** (empirical) | Delay, then nonlinear storage | `L = 5.33·[1 − exp(−0.03·(Δt/6)·W_i/E)]` h | `R₁ = 1/(1 + 5·exp(−500·E_ls/W_is^1.3))` per hour, `O = (S + E_l)·R₁` | Yes, both lag and storage | Lag uses the 6 h input step; the attenuation is "always" computed hourly | Lag array + storage `S` | SNOW-17 (Anderson 2006, eqs. 21–24), from USACE / Snow Investigations (1955) data | Fitted to CSSL lysimeter outflow; "reasonably mimic this variable response" from early to late in the melt season |
| **Kinematic wave** (gravity flow) | A wave with a sharp front and a drainage tail; speed `c = 3·K_sat^⅓·q^⅔/φ_e` (computed here from `q = K_sat·S*³`, `θ = φ_e·S*`) | `d/c`, shorter at higher flux | Yes (drainage tail) | Yes, `c ∝ q^⅔` | Depends on the solver | Flux or saturation profile | Colbeck (1972); Dunne et al. (1976); SUMMA, discretised as `q = k_snow·S_e³` per layer and solved implicitly (section 2.1) | Peaks well predicted, lag slightly overestimated (O14); fronts more diffuse than the theory (O11) |
| **Richards equation** (layered) | A wave with capillary diffusion, layer effects and ponding | Emerges from the solution | Yes | Yes | Internal adaptive step | Water content per layer | SNOWPACK (Wever et al. 2014); Crocus (D'Amboise et al. 2017); research SHE snow model (Morris 1983) | Best hourly agreement: NSE 0.49 (WFJ), 0.47 (CDP); timing within 0–1 h. Costs 1.5–2 × the bucket |
| **Dual domain** (preferential + matrix flow) | A fast early fraction, then the matrix wave | Yes | Yes | Yes | Internal | Two domains per layer | SNOWPACK (Würzer et al. 2017) | Better onset of runoff, mainly for cold packs (O10) |

Among the sources read, the schemes with good hourly timing against
lysimeter data (SNOW-17, Richards) all have both a lag and an attenuation.
Single linear reservoirs appear in glacier models, at catchment scale,
where they lump several flow paths. In snow models a linear reservoir
appears only as the last stage of Noah-MP's bucket cascade. No model other
than SHETRAN was found that uses a pure delay without attenuation;
SNOW-17's lag comes with a storage.

### 2.1 Land surface models

Read from the current source code or the model documentation (see Status).
"Within the step" means water can pass through all layers in a single step.
"One layer per step" means each layer's outflow is computed from its
start-of-step content, so water moves down at most one layer per step.

| Model | Snow layers | Holding capacity | Movement between layers | Release at the base | Travel time through the pack | Source |
|:------|:------------|:-----------------|:------------------------|:--------------------|:-----------------------------|:-------|
| **Noah-MP** v5 | ≤ 3 | `SSI` = 0.03 of the effective porosity; liquid mass fraction ≤ `SNLIQMAXFRAC` = 0.4 | Bucket, within the step | Bottom layer: excess above capacity released at `SNOW_RET_FAC·Δt·excess` per step, `SNOW_RET_FAC` = 5·10⁻⁵ s⁻¹, i.e. a linear reservoir with `k` = 2·10⁴ s = 5.6 h. Water above the full porosity is released at once | None above the bottom layer. Fixed 5.6 h exponential storage at the base, independent of depth and input | `SnowpackHydrologyMod.F90`; `NoahmpTable.TBL` |
| **CLM5** (CTSM) | ≤ 12 | `S_r` = 0.033 of the effective porosity; no flow if the effective porosity of either layer is < 0.05 | Bucket, **one layer per step**; limited by the pore space of the layer below | Bucket excess of the bottom layer | None by design; the numerical delay is about (number of layers) × `Δt` | `SnowHydrologyMod.F90` (`BulkFlux_SnowPercolation`); CLM5 technical note, eqs. 2.8.18–2.8.21 |
| **JULES** | 0 or `nsmax` | Multi-layer: `snowliqcap` = 0.05 (default). The namelist documentation defines it as a fraction of the snow mass, Best et al. (2011) as a fraction of `ρ_w·d_k`. Zero-layer: none | Multi-layer: "excess water is passed to the layer below"; zero-layer: "Melt water drains immediately" | Bucket excess | None | Best et al. (2011), sect. 2.3; JULES namelist documentation |
| **ISBA-ES** (SURFEX) | 3 (original), 12 (Decharme et al. 2016) | 3–10 % of the snow mass, falling with density (Anderson 1976) | "Succession of bucket-type reservoirs" | Bucket excess | None | Decharme et al. (2016), sect. 2.2; Boone & Etchevers (2001) |
| **ECLand** (ECMWF IFS, since CY48R1) | ≤ 5 | `S_lc = S·[0.03 + 0.07·max(0, 200 − ρ_sn)/200]`, i.e. 3–10 % of the layer mass (Anderson 1976) | Bucket: "Any excess of water above this threshold is transferred to the ith+1 layer" | `R_sn = c_sn·M_sn` (`c_sn` = snow cover fraction): water not retained leaves the pack | None | IFS CY49R1 Part IV, eqs. 8.37–8.39; Arduini et al. (2019) |
| **VIC** 5 | 2 (surface + pack) | `SNOW_LIQUID_WATER_CAPACITY` = 0.035 of each layer's SWE | Bucket, within the step: surface excess goes to the pack, the pack refreezes against its cold content, then drains its excess | Bucket excess | None | `snow_melt.c`; `initialize_parameters.c`; Andreadis et al. (2009) |
| **CLASS** (CLASSIC) | 1 | `WSNCAP` = 0.04 of the snow mass | – | Retained water first ripens (refreezes into) cold snow; the excess leaves as `ROFN` in the step | None | `snowInfiltrateRipen.f90`; `model_parameters.json` |
| **SUMMA** | Multi-layer | Residual `Fcapil` = 0.06 of the pore space (reduced at high density) | Gravity drainage `q = k_snow·S_e^mw_exp` at each layer base, `mw_exp` = 3; `k_snow` = 0.015 m/s in the parameter file read (range 0.005–0.05; the code comment gives 0.0055 m/s ≈ 20 m/h "from UEB"); solved implicitly with the coupled state | Flux of the bottom layer | Emerges from the solution, shorter at higher flux (discretised kinematic wave) | `snowLiqFlux.f90`; Clark et al. (2015) |

Findings:

* **No pure delay, and only one linear reservoir.** Six of the eight
  models are bucket schemes without a travel time. The CLM code says why:
  "The general expression for water flow is 'K * ss**3', however, no
  effective parameterization for 'K'. Thus, a very simple consideration
  (not physically based) is introduced: when the liquid water of layer
  exceeds the layer's holding capacity, the excess meltwater adds to the
  underlying neighbor layer." The SNOWPACK comparison (Wever et al. 2014)
  shows what this costs at the hourly scale: about the same daily runoff,
  but outflow that is too early by hours.
* **Noah-MP's reservoir is a late addition.** It was added on 2020-05-13
  (commit `f49b54c`, "add snow retention for lowest snow layer"), with the
  `SNOW_RET_FAC` table entry in the same change. Noah-MP 5.0 and later
  carry it. The commit gives no reference, and no publication was found
  that derives or evaluates the 5.6 h value. Two properties of the
  implementation:
  * it is explicit: per step it releases the fraction `SNOW_RET_FAC·Δt`
    rather than `1 − exp(−Δt/k)`, which is 9 % too much at `Δt` = 1 h
    (0.18 against 0.165), and more than the whole excess once
    `Δt` > 5.6 h;
  * `k` is fixed, so a 0.1 m and a 3 m pack drain alike.

  The release only adds attenuation at the base; the delay through the
  pack is still zero.
* **The travel time in CLM depends on the numerics.** Because each layer
  drains its start-of-step content, water needs one step per layer, so the
  delay scales with `Δt` and the number of layers. This is the same class of
  defect as SHETRAN's issue 5. In Noah-MP, VIC and CLASS the bucket excess
  passes through within the step. For JULES, ISBA-ES and ECLand the order
  within the step was not checked.
* **SUMMA is the only one close to the physics.** Its per-layer
  `q = k·S_e³` is Colbeck's gravity flow, which UEB applies in bulk.
  Implicit integration over thin layers makes it a discretised kinematic
  wave, with a travel time that depends on flux and some numerical
  dispersion.
* **Why the land surface models get away with it.** They are built and
  evaluated for snow mass, snow depth, the surface energy balance and
  daily-to-monthly runoff. A delay of a few hours in the meltwater hardly
  affects those targets. JULES's zero-layer scheme, which lets melt drain
  at once and stores no liquid water, "tends to melt snow too rapidly",
  partly for that reason (Best et al. 2011). Retention and refreezing
  matter for mass; the routing timing does not, at those scales.
* **For SHETRAN** the relevant scales are hourly discharge and steps below
  1 h, so the land surface model practice is no argument against routing.
  It is an argument for adding retention: all eight models hold liquid
  water, 3–10 % of the snow mass or pore volume (JULES in multi-layer mode).
  SHETRAN holds none
  ([section 5](#5-implications-for-the-proposal)).

## 3. SHETRAN's `T(d)` against the observations

Computed here from `SMmod.f90:483` (`d` = pack depth in m, not SWE):

| `d` (m) | `T` (h) | Mean speed `d/T` (m/h) |
|--------:|--------:|-----------------------:|
| 0.2 | 0.32 | 0.63 |
| 0.5 | 0.90 | 0.56 |
| 1 | 2.17 | 0.46 |
| 2 | 5.84 | 0.34 |
| 3 | 10.99 | 0.27 |
| 5 | 25.8 | 0.19 |

For comparison:

* **Kinematic wave**, computed here with `K_sat` = 20 m/h (UEB) and
  `φ_e` = 0.5. These are illustrative values; `K_sat` varies widely with
  grain size and density.

  | Input `q` (mm/h) | 1 | 2 | 5 | 10 |
  |:-----------------|--:|--:|--:|---:|
  | Speed (m/h) | 0.16 | 0.26 | 0.48 | 0.76 |
  | Time through 1 m (h) | 6.1 | 3.9 | 2.1 | 1.3 |

* **SNOW-17 lag**, computed here for `W_i` = 500 mm SWE (≈ 1.3–1.7 m of
  snow at a density of 0.3–0.4): 5.1 h for 5 mm of excess water per 6 h,
  and 2.1 h for 30 mm.
* **Observed**: 0.5–4 h at WFJ (O1), 3–4 h for a moderately deep pack (O2),
  and 0.1–0.3 m/h in firn (O5).

`T(d)` lies within the observed range for moderate inputs. The data do not
support three of its properties:

* it does not depend on the input rate (O4, O6), so it is too slow for
  intense rain on snow and too fast for weak melt;
* its speed falls with depth, from 0.63 to 0.19 m/h. Under kinematic theory
  the speed depends on flux and snow properties, not on depth, so a
  quadratic `T(d)` can only be a fit. Its basis is unknown (see Status);
* it has no attenuation.

## 4. Pure delay against linear reservoir

Response to a sinusoidal diurnal input (`ω = 2π/24 h⁻¹`), computed here.
The reservoir uses `k = T`. Its phase lag is `atan(ωk)/ω` and its amplitude
ratio is `1/√(1 + (ωk)²)`.

| `d` (m) | `T` (h) | Delay: phase lag (h) | Delay: amplitude | Reservoir: phase lag (h) | Reservoir: amplitude |
|--------:|--------:|---------------------:|-----------------:|-------------------------:|---------------------:|
| 0.2 | 0.32 | 0.32 | 1 | 0.31 | 1.00 |
| 0.5 | 0.90 | 0.90 | 1 | 0.88 | 0.97 |
| 1 | 2.17 | 2.17 | 1 | 1.98 | 0.87 |
| 2 | 5.84 | 5.84 | 1 | 3.79 | 0.55 |
| 3 | 10.99 | 10.99 | 1 | 4.72 | 0.33 |
| 5 | 25.8 | 25.8 (1.8 in phase) | 1 | 5.44 | 0.15 |

| Property | Pure delay (F7) | Linear reservoir, `k = T` (F7b) | Observed |
|:---------|:----------------|:--------------------------------|:---------|
| Response to the first melt | Nothing until `T`, then everything | Starts at once | A wetting front plus an early preferential fraction (O9) |
| Diurnal phase lag | `T` (unbounded) | < 6 h; ≈ `T` only while `ωT` ≪ 1 | 0.5–5 h (O1–O3) |
| Diurnal damping | None | Strong for `T` > 3 h | Present, grows with depth (O4) |
| Night recession | None: the wave is shifted, not smoothed | Exponential | Present (O8) |
| Rain-on-snow event | The input pattern shifted by `T` | Peak cut and smeared over about `k` | Faster and less damped than melt (O6) |
| Mean residence time | `T` | `T` | – |
| Dependence on the input rate | None | None | Strong (O4, O6) |
| Independent of the step | Yes, to within `Δτ` | Yes (analytical solution) | – |
| State, hotstart, memory | `NB` bins per element (400 × 8 bytes); hotstart format change | 1 value per element; minimal hotstart change | – |
| Water in transit (F4) | Sum of the bins | The storage | – |

For shallow packs, which include all SHETRAN examples with snow, both
schemes give practically the same diurnal response. Each is closer to the
observations than the current store, whose delay is `dt·⌈T/dt⌉` (issue 5).
For deep packs, each gets one half right: the delay keeps the amplitude and
loses the damping; the reservoir damps and caps the lag. Neither has the
dependence on the input rate.

## 5. Implications for the proposal

D3 is better asked as "which travel-time distribution, and on what?" than
as "delay line or reservoir?". The delay line in F7 stores water on a
binned absolute time axis. At input time it can distribute each step's
water over the bins according to **any** kernel with mean `T(SD)`, not only
the box `[t₀ + T, t₁ + T]`.

| Option | Kernel | Cost on top of F7 | New parameters | Result change against F7 |
|:-------|:-------|:------------------|:---------------|:-------------------------|
| A: F7 as proposed | Box (pure delay) | – | – | – |
| **B: lag + reservoir** (recommended) | Lag `(1−f)·T` from the delay line, then a linear reservoir with `k = f·T` (analytical solution) | One extra state per element; hotstart adds one value | `f` ∈ [0, 1]; `f` = 0 is option A | None at `f` = 0 |
| C: gamma kernel (Nash cascade) | Gamma distribution with mean `T` and `n` stages, spread into the bins at input time | Incomplete-gamma per step and element. The tail beyond the 40 h window goes into the last bin | `n` | None for `n` → ∞ |
| D: rate-dependent `T` | `T(SD, q)`, e.g. kinematic (`∝ q^−⅔`) or SNOW-17-like | Small | Formula and coefficients | All snow models |
| F7b: single reservoir | Exponential with `k = T` | Smallest | – | All snow models; strong damping for deep packs |

Why B:

* **It matches the empirical standard.** SNOW-17 has the same structure, a
  lag followed by a storage.
* **It reduces exactly to F7.** With `f` = 0 nothing changes, so F7 can be
  built and tested first and `f` added afterwards.
* **It does not truncate the tail.** The storage holds the exponential
  tail, so nothing has to go into the last bin, unlike C.
* **It stays independent of the step and conserves mass.** Water in
  transit is the sum of the bins plus the storage (F4).
* **The pack must be emptied at melt-out (F5).** When `SD` reaches 0, both
  the bins and the storage must be released.

Open points:

* **No data to fit `f` or a rate dependence.** None of the SHETRAN examples
  has lysimeter outflow. The hourly lysimeter records used by Wever et al.
  (2014) at Col de Porte and Weissfluhjoch would be the natural test cases.
  Their availability was not checked. Until such data are used, `f` = 0 is
  the only choice that does not change results.
* **Rate dependence (option D)** is the largest gap against the
  observations (O4, O6). It changes every snow model, so it belongs with
  the snow-physics review (stage 4, D10), together with a check of where
  `T(d)` comes from.
* **Preferential flow** (O9, O10) moves about 5 % of the seasonal runoff
  early. It needs a second domain and is out of scope for a conceptual
  snow routine.
* **Liquid-water holding capacity and refreezing.** All melt and rain on
  snow enters the slug store at once (`SMmod.f90:472-477`). There is no
  retention in a cold or unripe pack (bucket, O9). This is a separate
  physics question from the routing. It is the one point on which every
  model reviewed agrees: all of them retain 3–10 % liquid water, and
  JULES, ISBA-ES, VIC and CLASS are documented to refreeze it
  ([section 2.1](#21-land-surface-models)). Retention would delay the first
  outflow of the season until the pack is ripe, and refreezing would change
  the snow mass. Both are stage-4 material.

## References

* Anderson, E. A. (1976). *A point energy and mass balance model of a snow
  cover*. NOAA Technical Report NWS 19. (Source of the 3–10 % holding
  capacity in ISBA-ES and ECLand, and of `S_r` in CLM; not read.)
* Anderson, E. A. (2006). *Snow Accumulation and Ablation Model – SNOW-17*.
  NOAA National Weather Service, Hydrology Laboratory.
  <https://www.weather.gov/media/owp/oh/hrl/docs/22snow17.pdf>
* Andreadis, K. M., Storck, P., Lettenmaier, D. P. (2009). Modeling snow
  accumulation and ablation processes in forested environments. *Water
  Resour. Res.* 45, W05429. doi:10.1029/2008WR007042
* Arduini, G., et al. (2019). Impact of a multi-layer snow scheme on
  near-surface weather forecasts. *J. Adv. Model. Earth Syst.* 11,
  4687–4710. (Not read; scheme taken from the IFS documentation.)
* Baker, D., Escher-Vetter, H., Moser, H., Oerter, H., Reinwarth, O. (1982).
  A glacier discharge model based on results from field studies of energy
  balance, water storage and flow. IAHS Publ. 138, 101–112. (Cited by Hock
  & Noetzli 1997 and Jansson et al. 2003; not read.)
* Best, M. J., et al. (2011). The Joint UK Land Environment Simulator
  (JULES), model description – Part 1: Energy and water fluxes. *Geosci.
  Model Dev.* 4, 677–699. doi:10.5194/gmd-4-677-2011
* Boone, A., Etchevers, P. (2001). An intercomparison of three snow schemes
  of varying complexity coupled to the same land surface model: local-scale
  evaluation at an alpine site. *J. Hydrometeorol.* 2, 374–394. (Not read.)
* Clark, M. P., et al. (2015). A unified approach for process-based
  hydrologic modeling: 2. Model implementation and case studies. *Water
  Resour. Res.* 51, 2515–2542. doi:10.1002/2015WR017200 (Not read; SUMMA
  read from source.)
* Colbeck, S. C. (1972). A theory of water percolation in snow. *J.
  Glaciol.* 11(63), 369–385. doi:10.3189/S0022143000022346
* Colbeck, S. C. (1974). The capillary effects on water percolation in
  homogeneous snow. *J. Glaciol.* 13(67), 85–97.
  doi:10.3189/S002214300002339X
* D'Amboise, C. J. L., Müller, K., Oxarango, L., Morin, S., Schuler, T. V.
  (2017). Implementation of a physically based water percolation routine in
  the Crocus/SURFEX (V7.3) snowpack model. *Geosci. Model Dev.* 10, 3547–3566.
  doi:10.5194/gmd-10-3547-2017
* Decharme, B., Brun, E., Boone, A., Delire, C., Le Moigne, P., Morin, S.
  (2016). Impacts of snow and organic soils parameterization on northern
  Eurasian soil temperature profiles simulated by the ISBA land surface
  model. *The Cryosphere* 10, 853–877. doi:10.5194/tc-10-853-2016
* Dunne, T., Price, A. G., Colbeck, S. C. (1976). The generation of runoff
  from subarctic snowpacks. *Water Resour. Res.* 12(4), 677–685.
  doi:10.1029/WR012i004p00677
* ECMWF (2024). *IFS Documentation CY49R1 – Part IV: Physical Processes*,
  chapter 8. <https://www.ecmwf.int/sites/default/files/elibrary/112024/81626-ifs-documentation-cy49r1-part-iv-physical-processes.pdf>
* Essery, R. (2015). A factorial snowpack model (FSM 1.0). *Geosci. Model
  Dev.* 8, 3867–3876. doi:10.5194/gmd-8-3867-2015
* He, C., et al. (2023). Modernizing the open-source community Noah with
  multi-parameterization options (Noah-MP) land surface model (version 5.0)
  with enhanced modularity, interoperability, and applicability. *Geosci.
  Model Dev.* 16, 5131–5151. doi:10.5194/gmd-16-5131-2023
* Hock, R., Noetzli, C. (1997). Areal melt and discharge modelling of
  Storglaciären, Sweden. *Ann. Glaciol.* 24, 211–216.
  doi:10.3189/S0260305500012192
* Jansson, P., Hock, R., Schneider, T. (2003). The concept of glacier
  storage: a review. *J. Hydrol.* 282, 116–129.
  doi:10.1016/S0022-1694(03)00258-0
* Lawrence, D. M., et al. (2019). The Community Land Model Version 5:
  description of new features, benchmarking, and impact of forcing
  uncertainty. *J. Adv. Model. Earth Syst.* 11, 4245–4287.
  doi:10.1029/2018MS001583
* Lundquist, J. D., Dettinger, M. D. (2005). How snowpack heterogeneity
  affects diurnal streamflow timing. *Water Resour. Res.* 41.
  doi:10.1029/2004WR003649
* Lundquist, J. D., Dettinger, M. D., Cayan, D. R. (2005). Snow-fed
  streamflow timing at different basin scales: case study of the Tuolumne
  River above Hetch Hetchy, Yosemite, California. *Water Resour. Res.* 41.
* Morris, E. M. (1983). Modelling the flow of mass and energy within a
  snowpack for hydrological forecasting. *Ann. Glaciol.* 4, 198–203.
  doi:10.3189/S0260305500005474
* Morris, E. M., Godfrey, J. (1979). The European Hydrological System snow
  routine. In: *Proceedings, Modeling of Snow Cover Runoff*, CRREL, Hanover,
  NH, 269–278. (Not accessed.)
* Niu, G.-Y., et al. (2011). The community Noah land surface model with
  multiparameterization options (Noah-MP): 1. Model description and
  evaluation with local-scale measurements. *J. Geophys. Res.* 116, D12109.
  doi:10.1029/2010JD015139
* Singh, P., Huebl, H., Weinmeister, H. W. (2000). Use of the recession
  characteristics of snowmelt hydrographs in the assessment of snow water
  storage in a basin. *Hydrol. Process.* 14(1), 91–101. (Via Jansson et al.
  2003.)
* Singh, P., Spitzbart, G., Hübl, H., Weinmeister, H. W. (1997).
  Hydrological response of snowpack under rain-on-snow events: a field
  study. *J. Hydrol.* 202, 1–20. (Via Jansson et al. 2003.)
* Tarboton, D. G., Luce, C. H. (1996). *Utah Energy Balance Snow
  Accumulation and Melt Model (UEB)*. Utah Water Research Laboratory and
  USDA Forest Service Intermountain Research Station.
  <https://hydrology.usu.edu/dtarb/snow/snowrep.pdf>
* US Army Corps of Engineers (1998, 31 March). *Runoff from Snowmelt*, EM
  1110-2-1406, chapter 7. (Search excerpt only.)
* Vionnet, V., et al. (2012). The detailed snowpack scheme Crocus and its
  implementation in SURFEX v7.2. *Geosci. Model Dev.* 5, 773–791.
  doi:10.5194/gmd-5-773-2012 (Bucket scheme as described by D'Amboise et
  al. 2017; not read.)
* Wever, N., Fierz, C., Mitterer, C., Hirashima, H., Lehning, M. (2014).
  Solving Richards Equation for snow improves snowpack meltwater runoff
  estimations in detailed multi-layer snowpack model. *The Cryosphere* 8,
  257–274. doi:10.5194/tc-8-257-2014
* Wflow.jl documentation, HBV snow model (`whc`, `cfr`).
  <https://deltares.github.io/Wflow.jl/>
* Würzer, S., Wever, N., Juras, R., Lehning, M., Jonas, T. (2017). Modelling
  liquid water transport in snow under rain-on-snow conditions –
  considering preferential flow. *Hydrol. Earth Syst. Sci.* 21, 1741–1756.
  doi:10.5194/hess-21-1741-2017

Model source code and documentation (read in December 2026):

* Noah-MP: <https://github.com/NCAR/noahmp>, `src/SnowpackHydrologyMod.F90`,
  `parameters/NoahmpTable.TBL`; commit `f49b54c` (2020-05-13).
* CLM/CTSM: <https://github.com/ESCOMP/CTSM>,
  `src/biogeophys/SnowHydrologyMod.F90`; CLM5 technical note, Snow
  Hydrology: <https://escomp.github.io/CTSM/release-clm5.0/tech_note/Snow_Hydrology/CLM50_Tech_Note_Snow_Hydrology.html>
* VIC: <https://github.com/UW-Hydro/VIC>, `vic/vic_run/src/snow_melt.c`,
  `vic/drivers/shared_all/src/initialize_parameters.c`.
* SUMMA: <https://github.com/CH-Earth/summa>,
  `build/source/engine/snowLiqFlux.f90`;
  `test_ngen/gauge_01073000/settings/SUMMA/localParamInfo.txt`.
* CLASSIC: <https://gitlab.com/cccma/classic>,
  `src/base/snowInfiltrateRipen.f90`, `configurationFiles/model_parameters.json`.
* JULES namelist `jules_snow` (`snowliqcap`):
  <https://jules-lsm.github.io/vn7.7/namelists/jules_snow.nml.html>
