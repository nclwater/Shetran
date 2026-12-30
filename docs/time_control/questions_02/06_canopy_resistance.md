# Question 6: Canopy resistance from a table on saturated soil

> *"if the canopy resistance is taken from a table (MODE 2), Equation 3.5 is used with the last value of the table.": should it be taken from the last
> value in the table? What is the original intention? Create a proposal of how it should be.*

## Answer

* **Yes, the last value is right**, and it was intended. The user manual says at `ET16`: if the tension is "zero or positive, RC takes the default value of
  RCF". The table is ordered from dry to wet, so the last value is the resistance of a plant with enough water.
* **The odd one is MODE 1:** there, the resistance drops from RC to 0 at ψ = 0, so transpiration *jumps up* to the potential rate when the soil becomes
  saturated. MODE 3 uses AE/PE = 1.
* **What is really missing** in all three modes is the lack of oxygen in wet soil. The theory manual shows it (anaerobiosis point), the code does not have it.
* **Proposal:** keep MODE 2 as it is, check the table, and add an optional reduction near saturation for all modes.

| Mode | ψ < 0 | ψ ≥ 0 | Continuous at 0? |
|:-----|:------|:------|:--|
| 1 | Penman–Monteith with constant RC | Potential rate (RC = 0) | **No** |
| 2 | Penman–Monteith with RC(ψ) | RC = last value | Yes, if the table ends at 0 |
| 3 | PE × f(ψ) | PE | Yes, if the last f is 1 |

## Impact

No example uses MODE 2. Test: `Slapton` changed to MODE 2, resistance from 5000 s/m (dry) to 70 s/m (wet).

| [mm] | Transpiration | Soil evaporation | Discharge |
|:-----|---:|---:|---:|
| MODE 2 as now | 7.360 | 33.339 | 189.889 |
| MODE 2 with the potential rate at ψ ≥ 0 | 7.363 | 33.341 | 189.876 |

The choice hardly matters here (0.04 % of the transpiration), because the root zone is rarely saturated. It would matter in bogs and riparian zones.

## Proposal

| Step | Content | Results change? |
|:-----|:--------|:--|
| 1 | Manual: say that the last row is the value for wet soil and should be at ψ = 0 | No |
| 2 | Check in `INET`: ψ of the table increasing (else error); last row below 0 or RCF not smallest there: warning | No |
| 3 | Optional record `:ET15a` per vegetation type: ψ₁ and ψ₂. Uptake falls linearly from full at ψ₂ to 0 at ψ₁ (wetter). Missing = no reduction | Only if used |
| 4 | MODE 1: use RC also at ψ ≥ 0, with the same record as switch | Only if used |

Typical values for ψ₁ and ψ₂: −0.10 and −0.25 m (Feddes [1]); not for wetland plants and rice.

**Test:** one column with the water table at the surface. The transpiration must be 0 with the record, and as now without it.

## Sources

1. [EGU24-15054, thresholds of the Feddes function](https://meetingorganizer.copernicus.org/EGU24/EGU24-15054.html). Similar in
   [SWAP](https://swap.wur.nl/manual/03_evapotranspiration_and_rainfall_interception.html)
