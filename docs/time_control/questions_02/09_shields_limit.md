# Question 9: Limit of R* at 400

> *"R∗ is also limited to at most 400": Why is it limited to that in the code? Can the situation actually arise where it should be bigger?*

## Answer

* **Why:** the Shields curve is stored as five power laws. The last is 0.03 · R*^0.1 and was fitted for R* of 135 to 400. The curve itself becomes
  **constant** for coarse grains (about 0.055 to 0.06 [1]). The limit makes the program constant as well. So it is the right treatment, not a
  safeguard.
* **Yes, larger values occur**, with coarse sediment and high shear stress:

| Model | Largest R* | Share of the calls above 400 |
|:------|---:|---:|
| `Cobres` | 3884 | 4.7 % |
| `change-cm-history` (Aire) | 3626 | 11 % |

* **R* should not be larger in the formula.** Without the limit, the critical shear stress at R* = 3884 would be 26 % too high (0.0686 instead of 0.0546).

## Would a better constant matter?

At the limit, the curve is 0.0546. With 0.056 (+2.5 %) above 400:

| Model | Mean sediment | Highest value |
|:------|---:|---:|
| `Cobres` | 0.00 % | 0.00 % |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 0.00 % | +0.08 % |
| the same, fine fraction | +0.03 % | +0.18 % |

**No.** The uncertainty of the Shields curve itself is much larger [1].

## Recommendation

Leave the code. Change the text in the manuals from "is limited" to "is constant above R* = 400, as in the measured curve". No decision needed.

## Sources

1. [Shields formula](https://en.wikipedia.org/wiki/Shields_formula); [Buffington (2000)](https://www.fs.usda.gov/rm/boise/publications/watershed/rmrs_2000_buffingtonj001.pdf),
   a critical review of the curve
