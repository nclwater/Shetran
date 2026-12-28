# Check against the code

Reference: V4.7.5 on the branch `manual_to_typst`. Result: **agrees**, **differs** (with file and line), or **not found**.
"Box" means that the manual has a warning box. Doubts about the sources themselves are listed at the end.

## Theory manual

### Chapter 6, Snowmelt

| Item | Result | Evidence |
|:--|:--|:--|
| 6.1, 6.2 degree-day melt | **differs**, box | `SMmod.f90:346-347`: `USM = ddf*(TA - 2)*dtuz`, zero below 2 °C; report: 0 °C |

## Doubts and corrections in the sources

| Source | Place | Remark |
|:--|:--|:--|
| Water flow | 6.4.1 | Equation number 6.1 used twice; the second is now 6.2 |
| Water flow | 6.4.2 | "the temperature T, is not known" read as T_s, as in equations 6.5 and 6.6 |
| Water flow | 6.4.3 | Reference to "Eq. 7.13" read as 6.13 |
| Water flow | references | Anderson (1968): "431, 19-37" corrected to volume 4, number 1 |
