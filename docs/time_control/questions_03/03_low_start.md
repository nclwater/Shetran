# Question 3: Short first step instead of the soft start

> *After "error controlled time step": check whether the soft start can be replaced by a "start by a low time step" version.*

## Answer

* **Yes, with the error control.** Start at `TMAX`/32 and let the error control lengthen the step. All four models tested are then at least as good as today.
* **Without the error control, no.** The result of [question 17 of the second series](../questions_02/17_low_start.md) is confirmed: `Slapton` gets worse.
* **Something is needed at the start.** With the error control but a full first step, the highest peak of `Slapton` is still 26 % too high. The first step has no previous step to estimate an error from.
* **It saves 18 to 74 steps per run**, and one input value (`BSOFT`) loses its meaning.

## Test

Error control with factor 1 ([document 1](01_error_control.md)). Cost: steps including repeats. Reference: 1/16 of the step.

| | Cost | 1−NSE | Highest peak |
|:--|---:|---:|---:|
| **`Slapton`** | | | |
| Today: soft start, no error control | 805 | 5.1·10⁻³ | −0.3 % |
| Start at 1/32, no error control | 735 | 8.7·10⁻³ | **+6.4 %** |
| Error control, soft start | 853 | 2.8·10⁻³ | 0.0 % |
| Error control, no start control | 807 | **0.125** | **+26.3 %** |
| Error control, start at 1/2 | 807 | 1.8·10⁻² | +3.0 % |
| Error control, start at 1/8 | 806 | 6.7·10⁻³ | +3.0 % |
| **Error control, start at 1/32** | **808** | **3.9·10⁻³** | +2.9 % |
| Error control, start at 1/256 or 1/1024 | 815, 825 | 3.9·10⁻³ | +2.9 % |
| **`change-cm-history`** | | | |
| Today | 537 | 1.7·10⁻³ | +4.3 % |
| Error control: soft start → 1/32 | 435 → 419 | 1.7·10⁻³, same | −2.1 %, same |
| Error control, no start control | 398 | 2.5·10⁻² | −2.1 % |
| **`Cobres`** | | | |
| Today | 2152 | 4.4·10⁻⁴ | −2.0 % |
| Error control: soft start → 1/32 | 2079 → 2005 | 2.4·10⁻⁴, same | −1.8 %, same |
| **`dunsop`** | | | |
| Today | 1702 | 2.7·10⁻³ | −2.0 % |
| Error control: soft start → 1/32 | 1743 → 1680 | 2.2·10⁻³, same | −1.6 %, same |

* **The only loss is the first peak in `Slapton`:** +2.9 % instead of −0.3 %. The run starts very wet, and the peak is the drainage of this start condition, not an event. 1−NSE is better than today.
* **The soft start would still be a little more accurate there** (2.8·10⁻³), because it keeps the steps short for a fixed time. It does this in every model, needed or not.
* **Shorter than 1/32 brings nothing.** The error arises when the step grows, not in the first step.
* With factor 0.5, the same picture: `Slapton` 1.7·10⁻³ with soft start, 2.7·10⁻³ with 1/32.

## Implementation

| # | Content |
|:--|:--------|
| 1 | Constant `START_LEVEL = 5`: first step `TMAX`/2⁵ |
| 2 | The first step has no error estimate, so it is accepted and does not count as "low". Doubling is possible from the second step on, after the 5 steps of waiting |
| 3 | `BSOFT` has no effect with the error control, with a message if it is T. Without the error control, it works as now |
| 4 | Hotstart: not a start in this sense. The run continues with the stored length and rates |

About 20 lines, in the same change as the error control.

## To decide

Should a hotstart **without** stored rates (old file) start at `TMAX`/32 too? Recommended: **yes**, the situation is the same.

## How it was tested

Prototype as in document 1, with mixed form in all runs. The values of `dunsop` differ from those in document 1 (1.9·10⁻³), because another reference was used. A hotstart with
error control was not tested.
