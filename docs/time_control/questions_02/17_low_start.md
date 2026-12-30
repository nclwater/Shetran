# Question 17: Start with a short step instead of the soft start

> *03_soft_start: as a possible option, how would it behave starting at a low time step instead? Would that work in comparison to a soft start?*

## Answer

* **It works, but is slightly worse where it matters.** In `Slapton`, the error is 0.0085 instead of 0.0049, and the highest peak is 6 % too high instead of
  0.3 % too low. Without any start control it is 28 % too high.
* **In the other four models there is no difference** between all variants.
* **It saves 60 to 80 steps per run**, 9 % in `Slapton` and below 1 % in runs of a year.
* **How short the first step is does not matter** (1/32 to 1/1024 of `TMAX`). The growth afterwards is what matters.
* **Recommendation: no change now.** With an error control, a short first step is the right solution ([question 3](../questions_01/03_soft_start.md)).

## Test

First step `TMAX`/2^k, then it doubles when the current rules allow it. Reference: 1/16 of the step.

| | Steps | 1−NSE | Highest peak |
|:--|---:|---:|---:|
| **`Slapton`** | | | |
| Soft start (now) | 807 | **0.0049** | −0.3 % |
| No start control | 737 | 0.133 | **+27.8 %** |
| Start at 1/8 | 734 | 0.019 | +6.5 % |
| Start at 1/32 | 735 | 0.0086 | +6.5 % |
| Start at 1/1024 | 746 | 0.0085 | +6.4 % |
| Start at 1/32, slow growth in the first 100 steps | 742 | 0.0074 | +6.7 % |
| **`change-cm-history`** | | | |
| Soft start (now) | 537 | 0.0018 | +4.6 % |
| Start at 1/8 to 1/1024 | 495 to 510 | 0.0019 | +4.6 % |
| **`Cobres`, `dunsop`, `Aire_at_Kildwick_Bridge-simple`** | | | |
| Soft start → start at 1/32 | 2152 → 2077, 1702 → 1644, 9370 → 9295 | Same | Same |

## Why it is not as good

| | Soft start | Short first step |
|:--|:--|:--|
| First step | 5 % of `TMAX` | Free |
| Growth | 3 % per step, so it doubles after about 23 steps | Doubles after 1 to 15 steps |
| Reacts to the model | No | Yes, but only to the values the control looks at |

The control looks at the level in the **channels** and at the iterations. In `Slapton`, the water runs off the **slopes**, which it does not see. So the
step grows back too early.

## If you want it anyway

* Start at `TMAX`/32 and add the change of the water depth on **land** to the values that allow doubling. About 15 lines. Not tested.
* `BSOFT` = T could then mean this, but results of all models would change slightly.

## To decide

Keep the soft start until the error control exists? **Recommended.**
