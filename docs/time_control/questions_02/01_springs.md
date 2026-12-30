# Question 1: Water of springs

> *"The water of a spring is taken out of the ground but not applied to the other element": shouldn't it be applied to the "current" surface element? If
> it isn't, add a config option where you can set it to applied (if it isn't there, it defaults to "water is lost" like now).*

## Answer

* **Implemented** as an option. Without it, results are unchanged (11 models compared, all output files identical).
* **The input already names the target**: the second element of `VS13a`. The theory manual intends the stream channel there. So the water goes to that
  element, not always to the current one. For the current element, give its own number.
* **Now, the water is lost**: it is removed from the ground and appears in no output.

## Input

One optional record after the last `VS13b`:

```
:VS13c  water of springs: 0 = lost (default), 1 = applied to the target element of VS13a
      1
```

* Several springs may have the same target. A target of 0 is outside the catchment: the water is lost, also with option 1.
* Other values, or a target outside the element numbers, stop the run with error 1077.

## What it does

| Target | Water arrives | Where |
|:-------|:--------------|:------|
| Channel link | In the same step | Source term of the channel (`run_sim.f90`) |
| Land | In the next step | Added to the net rainfall (`ETIN`), so it can infiltrate or run off |

The *volume* is handed over, not the rate, so a change of the step length loses nothing. It is stored in the hotstart file if the option is on.

## Test

`change-vs-spring-applied` and `change-vs-spring-lost` (`Cobres`, 480 h, five springs):

| [mm] | Lost | Applied |
|:-----|---:|---:|
| Discharge | 51.705 | 52.285 |
| Ground at the end | 1180.288 | 1180.338 |
| Channels at the end | 0.964 | 0.988 |

Restarts at 120 and 240 h give identical results (`check_hotstart.py -c springs`, gfortran and ifx).

## Open points

1. **The depth of the spring is not checked.** A source below the soil column has no effect, without a message, and reads outside the column.
   Recommended: fatal error. (Now documented in the setup manual.)
2. **Contaminants:** water on land arrives like rain, with the concentration of rain. Sediment: none.
3. The derivative in `VSSPR` lacks its main term ([question 11](../questions_01/11_column_flip_flop.md) of the first series).
4. The outflow is not limited by the water in the cell, see [question 15](15_over_extraction.md).
