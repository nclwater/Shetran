# Question 6: Results depend on the compiler

> *"results depends on the compiler": isn't the strict math mode supposed to be "fixing" that? Any way to deal with that? How big is the error in
> balance and flow?*

## Answer

* **Strict mode does not fix it.** It controls what a compiler does with *our* expressions. The differences come from the **mathematical functions**
  (`exp`, `log`, `log10`, `pow`), which each compiler takes from its own library: glibc for gfortran, `libimf` for ifx. They differ in the last digit.
* **It can be fixed.** With the same functions for both compilers, gfortran and ifx gave bit-identical results in eight of nine models, including the
  sensitive `reservoir-ZQmodule-example`. The ninth differed only in contaminants, because of a small defect that is now explained ([document
  9](09_slapton_contaminants.md)).
* **The error is small.** Nine of ten models differ by at most 10⁻⁵ of the largest flow. The exception is `reservoir-ZQmodule-example`: 0.14 mm of 14
  406 mm in the balance at the end and NSE 0.99973. Its error from the length of the step is ten times larger.

## How big is the difference?

gfortran against ifx, Release builds of the current code:

| Model | Steps gfortran / ifx | 1−NSE of discharge | Largest difference of flow [m³/s] | Largest flow [m³/s] | Volume | Balance, largest difference at the end [mm] |
|:------|:--|---:|---:|---:|---:|---:|
| `Cobres`, `Slapton`, `dunsop`, `Aire_at_Kildwick_Bridge-simple`, `change-cm-history`, `change-zq-interpolation` | same | 0 | 0 | – | 0 | 0 |
| `foston100m` | same | 2·10⁻¹³ | 0.00003 | 84 | < 10⁻⁶ % | 0 |
| `38014-100m-SurfaceErrors` | same | 5·10⁻¹¹ | 0.00002 | 2.8 | < 10⁻⁴ % | 0 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | same | 2·10⁻¹³ | 0.00008 | 50 | < 10⁻⁵ % | 0 |
| **`reservoir-ZQmodule-example`** | 172099 / 172874 | 2.7·10⁻⁴ | 3.3 | 81 | −0.001 % | 0.14 (1.3 during the run) |

Discharge and balance are compared as printed. A 0 therefore means "equal in all printed digits". The HDF5 files of these models still differ
slightly. The largest difference in the depth of the water table is 10⁻⁴ m of 7.5 m (`change-zq-interpolation`).

**Comparison with the error of the time step.** For `reservoir-ZQmodule-example`, 1−NSE against fine steps is 2.7·10⁻³ with gfortran and 2.6·10⁻³ with
ifx. Both are equally wrong, and the compilers differ by a tenth of that. The compiler is not the main uncertainty in any model.

## Why is `reservoir-ZQmodule-example` different?

The other models absorb a difference in the last digit. This one amplifies it, because the solution contains **yes/no decisions**:

* a step doubles or not, or is repeated or not (1463 repeats);
* the sluice takes the discharge from a table row without interpolation;
* the column solver ends in a cycle between two rows of the soil table (see [question 2](02_iteration_limits.md)).

If a value is close to such a limit, the last digit decides. From then on the two runs have different steps, and the difference grows to the size of a
small step error. It does not grow further. The first visible difference (0.1 % of the largest flow) is after 7566 of 67920 h.

A smoother storage curve does not remove this. With the interpolation proposed in question 2, exchanging only the maths library still changes the
steps (161696 against 161632), with 1−NSE 9·10⁻⁵.

## What was tested

| Test | Result |
|:-----|:-------|
| ifx `-fp-model=precise` (as now) against `-fp-model=strict` | **Identical files** in all seven models tested, including `reservoir-ZQmodule-example` |
| gfortran with the maths library of ifx, against ifx | Identical in seven of ten models. In `Cobres`, sediment values differ by 10⁻¹⁶; in `Slapton` and `Aire…AllOptions` only contaminants differ |
| gfortran and ifx, both with **the same correctly rounded functions** | **Bit-identical** in eight of nine models. `Slapton` differs in contaminants only |
| gfortran `-O0` against `-O2`, with these functions (3 models) | Identical |
| gfortran with fused multiply-add (FMA), with these functions (3 models) | **Differs** (10⁻⁷ to 10⁻⁴) |
| The same with `-ffp-contract=off` | Identical again |

So there are two causes for the water flow: the maths functions, and FMA. A third one only concerns contaminants, see below. FMA is not used in the
normal Release build, but in `ReleaseNative` (`-march=native`, `-xHost`).

This corrects [`source_and_fix_compiler_differences.md`](../../problems/source_and_fix_compiler_differences.md): its main recommendation
(`-fp-model=strict`) has no effect here, and bit-identical results are possible, contrary to its last section.

**The remaining difference** in the contaminants (`Slapton`, `Slapton-3D-1year-nitrate`, `Aire…AllOptions`) is explained in [document
9](09_slapton_contaminants.md): the two compilers treat `SIGN(x, -0.0)` differently. It shows a small defect in `COLM`. With a fix of three lines, all
ten contaminant and nitrate models tested are bit-identical as well.

## Options

| Option | Effect | Cost |
|:-------|:-------|:-----|
| A. Accept and document | None | None. Compare compilers with tolerances (NSE, balance), not digit by digit |
| B. `-ffp-contract=off` (gfortran), `-no-fma` (ifx) also for `ReleaseNative` | `ReleaseNative` no longer adds a difference of its own | Small loss of speed in that build, not measured |
| C. **Own versions of `exp`, `log`, `log10` and `pow`** in the code, correctly rounded or at least the same source for all compilers | gfortran and ifx, probably also Windows, give the same results | One module and changes in all formulas. Run time must be measured |

For C, the test used functions calculated in quadruple precision. They prove the point but are far too slow for normal use (`Cobres` 7 → 35 s).
Published double precision versions with correct rounding are fast (e.g. the CORE-MATH project; its licence and its use from Fortran are not checked
here). An operator such as `a**b` with a real exponent must be replaced as well, because it calls `pow`.

Not useful: `strict` (no effect, prevents optimisation), and tolerances around every threshold (this only moves the limit where the last digit
decides).

## Recommendation

1. **A now.** The difference is far below the error of the time step.
2. **B now**, it is one line per compiler.
3. **C only if bit-identical results are a goal**, for example to use one set of reference results for both compilers and platforms. This would make
   testing much simpler, and is the main benefit.
4. Fix the choice of the flow direction in `COLM` in any case ([document 9](09_slapton_contaminants.md)). It is also a small error of the model.

## To decide

Are identical results across compilers a goal (C), or is agreement within tolerances enough (A)?
