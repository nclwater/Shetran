# Question 7: Build with profile guided optimisation (PGO)

> *Extra build for Windows and Linux with profile guided optimisation using the "real models". Test whether it improves runtime.*

## Answer

* **Not worth a build type of its own.** Mean over seven real models: **2 % faster with gfortran, 1 % with ifx.** This is within the scatter of single runs (median 3 %).
* **The results stay the same** (see below), so nothing speaks against it except the effort.
* **Choosing the compiler brings more:** ifx `Release` is 8 % faster than gfortran `Release`.
* **Important side finding: `ReleaseNative` with ifx is broken**, because of an error of the compiler. `Slapton` and `change-cm-history` crash. One option corrects it. But the other models are on average
  10 % **slower** than with `Release`, and this stays so.
* **Windows could not be tested here.** ifx is the only compiler there, and ifx gains nothing on Linux. I found no documentation of this kind of PGO for ifx, see below.

## Run times

Median CPU time [s] of 3 runs (`foston100m`, `Slapton-3D…`: 2), each on its own core of a Ryzen 7 9700X, with other runs at the same time:

| Model | gfortran `Release` | + PGO | gfortran `ReleaseNative` | + PGO | ifx `Release` | + PGO | ifx `ReleaseNative` |
|:------|---:|---:|---:|---:|---:|---:|---:|
| `dunsop` | 33.0 | 32.4 | 33.6 | 33.6 | 32.2 | 32.2 | **28.6** |
| `reservoir-step1-standard` | 117.8 | 111.9 | 111.6 | 109.7 | 106.8 | 105.1 | **135.8** |
| `Aire…AllOptions-withdates` | 113.6 | 110.7 | 110.5 | 109.2 | 98.8 | 99.7 | 110.9 |
| `Slapton` | 6.0 | 5.8 | 5.5 | 5.6 | 6.0 | 6.0 | **crash** |
| `Cobres` | 3.8 | 3.8 | 4.0 | 3.8 | 3.0 | 2.9 | 3.5 |
| `foston100m` | 232.4 | 224.4 | – | – | 215.2 | 215.8 | – |
| `Slapton-3D-1year-nitrate` | 82.4 | 83.2 | – | – | 83.0 | 82.0 | – |
| **Mean change** | | **−2.2 %** | | **−1.4 %** | | **−0.8 %** | **+9.5 %** |

"Mean change": against the same build without PGO; last column against ifx `Release`.

* **Why so little?** PGO helps code with many branches and calls. SHETRAN spends its time in dense loops: in `dunsop`, the existing flame graph shows 74 % in the matrix solver of the surface water (`OCSIM`: `jematmul_mm`,
  `INVERTMAT`). The compiler already knows what to do there.
* **The training is not the problem:** `Cobres` and `Slapton` were in the training and gain no more than the others.

**Results:** the output tables of discharge, balance and sediment are identical with and without PGO, for both compilers. The only numeric difference is in gfortran `ReleaseNative`, in 8 of 8806 contaminant values
of `Aire…AllOptions`.

## How it works, if you want it anyway

Training (about 40 s per compiler): `Cobres`, `Slapton`, `change-cm-history`, `Aire_at_Kildwick_Bridge-simple`, `Slapton-1D-1year-nitrate`, `Cobres1D`, `zq-reversing-flow`. They cover water, sediment, contaminants, nitrate and ZQ.

| | gfortran, Linux | ifx 2025.2, Linux |
|:--|:--|:--|
| Build 1 | `-fprofile-generate -fprofile-update=single` | `-fprofile-instr-generate` |
| Training | Writes `.gcda` into the build directory | `LLVM_PROFILE_FILE`, then `llvm-profdata merge` (in the compiler directory `bin/compiler`) |
| Build 2 | `-fprofile-use -fprofile-correction`, same directory | `-fprofile-instr-use=shetran.profdata` |

* **ifx accepts these options, but I did not find them in the documentation of the Fortran compiler.** What Intel documents is
  [hardware profiles for the C++ compiler](https://www.intel.com/content/www/us/en/docs/dpcpp-cpp-compiler/developer-guide-reference/2026-2/hardware-profile-guided-optimization.html). So they can disappear with any version.
* **Effort:** build type `ReleasePGO` in CMake, `build.sh` and `build.bat`, two builds and a training for each release. About 150 lines.

## Why does `ReleaseNative` fail with ifx?

> *Why is ifx ReleaseNative failing? Can it be fixed?*

**It is an error of ifx 2025.2.1, not of SHETRAN. Yes, it can be fixed with one option.**

* **What happens:** the crash comes when the contaminants start (`INCM`). In `Slapton`, a simple copy loop (`FRmod.f90:4576`) writes outside of its array. In `change-cm-history`, it is `ALINTP`, called from the same routine.
* **Cause:** with `-O3` and optimisation over all files (`-ipo`, set by CMake for this build type), ifx may store an array with its dimensions swapped, if the loops then run faster. Here it swaps the access,
  but the memory does not fit to it.
* **Proof:** a program of 30 lines without any SHETRAN code, with the same kind of loop, crashes in the same way ("corrupted top size"):

| Options, test program | Result |
|:--|:--|
| `-O3 -ipo` | **Crash** |
| `-O3 -ipo -no-vec` | **Crash**, so it is not the vectorisation |
| `-O3 -ipo -qopt-mem-layout-trans=0` | **Crash** |
| `-O3 -ipo -qopt-mem-layout-trans=1` or `=2` | Correct |
| `-O3` without `-ipo`; `-O2 -ipo`; `-O2` | Correct |

* **It can be worse than a crash:** the same wrong access can hit valid memory and change other data without a message. In 70 examples, two crash, and all others end with the same exit code as `Release`.

**Three corrections, all tested.** Both models run to the end, with the same output as ifx `Release`:

| CPU time [s], best of 2 | `Release` | **A. `-O2 -xHost`** | B. `-O3 -xHost`, layout option 2 | C. `-O3 -xHost`, no `-ipo` |
|:--|---:|---:|---:|---:|
| `reservoir-step1-standard` | 103.0 | 132.1 | 131.3 | 128.9 |
| `Aire…AllOptions-withdates` | 85.2 | 94.5 | 93.2 | 112.6 |
| `dunsop` | 42.4 | 35.9 | 39.0 | 45.4 |
| `Slapton` | 6.4 | 7.7 | 7.5 | 7.7 |

* **The correction does not make it fast.** Only `dunsop` gains. A second series on a busier machine scattered more, but also showed no variant that is faster than `Release` in general. `-march=native` instead of
  `-xHost` was the slowest in all models. Measured on an AMD processor; on Intel processors, for which `-xHost` is made, it may be different.
* **Recommended: A**, `-O2` instead of `-O3` in `CMakeLists.txt:835`. It also avoids other errors of this optimisation level. On Windows, `/O3` in `:812` with `/Qipo` is probably affected too, but I could not test it.
* **Or remove the build type for ifx.** It has no advantage here, except in `dunsop`.
* **Report to Intel:** I found no report of exactly this error. Similar ones:
  [matmul/transpose in ifx 2026](https://community.intel.com/t5/Intel-Fortran-Compiler/ifx-2026-matmul-transpose-codegen-bug/m-p/1750845),
  [wrong results with -O2 in ifx 2025.2.0](https://community.intel.com/t5/Intel-Fortran-Compiler/Possible-IFX-2025-2-0-optimization-bug-O2-vs-O1/td-p/1749545). The test program is ready to be sent.
* gfortran `ReleaseNative` is not affected.

## What would make the program faster

| Measure | Expected |
|:--------|:---------|
| Error control ([document 1](01_error_control.md)) | Run time −5 % on average, −30 to −35 % in the reservoir models. With `TMAX` = 2 h, −29 % on average |
| Matrix products and inversions of the surface water solver (`OCSIM`) | 56 to 74 % of the time in `dunsop`, `foston100m` and `38014…` goes there (flame graphs of September). Not examined here |

## To decide

1. Drop the PGO build? Recommended: **yes**.
2. `ReleaseNative` for ifx: change to `-O2` (recommended), or remove it?
3. Send the test program to Intel? It contains nothing of SHETRAN.

## How it was tested

State `69761c8`, gfortran and ifx 2025.2 on Linux, full builds with the HDF5 of the project. Not tested: Windows; PGO with ifx `ReleaseNative`.
