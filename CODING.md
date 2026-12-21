# Coding Guide

Goal: legible, consistent, portable code. Legacy code does not yet fully comply.

## Workflow

- Build via CMake; `build.sh`/`build.bat` wrap it (see COMPILING.md).
- One commit per feature/bug fix; short, descriptive message.
- Regression-test (function, output, performance) with the models in `examples/`; ideally on all supported platform/compiler combinations.
- Bug fix, new feature or changed output: add an example model to `examples/`.
- MR/PR: include a bulleted list of changes (used for change notes).

## Fortran

- Fortran 2018; no deprecated/obsolescent features.
- `IMPLICIT NONE` everywhere.
- Modules: `PRIVATE` by default; export only what other modules use; `PROTECTED` where applicable.
- Initialise all variables explicitly in code (uninitialised behaviour differs between compilers/platforms). Never rely on compiler flags for initialisation or default kinds (e.g. `-finit-local-zero`, `-fdefault-real-8`).
- Declare kinds using the parameters from `mod_parameters` (`R8P`, `I4P`, ...), for floating point literals too (`0.1_R8P`); no mixed-kind arithmetic.
- `USE <module>, ONLY: ...`.
- `INTENT` on every dummy argument.
- Always capture `STAT`/`IOSTAT` and handle them with the `mod_error` routines (`errstat_*`); report errors only via `mod_error`.
- No `STOP`/`ERROR STOP`; terminate via `ERR_STOP`.
- Paths/filenames: use Fortran stdlib routines.
- Non-trivial size arrays: `ALLOCATABLE`, allocated at runtime.
- No `GOTO` unless it markedly improves legibility/length; then document why and how.
- Line length: target 80, hard limit 130; exception: long character literals.
- FORD docs for every module and procedure, and at least for every dummy argument.
- New modules: one per file, named `mod_<name>.f90`.
- Optional: if available, format with `findent` (used for the existing code base; default 3-space indent).

## Naming (guidelines)

- Separate name parts with `_`; descriptive, concise, typically 2-3 parts.
- No abbreviations except domain terms, e.g. SM for soil moisture and ET for evapotranspiration, or symbols of the implemented formula. Define them in the FORD header, e.g. "evapotranspiration (ET)".
- No duplicate names across the code base, except loop counters (`I`, `J`), IOS & similar standard names, and type-bound procedures.
