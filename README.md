# SHETRAN

This is the repository for the **SHETRAN Hydrological Model**.

Details of features and the history of the program itself can be found on the [webpage](https://research.ncl.ac.uk/shetran/).

## Installation

Download the zip file from the latest release and then extract it.

## Sample Usage

Double click on exectuable, e.g. 'shetran.exe' in the shetran folder that has been extracted.
Then select a rundata file from one of the examples data sets.

## Compiling & Development

See [COMPILING.md](COMPILING.md) for instructions on how to compile the program.

For iterative local development builds on Windows, use `build.bat -t Release --clean-app` to rebuild SHETRAN quickly without rebuilding external libraries.
The equivalent Linux command is nearly identical: `./build.sh -t Release --clean-app`.

## Documentation

This project is setup to support [FORD](https://github.com/Fortran-FOSS-Programmers/ford) for in-code documentation.
The current state of the documentation can be generated from the project root using either:

```cmd
build.bat --docs-only
```

or directly via FORD:

```powershell
ford -o docs\ford .\ford_project.md
```

The generated documentation entry point is [FORD index](docs/ford/index.html).

### Manuals

There are four manuals, written in [Typst](https://typst.app/):

- *User Guide and Data Input Manual* ([docs/manual_user](docs/manual_user/)): running SHETRAN, input files, output
- *Setting up a Catchment Model* ([docs/manual_setup](docs/manual_setup/)): data, their preparation, calibration
- *Equations and Algorithms* ([docs/manual_theory](docs/manual_theory/)): the theory, with notes where the program differs
- *Developer Guide* ([docs/manual_developer](docs/manual_developer/)): overview of the source code, structure of the HDF5 file

How to edit them is described in [docs/manual_common](docs/manual_common/README.md).
With Typst installed, build the PDFs with

```cmd
build.bat --manual-only
```

or `./build.sh --manual-only` on Linux.
The PDFs are written to `build/manual`. They are not kept in the repository; releases include them.
