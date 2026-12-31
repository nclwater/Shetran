#import "../../manual_common/boxes.typ": changelog
#import "../../manual_common/links.typ": manual-ref

= The Source Code and its Documentation <ch-source-code>

== Overview

SHETRAN is written in Fortran. The source code is in the folder `src`, with one subfolder for each component (@tab-source-folders). `COMPILING.md` in the root of the repository describes how to compile it.

#figure(
  table(columns: (3.6cm, 1fr, 5.4cm), align: (center, left, left),
    table.header([Folder], [Contents], [Main modules]),
    [`src`], [main program], [`Shetran` (program)],
    [`driver`], [control of the simulation, hotstart, command line, selection of the rundata file], [`run_sim`, `rest`, `mod_hotstart`, `getdirqq`],
    [`frame`], [catchment frame, opening and reading of the main files, printed output], [`FRmod`],
    [`core`], [array limits, constants, kinds and shared state], [`sglobal`, `mod_parameters`, `AL_C`, `AL_D`, `AL_G`],
    [`evapotranspiration`], [interception and evapotranspiration], [`ETmod`],
    [`snow`], [snowmelt], [`SMmod`],
    [`overland_channel`], [overland and channel flow, reservoirs], [`OCmod`, `OCmod2`, `OCQDQMOD`, `mod_zq_network`],
    [`subsurface`], [variably saturated subsurface], [`VSmod`],
    [`sediment`], [erosion and sediment transport], [`SYmod`],
    [`contaminant`], [contaminant transport], [`CMmod`],
    [`nitrate`], [nitrate component], [`MNmod`],
    [`visualisation`], [visualisation plan and HDF5 output], [`visualisation_*`],
    [`resource`], [template for the version information of the Windows program], [-],
    [`util`], [reading of input data, time series, length of the timesteps, storage of the state, error handling, numerical tools], [`mod_load_filedata`, `mod_time_series`, `mod_time_control`, `mod_state_store`, `mod_error`, `utilsmod`],
  ),
  caption: [Folders of the source code],
) <tab-source-folders>

The folder `test` contains unit tests, for example of the timesteps, the time series and the hotstart file. The option `--test` of the build scripts builds and runs them; `test/README.md` describes them. The models in the folder `examples` test the whole program (`examples/README.md`).

#changelog(
  ("f51a4da", "2026-12-23", [Added `mod_time_control`]),
  ("9cdde4b", "2026-12-23", [Added `mod_time_series`]),
  ("4dd11dc", "2026-12-23", [Added `mod_state_store`]),
  ("3258d4f", "2026-12-23", [Added `mod_hotstart`]),
  ("cc1ac61", "2026-12-28", [Added the option `--test`]),
)

== FORD <sec-ford>

#link("https://github.com/Fortran-FOSS-Programmers/ford")[FORD] (Fortran Documenter) creates web pages from the comments in the source code. These pages are the reference for the modules, routines, arguments and variables of SHETRAN. For each module there is one page with its purpose, its history and notes on known limitations, and links to its routines.
This manual only gives an overview and names the page to look at.

FORD must be installed first (`pip install ford`). The graphs, such as the one that shows which routines call a routine, also need the program Graphviz. Then create the pages from the root of the repository, on Linux with

```
./build.sh --docs-only
```

and on Windows with

```
build.bat --docs-only
```

The option `--ford` creates them after a successful build of the program. The pages are written to `docs/ford`. Open `docs/ford/index.html` in a browser. The settings are in `ford_project.md`.

== Which question is answered where <sec-which-document>

#figure(
  table(columns: (1fr, 7.6cm), align: left,
    table.header([Question], [Document]),
    [How do I run SHETRAN? What must be in an input file? What is in the output?], [#manual-ref("user", "ch-input-formats") and #manual-ref("user", "ch-results")],
    [How do I set up a model of a catchment?], [#manual-ref("setup", "ch-ways")],
    [Which equations are solved, and how?], [#manual-ref("theory", "ch-frame") and the following chapters],
    [What does a routine do? What are its arguments? Which routines call it?], [FORD],
    [How is the HDF5 file structured?], [@ch-hdf5],
    [How do I compile SHETRAN?], [`COMPILING.md`],
    [What has changed?], [`CHANGELOG.md`, and the history on the FORD pages],
    [Which errors are known?], [the warnings on the FORD pages, and the issues of the repository on GitHub],
  ),
  caption: [Documents for different questions],
) <tab-which-document>
