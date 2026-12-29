#import "../../manual_common/links.typ": manual-ref

= Nitrate Component <ch-nitrate-code>

The nitrate component is the module `MNmod` (`src/nitrate/MNmod.f90`). It depends on the contaminant component, the module `CMmod`. #manual-ref("theory", "ch-nitrate") contains the equations and #manual-ref("user", "sec-nitrate") the input data.

== Interface with the contaminant component

The two modules share the work:

- `CMmod` reads the initial nitrate concentrations and transports the nitrate. (`INCM` in `FRmod` copies the initial values to the arrays for the concentrations.)
- `MNmod` calculates the source and sink terms of the nitrate.

`CMSIM` in `CMmod` calls the nitrate component in every timestep: `MNINITIALISE` the first time, and `MNCONT`, the controlling routine, from then on.
The results are the arrays `SSS1` and `SSS2`, the source/sink terms for each cell in the dynamic region and in the dead space. `COLMSM` in `CMmod` uses them for the transport.

The component only runs if the variable `ISMN` is true. This is the case if the rundata file contains a file name under number 53.

At the moment only one contaminant is allowed together with the nitrate component.

== Input and output files

The files are at the end of the rundata file (@tab-nitrate-units). The rundata files of the examples `Slapton-1D-1year-nitrate` and `Slapton-3D-1year-nitrate` name all of them.

#figure(
  table(columns: (1.7cm, 2.1cm, 1fr, 5.6cm), align: (center, center, left, center),
    table.header([Number], [Variable], [Contents], [File in the examples]),
    [53], [`MND`], [static nitrate data], [`input_slap_mn.txt`],
    [54], [`MNFC`], [time-varying input of organic matter (carbon)], [`input_slap_mnfc.txt`],
    [55], [`MNFN`], [time-varying input of inorganic matter (nitrogen)], [`input_slap_mnfn.txt`],
    [56], [`MNPL`], [plant uptake of nitrate], [`input_slap_mnpl.txt`],
    [57], [`MNPR`], [output], [`output_slap_mn.txt`],
    [58], [`MNOUT1`], [additional output (carbon)], [`output_slap_mn-extraC.txt`],
    [59], [`MNOUT2`], [additional output (nitrogen)], [`output_slap_mn-extraN.txt`],
    [60], [`MNOUTPL`], [output for the plants], [`output_slap_mn-plant.txt`],
  ),
  caption: [Files of the nitrate component],
) <tab-nitrate-units>

== Array sizes

Variables that end in `EE`, such as `NELEE` and `LLEE`, are limits with fixed values in `sglobal.f90`. They set the sizes of arrays. If `NELEE` and `LLEE` are too large, there are problems with the memory.
The large arrays, such as `VSTHE`, are allocated dynamically. This should also be done for the others.

== Routines from other modules

The nitrate component uses routines for reading, checking and interpolating data (`ALALLF`, `ALALLI`, `ALCHK`, `ALCHKI`, `ALINTP`, `ALREDC`, `ALREDF`, `ALREDI`, `ALREDL`, `ALRED2`) from `mod_load_filedata`, the routines for dates (`HOUR_FROM_DATE`) and for the tridiagonal matrix of the temperature calculation (`TRIDAG`) from `utilsmod`, and the error routine `RAISE_ERROR` from `mod_error`.

== FORD pages

#figure(
  table(columns: (5.5cm, 1fr), align: left,
    table.header([Page], [Contents]),
    [module `mnmod`], [purpose of the component, control of the calculation, known limitations, list of all routines],
    [procedure `mncont`], [most arguments of the interface with `CMmod`, with their descriptions],
    [procedure `mninitialise`], [arguments of the first call (names and types only); `MND`, `MNPL`, `MNOUTPL`, `NVC` and `PLAI` are described in the module `al_c`, `NCON` in the procedure `mnerr0`],
    [procedure `mnmain`], [sequence of the process calculations],
    [procedure `mnplantinitialise`], [plant uptake: description of the method that `mnplant` uses],
    [module `cmmod`, procedure `cmsim`], [calls from the contaminant component],
    [module `is_cc`], [the switches `ISMN` and `ISPLT`],
  ),
  caption: [FORD pages on the nitrate component],
) <tab-nitrate-ford>
