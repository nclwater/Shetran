# Manual compared with the code

Done on 2026-12-28 against the source at commit `fcb735e` (version 4.7.5.0), by reading every input routine next to
the matching section. The command line forms were run with the release build; some file layouts were confirmed
with the data sets in `examples/`. Nothing else was tested by running the program. No Fortran code was changed.

## Possible errors in the code (for the user / Steve Birkinshaw)

Items 1 to 3 have a comment in the manual, item 1 also in the source, as decided by the user on 2026-12-28.
The manual was not changed for the others, except where noted.

1. **Relative conductivity.** At the end of `VSSOIL` (`VSmod.f90`, "DSATG-specific code") the relative conductivity of
   all soil types is replaced by ((θ-θr)/(θs-θr))². The van Genuchten, tabulated and exponential curves chosen in VS05
   therefore do not affect conductivity. Intended?
2. **Nitrate plant uptake.** `MNPLANTINITIALISE` (`MNmod.f90:4194`) stores the MNP11 table of every vegetation type in
   row `NV` instead of row `I`. Only the last type gets a table, the others seem to use a factor of 1.
3. **Boundary types that do nothing.** Free drainage (type 8) gives no flow (`VSLOWR`), lateral head gradient (type 5)
   only prints a message (`VSBC`). Manual now says so. The title line of the LGB file is also not skipped (`VSIN`).
4. **`catchments.txt`.** Paths with `/` are cut unless quoted, as the line is read in free format. Manual now says so.
5. **Unit 51 (ZQ).** Its path is not prefixed with the rundata directory, unlike the others (`FRmod.f90`, about 1957).
6. **Snowmelt with PRD/EPD data and no temperature files.** `TAHIGH` and `TALOW` appear to be undefined (`rest.f90`, `METIN`).
7. **`snow_dep`** is labelled "m" in the HDF5 file, but the values are mm of snow (`visualisation_interface_centre.f90`).
   The manual has mm.
8. **`spatial1`** is written to CONSTANTS without data.
9. **Rundata lists that end before unit 47** leave the extra discharge and temperature files switched on, and the run stops.
10. **FICRIT** is compared after division by (1-PBSED) (`SYmod.f90:2807`), so it is not in the same unit as FDEL.

## Open questions about the text

- 1.6.2: "impermeable bed at least 0.5 m below the channel bed": no such check found. Advice or outdated?
- 1.6.4 and FR25: "BK must be included with CM": not checked by the program.
- 2.9, CM17: the restriction "DBDI must not equal 2*DBI" cannot be traced in the code.
- 2.4: a negative Strickler coefficient is used as a surface storage depth in mm (`OCQDQMOD.F90:223`); not described.

## Files without a description in the Word manual

Now in section 2.14 with a short description, marked "To be done".

- Maximum and minimum temperature (units 45, 46): title line, then one value per meteorological station every DTMET3,
  with a date first if BMETDATES is true.
- Extra discharge points (47): title line, `text count`, then `element face` per line.
- Water table points (52): title line, `text count`, then one element per line.
- Reservoir file (51): see `docs/module_docs/ZQ module.md`.

## Corrected in the manual

| Section | Correction | Source |
|:--|:--|:--|
| 1.2 | A file name alone is rejected: `-f` is needed; popup on Windows builds only | `getdirqq.f90`, tested |
| 1.4 | NXOCEE removed; NLYREE is the maximum plus one | `sglobal.f90` |
| 1.5 | 0 also means unused; list must reach unit 50; types of 27 and 28; name of 44 | `FRmod.f90` |
| 2.1 | Full integer grid is read as `(*)` | `utilsmod.f90` `AREADI` |
| 2.2 | FR7 start order, FR13/FR23/FR31/FR33 unused values, FR21 (PMAX and PALFA are used, QMAX stops the run), FR22 condition, 500 columns, FR53 TOUTPUT | `FRmod.f90` `INFR` |
| 2.3 | BMETDATES is the fourth value of ET2; RDL has no effect; ET14 free format; order of PS1; ET18 reference | `ETmod.f90`, `FRmod.f90` `INET` |
| 2.4 | Free format; OC2a one line; OC6; category grids; conditions on title lines OC17, 22, 24, 26, 28; OC21 counts grid elements only; OC33 one value; IDEFX limits | `OCmod.f90` `OCREAD`, `JEOCBC` |
| 2.5 | BFAST; VS06/VS07 are thicknesses; unit of α; table rules; IVSFLG 4; VS08d condition; VS13 removed; VS17/VS18 link lists; unit of VSSPCO | `VSmod.f90` `VSREAD`, `VSSOIL` |
| 2.6, 2.7 | Units; snow depth in mm; ZGRUND type 2; type 3; no effect of ZVSPSL | `FRmod.f90` `INSM`, `INBK` |
| 2.8 | SY23 list; SY32 real; SY41 to SY43 always read; NFINE with one size group | `SYmod.f90` `SYREAD` |
| 2.9 | At most 3 contaminants; loop count NCONCM; conditions of CM31, CM37; CM57, CM59, CM61 have no effect | `CMmod.f90` `CMRD`, `PHI`, `DISP` |
| 2.10 | ME3 format; units of PR2, EP2 | `rest.f90` `METIN` |
| 2.11 | Number of values; overland/channel head above datum; link categories; data must cover the run | `VSmod.f90`, `OCmod.f90` |
| 2.12 | Code MN01; MN30 count; real formats; closing date line; table limits; units | `MNmod.f90` |
| 2.13 | GRID_OR_LIST_NO; EXTRA_DIMENSIONS ignored; rules for as_above, tabs, sediment and contaminant numbers | `visualisation_metadata.f90` |
| 3 | HDF5 group names, compression level, dimensions of lists, list of text files | `visualisation_hdf5.f90`, `FRmod.f90` |

Appendices A and B agree with the code.
