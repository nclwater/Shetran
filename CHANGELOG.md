# Changelog

## Unreleased

Input that led to wrong results or a crash without a message now stops the run:

- met and boundary series, and vegetation tables, that end before the run (error 1075)
- a file of ZQ connections or one of its tables with errors (errors 1083 to 1085)
- input that exceeds a fixed array size (error 1076)
- input options that cannot work together (error 1077)
- a snow pack that is not finite, or with too many meltwater slugs (error 1078)
- hotstarts without a usable dump, or with one that does not fit the model (error 1080)
- step settings and run windows that cannot work (error 1070). This includes `TMAX` above 2 h, which was capped at 2 h before. Unusual values of `PALFA` give warning 1072

Met files:

- in files with dates (`BMETDATES`) the time stamps now determine when a record applies. Before, only their order counted, and a gap shifted all later records to earlier times. In a gap, rain is zero, potential evaporation is interpolated, and temperature holds; warning 1079 names the first gap
- a dated file must start at the start of the run or earlier, otherwise the run stops with error 1079. **Files with time stamps at the end of the interval no longer run**: a time stamp is the start of the interval, so move the stamps by one interval
- blank lines at the end of a dated file are ignored. Before, they stopped the run with error 4820
- a missing value in a record that the run needs (`,,`) stops the run (error 1075)
- an interval in ET3 that is not above 0 h stops the run (error 1077), if its file is used
- without the fourth value in line ET1 (`BMETDATES`), executables built with gfortran could take a file without dates for one with dates, depending on what was in memory. The run then stopped with error 24
- after a hotstart, the first step no longer gets the rain from before the restart time a second time
- the nitrate component no longer changes the air temperature of the snow component

Snow:

- no root extraction, net rain or drainage from an earlier step or element where snow or frost stops evapotranspiration
- energy budget: the melt of packs up to 100 mm no longer depends on the length of the step
- the mass balance contains the meltwater that is still in the pack (snow storage) and the evaporation from the pack (soil evaporation). Only the balance output changes
- the PRI file gives the highest number of meltwater slugs in one element (limit 400)

Vegetation tables:

- are now updated in every step in both met modes. In full-met mode they waited for a new `MED` record

Nitrate:

- nitrogen and carbon additions are applied in the step that contains their date. Before, they came up to one step too early, and the minutes were ignored
- several additions in one step are all applied in it, each with its own depth and composition. Before, the second one waited for the next step
- additions before the start of the nitrate simulation are skipped, with warning 1079. Before, all of them were applied in the first steps
- each vegetation type uses its own canopy table (`MNP11`). Before, all tables were stored in the place of the last type, and the others had no table and practically no uptake. **Models with several vegetation types change a lot**: in `Slapton-3D-1year-nitrate`, the mean nitrate concentration at the outlet falls by 44 %
- plants take up nitrate from the same root cells as water. Before, it was one cell more
- after the end of a canopy table (`MNP11`) its last value holds, with warning 1075. Before, the canopy factor jumped to 1, which caused uptake in one step

Contaminants:

- all contaminants see the change of the sediment composition in a step. Before, only the first one did, and further contaminants that adsorb to sediment had wrong concentrations. Models with one contaminant do not change

Hotstart:

- **a restarted run now gives exactly the results of the continuous run**. The hot file has a new format: text with named items, all digits, and an end mark for each dump
- the output of a restarted run contains only the time after the restart. Totals of the water balance, output times and mean values over an output interval continue; before, they started again at zero
- the first record of the visualisation has the time of the restart. Before, it was labelled 0 h
- files in the old format can still be read, with warning 1081, because they do not contain everything. The totals then start at zero
- dumps are written at multiples of the output interval and at the end of the run. The dump after the first step is gone
- a restart with meltwater in transit in the snow pack no longer crashes
- a dump whose time was edited by hand is rejected (error 1080)
- new: a dump can be the initial state of a new run, at the start of the run (mode 1) or at a given date (mode 2). The mode and the date are at the end of line FR26; lines without them work as before. This replaces the editing of the time in the hot file

Reservoirs, weirs and gates (ZQ connections):

- **new file formats, the old ZQ tables are no longer read** (error 1083). Entry 51 of the rundata file now names a connection file (YAML), which names one table file for each state of a gate. The formats are in the user manual, section "ZQ connections", the setup in the setup manual
- the tables have the water levels of both sides, for flow in both directions, or one table for each direction, for example for a flap. The discharge is interpolated linearly between the rows and columns. Before, it was taken from the first row that was not below the water level
- gates: the state depends on the water level or discharge of any element, checked once a day or in an interval. The gate moves with a given travel time, and has separate thresholds for opening and closing. Before, the column of the table changed at once, at an operation hour that was not the hour of the day
- levels above a table no longer stop the run. The table is continued as a straight line, with warning 1087
- new output file `output_<name>_zq_connections.csv` with levels, openings and discharges. `output_readZQTable.txt` is gone
- warning 1086 if a gate goes back and forth at nearly every check
- openings are part of the hotstart file, so restarted runs are exact
- **the results of models with ZQ tables change**, for three reasons: the solution uses the slope of the table and interpolates (before, the outflow was too high and depended on the time step); the water levels in lakes, see the next section (before, the applied discharge of one lake was 39 % above that of its table); and the new control of the gates. In `reservoir-ZQmodule-example`, the highest discharge falls from 80.8 to 76.9 m³/s, and the total discharge by less than 0.01 %

Overland and channel flow:

- almost equal water levels in neighbouring elements, as in lakes, are now solved with a slope that fits the flow. Before, these levels jumped by some millimetres from step to step. **Models with lakes or ponded water change slightly**, also without ZQ connections: the mean discharge stays the same, single hours can differ, in the examples by at most 0.003 m³/s, and up to 3.8 m³/s on steep recessions in `reservoir-step1-standard` and `reservoir-step2-lakes` (1−NSE of the hourly discharge below 0.0001)

Boundary series:

- a record before the start of the run no longer changes the flux of the first step
- the overland and channel boundary series (`OHB`, `OFB`) no longer start from undefined values

Subsurface:

- new: the water of springs can be applied to the target elements, with the optional record `VS13c` = 1 after `VS13b`. Without it, the water is lost from the catchment as before
- lateral head gradient data (type 5) and free drainage (type 8) never had an effect. Warning 1082 now tells this once for each. Before, there was a line on the console in every iteration for the first, and no message for the second

Time step:

- the time step and the simulation clock are in the new module `mod_time_control`
- **all models take other steps, so their results change slightly.** A step has the length `TMAX`, `TMAX`/2, `TMAX`/4 and so on
- every multiple of `TMAX` is the end of a step. Output and hotstart times that are such multiples are reached exactly, and the run ends exactly at its end time
- **a step without a valid solution is computed again with half the length.** Before, it was accepted, and only the next step was cut. This applies to corrections of the overland and channel flow that create water (1024, 1030) or do not converge (1060), and now also to a subsurface that does not converge (1039) and to a flow above `QMAX` (1029, which stopped the run before)
- if a step fails even with the shortest length (0.0003 h), the run stops with error 1073, which names the reason
- `PALFA` now sets the number of steps before the step can double. The step can double when the computed values are low
- the PRI file gives the number of repeated steps at its end
- removed the line `DEPTH OF SURFACE WATER BELOW GROUND` after warning 1024. It printed an undefined value; the text of the warning contains the depth

Visualisation:

- the unit of the snow depth (`snow_dep`) is now `mm` in the HDF5 file. Before, it was `m`, although the values were and are in mm
- writing to the HDF5 file read a few values behind the end of an array. The output does not change

Build:

- `--test` of `build.sh` and `build.bat` builds and runs all unit tests (target `shetran_tests`). Before, it built and ran only the visualisation parser tests

Documentation:

- the user manual is now written in Typst (`docs/manual_user`) instead of Word, with links between input lines, tables, figures and sections
- new manuals for setting up a catchment (`docs/manual_setup`), for the equations and algorithms (`docs/manual_theory`) and for developers (`docs/manual_developer`), made from the documents of the SHETRAN web page and of the repository. They were checked against the code; boxes mark where the program differs
- the four manuals describe the changes above. Boxes with the title "Changelog" list the commits that changed the program at this place
- `build.bat` and `build.sh` build the PDFs with `--manual` or `--manual-only`; CMake has the target `user_manual` (option `ENABLE_USER_MANUAL`)

## V4.7.5 121026

- replaced the `-error` command line option with `-wait-on-error`: a fatal error now waits for Enter only when it is given (dialog launches still always wait). `-error` is no longer accepted.
- any unknown command line option, stray argument, or second rundata selection option now stops with a descriptive error
- `-f` on Windows now accepts rundata paths with `/` separators (previously failed to open `<path>\\`)
- Linux ifx ReleaseNative builds now use `-fp-model=precise` (was applied to Release twice instead)

## V4.7.3 280926

- Fixes for Visual Studio Setup

## V4.7.2 280926

- Broke up SGLOBAL into one file with all the error handling, one file with the other functions and one file with the variables (still called SGLOBAL)
- Added default check routines of the STATUS returns from ALLOCATE, DEALLOCATE, READ, WRITE, OPEN, REWIND. 
- Moved the location all files apart from visualisation into a more self-explanatory layout

## V4.7.1 250826

 - adds complete in-code documentation, both for module & routines and for variables (FORD). Might still contain some errors due to AI assistance.
 - changed V4.7.0 to use the portable stdlib sleep function.


## V4.7.0 200826

Significant changes across the whole code base, including setting up a CMake build system for ease of use.
Refactored to being standard Fortran 2018 conformant by removing anything deprecated and obsolescent.
Exceptions are some Quickwin related code gated behind a preprocessor call and "lines too long" instances.
Also refactored out any GOTO in the codebase.
Results in noticeable speedups in comparison to previous versions as the compiler can optimise better.
Also, only the executable is necessary now, the previous library files are now "included" and therefore do not need to be copied over for Shetran to run.
 
Some file-read operations are now stricter but also include more descriptive error messages now.
Likely culprits are "hidden" Unicode characters, which need to be deleted from the corresponding files.
 
 
- Setup of CMake build system.
  See the compiling.md file for information on how to use it.
- The libraries are now "included" in the generated executable, improving the ease of program handling.
- Setup two build scripts for Windows and Linux, which also support program testing and documentation generation.
- Supports GFortran builds under Linux (only tested with v16.1 or newer).
- Refactored code to Fortran 2018 standard.
- Refactored to remove all GOTOs.
- Shetran is now OS aware for path handling by utilising the Fortran Standard Library.
- Updated the HDF5 library to v1.14.6.


## V4.6.4 190626

- changed getdirqq.f90 so Linux and Windows versions use the same code


## V4.6.3 210526

- improved channel junction convergence
- VSS error messages turned to warnings

## 080526

- add percentage completion and other improved output to command prompt during simulation
- improved error messages and their output to the command prompt and pri file
- add -error option to command prompt options
- compiled with -O2 and and -fp:precise which leads to noticeable improvements in runtime (20%-80%, depending on model) 


## 230426

Changes dates to allow "T" or not. Updates output to command prompt

## 080426

update to Intel IFX compiler. This required minor updates to the visulisation code (in the folder src/visualisation.
Running of the test catchments produced very minor changes to the text output (8th significant figure)

## 300326

Update to version 4.6.1
Made most 2D arrays allocatable
Add the option of dates to meteorological time series input data and added dates to the output data.

Specific changes are highlighted below

### mnmod.f90 
change arrays as now allocatable in the core SHETRAN code. Capitailize mncont so it works in Linux

### frmod.f90 
Allocate using following subroutines: INITIALISE_AL_C3 and INITIALISE_ETMOD
Add BMETDATES so met data has the option of including dates
Produce text files of time series of sediment and containants at the outlet if these components are being used
Produce text files for water table depths and virtual discharge stations
Error messages improved a bit
ouptut hardcoded array sizes to the pri file

### utilsmod.f90 
Error traping of dates

### vsmod.f90
Allocate using following subroutines: INITIALISE_AL_C2

### rest.f90
Added dates to met files. precipitation (prd), Potential evaporation (epd) and max and min temperatrue

###etmod.f90
read if dates included in met data (BMETDATES)
allocatable arrays for RA,RC,RTOP, CSTCAP,CK,CB,DEL, PSI4,UZALFA, CSTCA1,PLAI1, CLAI1,VHT1
PS1,FET,RCF,RELCST,TIMCST,RELPLA,TIMPLA,RELCLA,TIMCLA,RELVHT,TIMVHT
allocated in new subroutine INITIALISE_ETMOD

### run_sim.f90
Added DATE_FROM_HOUR so simulated start and end time visible when running model
call initialise_cont_cc, initialise_colm_cg, initialise_colm_co, deallocate_colm_cg

### OCmod.f90
Make following arrays allocatable: AA, DD, FF, BB, GG, CC, EE, TM1, TM, TV1,TV2, inhrf, GGGETHRF, inqsa, GGGETQSA, ijedum, ijedum2

### SYmod.f90
Change dimensions of NTSOIL    

### sglobal.f90
Increase array sizes now all the 2 and 3D arrays are allocatable
NXOCEE=4*nxee

### COLM_CG
comment out KSPE and KSPPE as no longer used
comment out JKZCOB as no longer used
comment out JKZWEL and JKZWCE as no longer used
make the following arrays allocatable: JKZCOL,JOLFN,NOL, NOLBT,NOLCE, NOLCEA
added initialise_colm_cg and deallocate_colm_cg subroutines

### COLM_CO
Make the following arrays allocatable: DSWO, QIO, QQRFO, RSZWLO, ZONEO, GGAMMO,QQQSWO, QQO, UUAJPO,VSTHEO
Add subroutine initialise_colm_co

### AL_C.f90
Make the following variables ALLOCATABLE :: JVSACN,JVSDEL,DELTAZ, ZVSNOD, RDF, NLYRBT,NTSOIL,ZLYRBT
Some are allocated in initialise_al_c and some in the new SUBROUTINE initialise_al_c2() and SUBROUTINE initialise_al_c3()_

### CONT_CC
added total_no_elements,top_cell_no,total_no_links to subroutine
make the following allocatable CCCC, CCCCO, SSSS, SSSSO, SSS1, SSS2, FCPBKO, GCPBKO
Add initialise_cont_cc() where these arrays are allocated

### visualisation_metadata.f90
delete temporary.txt file



## 071025

Added nitrate component - version is now 4.5.3.

### mnmod.f90

New file containing the nitrate compute module.

### cmmod 

```fortran
add USE MNMOD, only : MNCONT
USE COLM_CG  
USE PLANT_CC
USE SGLOBAL, ONLY       : uznow
USE AL_D, ONLY       : TA
```

Add nitrate call:

```fortran
IF (ismn) then 
    CALL MNCONT(MND,MNFC,MNFN,MNPL,MNPR,MNOUT1,MNOUT2,MNOUTPL,NCETOP,NCON,NEL,NLF, &....
```

Change source/sink terms for nitrate:

```fortran
   if (ISMN) then
       DO NCE = NCEBOT,NCETOP
           EDCAP(NCE) = SSS1(NCL,NCE,NCONT).....
```

### frmod

Add extra files to be read in:

```fortran
USE AL_C, ONLY :..... MND,MNFC,MNFN,MNPL,MNPR,MNOUT1,MNOUT2,MNOUTPL
USE IS_CC,    ONLY : ISPLT,ISMN
```

File unit numbers: log = unit 61, nitrate 53-60

Stop crash for 1d simulation with no outlet

```fortran
    if ((mblink.eq.0).and.(mbface.eq.0)) then
        qocav=0
    else
           qocav     = qoc (mblink, mbface)
    endif
```

For reading spatially variable contaminant array just read the active bit.

```fortran
DOUBLEPRECISION DUMMYCONC(total_no_elements,top_cell_no)
      CALL ALINTP (LLEE, NCETOP, ..... DUMMYCONC )
              CCCC (NCL, NCE, NCONT)= DUMMYCONC (NCL,NCE)
```

### AL_C.f90

Added file unit numbers for nitrate

```fortran
CONT_CC add
      DOUBLEPRECISION SSS1(NELEE,LLEE,NCONEE), SSS2(NELEE,LLEE,NCONEE)
!                           SOURCE/SINK TERMS FOR PLANT UPTAKE AND NITRATE
```

### IS_CC.f90 

Added ISMN.

### mod_load_filedata

Change error message in ALALLI. Correct error in ALREAD and ALRED2 for number of characters in ALINTP chage so the cacultion only uses dynamic cells.

## 230922

Reduced maximum allowed number of grid sizes in x and y directions and allow more raingauges.
Allows negative Strickler for additional storage.

## 070920

Add all the visulaisation.f90 files and up to date include and library files. Remove shegraph dll.

## 090720

Add Reservoir ZQ component. 
Version is now 4.5.0. 
See the chapters on reservoirs in the setup, theory and developer manuals for details.


## 080720

Sort out problem with 1024,1030 and 1060 errors.
There is now a reduction in timestep length if one of the above errors occurs.

## 220420

Renaming of variables in contaminant code. See [Rename_Overview.md](docs/Rename_Overview.md).
Update compiler, minor changes needed.
Minor bug in writing of syd file (Dano example).
Heading for writing of every timestep discharge.


## 240915
Changed NLYREE from 10 to 20

```fortran
    ! --- MAXIMUM NUMBER OF SOIL LAYERS + 1
          INTEGER, PARAMETER :: NLYREE=20
```

## 270515

### etmod.f90

```fortran
    ! sb 270515 bare soil evap should be less than short grass evap    
        IF (II.EQ.top_cell_no) ESOIL = 0.5 * AE * (1 - CPLAI)  
```

## 200515

Put needed dll's in program file.

## 220415

Optional Extra discharge points. 
Read in rundata number 47 and output the data in regular discharge output.
Changes to al_D.f90 and frmod.f90 mostly froutput.f90.


## 210415

For big catchments change formating from 200 to 500 in the following lines:

- frmod.f90: L4313, L1388
- ocmod.f90: L1020,L1042
- utilsmod.f90: L646,L648,L661,L739


## 060415

Reduced value of invalid timestep.


## 260215

Tidy up output. Needs new shegrpah2.3.dll.


## 240215

- Change write sta to remove ```*****``` in pri file.
- Change cobres example so it only needs 50 cells.
- improve output to the screen.


## 130215

Time varying output step (in fr52)

### FRmod.f90(25)

```fortran
    SF, SMD, SD, TIMEUZ, TS, TIM, TMAX, TTH, UZVAL, VHT, VED, VSE,TOUTPUT                  
```

### FRmod.f90(1797)

```fortran
    uznowt=uznow*(1/TOUTPUT)
    next_hour = INT(uznowt) + 1.0
```

### FRmod.f90(1803)

```fortran
    uznowt=uznow*(1/TOUTPUT)
    
    hour_now  = INT(uznowt)

    IF(hour_now<next_hour) THEN  ! not new hour
        qoctot = qoctot + qocav*(uznowt-uzold)  

        qoctot    = qocav * (uznowt-next_hour)
```

### FRmod.f90(4359)

```fortran
    READ (FRD, *) TOUTPUT
```

## 130215

Add spatially distributed temperature.

### frmod.f90:

```fortran
    1673 ista=.true.

    1690:
    !***Sb 161213
          if (I.eq.45.or.i.eq.46) then 
             ista=.false.
          endif

    4022:
          if (ISTA) then 
             READ (TAH,*,err=570,end=570)
             READ (TAL,*,err=571,end=571)
          endif
    4036:
     570  CALL ERROR(FFFATAL,1066,PPPRI,0,0,   'no data in air temp - high file')
     571  CALL ERROR(FFFATAL,1067,PPPRI,0,0,   'no data in air temp - low file')
```

### rest.f90

L14

```fortran
                         tah, tal, ista
```

L385

```fortran
     284    if (ista) then
             READ (TAH, *, END = 383) (tahigh (I), I = 1, NM)  
             goto 384
             endif

      383    do i=1,nm
               tahigh(i) = 10.0
             enddo

      384    if (ista) then
             READ (TAL, *, END = 483) (talow (I), I = 1, NM)  
             goto 484
             endif
    
      483     do i=1,nm
               talow(i) = 10.0
             enddo

    
      484 do i = 1, nm 
```

L488

```fortran
          ta (I) = (tahigh (I) +  talow (I) )/2.0
```

### AL.D:

```fortran
    ISTA
```

## 051214

In utilsmod.f90 change the following to be compatible with prepare-xml.exe

```fortran
    !          READ (INF, 30) (IA (J, K), J = 1, NX)  
               READ (INF, *) (IA (J, K), J = 1, NX)  
               30 FORMAT(20I4)  
```


## 120914

Compiled with vs2012 and cvf2013. Changed location of "incl_mod_shegraph" directory in the following two places

```
        project | properties | fortran | general |additional include direcories
        project | properties | linker  | general |additional library direcories
```


## 120514

Outlet link and face now calculated correctly. Check it is type 7 (weir).

Lateral flow input not working: 

```
    CALL OCEXT  was commented out, now included
```

and

```fortran
    READ (OCD, * ) NOCHB,NOCFB,NOCPB  
```

was put back in.

Made xstab dynamically alloctable ```***************```

ocmod.f90 line14, 156
ocmod2.f90 line15 lines61-64 and line18

As 4.4.1 except the following bug fixes

4.4.1 As 4.4.0 except uses start.exe not sv4.4.0.exe


## 211112

```fortran
    nxscee=20000
```


## Error in smmod.f90

Needed the following change:

```fortran
    SUBROUTINE initialise_smmod
       LOGICAL         :: first=.TRUE.
       if (FIRST) then
          ALLOCATE (TMELT(max_no_snowmelt_slugs,total_no_elements))
          ALLOCATE (SMELT(max_no_snowmelt_slugs,total_no_elements))
          FIRST = .FALSE.
       endif
    END SUBROUTINE initialise_smmod
```

## Error in utilsmod.f90 *

```fortran
    r= r+ 0.0000028  !add 1/100 of a second to sort out round error with mins
```

## Error in Frmod.90 and subroutine frmb

Leap years were wrongly calculated wrong!!

```fortran
    CALL FRRESP (AIOSTO, UZNOW, .TRUE.)  
    ! Calculate the next output time
    IF (MBFLAG.EQ.1) THEN  
    !         * next day
       LYEAR = 0  
       IF (MOD (MBYEAR, 4) .EQ.0.AND.MBMON.EQ.2) LYEAR = 1  
       MBDAY = MOD (MBDAY, MONEND (MBMON) + LYEAR) + 1  
    ELSE  
    !         * next month
       MBDAY = 1  
    ENDIF  
```

### utilsmod.f90

```fortran
    IF (MBFLAG.EQ.1) THEN  
    !         * next day
       LYEAR = 0  
    
    
       IF(MOD(mbyear,4)==0) THEN
        IF(MOD(mbyear,100)==0) THEN
            r = MOD(mbyear,400)==0
        ELSE
            r = .TRUE.
        ENDIF
       ELSE
        r = .FALSE.
       ENDIF
    
    
       IF ((r=.true.).AND.MBMON.EQ.2) LYEAR = 1  
       MBDAY = MOD (MBDAY, MONEND (MBMON) + LYEAR) + 1  
    ELSE  
    !         * next month
       MBDAY = 1  
    ENDIF  
```
