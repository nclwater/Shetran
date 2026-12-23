!> @brief Transports contaminants through soil columns, channel links, sediment, and plants.
!>
!> `CMmod` is the controller and numerical core of SHETRAN's legacy
!> contaminant component. [[cmrd]] reads manual records `CM1`--`CM61`, while
!> [[cmsim]] advances all active contaminants through the catchment for one VSS
!> timestep. The column path comprises [[colmw]], [[colmsm]], [[colm]], and
!> [[slvclm]]; the channel path comprises [[linkw]], [[linksm]], [[link]], and
!> [[snl3]]. [[ret]] and [[fret]] provide soil/sediment sorption factors, and
!> [[plprep]], [[plcolm]], and [[plant]] implement the optional two-compartment
!> plant path.
!>
!> Both paths solve dimensionless advection--dispersion--reaction balances.
!> They share mutable work arrays from the `COLM_*`, `LINK_*`, sediment, plant,
!> and contaminant parameter modules. [[cmsim]] therefore processes elements
!> serially in `ISORT` order; these work arrays are not independent state for
!> multiple columns or links. Concentrations are processed in numeric order so
!> decay products can use the immediately preceding contaminant as their parent.
!>
!> When mineral nitrogen is enabled, the first [[cmsim]] call runs
!> [[mnmod:mninitialise]] and later calls run [[mnmod:mncont]] before transport.
!> [[colmsm]] substitutes the resulting `SSS1`/`SSS2` source and sink terms into
!> the column equations. Sediment transport supplies link sediment fluxes when
!> it is active; otherwise [[cmsim]] derives only the water-flow directions.
!>
!> | Module-scope work state | Producer | Consumer |
!> |:------------------------|:---------|:---------|
!> | Column geometry, topology, water, and boundary work state | [[colmw]] | [[colmsm]] and [[colm]] |
!> | `LWORK`, `NBK`, `ISLK`, `QQQSL1` | [[linkw]] | [[linksm]] and [[link]] |
!> | `NWELL`, `QQQDUM` | [[linkw]] (irrigation hand-off) | [[linksm]] |
!>
!> @warning
!> Manual fields `CM57`, `CM59`, and `CM61` are read by [[cmrd]] into local
!> arrays which are discarded on return. Consequently [[phi]] still returns
!> `0.5D0` and [[disp]] still returns `3.0D-8`, irrespective of those input
!> records.
!> @endwarning
!>
!> @warning
!> `ISPLT` in [[is_cc]] has no assignment in the current source, so the
!> contaminant plant-uptake path depends on undefined logical state.
!> @endwarning
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1993--1998 | GP / RAH / SB | 3.4--4.2 | Developed and reorganised the contaminant transport routines. |
!> | 2008-12 | JE | 4.3.5F90 | Created this module while converting the former CM `COLM` and `LINK` Fortran sources to Fortran 90. |
!> | 2020-03-05 | SvB | - | Replaced the complete `SGLOBAL` include with selected imports. |
!> @endhistory
MODULE CMmod
   USE SGLOBAL, ONLY: &
      nlf => total_no_links, area => cellarea, NEL => total_no_elements, &
      ZERO, ONE, TWO, HALF, DYQQ, DXQQ, ZGRUND

   USE mod_time_control, ONLY: DTUZ, TIH, sim_time => UZNOW
   USE mod_error, ONLY: RAISE_ERROR
   USE tolerance_testing, ONLY: notzero, iszero, gtzero, ltzero, gezero, idimje

   USE OCMOD2, ONLY: hrf => hrfzz
   USE AL_C
   USE AL_G
   USE IS_CC
   USE UTILSMOD, ONLY: TRIDAG
   USE IS_CC
   USE mod_load_filedata, ONLY: ALALLI, ALREDC, ALREDF, ALREDI, ALREDL, ALRED2
   USE UTILSMOD, ONLY: DCOPY
   USE MNMOD, only: MNCONT, MNINITIALISE, MNISINITIALISED
   USE mod_state_store, ONLY: state_store
   IMPLICIT NONE

   INTEGER :: JBK       !! Current bank side, 1 or 2, shared by the column preparation and solve paths.
   INTEGER :: JFLINK    !! Face of the adjacent link for the current bank column.
   INTEGER :: JSOL(LLEE) !! Soil-type number for each current local column cell.
   INTEGER :: NWORK(4)  !! Adjacent element number for each face of the current column.
   INTEGER :: NLINKA    !! Link adjacent to the current bank column, or zero for an ordinary land column.
   INTEGER :: NCWELL    !! Well/spring element associated with the current column, or zero.
   DOUBLEPRECISION :: VELDUM(LLEE) !! Bank-width correction applied to current local vertical-flow terms.
   DOUBLEPRECISION :: QQQWEL       !! Current well/spring water rate used by [[colmsm]].
   DOUBLEPRECISION :: QQQWL1       !! New well/spring water rate prepared by [[colmw]].
   DOUBLEPRECISION :: QQRV(LLEE)   !! Bank-to-link lateral water rates by local cell.
   DOUBLEPRECISION :: ROH(LLEE)    !! Fraction of a bank/link composite cell assigned to the bank column.
   LOGICAL :: ISBDY(4)             !! True where the corresponding current-column face is a catchment boundary.
   INTEGER :: count = 0            !! Unused legacy module counter; [[snl3]] owns its active saved warning counter.
   INTEGER :: LWORK(6)             !! Up to three adjacent-link entries at each end of the current link.
   INTEGER :: NBK(2)               !! Bank-column element numbers on the two sides of the current link.
   INTEGER :: nwell                !! Current link irrigation-well number, set by [[linkw]] for [[linksm]].
   LOGICAL :: islk(2)              !! True where the corresponding end of the current link connects to another link.
   DOUBLEPRECISION :: qqqdum       !! Current link well inflow rate, set by [[linkw]] for [[linksm]].
   DOUBLEPRECISION :: QQQSL1       !! Current effective rainfall input rate to the link, using the contaminant sign convention.
   !> Concentration of the flow from bank to stream; [[colmsm]] keeps it until the next bank column.
   DOUBLEPRECISION :: bank_flow_concentration = 0.0D0

   PRIVATE
   PUBLIC :: CMSIM, CMRD, start_nitrate, cm_state
CONTAINS

   !> Writes or reads the state of the contaminant component, which must be initialised.
   !>
   !> Most of it are values of the previous step, because the solution uses their change over the step.
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Initial version. |
   !> @endhistory
   SUBROUTINE cm_state(store)
      USE MOD_PARAMETERS, ONLY: I_P
      USE CONT_CC, ONLY: NCON, CCCC, CCCCO, SSSS, SSSSO, CCAPIO, IIICFO, CCCCW, RSW, RSWC, RSWT, FSF, FSFC, FSFT, FCPBKO, GCPBKO
      USE COLM_CO, ONLY: DSWO, QIO, QQRFO, RSZWLO, ZONEO, GGAMMO, QQQSWO, QQO, UUAJPO, VSTHEO
      USE SED_CS, ONLY: NSED
      USE SED_CO, ONLY: DLSO, GNUO, FBETAO, FDELO, FBBEDO, FBTSDO
      USE LINK_CW, ONLY: ACPBDO, ACPSFO, THBED, THBEDO
      USE PLANT_CC, ONLY: BCPAA, BCPBB, GMCBBO, PFONE, NPL

      TYPE(state_store), INTENT(INOUT) :: store !! Hotstart file.

      INTEGER(KIND=I_P) :: i
      CHARACTER(LEN=8) :: suffix !! Number of the contaminant.

      ! concentrations
      DO i = 1, NCON
         WRITE (suffix, '(A,I0)') '_', i
         CALL store%item('contaminants/dynamic'//TRIM(suffix), CCCC(1:NEL, :, i))
         CALL store%item('contaminants/dynamic_previous'//TRIM(suffix), CCCCO(1:NEL, :, i))
         CALL store%item('contaminants/dead_space'//TRIM(suffix), SSSS(1:NEL, :, i))
         CALL store%item('contaminants/dead_space_previous'//TRIM(suffix), SSSSO(1:NEL, :, i))
         CALL store%item('contaminants/bank_factor_dynamic'//TRIM(suffix), FCPBKO(:, :, :, i))
         CALL store%item('contaminants/bank_factor_dead_space'//TRIM(suffix), GCPBKO(:, :, :, i))
      END DO
      CALL store%item('contaminants/rain_previous', CCAPIO(1:NCON))
      CALL store%item('contaminants/dry_deposition_previous', IIICFO(1:NCON))
      CALL store%item('contaminants/well_water', CCCCW(1:NEL, 1:NCON))
      CALL store%item('contaminants/bank_flow', bank_flow_concentration)

      ! retardation factors of the surface water and their derivatives
      CALL store%item('contaminants/surface_factor', RSW(1:NEL, 1:NCON))
      CALL store%item('contaminants/surface_factor_by_concentration', RSWC(1:NEL, 1:NCON))
      CALL store%item('contaminants/surface_factor_by_time', RSWT(1:NEL, 1:NCON))
      CALL store%item('contaminants/stream_factor', FSF(1:NLF, 1:NCON))
      CALL store%item('contaminants/stream_factor_by_concentration', FSFC(1:NLF, 1:NCON))
      CALL store%item('contaminants/stream_factor_by_time', FSFT(1:NLF, 1:NCON))

      ! water in the columns, previous step
      CALL store%item('contaminants/surface_depth', DSWO)
      CALL store%item('contaminants/net_rain_flow', QIO)
      CALL store%item('contaminants/base_flow', QQRFO)
      CALL store%item('contaminants/well_flow', RSZWLO)
      CALL store%item('contaminants/column_depth', ZONEO)
      CALL store%item('contaminants/exchange_rate', GGAMMO)
      CALL store%item('contaminants/surface_flow', QQQSWO)
      CALL store%item('contaminants/lateral_flow', QQO)
      CALL store%item('contaminants/vertical_flow', UUAJPO)
      CALL store%item('contaminants/theta', VSTHEO)

      ! sediment and river bed, previous step
      CALL store%item('contaminants/loose_depth', DLSO(1:NEL))
      CALL store%item('contaminants/erosion_rate', GNUO(1:NEL))
      CALL store%item('contaminants/loose_fractions', FBETAO(1:NEL, 1:NSED))
      CALL store%item('contaminants/mobile_fractions', FDELO(1:NEL, 1:NSED))
      CALL store%item('contaminants/bed_fractions', FBBEDO(1:NLF, 1:NSED))
      CALL store%item('contaminants/deposited_fractions', FBTSDO(1:NLF, 1:NSED))
      CALL store%item('contaminants/bed_area', ACPBDO(1:NLF))
      CALL store%item('contaminants/stream_area', ACPSFO(1:NLF))
      CALL store%item('contaminants/bed_theta', THBED(1:NLF))
      CALL store%item('contaminants/bed_theta_previous', THBEDO(1:NLF))

      IF (.NOT. ISPLT) RETURN
      DO i = 1, NCON
         WRITE (suffix, '(A,I0)') '_', i
         CALL store%item('contaminants/plant_a'//TRIM(suffix), BCPAA(1:NEL, :, i))
         CALL store%item('contaminants/plant_b'//TRIM(suffix), BCPBB(1:NEL, :, i))
      END DO
      CALL store%item('contaminants/plant_mass_previous', GMCBBO(1:NEL, :))
      CALL store%item('contaminants/plant_cover', PFONE(1:NEL, :))
      CALL store%item('contaminants/plant_types', NPL(1:NEL))

   END SUBROUTINE cm_state

!> @brief Reads the contaminant data file and initialises contaminant controls.
!>
!> The record sequence is the one documented in the user manual's
!> *Contaminant Migration Components* section:
!>
!> | Records | Current destination |
!> |:--------|:--------------------|
!> | `CM1`--`CM5` | Title, `NCON`, and the base-boundary selector `ISFLXB` in [[is_cc]]. |
!> | `CM7`--`CM11` | Default and exceptional bottom contaminant cells in `NCOLMB`; `-1` selects `NLYRBE`. |
!> | `CM13`--`CM23` | Nonlinear-adsorption flag `ISADNL`, bed depths, and property-table counts. |
!> | `CM25`--`CM26e` | Uniform or category/depth-dependent initial concentrations. |
!> | `CM27`--`CM39` | Rain, external-flow, base, and dry-deposition boundary data. |
!> | `CM41`--`CM55` | Soil fractions, reaction/exchange constants, distribution coefficients, and adsorption-site fractions. |
!> | `CM57`--`CM61` | Local mobile-water, diffusion, and dispersivity tables which are read but not retained. |
!>
!> With `ISFLXB` true, `CM33` and `CM37` populate `CCAPR`, the
!> concentration convected by base flux. Otherwise they populate the prescribed
!> base-cell concentration `CCAPB`. Spatial initial conditions retain the link
!> default in `CCAPIN`; the assignment of link entries in `NCATTY` remains
!> commented out in current code.
!>
!> `CMD` is opened/closed through `ALRED2`; the title is echoed on `CPR`.
!> Invalid dimensions, element/soil/contaminant indices, or workspace demands
!> call `ERROR` with fatal codes 2101, 2102, or 3001--3008. `IDUM` and `DUMMY`
!> are caller-owned work arrays and their contents are not preserved.
!>
!> @warning `PHIDAT`, `DIFDAT`, and `DISPDT` are local arrays and are
!> discarded. See [[phi]] and [[disp]].
!> @endwarning
!>
!> @note `ISFLXB` and `ISADNL` are the [[is_cc]] module flags consumed by the
!> transport solvers; they must not be redeclared locally (regression
!> introduced in 4.7.0).
!> @endnote
!>
!> @note The manual requires `DBDI>DBS` and also records an unexplained legacy
!> restriction that `DBDI` must not equal twice `DBI`. This routine reads both
!> bed depths but validates neither condition.
!> @endnote
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1995-02-01 | RAH | 3.4.2 | Created the CM reader represented by this routine. |
!> | 1995-03-22 | RAH | 3.4.2 | Recorded the routine in the legacy modification header. |
!> | 1997-05-01 | SB | 4.2 | Added the spatially distributed initial-condition input path. |
!> @endhistory
   SUBROUTINE CMRD(CMD, CPR, MAX_NUM_CATEGORY_TYPES, NCONEE, NELEE, NEL, NLF, NLFEE, NSEE, NS, &
                   NSEDEE, NSED, MAX_NUM_DATA_PAIRS, NX, NXEE, NYEE, NY, NLYRBE, ICMXY, ICMBK, &
                   ICMREF, BEXBK, LINKNS, NUM_CATEGORIES_TYPES, NCATTY, NCON, NCOLMB, NTAB, DBS, &
                   DBDI, CCAPI, CCAPE, CCAPR, CCAPB, TABLE_CONCENTRATION, TABLE_WATER_DEPTH, &
                   IIICF, SOFN, GNN, GGLMSO, ALPHBD, ALPHBS, KDDLS, ALPHA, FADS, ISCNSV, IDUM, &
                   DUMMY)

      USE CONT_CC, ONLY: CCAPIN

      IMPLICIT NONE

      ! Input arguments
      INTEGER, INTENT(IN) :: CMD                    !! CM input unit.
      INTEGER, INTENT(IN) :: CPR                    !! CM print and diagnostic unit.
      INTEGER, INTENT(IN) :: MAX_NUM_CATEGORY_TYPES !! Allocated maximum number of spatial categories.
      INTEGER, INTENT(IN) :: NCONEE                 !! Allocated contaminant dimension.
      INTEGER, INTENT(IN) :: NELEE                  !! Allocated element/workspace dimension.
      INTEGER, INTENT(IN) :: NEL                    !! Active element count.
      INTEGER, INTENT(IN) :: NLF                    !! Active channel-link count.
      INTEGER, INTENT(IN) :: NLFEE                  !! Allocated channel-link dimension.
      INTEGER, INTENT(IN) :: NSEE                   !! Allocated soil-type dimension.
      INTEGER, INTENT(IN) :: NS                     !! Active soil-type count.
      INTEGER, INTENT(IN) :: NSEDEE                 !! Allocated sediment-fraction dimension.
      INTEGER, INTENT(IN) :: NSED                   !! Active sediment-fraction count.
      INTEGER, INTENT(IN) :: MAX_NUM_DATA_PAIRS     !! Allocated depth/concentration pairs per category.
      INTEGER, INTENT(IN) :: NX                     !! Active grid-cell count in the x direction.
      INTEGER, INTENT(IN) :: NXEE                   !! Allocated grid dimension in the x direction.
      INTEGER, INTENT(IN) :: NYEE                   !! Allocated grid dimension in the y direction.
      INTEGER, INTENT(IN) :: NY                     !! Active grid-cell count in the y direction.
      INTEGER, INTENT(IN) :: ICMXY(NXEE, NY)        !! Grid-cell to element-number map.
      INTEGER, INTENT(IN) :: ICMBK(NLFEE, 2)        !! Link to left/right bank-element map.
      INTEGER, INTENT(IN) :: ICMREF(NELEE, 4, 2:2)  !! Element reference map passed to the category reader.
      INTEGER, INTENT(IN) :: NLYRBE(NLF + 1:NEL)    !! Base VSS layer for every land column.
      LOGICAL, INTENT(IN) :: BEXBK                  !! True when explicit bank elements are present.
      LOGICAL, INTENT(IN) :: LINKNS(NLFEE)          !! True for north--south channel links.

      ! Output arguments
      INTEGER, INTENT(OUT) :: NCON !! Number of simulated contaminants read from `CM3`.
      INTEGER, INTENT(OUT) :: NUM_CATEGORIES_TYPES(NCONEE) !! Spatial category count by contaminant.
      INTEGER, INTENT(OUT) :: NCATTY(NELEE, NCONEE) !! Spatial category by element and contaminant.
      INTEGER, INTENT(OUT) :: NCOLMB(NLF + 1:NEL) !! Bottom contaminant cell by land column.
      INTEGER, INTENT(OUT) :: NTAB(MAX_NUM_CATEGORY_TYPES, NCONEE) !! Depth-table length by category and contaminant.
      DOUBLE PRECISION, INTENT(OUT) :: DBS !! Depth to the base of the bed-surface layer (m).
      DOUBLE PRECISION, INTENT(OUT) :: DBDI !! Initial depth to the base of the deep-bed layer (m).
      DOUBLE PRECISION, INTENT(OUT) :: CCAPI(NCONEE) !! Rainfall concentration by contaminant.
      DOUBLE PRECISION, INTENT(OUT) :: CCAPE(NELEE, NCONEE) !! External-flow concentration by element and contaminant.
      DOUBLE PRECISION, INTENT(OUT) :: CCAPR(NELEE, NCONEE) !! Concentration convected through a flux base boundary.
      DOUBLE PRECISION, INTENT(OUT) :: CCAPB(NELEE, NCONEE) !! Prescribed base-cell concentration.
      DOUBLE PRECISION, INTENT(OUT) :: &
         TABLE_CONCENTRATION(MAX_NUM_CATEGORY_TYPES, &
                             MAX_NUM_DATA_PAIRS, NCONEE) !! Initial concentration by category/depth/contaminant.
      DOUBLE PRECISION, INTENT(OUT) :: &
         TABLE_WATER_DEPTH(MAX_NUM_CATEGORY_TYPES, MAX_NUM_DATA_PAIRS, NCONEE) !! Depth paired with each spatial concentration.
      DOUBLE PRECISION, INTENT(OUT) :: IIICF(NCONEE) !! Dry-deposition rate by contaminant.
      DOUBLE PRECISION, INTENT(OUT) :: SOFN(NSEE, 3) !! Three default sediment-size fractions by soil type.
      DOUBLE PRECISION, INTENT(OUT) :: GNN(NCONEE) !! Freundlich isotherm power by contaminant.
      DOUBLE PRECISION, INTENT(OUT) :: GGLMSO(NCONEE) !! Chemical decay coefficient by contaminant.
      DOUBLE PRECISION, INTENT(OUT) :: ALPHBD(NCONEE) !! Exchange coefficient between the two channel-bed layers.
      DOUBLE PRECISION, INTENT(OUT) :: ALPHBS(NCONEE) !! Exchange coefficient between channel water and bed surface.
      DOUBLE PRECISION, INTENT(OUT) :: &
         KDDLS(NSEDEE, NCONEE) !! Reference distribution coefficient by sediment fraction and contaminant.
      DOUBLE PRECISION, INTENT(OUT) :: ALPHA(NSEE, NCONEE) !! Dynamic/dead-space soil exchange coefficient.
      DOUBLE PRECISION, INTENT(OUT) :: FADS(NSEE, NCONEE) !! Fraction of adsorption sites in the dynamic region.
      LOGICAL, INTENT(OUT) :: ISCNSV(NCONEE) !! True where spatial initial concentrations are read for a contaminant.

      ! Workspace arguments
      INTEGER, DIMENSION(NXEE*NYEE), INTENT(INOUT) :: IDUM !! Integer input workspace; contents are overwritten.
      DOUBLE PRECISION, DIMENSION(NELEE), INTENT(INOUT) :: DUMMY !! Real input workspace; contents are overwritten.

      ! Locals, etc
      INTEGER, PARAMETER :: FATAL = 1

      INTEGER :: rubbish(1, 1), j
      INTEGER :: I, IEL, INDX, NC, NCBC, NCED, NCLBND, NCONCM, NCONT
      INTEGER :: NDATA, NFEX, NMAX(3), NREQ, NSCM, NSEDCM, NTB, NTBL, SOIL
      LOGICAL :: LDUM(1) !! One-value logical input buffer.
      ! NB: ISFLXB (CM5) and ISADNL (CM13) are the [[is_cc]] module flags and must
      ! not be redeclared here, otherwise the solvers never see the input values.
      CHARACTER(80)  :: CDUM(1)
      CHARACTER(132) :: MSG

      DOUBLE PRECISION :: PHIDAT(NSEE)        !! `CM57` mobile-water fractions, discarded on return.
      DOUBLE PRECISION :: DIFDAT(NCONEE)      !! `CM59` diffusion coefficients, discarded on return.
      DOUBLE PRECISION :: DISPDT(NSEE, NCONEE) !! `CM61` dispersivities, discarded on return.

      !----------------------------------------------------------------------*

      ! Preliminaries
      ! -------------
      !
      ! * Check status of data file
      CALL ALRED2(0, CMD, CPR, 'CMD')

      ! * Print title for contaminant simulation
      CALL ALREDC(0, CMD, CPR, ':CM1', 1, 1, CDUM)
      WRITE (CPR, '(/1X,A/)') CDUM(1)

      ! Some Static Data
      ! ----------------
      !
      ! * Number of contaminants
      CALL ALREDI(0, CMD, CPR, ':CM3', 1, 1, IDUM)
      NCON = IDUM(1)

      ! * Flux boundary condition at base of column?
      CALL ALREDL(0, CMD, CPR, ':CM5', 1, 1, LDUM)
      ISFLXB = LDUM(1)

      ! Bottom Cell Data
      ! ----------------
      !
      ! * Default cell number at base of columns (-1 special: see below)
      CALL ALREDI(0, CMD, CPR, ':CM7', 1, 1, IDUM)
      NCED = IDUM(1)

      ! * Number of columns where bottom cell number is not default value
      CALL ALREDI(0, CMD, CPR, ':CM9', 1, 1, IDUM)
      NCLBND = IDUM(1)

      IF (NCLBND > 0) THEN
         ! * Column numbers & bottom cell numbers for those columns
         NREQ = 2*NCLBND
         IF (NREQ > NELEE) THEN
            WRITE (MSG, 9809) NELEE, NREQ, 'non-default columns', 'CM9: NCLBND ', NCLBND
            CALL RAISE_ERROR(FATAL, 3001, CPR, 0, 0, MSG, sim_time)
         END IF
         CALL ALREDI(0, CMD, CPR, ':CM11', 2, NCLBND, IDUM)
      END IF

      ! * Assemble the above information: set the default ...
      DO IEL = NLF + 1, NEL
         IF (NCED == -1) THEN
            ! * special case
            NCOLMB(IEL) = NLYRBE(IEL)
         ELSE
            NCOLMB(IEL) = NCED
         END IF
      END DO

      ! ... then overwrite any non-default columns
      INDX = 1
      DO I = 1, NCLBND
         IEL = IDUM(INDX)
         IF (IEL <= NLF .OR. IEL > NEL) THEN
            WRITE (MSG, 9811) IEL, 'CM11', 'column element'
            CALL RAISE_ERROR(FATAL, 3002, CPR, 0, 0, MSG, sim_time)
         END IF
         NCOLMB(IEL) = IDUM(INDX + 1)
         INDX = INDX + 2
      END DO

      ! More Static & Initialization Data
      ! ---------------------------------
      !
      ! * Non-linear adsorption?
      CALL ALREDL(0, CMD, CPR, ':CM13', 1, 1, LDUM)
      ISADNL = LDUM(1)

      ! * Depth of bed surface layer
      CALL ALREDF(0, CMD, CPR, ':CM15', 1, 1, DUMMY)
      DBS = DUMMY(1)

      ! * Initial depth of bed deep layer
      CALL ALREDF(0, CMD, CPR, ':CM17', 1, 1, DUMMY)
      DBDI = DUMMY(1)

      ! Local Data
      ! ----------
      !
      ! * Number of contaminants for which there are property data
      CALL ALREDI(0, CMD, CPR, ':CM19', 1, 1, IDUM)
      NCONCM = IDUM(1)

      ! * Number of soil types for which there are contaminant data
      CALL ALREDI(0, CMD, CPR, ':CM21', 1, 1, IDUM)
      NSCM = IDUM(1)

      ! * Number of sediment sizes for which there are contaminant data
      CALL ALREDI(0, CMD, CPR, ':CM23', 1, 1, IDUM)
      NSEDCM = IDUM(1)

      ! * Set maximum admissible values for the above
      NMAX(1) = MIN(NCONEE, NELEE)
      nmax(2) = nsee
      nmax(3) = nsedee

      ! Initial Conditions
      ! ------------------
      !
      IF (NCONCM < 1 .OR. NCONCM > NMAX(1)) THEN
         WRITE (MSG, 9819) 'contaminants', 'CM19: NCONCM', NCONCM, NMAX(1)
         CALL RAISE_ERROR(FATAL, 3003, CPR, 0, 0, MSG, sim_time)
      END IF

      DO I = 1, NCONCM

         ! Is the initial contaminant concentration spatially variable ?
         CALL ALREDL(0, CMD, CPR, ':CM25', 1, 1, LDUM)
         ISCNSV(I) = LDUM(1)

         IF (.NOT. ISCNSV(I)) THEN
            ! * Initial concentration throughout catchment
            CALL ALREDF(0, CMD, CPR, ':CM26', 1, 1, CCAPIN(I))
         ELSE
            ! * Initial concentration for link elements
            CALL ALREDF(0, CMD, CPR, ':CM26a', 1, 1, CCAPIN(I))
            DO J = 1, NLF
               !"" NCATTY (J, I) = CCAPIN (I)  !AD
            END DO

            ! * Find out how many typical element categories
            CALL ALREDI(0, CMD, CPR, ':CM26b', 1, 1, IDUM)
            NUM_CATEGORIES_TYPES(I) = IDUM(1)

            IF ((NUM_CATEGORIES_TYPES(I) > MAX_NUM_CATEGORY_TYPES) .OR. &
                (NUM_CATEGORIES_TYPES(I) <= 0)) THEN
               CALL RAISE_ERROR(FATAL, 2101, CPR, 0, 0, 'Error in NUM_CATEGORIES_TYPES in :CM26 in CM data file', sim_time)
            END IF

            ! * Read the category type for each element into the element number
            CALL ALALLI(NUM_CATEGORIES_TYPES(I), CMD, CPR, ':CM26c', NEL, NLF, NX, NY, NELEE, &
                        NLFEE, NXEE, ICMXY, ICMBK, ICMREF, BEXBK, LINKNS, NCATTY(NLF + 1, I), &
                        IDUM)

            ! * Table of values for each typical element
            DO NC = 1, NUM_CATEGORIES_TYPES(I)
               CALL ALREDI(0, CMD, CPR, ':CM26d', 1, 1, rubbish)
               ntbl = rubbish(1, 1)

               NTAB(NC, I) = NTBL
               IF ((NTBL > MAX_NUM_DATA_PAIRS) .OR. (NTBL <= 0)) THEN
                  CALL RAISE_ERROR(FATAL, 2102, CPR, 0, 0, 'Error in NTBL in :CM26a in CM data file', sim_time)
               END IF

               NDATA = NTBL*2
               CALL ALREDF(0, CMD, CPR, ':CM26e', NDATA, 1, DUMMY)

               DO NTB = 1, NTBL
                  TABLE_WATER_DEPTH(NC, NTB, I) = DUMMY(2*NTB - 1)
                  TABLE_CONCENTRATION(NC, NTB, I) = DUMMY(2*NTB)
               END DO
            END DO
         END IF

      END DO

      ! Boundary Conditions
      ! -------------------
      !
      ! * Concentrations in rainfall
      CALL ALREDF(0, CMD, CPR, ':CM27', NCONCM, 1, CCAPI)

      ! * Number of columns which receive flow from outside catchment
      CALL ALREDI(0, CMD, CPR, ':CM29', 1, 1, IDUM)
      NFEX = IDUM(1)

      IF (NFEX > 0) THEN
         ! * Numbers of those columns, and concentrations in the flows
         ! * (read list index as extra column of floating-point data)
         NREQ = (1 + NCONCM)*NFEX
         IF (NREQ > NELEE) THEN
            WRITE (MSG, 9809) NELEE, NREQ, 'flow-receiving columns', 'CM29: NFEX', NFEX
            CALL RAISE_ERROR(FATAL, 3001, CPR, 0, 0, MSG, sim_time)
         END IF
         CALL ALREDF(0, CMD, CPR, ':CM31', 1 + NCONCM, NFEX, DUMMY)
      END IF

      ! * Assemble the above info
      ! Replaced ALINIT with array slices
      CCAPE(NLF + 1:NEL, 1:NCONCM) = 0.0D0

      INDX = 1
      DO I = 1, NFEX
         IEL = NINT(DUMMY(INDX))
         IF (IEL <= NLF .OR. IEL > NEL) THEN
            WRITE (MSG, 9811) IEL, 'CM31', 'column element'
            CALL RAISE_ERROR(FATAL, 3002, CPR, 0, 0, MSG, sim_time)
         END IF
         CALL DCOPY(NCONCM, DUMMY(INDX + 1), 1, CCAPE(IEL, 1), NELEE)
         INDX = INDX + 1 + NCONCM
      END DO

      ! * Default concentration at or convected into bases of columns
      CALL ALREDF(0, CMD, CPR, ':CM33', NCONCM, 1, DUMMY)

      ! Replaced ALINIT with array slices
      DO NCONT = 1, NCONCM
         IF (ISFLXB) THEN
            CCAPR(NLF + 1:NEL, NCONT) = DUMMY(NCONT)
         ELSE
            CCAPB(NLF + 1:NEL, NCONT) = DUMMY(NCONT)
         END IF
      END DO

      ! * Number of columns where base concentration is not default value
      CALL ALREDI(0, CMD, CPR, ':CM35', 1, 1, IDUM)
      NCBC = IDUM(1)

      IF (NCBC > 0) THEN
         ! * Numbers and concentrations for those columns
         ! * (read list index as extra column of floating-point data)
         NREQ = (1 + NCONCM)*NCBC
         IF (NREQ > NELEE) THEN
            WRITE (MSG, 9809) NELEE, NREQ, 'non-default columns', 'CM35: NCBC ', NCBC
            CALL RAISE_ERROR(FATAL, 3001, CPR, 0, 0, MSG, sim_time)
         END IF

         CALL ALREDF(0, CMD, CPR, ':CM37', 1 + NCONCM, NCBC, DUMMY)
         INDX = 1

         DO I = 1, NCBC
            IEL = NINT(DUMMY(INDX))
            IF (IEL <= NLF .OR. IEL > NEL) THEN
               WRITE (MSG, 9811) IEL, 'CM37', 'column element'
               CALL RAISE_ERROR(FATAL, 3002, CPR, 0, 0, MSG, sim_time)
            END IF

            IF (ISFLXB) THEN
               CALL DCOPY(NCONCM, DUMMY(INDX + 1), 1, CCAPR(IEL, 1), NELEE)
            ELSE
               CALL DCOPY(NCONCM, DUMMY(INDX + 1), 1, CCAPB(IEL, 1), NELEE)
            END IF

            INDX = INDX + 1 + NCONCM
         END DO
      END IF

      ! * Rate of dry deposition, for each contaminant
      CALL ALREDF(0, CMD, CPR, ':CM39', NCONCM, 1, IIICF)

      ! Some Soil Properties
      ! --------------------
      !
      IF (NSCM < 1 .OR. NSCM > NMAX(2)) THEN
         WRITE (MSG, 9819) 'soil types', 'CM21: NSCM', NSCM, NMAX(2)
         CALL RAISE_ERROR(FATAL, 3004, CPR, 0, 0, MSG, sim_time)
      END IF

      ! * 3 size fractions (used only if SY module inactive)
      ! * (read soil index as extra column of floating-point data)
      CALL ALREDF(0, CMD, CPR, ':CM41', 4, NSCM, DUMMY)
      INDX = 1
      DO I = 1, NSCM
         SOIL = NINT(DUMMY(INDX))
         IF (SOIL < 1 .OR. SOIL > NSCM) THEN
            WRITE (MSG, 9811) SOIL, 'CM41', 'soil type'
            CALL RAISE_ERROR(FATAL, 3006, CPR, 0, 0, MSG, sim_time)
         END IF
         CALL DCOPY(3, DUMMY(INDX + 1), 1, SOFN(SOIL, 1), NSEE)
         INDX = INDX + 4
      END DO

      ! Some Contaminant Properties
      ! ---------------------------
      !
      ! * Freundlich isotherm power constant
      CALL ALREDF(0, CMD, CPR, ':CM43', NCONCM, 1, GNN)

      ! * Chemical decay constant
      CALL ALREDF(0, CMD, CPR, ':CM45', NCONCM, 1, GGLMSO)

      ! * Coefficients for exchange between bed layers
      CALL ALREDF(0, CMD, CPR, ':CM47', NCONCM, 1, ALPHBD)

      ! * Coefficients for exchange between water and bed
      CALL ALREDF(0, CMD, CPR, ':CM49', NCONCM, 1, ALPHBS)

      ! More Contaminant/Sediment/Soil Properties
      ! -----------------------------------------
      !
      IF (NSEDCM < 1 .OR. NSEDCM > NMAX(3)) THEN
         WRITE (MSG, 9819) 'sediment sizes', 'CM23: NSEDCM', NSEDCM, NMAX(3)
         CALL RAISE_ERROR(FATAL, 3005, CPR, 0, 0, MSG, sim_time)
      END IF

      ! * Reference Kd for each particle size
      ! * (read contaminant index as extra column of floating-point data)
      CALL ALREDF(0, CMD, CPR, ':CM51', 1 + NSEDCM, NCONCM, DUMMY)
      INDX = 1
      DO I = 1, NCONCM
         NCONT = NINT(DUMMY(INDX))
         IF (NCONT < 1 .OR. NCONT > NCONCM) THEN
            WRITE (MSG, 9811) NCONT, 'CM51', 'contaminant number'
            CALL RAISE_ERROR(FATAL, 3007, CPR, 0, 0, MSG, sim_time)
         END IF
         CALL DCOPY(NSEDCM, DUMMY(INDX + 1), 1, KDDLS(1, NCONT), 1)
         INDX = INDX + 1 + NSEDCM
      END DO

      ! * Coefficients for exchange between soil regions
      CALL ALREDF(0, CMD, CPR, ':CM53', 1 + NSCM, NCONCM, DUMMY)
      INDX = 1
      DO I = 1, NCONCM
         NCONT = NINT(DUMMY(INDX))
         IF (NCONT < 1 .OR. NCONT > NCONCM) THEN
            WRITE (MSG, 9811) NCONT, 'CM53', 'contaminant number'
            CALL RAISE_ERROR(FATAL, 3007, CPR, 0, 0, MSG, sim_time)
         END IF
         CALL DCOPY(NSCM, DUMMY(INDX + 1), 1, ALPHA(1, NCONT), 1)
         INDX = INDX + 1 + NSCM
      END DO

      ! * Fraction of adsorption sites in dynamic region
      CALL ALREDF(0, CMD, CPR, ':CM55', 1 + NSCM, NCONCM, DUMMY)
      INDX = 1
      DO I = 1, NCONCM
         NCONT = NINT(DUMMY(INDX))
         IF (NCONT < 1 .OR. NCONT > NCONCM) THEN
            WRITE (MSG, 9811) NCONT, 'CM55', 'contaminant number'
            CALL RAISE_ERROR(FATAL, 3007, CPR, 0, 0, MSG, sim_time)
         END IF
         CALL DCOPY(NSCM, DUMMY(INDX + 1), 1, FADS(1, NCONT), 1)
         INDX = INDX + 1 + NSCM
      END DO

      ! * Fraction of pore water in dynamic region
      CALL ALREDF(0, CMD, CPR, ':CM57', NSCM, 1, PHIDAT)

      ! * Diffusion coefficient
      CALL ALREDF(0, CMD, CPR, ':CM59', NCONCM, 1, DIFDAT)

      ! * Dispersivity
      CALL ALREDF(0, CMD, CPR, ':CM61', 1 + NSCM, NCONCM, DUMMY)
      INDX = 1
      DO I = 1, NCONCM
         NCONT = NINT(DUMMY(INDX))
         IF (NCONT < 1 .OR. NCONT > NCONCM) THEN
            WRITE (MSG, 9811) NCONT, 'CM61', 'contaminant number'
            CALL RAISE_ERROR(FATAL, 3007, CPR, 0, 0, MSG, sim_time)
         END IF
         CALL DCOPY(NSCM, DUMMY(INDX + 1), 1, DISPDT(1, NCONT), 1)
         INDX = INDX + 1 + NSCM
      END DO

      ! Epilogue
      ! -----------
      !
      ! * Close the data file
      CALL ALRED2(1, CMD, CPR, 'CMD')

      ! * Is everything defined?
      IF (NCONCM < NCON .OR. NSCM < NS .OR. NSEDCM < NSED) THEN
         WRITE (MSG, 9800) NCONCM, NSCM, NSEDCM, NCON, NS, NSED
         CALL RAISE_ERROR(FATAL, 3008, CPR, 0, 0, MSG, sim_time)
      END IF

      RETURN

      ! Formats
      ! -------
      !
9800  FORMAT('No. of contaminants/soils/sediments with data', &
             ' (CM19-23: NCONCM/NSCM/NSEDCM = ', 2(I3, '/'), I3, ')', &
             ' must be at least ', 2(I3, '/'), I3)

9809  FORMAT('Insufficient workspace (have NELEE =', I6, ', need', I6, ')', &
             ' for the number of ', A, ' given (', A, ' =', I6, ')')

9811  FORMAT('Index', I6, ' (given as part of data item ', A, ')', &
             ' is not a valid ', A)

9819  FORMAT('Number of ', A, ' with data (', A, ' =', I6, ')', &
             ' must be positive & not greater than', I6)

   END SUBROUTINE CMRD

!> @brief Advances every active contaminant through the catchment for one timestep.
!>
!> If `ISSDON` is false, the routine first reconstructs the two link-end flows
!> from `QOC`: north--south links use `(-QOC(:,2),QOC(:,4))`, and east--west
!> links use `(-QOC(:,1),QOC(:,3))`. It then establishes the dimensionless
!> contaminant timestep
!>
!> \[
!> TSE = D0\,DTUZ/Z2SQ .
!> \]
!>
!> When `ISMN` is true, the first call performs [[mnmod:mninitialise]] but does
!> not advance the MN processes; later calls run [[mnmod:mncont]]. The optional
!> plant preparation follows, after which `ISORT` determines the serial sweep:
!> land elements call [[colmw]] then [[colmsm]], and links call [[linkw]] then
!> [[linksm]]. Finally the current link and column concentrations are copied to
!> `CCCCO`/`SSSSO` for the next time level. `RSZWLO` is refreshed from `QVSWEL`
!> inside every contaminant pass, so the same assignment is repeated `NCON`
!> times for each land element.
!>
!> @note The initialization-only first MN call is intentional legacy behaviour.
!> That contaminant solve uses the zero source/sink terms produced by
!> `MNINITIALISE`; the first MN process timestep occurs on the following
!> `CMSIM` call.
!> @endnote
!>
!> @warning Plant preparation is gated by the currently unassigned `ISPLT`
!> module flag described in [[is_cc]].
!> @endwarning
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1994-10-03 | RAH | 3.4.1 | Brought the former `AL.P` implicit declarations into the routine. |
!> | 1995-03-22 | RAH | 4.0 | Replaced `RSZWEL` with `QVSWEL` for VSS. |
!> | 1997-03-13 | RAH | 4.1 | Added explicit typing. |
!> | 2025-09-23 | SB | - | Added the mineral-nitrogen call and source/sink coupling. |
!> | 2026-12-23 | SvB | - | Added the start of the contaminant simulation for the nitrate component. |
!> @endhistory
   SUBROUTINE CMSIM(ISSDON, start_time)

      ! Commons and constants
      USE SED_CS
      USE CONT_CC
      USE COLM_C1
      USE COLM_CO
      USE COLM_CG
      USE LINK_CW
      USE PLANT_CC
      USE mod_time_control, ONLY: UZNOW
      USE MOD_PARAMETERS, ONLY: R8P

      IMPLICIT NONE

      ! Input arguments
      LOGICAL, INTENT(IN) :: ISSDON !! True when sediment transport has already supplied current link flows.
      REAL(KIND=R8P), INTENT(IN) :: start_time !! Start of the contaminant simulation (h since the start of the run).

      ! Locals
      INTEGER :: NLINK, NDUM, NELM, NCONT, NCE

      !----------------------------------------------------------------------*

      ! IF THE SEDIMENT CODE IS NOT RUNNING, SET UP FLOWS INTO LINKS
      IF (.NOT. ISSDON) THEN
         link_flow_loop: DO NLINK = 1, NLF
            IF (LINKNS(NLINK)) THEN
               QLINK(NLINK, 1) = -QOC(NLINK, 2)
               QLINK(NLINK, 2) = QOC(NLINK, 4)
            ELSE
               QLINK(NLINK, 1) = -QOC(NLINK, 1)
               QLINK(NLINK, 2) = QOC(NLINK, 3)
            END IF
         END DO link_flow_loop
      END IF

      ! SET NON-DIMENSIONED TIME STEP
      TSE = D0*DTUZ/Z2SQ

      ! SB 230925 call nitrate component
      IF (ismn) THEN
         ! Modern Fix: Replaced 'ICMREF(1,5)' with explicit array slice 'ICMREF(1:NEL, 5)'
         ! to prevent rank-mismatch and AD aliasing compiler crashes.
         IF (.NOT. MNISINITIALISED()) THEN
            CALL start_nitrate(start_time)
         ELSE
            CALL MNCONT(MNFC, MNFN, MNPR, MNOUT1, MNOUT2, NCETOP, NEL, NLF, NS, NV, NX, NY, &
                        ICMBK, ICMREF(1:NEL, 5), ICMXY, NCOLMB, NLYR, NRD, NLYRBT, NTSOIL, &
                        D0, TIH, RHOPL, Z2, DELONE, DXQQ, DYQQ, VSPOR, DELTAZ, RDF, ZVSNOD, BEXBK, LINKNS, &
                        DTUZ, uznow, CLAI, CCCC, PNETTO, SSSS, VSPSI, VSTHE, VSTHEO, SSS1, SSS2)
         END IF
      END IF

      ! Prepare for plant uptake calculations
      IF (ISPLT) CALL PLPREP

      ! STEP THROUGH COLUMNS AND LINKS UPDATING THE CONCENTRATIONS IN THE
      ! CATCHMENT ARRAYS CCCC AND SSSS
      update_loop: DO NDUM = 1, NEL
         NELM = ISORT(NDUM)
         IF (NELM > NLF) THEN
            CALL COLMW(NELM)
            CALL COLMSM(NELM)
         ELSE
            CALL LINKW(NELM)
            CALL LINKSM(NELM)
         END IF
      END DO update_loop

      ! SAVE THE NEW CONCENTRATIONS, FOR THE ENTIRE CATCHMENT, FOR USE AT THE NEXT TIME LEVEL
      ! High-Performance Fix: Replaced inner 'DO 12/14 NCE' loops with vectorized array slices
      contaminant_loop: DO NCONT = 1, NCON

         link_save_loop: DO NELM = 1, NLF
            DO NCE = NCETOP - 2, NCETOP
               CCCCO(NELM, NCE, NCONT) = CCCC(NELM, NCE, NCONT)
            END DO
         END DO link_save_loop

         column_save_loop: DO NELM = NLF + 1, NEL
            ! Put here temporarily after introduction of irrigation
            RSZWLO(NELM) = QVSWEL(NELM)

            DO NCE = NLYRBT(NELM, 1), NCETOP
               CCCCO(NELM, NCE, NCONT) = CCCC(NELM, NCE, NCONT)
               SSSSO(NELM, NCE, NCONT) = SSSS(NELM, NCE, NCONT)
            END DO
         END DO column_save_loop

      END DO contaminant_loop

   END SUBROUTINE CMSIM

   !> Reads the input of the nitrate component and sets its initial state.
   !>
   !> Called in the first step of [[cmsim]].
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Taken from [[cmsim]], so that a hotstart can call it before the main loop. |
   !> @endhistory
   SUBROUTINE start_nitrate(start_time)
      USE CONT_CC
      USE COLM_C1
      USE COLM_CG, ONLY: NCOLMB
      USE PLANT_CC
      USE MOD_PARAMETERS, ONLY: R8P

      REAL(KIND=R8P), INTENT(IN) :: start_time !! Start of the contaminant simulation (h since the start of the run).

      ! explicit slice of ICMREF, to avoid a rank mismatch
      CALL MNINITIALISE(MND, MNFC, MNFN, MNPL, MNPR, MNOUTPL, NCETOP, NCON, NEL, NLF, NS, NV, NX, NY, &
                        ICMBK, ICMREF(1:NEL, 5), ICMXY, NCOLMB, NLYR, NVC, NLYRBT, NTSOIL, &
                        D0, TIH, RHOPL, Z2, DELONE, DXQQ, DYQQ, VSPOR, DELTAZ, PLAI, ZVSNOD, &
                        BEXBK, LINKNS, CLAI, start_time, SSS1, SSS2)

   END SUBROUTINE start_nitrate

!> @brief Assembles and solves one contaminant balance for one soil column.
!>
!> Shared state prepared by [[colmw]] and [[colmsm]] defines cells
!> `NCEBOT:NCETOP`. For each cell, `COLM` assembles vertical advection and
!> dispersion, four-face lateral transport, dynamic/dead-space exchange,
!> dissolved and sorbed storage, decay/generation, plant and nitrate terms,
!> surface-water coupling, and the selected lower boundary condition.
!>
!> With mobile concentration (C_i), dead-space concentration (S_i), water
!> content \(\theta_i\), mobile fraction \(\phi_i\), dynamic sorption fraction
!> \(f_i\), distribution coefficient \(K_{d,i}\), and Freundlich power \(n\),
!> the old-state storage factors represented by the code are
!>
!> \[
!> F_C=\phi_i\theta_i+f_iK_{d,i}C_i^{n-1},\qquad
!> F_S=(1-\phi_i)\theta_i+(1-f_i)K_{d,i}S_i^{n-1}.
!> \]
!>
!> After mapping physical cells onto local indices, the two linearised rate
!> equations passed to [[slvclm]] are
!>
!> \[
!> FLT_i\Omega_{i-1}+ELT_i\Omega_i+DLT_i\Omega_{i+1}
!>       -GLT_i\epsilon_i=SLT_i,
!> \]
!> \[
!> PLT_i\epsilon_i-TLT_i\Omega_i=QLT_i.
!> \]
!>
!> The solved rates advance `CCAP` and `SCAP` by `TSE`; `WORKA` and `WORKB`
!> then correct the generation/storage terms for the solved nonlinear rates.
!> A flux lower boundary uses the convected `CCPRF`; the alternative replaces
!> the bottom mobile equation with the prescribed `CCAPB` concentration.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1994-10-03 | RAH | 3.4.1 | Brought the former `AL.P` implicit declarations into the routine. |
!> | 1995-05-09 | RAH | 4.0 | Incorporated `KSP` in `OCAPP` and `OCAPP1`. |
!> | 1997-03-13 | RAH | 4.1 | Added explicit typing and generic intrinsics. |
!> @endhistory
   SUBROUTINE COLM

      ! Commons and constants
      USE COLM_C1
      USE COLM_C2
      USE COLM_CC
      USE COLM_CC1

      IMPLICIT NONE

      ! Locals, etc
      INTEGER :: NC, J, NCADJ, NDUM
      DOUBLE PRECISION :: TTHT, TTHT1, PPHITH, PPHIT1, PPHTHP, PPHTP1
      DOUBLE PRECISION :: KKD, MCAP, MCAPC, MCAPT, WORKA(LLEE), WORKB(LLEE)
      DOUBLE PRECISION :: FFKD, GGNMON, AALPH
      DOUBLE PRECISION :: SUM1, SUM2, SUM3, CBCAPC, OMCBCC, CBCAP, CBCAPT
      DOUBLE PRECISION :: ANCAP, ANCAPT, ANCAPS, BCAP, BCAP1, BCAPSG
      DOUBLE PRECISION :: FCAP, FCAPT, FCAPC
      DOUBLE PRECISION :: GCAP, GCAPT, GCAPS, GMCAP, GMCAP1, GMCPSG
      DOUBLE PRECISION :: OCAPM, OCAPP, OCAPM1, OCAPP1
      DOUBLE PRECISION :: PCAPM, PCAPP, PCAPM1, PCAPP1
      DOUBLE PRECISION :: BPGSG, BMGSG, DUMMY
      DOUBLE PRECISION :: ALT, ALT1, HLT, HLT1, BLT, BLT1, ALTSG, HLTSG, BLTSG
      DOUBLE PRECISION :: VCAP, VCAP1
      DOUBLE PRECISION :: CBSWC, OMCBSC, CBSW, CBSWT, RRRB, RRRBT, RRRBC
      DOUBLE PRECISION :: CCPRFC, OMCRFC, CBRF, CBRFT

      !----------------------------------------------------------------------*

      OCAPP = zero
      OCAPP1 = zero
      PCAPP = zero
      PCAPP1 = zero

      ! MAIN LOOP - SETS ELEMENTS, FOR ALL CELLS, FOR VECTORS FOR DIFFERENCE EQUATIONS
      main_loop: DO NC = NCEBOT, NCETOP

         TTHT = TTHET(NC)
         TTHT1 = TTHET1(NC)
         PPHITH = PPHI(NC)*TTHT
         PPHIT1 = PPHI1(NC)*TTHT1
         PPHTHP = PPHI(NC + 1)*TTHET(NC + 1)
         PPHTP1 = PPHI1(NC + 1)*TTHET1(NC + 1)
         KKD = KKDSO(NC)
         FFKD = FFSO(NC)*KKD
         GGNMON = GGNNSO(NC) - one
         AALPH = AALPSO(NC)

         ! SET DEPTH AND SOIL DEPENDENT VARIABLES
         SUM1 = zero
         SUM2 = zero
         SUM3 = zero

         IF (NC <= (NCEPSF + 1)) THEN
            face_loop: DO J = 1, 4
               CBCAPC = half - SIGN(half, QQ(NC, J))
               OMCBCC = one - CBCAPC
               CBCAP = OMCBCC*CCAPA(NC, J) + CBCAPC*COLCAP(NC)
               CBCAPT = OMCBCC*CCAPAT(NC, J)
               SUM1 = SUM1 + QQ(NC, J)*CBCAP
               SUM2 = SUM2 + (QQ1(NC, J)/ZONE1 - QQ(NC, J)/ZONE)*CBCAP + &
                      TSE*QQ(NC, J)*CBCAPT/ZONE
               SUM3 = SUM3 + QQ(NC, J)*CBCAPC
            END DO face_loop
         END IF

         ! SUM CONVECTION TERMS OVER FOUR FACES
         MCAP = GNERD(NC) - EDCAP(NC) + CST1*SUM1
         MCAPT = GND2(NC) - EDCAPT(NC) + CST1*SUM2*ZONE/TSE
         MCAPC = -EDCAPC(NC) + CST1*SUM3

         ANCAP = GNDSE(NC) - ESCAP(NC)
         ANCAPT = GNDSE2(NC) - ESCAPT(NC)
         ANCAPS = -ESCAPS(NC)

         BCAP = Z2SQOD*(AALPH + half*ABS(GGAMM(NC)))
         BCAP1 = Z2SQOD*(AALPH + half*ABS(GGAMM1(NC)))
         BCAPSG = OMSGMA*BCAP + SGMA*BCAP1

         FCAP = PPHITH + FFKD*COLCAP(NC)**GGNMON
         FCAPT = (PPHIT1 - PPHITH)/TSE
         FCAPC = GGNMON*(FCAP - PPHITH)/COLCAP(NC)

         GND2(NC) = GCAPLA*FCAPT*COLCAP(NC)
         GNERD(NC) = GCAPLA*COLCAP(NC)*FCAP + SGTSE*GND2(NC)
         WORKA(NC) = GCAPLA*FCAP*SGTSE

         ! SET GENERATION TERMS FOR DYNAMIC REGION
         ! A FURTHER TERM WILL BE ADDED TO GENRD LATER
         GCAP = TTHT - PPHITH + (KKD - FFKD)*SOLCAP(NC)**GGNMON
         GCAPT = (TTHT1 - PPHIT1 - TTHT + PPHITH)/TSE
         GCAPS = GGNMON*(GCAP - TTHT + PPHITH)/SOLCAP(NC)

         GNDSE2(NC) = GCAPLA*GCAPT*SOLCAP(NC)
         GNDSE(NC) = GCAPLA*SOLCAP(NC)*GCAP + SGTSE*GNDSE2(NC)
         WORKB(NC) = GCAPLA*GCAP*SGTSE

         ! SET GENERATION TERMS FOR DEAD SPACE
         ! A FURTHER TERM WILL BE ADDED TO GNDSE LATER
         GMCAP = Z2SQOD*GGAMM(NC)/two
         GMCAP1 = Z2SQOD*GGAMM1(NC)/two
         GMCPSG = OMSGMA*GMCAP + SGMA*GMCAP1

         OCAPM = OCAPP
         ! WEIGHTED HARMONIC MEAN
         OCAPP = two*PPHITH*DDOD(NC)*PPHTHP*DDOD(NC + 1)* &
                 KSP(NC)*KSP(NC + 1)/(PPHITH*DDOD(NC)*KSP(NC + 1) + &
                                      PPHTHP*DDOD(NC + 1)*KSP(NC))

         OCAPM1 = OCAPP1
         OCAPP1 = two*PPHIT1*DDOD1(NC)*PPHTP1*DDOD1(NC + 1)* &
                  KSP(NC)*KSP(NC + 1)/(PPHIT1*DDOD1(NC)*KSP(NC + 1) + &
                                       PPHTP1*DDOD1(NC + 1)*KSP(NC))

         PCAPM = PCAPP
         PCAPP = Z2OD*UUAJP(NC)
         PCAPM1 = PCAPP1
         PCAPP1 = Z2OD*UUAJP1(NC)

         ! SET VALUES FOR NON-DIMENSIONED VARIABLES
         BPGSG = BCAPSG + GMCPSG
         BMGSG = BCAPSG - GMCPSG
         DUMMY = one/KSP(NC)

         ALT = DUMMY*MAX(zero, OCAPP/KSPP(NC) - half*PCAPP, -PCAPP)
         ALT1 = DUMMY*MAX(zero, OCAPP1/KSPP(NC) - half*PCAPP1, -PCAPP1)
         HLT = DUMMY*MAX(zero, OCAPM/KSPP(NC - 1) + half*PCAPM, PCAPM)
         HLT1 = DUMMY*MAX(zero, OCAPM1/KSPP(NC - 1) + half*PCAPM1, PCAPM1)

         BLT = -ALT - HLT - DUMMY*(PCAPP - PCAPM)
         BLT1 = -ALT1 - HLT1 - DUMMY*(PCAPP1 - PCAPM1)
         ALTSG = OMSGMA*ALT + SGMA*ALT1
         HLTSG = OMSGMA*HLT + SGMA*HLT1
         BLTSG = OMSGMA*BLT + SGMA*BLT1

         ! SET WORKING VALUES, AND COEFFICIENTS (A, B, AND H) FOR COMBINED
         ! CONVECTION AND DISPERSION TERM

         NCADJ = NC - NCEBOT + 1

         ! ADJUST CELL NUMBERS SO THE COEFFICIENTS BELOW ARE SET FOR NCADJ=1,2,3 ETC
         DLT(NCADJ) = -SGTSE*ALTSG
         ELT(NCADJ) = SGTSE*(-BLTSG + BPGSG) + OPSGL*(FCAP + FCAPC*COLCAP(NC)) + &
                      OPSGSL*TSE*FCAPT - SGTSE*MCAPC
         ELTSTR(NCADJ) = OPSGSL*TSE*FCAPC
         FLT(NCADJ) = -SGTSE*HLTSG
         GLT(NCADJ) = SGTSE*BMGSG
         PLT(NCADJ) = SGTSE*BMGSG + OPSGL*(GCAP + GCAPS*SOLCAP(NC)) + &
                      OPSGSL*TSE*GCAPT - SGTSE*ANCAPS
         PLTSTR(NCADJ) = OPSGSL*TSE*GCAPS
         QLT(NCADJ) = -(GCAPLA*GCAP + BMGSG + OPSGL*GCAPT)*SOLCAP(NC) + &
                      BPGSG*COLCAP(NC) + ANCAP + SGTSE*ANCAPT
         SLT(NCADJ) = ALTSG*COLCAP(NC + 1) + (BLTSG - BPGSG - GCAPLA*FCAP - &
                                              OPSGL*FCAPT)*COLCAP(NC) + HLTSG*COLCAP(NC - 1) + &
                      BMGSG*SOLCAP(NC) + MCAP + SGTSE*MCAPT
         TLT(NCADJ) = SGTSE*BPGSG

         ! SET ELEMENTS, FOR INTERNAL CELLS, OF THE VECTORS FOR THE DIFFERENCE EQUATIONS

      END DO main_loop
      ! END OF MAIN LOOP

      NC = NCETOP
      VCAP = GGGNU*Z2OD
      VCAP1 = GGGNU1*Z2OD
      SUM1 = zero
      SUM2 = zero
      SUM3 = zero

      top_face_loop: DO J = 1, 4
         CBSWC = half - SIGN(half, QQQSW(J))
         OMCBSC = one - CBSWC
         CBSW = OMCBSC*CSWA(J) + CBSWC*COLCAP(NCETOP)
         CBSWT = OMCBSC*CSWAT(J)
         RRRB = OMCBSC*RRRSWA(J) + CBSWC*RRRSW
         RRRBT = OMCBSC*RRRSAT(J) + CBSWC*RRRSWT
         RRRBC = CBSWC*RRRSWC

         SUM1 = SUM1 + QQQSW(J)*RRRB*CBSW
         SUM2 = SUM2 + (QQQSW1(J) - QQQSW(J))*RRRB*CBSW + QQQSW(J)* &
                TSE*(RRRB*CBSWT + RRRBT*CBSW)
         SUM3 = SUM3 + QQQSW(J)*(RRRB*CBSWC + RRRBC*CBSW)
      END DO top_face_loop

      ! SUM CONVECTION TERMS OVER FOUR FACES
      MCAP = MCAP + (VCAP*(FCAP*COLCAP(NC) + GCAP*SOLCAP(NC)) - &
                     ESSCAP - ICAP - QCAP + CST2*SUM1)/KSP(NC)

      ! THE GENERATION TERM FOR SOIL, SURFACE WATER, AND SEDIMENTS IS INCLUDED
      ! IN MCAP AS SET IN THE MAIN LOOP
      MCAPT = MCAPT + ((VCAP1 - VCAP)*(FCAP*COLCAP(NC) + GCAP*SOLCAP(NC))/TSE + &
                       VCAP*(FCAPT*COLCAP(NC) + GCAPT*SOLCAP(NC)) - ESSCPT - ICAPT - &
                       QCAPT + CST2*SUM2/TSE)/KSP(NC)

      MCAPC = MCAPC + (VCAP*(FCAPC*COLCAP(NC) + FCAP) - ESSCPC - ICAPC - &
                       QCAPC + CST2*SUM3)/KSP(NC)

      ! THE FOLLOWING CODE MUST COME AFTER MCAP IS OVERWRITTEN
      FCAP = FCAP + (DDDSW*RRRSW + DDDLS*TTTLSE*RRRLS)/(Z2*KSP(NC))
      FCAPT = FCAPT + (RRRSW*(DDDSW1 - DDDSW) + TTTLSE*RRRLS*(DDDLS1 - DDDLS) + &
                       TSE*(DDDSW*RRRSWT + DDDLS*TTTLSE*RRRLST))/(TSE*KSP(NC)*Z2)
      FCAPC = FCAPC + (DDDSW*RRRSWC + DDDLS*TTTLSE*RRRLSC)/(KSP(NC)*Z2)

      ! ADD EFFECT OF SURFACE WATER AND SED. TO F
      GND2(NC) = GCAPLA*FCAPT*COLCAP(NC)
      GNERD(NC) = GCAPLA*COLCAP(NC)*FCAP + SGTSE*GND2(NC)
      WORKA(NC) = GCAPLA*FCAP*SGTSE

      BLT = -HLT + DUMMY*PCAPM
      BLT1 = -HLT1 + DUMMY*PCAPM1
      BLTSG = OMSGMA*BLT + SGMA*BLT1
      NCADJ = NC - NCEBOT + 1

      DLT(NCADJ) = zero
      ELT(NCADJ) = SGTSE*(-BLTSG + BPGSG) + OPSGL*(FCAP + FCAPC*COLCAP(NC)) + &
                   OPSGSL*TSE*FCAPT - SGTSE*MCAPC
      ELTSTR(NCADJ) = OPSGSL*TSE*FCAPC
      SLT(NCADJ) = (BLTSG - BPGSG - GCAPLA*FCAP - OPSGL*FCAPT)*COLCAP(NC) + &
                   HLTSG*COLCAP(NC - 1) + BMGSG*SOLCAP(NC) + MCAP + SGTSE*MCAPT

      ! OVERWRITE VECTOR ELEMENTS FOR THE TOP CELL
      NC = NCEBOT
      IF (ISFLXB) THEN
         CCPRFC = half - SIGN(half, QQRF)
         OMCRFC = one - CCPRFC
         CBRF = OMCRFC*CCPRF + CCPRFC*COLCAP(NC)
         CBRFT = OMCRFC*CCPRFT
         ELT(1) = ELT(1) - CST3*SGTSE*QQRF*CCPRFC
         SLT(1) = SLT(1) + CST3*QQRF*CBRF
         SLT(1) = SLT(1) + CST3*SGTSE*((QQRF1 - QQRF)*CBRF + TSE*QQRF*CBRFT)/TSE
      ELSE
         DLT(1) = zero
         ELT(1) = one
         ELTSTR(1) = zero
         FLT(1) = zero
         GLT(1) = zero
         SLT(1) = (CCAP(NCEBOT) - COLCAP(NCEBOT))/TSE
      END IF

      ! OVERWRITE VECTOR ELEMENTS FOR THE BOTTOM CELL
      NDUM = NCETOP - NCEBOT + 1

      ! SOLVE THE DIFFERENCE EQUATIONS FOR THE EPSILON AND OMEGA VECTORS
      CALL SLVCLM(NDUM)

      update_loop: DO NC = NCEBOT, NCETOP
         NCADJ = NC - NCEBOT + 1
         CCAP(NC) = COLCAP(NC) + OME(NCADJ)*TSE
         SCAP(NC) = SOLCAP(NC) + EPS(NCADJ)*TSE
         GNERD(NC) = GNERD(NC) + WORKA(NC)*OME(NCADJ)
         GNDSE(NC) = GNDSE(NC) + WORKB(NC)*EPS(NCADJ)
      END DO update_loop
      ! SET ELEMENTS OF CONCENTRATION VECTORS AND GENERATION VECTORS

   END SUBROUTINE COLM

!> @brief Prepares and updates every contaminant in one land or bank column.
!>
!> For column `NCL`, the routine copies the preceding mobile/dead-space state
!> from `CCCCO`/`SSSSO`, prepares soil properties and the effective dispersion
!> \(DDOD=DISP/D0\), and constructs face concentrations. Internal faces use a
!> water-flow-weighted adjacent concentration; catchment boundaries use
!> `CCAPE`; exposed bank faces use the bank column below the bed and link water
!> above it. [[ret]] supplies loose-sediment and surface-water retardation.
!>
!> Rainfall, wells, lower-boundary flow, bank exchange, dry deposition,
!> sediment and parent-contaminant generation are combined with optional plant
!> uptake before [[colm]] is called. If `ISMN` is true, the nitrate process
!> arrays `SSS1` and `SSS2` replace the ordinary plant source terms of
!> contaminant 1. Its direct surface inputs are then suppressed because nitrate
!> inputs are already represented by the MN component.
!>
!> The result is stored with the legacy positive floor
!>
!> \[
!> CCCC=\max(10^{-16},CCAP),\qquad SSSS=\max(10^{-16},SCAP).
!> \]
!>
!> Bank columns additionally populate `FCPBKO` and `GCPBKO`, which [[link]]
!> consumes later in the ordered element sweep. Linear adsorption uses
!> \(\phi\theta+fK_d\) and \((1-\phi)\theta+(1-f)K_d\); the nonlinear branch
!> multiplies each sorption term by the corresponding old concentration raised
!> to `GNN-1`.
!>
!> @warning The module flag `ISPLT` used here is not assigned anywhere in the
!> current source. Only bank calls recalculate `bank_flow_concentration` before it is stored as
!> the concentration of element 1; other columns store the last value.
!> @endwarning
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1993-09-30 | GP | 3.4 | Initialised the plant uptake arrays for the inactive-plant case. |
!> | 1994-10-03 | RAH | 3.4.1 | Brought the former `AL.P` implicit declarations into the routine. |
!> | 1996-07-17 | GP | 4.0 | Revised lateral averaging and incorporated well flow in surface inputs. |
!> | 1997-03-14 | RAH | 4.1 | Added explicit typing and split the former mixed-type work common block. |
!> | 1997-05-21 | RAH | 4.1 | Removed redundant shared workspace. |
!> | 2025-09-23 | SB | 4.5.3 | Changed the source terms when the nitrate component is in use. |
!> | 2026-12-23 | SvB | - | The nitrate sources replace those of contaminant 1 only. |
!> | 2026-12-23 | SvB | - | All contaminants see the change of the sediment fractions in a step; before, only the first one did. |
!> @endhistory
   SUBROUTINE COLMSM(NCL)

      ! Commons and constants
      USE SED_CS
      USE CONT_CC
      USE COLM_C1
      USE COLM_C2
      USE COLM_CC
      USE COLM_CG
      USE BK_CW
      USE SED_CO

      ! Input common
      ! INTEGER :: JBK, JFLINK, JSOL (LLEE), NWORK (4), NLINKA, NCWELL
      ! DOUBLE PRECISION VELDUM (LLEE), QQQWEL, QQQWL1, QQRV (LLEE), &
      !  ROH (LLEE)
      ! LOGICAL :: ISBDY (4)
      ! COMMON / WTOCI / JBK, JFLINK, JSOL, NWORK, NLINKA, NCWELL
      ! COMMON / WTOC / VELDUM, QQQWEL, QQQWL1, QQRV, ROH
      ! COMMON / WTOCL / ISBDY
      ! VARIABLES USED ONLY IN COLMW AND COLMSM

      IMPLICIT NONE

      ! Input arguments
      INTEGER, INTENT(IN) :: NCL !! Active land or bank element number.

      ! Locals, etc
      INTEGER :: NCONT, NCE, JA, NDUM, NOLDUM, NOLP, JCEA, JSED
      DOUBLE PRECISION :: CCBT, SUM, SUMQ, SUMQC, SUMW
      DOUBLE PRECISION :: DUM, DUM0, DUM1, DUM2, DUM3, DUMBED
      DOUBLE PRECISION :: GNDUM, QDUM, QCDUM, QCDUM1, UDUMP, UDUMM, UCDUMP, UCDUMM
      DOUBLE PRECISION :: FBO(NSEDEE), FB(NSEDEE), FDLO(NSEDEE), FDL(NSEDEE), KDDUM(NSEDEE)

      !----------------------------------------------------------------------*

      ! SET GENERATION VARIABLES TO ZERO IN PREPARATION FOR THE 1ST PASS OF THE CONTAMINANT LOOP
      init_loop: DO NCE = 1, LLEE
         GNERD(NCE) = zero
         GNDSE(NCE) = zero
         GND2(NCE) = zero
         GNDSE2(NCE) = zero
      END DO init_loop

      ! SEDIMENT FRACTIONS AT THE START AND THE END OF THE STEP, THE SAME FOR ALL CONTAMINANTS
      DO JSED = 1, NSED
         FBO(JSED) = FBETAO(NCL, JSED)
         FB(JSED) = FBETA(NCL, JSED)
         FDLO(JSED) = FDELO(NCL, JSED)
         FDL(JSED) = FDEL(NCL, JSED)
      END DO

      ! +++++ MAIN LOOP FOR UPDATING CONCS ++++++
      cont_loop: DO NCONT = 1, NCON

         ! SET OLD CONCENTRATION VECTORS
         old_conc_loop: DO NCE = NCEBOT - 1, NCETOP + 1
            COLCAP(NCE) = CCCCO(NCL, NCE, NCONT)
            SOLCAP(NCE) = SSSSO(NCL, NCE, NCONT)
         END DO old_conc_loop

         GCAPLA = GCPLA(NCONT)

         ! SET THE EFFECTIVE DISPERSION COEFFICIENTS AND OTHER SOIL PROPERTIES
         disp_loop: DO NCE = NCEBOT, NCETOP
            DDOD(NCE) = OODO*DISP(NCONT, JSOL(NCE), TTHET(NCE), UUAJP(NCE - 1), UUAJP(NCE))
            DDOD1(NCE) = OODO*DISP(NCONT, JSOL(NCE), TTHET1(NCE), UUAJP1(NCE - 1), UUAJP1(NCE))
            AALPSO(NCE) = ALPHA(JSOL(NCE), NCONT)
            FFSO(NCE) = FADS(JSOL(NCE), NCONT)
            GGNNSO(NCE) = GNN(NCONT)
            KKDSO(NCE) = KDDSOL(JSOL(NCE), NCONT)
         END DO disp_loop

         DDOD(NCETOP + 1) = zero
         DDOD1(NCETOP + 1) = zero

         face_loop: DO JA = 1, 4

            IF (.NOT. ISBDY(JA) .AND. (JA /= JFLINK)) THEN
               ! IS NOT FACE AT CATCHMENT BOUNDARY OR THE EXPOSED FACE OF A BANK
               NDUM = NCEPSF + 1

               ! EXPLICIT (IN C) LATERAL COUPLING IN SUBSURFACE
               subsurf_loop: DO NCE = NCEBOT, MIN(NDUM, NCETOP)
                  SUMQ = zero
                  SUMQC = zero
                  NOLDUM = MAX(1, NOLBT(NCL, NCE, JA))

                  layer_loop: DO NOLP = NOLDUM, NOLBT(NCL, NCE + 1, JA) - 1
                     JCEA = NOLCEA(NCL, NOLP, JA)
                     QDUM = QQ1(NCE, JA)
                     SUMQ = SUMQ + QDUM
                     SUMQC = SUMQC + QDUM*CCCCO(NWORK(JA), JCEA, NCONT)
                  END DO layer_loop

                  IF (NOTZERO(SUMQ)) SUMQ = SUMQC/SUMQ
                  CCAPA(NCE, JA) = SUMQ
                  CCAPAT(NCE, JA) = zero
               END DO subsurf_loop

               CSWA(JA) = CCCCO(NWORK(JA), NCETOP, NCONT)
               CSWAT(JA) = (CCCC(NWORK(JA), NCETOP, NCONT) - CSWA(JA))/TSE
               RRRSWA(JA) = RSW(NWORK(JA), NCONT)
               RRRSAT(JA) = RSWT(NWORK(JA), NCONT) + RSWC(NWORK(JA), NCONT)*CSWAT(JA)

               ! IMPLICIT (IN C) LATERAL COUPLING IN SURF.
               ! NB: TIME DERIVATIVE OF R IN ADJACENT COLUMN INCLUDES THE EFFECT OF
               ! THE CHANGING CONC. IN THAT COLUMN

            ELSE IF (ISBDY(JA)) THEN
               ! IF ADJACENT COLUMN IS OUTSIDE BOUNDARY
               bdy_loop: DO NCE = NCEBOT, NCEPSF + 1
                  CCAPA(NCE, JA) = CCAPE(NCL, NCONT)
                  CCAPAT(NCE, JA) = zero
               END DO bdy_loop

               CSWA(JA) = CCAPE(NCL, NCONT)
               CSWAT(JA) = zero
               RRRSWA(JA) = one
               RRRSAT(JA) = zero
               ! NB: NO SEDIMENT FLOWS OVER BOUNDARY

            ELSE
               ! IS THE EXPOSED FACE OF A BANK COLUMN
               bank_loop: DO NCE = NCEBOT, NHBED(NLINKA, JBK)
                  CCAPA(NCE, JA) = CCCCO(NWORK(JA), NCE, NCONT)
                  CCAPAT(NCE, JA) = zero
               END DO bank_loop

               ! EXPLICIT (IN C) LATERAL COUPLING IN SUBSURFACE
               imp_bank_loop: DO NCE = NHBED(NLINKA, JBK) + 1, NCETOP
                  CCAPA(NCE, JA) = CCCCO(NLINKA, NCETOP, NCONT)
                  CCAPAT(NCE, JA) = (CCCC(NLINKA, NCETOP, NCONT) - CCAPA(NCE, JA))/TSE
               END DO imp_bank_loop
               ! IMPLICIT COUPLING WITH STREAM WATER FOR SUBSURFACE EXPOSED BANK CELLS

               CSWA(JA) = CCAPA(NCETOP, JA)
               CSWAT(JA) = CCAPAT(NCETOP, JA)
               RRRSWA(JA) = FSF(NLINKA, NCONT)
               RRRSAT(JA) = FSFT(NLINKA, NCONT) + FSFC(NLINKA, NCONT)*CSWAT(JA)
               ! NB: TIME DERIVATIVE OF F IN ADJACENT LINK INCLUDES THE EFFECT OF THE CHANGING CONC.
            END IF

         END DO face_loop

         ! SET CONCENTRATIONS AND RETARDATION FACTORS IN ADJACENT COLUMN
         IF (.NOT. ISFLXB) THEN
            CCBT = CCAPB(NCL, NCONT)
            CCAP(NCEBOT) = CCBT
            ! NB: CCAP(NCEBOT) IS USED AS THE BOUNDARY CONCENTRATION IN SUBROUTINE COLM
            CCPRF = zero
            CCPRFT = zero
         ELSE
            CCPRF = CCAPR(NCL, NCONT)
            CCPRFT = zero
            CCBT = CCPRF
         END IF

         ! SET BOTTOM CELL VARIABLES
         bot_cell_loop: DO NCE = 1, NCEBOT - 1
            COLCAP(NCE) = CCBT
            CCAP(NCE) = CCBT
            SCAP(NCE) = CCBT
         END DO bot_cell_loop

         ! SET UP ARRAYS FOR USE IN CALLS TO FUNCTION RET
         ret_setup_loop: DO JSED = 1, NSED
            KDDUM(JSED) = KDDLS(JSED, NCONT)
         END DO ret_setup_loop

         ! SET LOOSE SEDIMENT RETARDATION VARIABLES
         CALL RET(COLCAP(NCETOP), GNN(NCONT), TTTLSE, TTTLSE, FBO, FB, &
                  KDDUM, RRRLS, RRRLSC, RRRLST, TSE, NSED, ISADNL)

         ! SET SURFACE WATER RETARDATION VARIABLES
         CALL RET(COLCAP(NCETOP), GNN(NCONT), one, one, FDLO, FDL, &
                  KDDUM, RRRSW, RRRSWC, RRRSWT, TSE, NSED, ISADNL)

         RSW(NCL, NCONT) = RRRSW
         RSWC(NCL, NCONT) = RRRSWC
         RSWT(NCL, NCONT) = RRRSWT
         ! SAVE SURFACE WATER RETARDATION VALUES FOR USE IN CALCULATING LATERAL CONVECTION RATES

         ! SET SURFACE INPUT VARIABLES
         ICAP = -Z2OD*IIICFO(NCONT)
         IIICFO(NCONT) = IIICF(NCONT)
         ICAPT = zero
         ICAPC = zero
         DUM = Z2OD/(DDA*DDB)

         QCDUM = (QI - QQQWEL)*CCAPIO(NCONT)
         QCDUM1 = (QI1 - QQQWL1)*CCAPI(NCONT)

         IF (NCWELL > 0) THEN
            QCDUM = QCDUM + QQQWEL*CCCCW(NCWELL, NCONT)
            QCDUM1 = QCDUM1 + QQQWL1*CCCCW(NCWELL, NCONT)
         END IF

         QCAP = DUM*QCDUM
         QCAPT = (DUM*QCDUM1 - QCAP)/TSE
         CCAPIO(NCONT) = CCAPI(NCONT)
         QCAPC = zero

         dummy_loop: DO NCE = NCEBOT, NCETOP
            DUMMY(NCE) = zero
         END DO dummy_loop

         IF (ISBK) THEN
            SUM = zero
            SUMQ = zero
            DUM0 = Z2OD/AREA(NCL)

            ! SET SOURCE FOR CONVECTION INTO STREAM FROM BANK
            bank_src_loop: DO NCE = NCEAB(NLINKA, JBK), NHBED(NLINKA, JBK) + 1
               SUMQ = SUMQ + QQRV(NCE)
               DUM1 = ABS(QQRV(NCE))
               DUM2 = half*(QQRV(NCE) + DUM1)
               DUM3 = half*(QQRV(NCE) - DUM1)
               QCDUM = DUM2*CCCC(NLINKA, NCETOP - 2, NCONT) + DUM3*CCCCO(NCL, NCE, NCONT)
               ! IMPLICIT COUPLING TO DEEP BED CONC.
               SUM = SUM + QCDUM
               DUMMY(NCE) = DUMMY(NCE) + ROH(NCE)*QCDUM*DUM0/KSP(NCE)
            END DO bank_src_loop

            IF (NOTZERO(SUMQ)) SUMQ = SUM/SUMQ
            bank_flow_concentration = SUMQ
            ! SET EFFECTIVE CONCENTRATION IN WATER FLOW INTO STREAM FROM BANK

            NCE = NCEBD(NLINKA, JBK) + 1
            UDUMP = UUAJP1(NCE)
            UDUMM = UUAJP1(NCE - 1)
            UCDUMP = MAX(zero, UDUMP*COLCAP(NCE)) - MAX(zero, -UDUMP*COLCAP(NCE + 1))
            UCDUMM = MAX(zero, UDUMM*COLCAP(NCE - 1)) - MAX(zero, -UDUMM*COLCAP(NCE))
            DUMBED = (ROH(NCE)*VELDUM(NCE - 1) - one)*UCDUMM - (ROH(NCE)*VELDUM(NCE) - one)*UCDUMP
            DUMBED = Z2OD*DUMBED/KSP(NCE)

         ELSE
            DUMBED = zero
         END IF

         IF (ISPLT) THEN
            CALL PLCOLM(NCL, NCONT)
         ELSE
            zero_edcap_loop: DO NCE = NCEBOT, NCETOP
               EDCAP(NCE) = zero
               EDCAPC(NCE) = zero
               EDCAPT(NCE) = zero
               ESCAP(NCE) = zero
               ESCAPS(NCE) = zero
               ESCAPT(NCE) = zero
            END DO zero_edcap_loop
         END IF

         ! SB 230925 change source terms if nitrate component being used.
         ! The first contaminant is nitrate, and MNERR0 allows no other one (3032)
         IF (ISMN .AND. NCONT == 1) THEN
            mn_loop: DO NCE = NCEBOT, NCETOP
               EDCAP(NCE) = SSS1(NCL, NCE, NCONT)
               ESCAP(NCE) = SSS2(NCL, NCE, NCONT)
               EDCAPT(NCE) = zero
               EDCAPC(NCE) = zero
               ESCAPT(NCE) = zero
               ESCAPS(NCE) = zero
            END DO mn_loop

            ! surface additions are considered in the MN component
            ICAP = zero
            QCAP = zero
            QCAPT = zero
         END IF

         ! Call contaminant plant uptake routine Sets EDCAP, ESCAP etc
         SUM = zero
         SUMW = zero

         uptake_loop: DO NCE = NCEBOT, NCETOP
            EDCAP(NCE) = EDCAP(NCE) - DUMMY(NCE) + WELDRA(NCE)*Z2OD*COLCAP(NCE)/KSP(NCE)
            ! Add stream and well uptake to plant uptake
            SUM = SUM + WELDRA(NCE)*COLCAP(NCE)
            SUMW = SUMW + WELDRA(NCE)
         END DO uptake_loop

         IF (ISBK) THEN
            NCE = NCEBD(NLINKA, JBK) + 1
            EDCAP(NCE) = EDCAP(NCE) - DUMBED
         END IF

         ! Add uptake to dry streams to plant and well uptake
         IF (NOTZERO(SUMW)) THEN
            CCCCW(NCL, NCONT) = SUM/SUMW
         ELSE
            CCCCW(NCL, NCONT) = zero
         END IF

         ! SET PLANT WELL AND STREAM UPTAKE VARIABLES; AND SET THE MIXED WELL WATER
         ! CONCENTRATION FOR USE IN PRINTOUTS. NB: WELL UPTAKE AND LOSS TO STREAM
         ! VIA BED INCLUDED IN EDCAP

         OPSGL = one + SGTSE*GCAPLA
         OPSGSL = one + SGSTSE*GCAPLA
         ! SET FACTORS AND TERMS DEPENDING ON SIGMA

         CALL COLM
         ! RETURNS UPDATED CONCENTRATIONS IN THE VECTORS CCAP AND SCAP

         ! FLOW RATE AVERAGED CONC. IN WATER FLOW FROM BANK TO STREAM STORED AS ELEMENT 1
         ! IN GLOBAL CONTAMINANT ARRAYS
         CCCCO(NCL, 1, NCONT) = bank_flow_concentration
         CCCC(NCL, 1, NCONT) = bank_flow_concentration

         ! SAVE THE UPDATED CONCENTRATIONS
         save_conc_loop: DO NCE = 1, NCETOP
            ! ##########################temporary MAX######################
            CCCC(NCL, NCE, NCONT) = MAX(1.0D-16, CCAP(NCE))
            SSSS(NCL, NCE, NCONT) = MAX(1.0D-16, SCAP(NCE))
            ! ##############################################################
         END DO save_conc_loop

         ! FCPBK AND GCPBK ARE USED IN THE BANK EROSION CALCULATIONS IN LINK
         IF (ISBK .AND. (.NOT. ISADNL)) THEN
            fcpbk_loop1: DO NCE = NHBED(NLINKA, JBK) + 1, NCETOP
               FCPBKO(NLINKA, JBK, NCE, NCONT) = PPHI(NCE)*TTHET(NCE) + FFSO(NCE)*KKDSO(NCE)
               GCPBKO(NLINKA, JBK, NCE, NCONT) = (one - PPHI(NCE))*TTHET(NCE) + (one - FFSO(NCE))*KKDSO(NCE)
            END DO fcpbk_loop1
         ELSE IF (ISBK .AND. ISADNL) THEN
            GNDUM = GNN(NCONT) - one
            fcpbk_loop2: DO NCE = NHBED(NLINKA, JBK) + 1, NCETOP
               FCPBKO(NLINKA, JBK, NCE, NCONT) = PPHI(NCE)*TTHET(NCE) + FFSO(NCE)*KKDSO(NCE)*COLCAP(NCE)**GNDUM
               GCPBKO(NLINKA, JBK, NCE, NCONT) = (one - PPHI(NCE))*TTHET(NCE) + (one - FFSO(NCE))*KKDSO(NCE)*SOLCAP(NCE)**GNDUM
            END DO fcpbk_loop2
         END IF

      END DO cont_loop
      ! ++++++++++++ END OF MAIN LOOP +++++++++++

      ! OLD SEDIMENT FRACTIONS FOR THE NEXT STEP
      DO JSED = 1, NSED
         FBETAO(NCL, JSED) = FB(JSED)
         FDELO(NCL, JSED) = FDL(JSED)
      END DO

   END SUBROUTINE COLMSM

!> @brief Maps current hydrology and geometry into the one-column contaminant workspace.
!>
!> `COLMW` is called immediately before [[colmsm]] for element `NCL`. It sets
!> the active interval, soil types and nondimensional cell dimensions; moves
!> current hydrological values into their old-state arrays; and prepares
!> old/new water contents, mobile fractions, vertical velocities, lateral
!> flows, surface-water flows, rain, wells, ET, plant withdrawal, and bank/link
!> exchange. The resulting module-scope and `COLM_*` work arrays are valid only
!> for this column.
!>
!> Cell geometry uses the reference length `Z2`:
!>
!> \[
!> KSP_i=\Delta z_i/Z2,\qquad
!> KSPP_i=(z_{i+1}-z_i)/Z2,\qquad
!> ZONE=(ZGRUND-ZCOLMB)/Z2.
!> \]
!>
!> For an explicit bank, `ROH` is the bank share of the bank/link composite
!> width and `VELDUM=1/ROH`; overlapping water contents and vertical flows are
!> width-weighted between bank and link. Ordinary columns use both factors as
!> one. [[phi]] supplies `PPHI` and `PPHI1`. Surface flow signs are
!> `-QOC` on faces 1--2 and `+QOC` on faces 3--4.
!>
!> The top vertical velocity is reconstructed from the surface storage change,
!> evaporation, rainfall, and lateral surface flow. A downward recurrence then
!> balances storage change, wells, root extraction, and lateral subsurface flow.
!> `EMULT` applies correction factors of 0, 0.1, 0.5, and 1 from the top five,
!> next three, next twelve, and remaining cells respectively. The prepared base
!> rate is `QQRF1=AREA(NCL)*UUAJP1(NCEBOT-1)`.
!>
!> @note `NCL` intentionally retains the current declaration without `INTENT`;
!> this documentation-only transfer does not import old-branch attributes.
!> @endnote
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1994-10-03 | RAH | 3.4.1 | Brought former include declarations into the routine and removed `INTEGER*2`. |
!> | 1996-07-17 | GP | 4.0 | Reworked bank, well, layer-flow, irrigation, and correction-damping setup. |
!> | 1997-02-18 | RAH | 4.1 | Swapped the principal VSS array subscripts. |
!> | 1997-03-14--1997-05-21 | RAH | 4.1 | Added explicit typing, simplified the shared workspace, and condensed well handling. |
!> | 1998-11-03 | RAH | 4.2 | Removed obsolete `ERUZO` output. |
!> | 2026-04-03 | SvB | - | Modernised the routine's loops and array operations with Gemini assistance. |
!> @endhistory
   SUBROUTINE COLMW(NCL)
! Commons and constants
      USE SED_CS
      USE COLM_C1
      USE COLM_C2
      USE COLM_CO
      USE COLM_CG
      USE BK_CW
      USE SED_CO
      USE PLANT_CC

! Input arguments
      INTEGER :: NCL !! Active land or bank element number; read only, but intentionally without imported `INTENT`.

! Locals, etc
      INTEGER :: JAL, JSOIL, JDUM, IW, JA, JLYR, JB
      INTEGER :: NAQU, NCE, NCEA, NCLA, NDIFF, NDUM, NELMA
      DOUBLE PRECISION :: DBK, DMULT, DINV, ROHDUM, OMROH, THEDUM, QVDUM, PHIDUM
      DOUBLE PRECISION :: DUM, DUM0, DUM1, UUOLD, UUNEW, ERRDUM, UIN
      DOUBLE PRECISION :: Q1(LLEE), TRAN1(LLEE), EMULT(LLEE)

!----------------------------------------------------------------------*
! Factors & indices
!___________________*
      SGTSE = SGMA*TSE
      SGSTSE = SGSQ*TSE
      !                             SET FACTORS DEPENDING ON SIGMA
      NCEBOT = NCOLMB(NCL)
      NAQU = NLYRBT(NCL, 1)

      !                             SET BOTTOM COLUMN CELL, AND
      !                             BOTTOM AQUIFER CELL NUMBERS
      NDUM = NCETOP - NAQU + 2
      ROH(NAQU - 1:NAQU - 1 + NDUM - 1) = ONE
      VELDUM(NAQU - 1:NAQU - 1 + NDUM - 1) = ONE

      !                             set defaults
      JBK = ICMREF(NCL, 1)
      ISBK = (JBK /= 0)

      IF (ISBK) THEN
         !                         ELEMENT IS A BANK
         NLINKA = ICMREF(NCL, 4)
         NDIFF = NLYRBT(NLINKA, 1) - NAQU

         !                         NUMBER & CELL OFFSET FOR ASSOCIATED LINK
         JAL = 0
         find_jal: DO
            JAL = JAL + 1
            IF (ICMREF(NLINKA, JAL + 4) == NCL) EXIT find_jal
         END DO find_jal

         JFLINK = ICMREF(NLINKA, JAL + 8)

         !                         NUMBER FOR FACE ASSOCIATED WITH LINK
         DBK = AREA(NCL)/CLENTH(NLINKA)
         DMULT = DBK/(DBK + half*CWIDTH(NLINKA))
         DINV = ONE/DMULT

         DO NCE = NAQU - 1, NCEBD(NLINKA, JBK)
            ROH(NCE) = DMULT
            VELDUM(NCE) = DINV
         END DO

         ROH(NCE) = ONE - (ONE - DMULT)*FNCEBD(NLINKA, JBK)
      ELSE
         !                         NOT A BANK
         JFLINK = 0
      END IF

      !                             SET ROH (& VELDUM): FOR A BANK
      !                             ROH IS THE RATIO OF THE WIDTH OF THE BANK
      !                             SOIL COLUMN TO THE SUM OF THE WIDTH OF THE
      !                             BANK SOIL COLUMN AND HALF THE WIDTH OF THE
      !                             STREAM; IT IS USED IN SUBSURFACE FLOW
      !                             CALCULATIONS TO ALLOW THE SAME CODE TO BE
      !                             USED FOR BANK AND NON-BANK COLUMNS
      !                             NB: ROH IS 1 ABOVE THE BOTTOM OF THE BED
      !                             DEEP LAYER.
      !                             FOR A NON-BANK, ROH IS 1
      !970521                       See also "temporary" section at the end

! Properties for each cell *
!__________________________*
      TRAN1(NAQU:NCETOP) = ERUZ(NCL, NAQU:NCETOP)

      !                             SET LOCAL VECTOR FOR RATE OF PLANT UPTAKE
      !                             OF WATER FOR THE FULL LENGTH OF THE COLUMN
      layer_loop: DO JLYR = 1, NLYR(NCL)
         JSOIL = NTSOIL(NCL, JLYR)

         cell_loop: DO NCE = MAX(NCEBOT, NLYRBT(NCL, JLYR)), NLYRBT(NCL, JLYR + 1) - 1
            JSOL(NCE) = JSOIL
            KSP(NCE) = DELTAZ(NCE, NCL)/Z2
            KSPP(NCE) = (ZVSNOD(NCE + 1, NCL) - ZVSNOD(NCE, NCL))/Z2

            !                     NB kspp(ncetop) is overwritten below
            TTHET(NCE) = VSTHEO(NCL, NCE)
            UUAJP(NCE) = UUAJPO(NCL, NCE)

            IF (JBK == 0) THEN
               !                 regular column element
               TTHET1(NCE) = VSTHE(NCE, NCL)
               UUAJP1(NCE) = QVSV(NCE, NCL)
            ELSE
               !                 element is (L-shaped) bank
               !                 NB uuajp1(nhbed) is overwritten below
               NCEA = NCE + NDIFF
               IF (NCEA <= NCETOP) THEN
                  ROHDUM = ROH(NAQU)
                  OMROH = one - ROHDUM
                  THEDUM = VSTHE(NCEA, NLINKA)
                  QVDUM = QVSV(NCEA, NLINKA)
                  TTHET1(NCE) = OMROH*THEDUM + ROHDUM*VSTHE(NCE, NCL)
                  UUAJP1(NCE) = OMROH*QVDUM + ROHDUM*QVSV(NCE, NCL)
               ELSE
                  TTHET1(NCE) = VSTHE(NCE, NCL)
                  UUAJP1(NCE) = QVSV(NCE, NCL)
               END IF
            END IF

            VSTHEO(NCL, NCE) = TTHET1(NCE)
            UUAJPO(NCL, NCE) = UUAJP1(NCE)
            PHIDUM = PHI(JSOIL, TTHET1(NCE))
            PPHI(NCE) = PHI(JSOIL, TTHET(NCE))
            PPHI1(NCE) = PHIDUM
            GGAMM(NCE) = GGAMMO(NCL, NCE)
            GGAMM1(NCE) = ((one - XXI*PHIDUM)*ROH(NCE)*TRAN1(NCE)/(KSP(NCE)*Z2)) &
                          + (((one - PHIDUM)*TTHET1(NCE) - (one - PPHI(NCE))*TTHET(NCE))/DTUZ)
            GGAMMO(NCL, NCE) = GGAMM1(NCE)
         END DO cell_loop
      END DO layer_loop

      !                             ordinary cells
      KSP(NCETOP + 1) = KSP(NCETOP)
      KSPP(NCETOP) = KSP(NCETOP)
      KSPP(NCEBOT - 1) = DELTAZ(NCEBOT, NCL)/Z2

      !                             special cells for KSP*
      IF (ISBK) THEN
         NCE = NHBED(NLINKA, JBK)
         UUAJP1(NCE) = QVSV(NCE, NCL)
      END IF

      !                             vert. vel. of cell below bed is in top
      !                             part of L-shaped column (over-rides above)
      NCE = NAQU - 1
      UUAJP(NCE) = UUAJPO(NCL, NCE)
      IF (JBK == 0) THEN
         UUAJP1(NCE) = QVSV(NCE, NCL)
      ELSE
         NCEA = NCE + NDIFF
         UUAJP1(NCE) = ((ONE - ROH(NCE))*QVSV(NCEA, NLINKA) + ROH(NCE)*QVSV(NCE, NCL))
      END IF

      UUAJPO(NCL, NCE) = UUAJP1(NCE)

      !                             vert vel for cell below aquifer base
      !                             SET cell properties, moisture content,
      !                             AND VERTICAL FLOW VALUES, AND
      !                             STORE 'OLD' VALUES FOR NEXT TIME STEP
      !970314                       NB See "temporary code" at end of routine

! Properties common to every cell *
!_________________________________*
      TTTLSE = 1.0D-4

      !                             SET MOISTURE CONTENT FOR LOOSE SEDIMENTS
      DDA = DYQQ(NCL)
      DDB = DXQQ(NCL)
      DDDSW = DSWO(NCL)
      DDDSW1 = HRF(NCL) - ZGRUND(NCL)
      DSWO(NCL) = DDDSW1
      DDDLS = DLSO(NCL)
      DDDLS1 = DLS(NCL)
      DLSO(NCL) = DLS(NCL)
      GGGNU = GNUO(NCL)
      GGGNU1 = GNU(NCL)
      GNUO(NCL) = GNU(NCL)
      ZONE = ZONEO(NCL)
      ZONE1 = (ZGRUND(NCL) - ZCOLMB(NCL))/Z2
      ZONEO(NCL) = ZONE1

      !                             SET WIDTHS OF COLUMN,
      !                             DEPTHS OF SURFACE WATER AND
      !                             SEDIMENTS, EROSION RATE, AND
      !                             NON-DIMENSIONED SATURATED DEPTH
      NCEPSF = NCETOP
      !                             FORMERLY (pre v4.0) THE HIGHEST CELL
      !                             NUMBER IN THE SATURATED ZONE;
      !                             now lateral transport is allowed
      !                             up to the ground surface
      CST2 = Z2/(AREA(NCL)*D0)
      CST1 = CST2/ZONE1
      CST3 = CST2/KSP(NCEBOT)

      !                             SET CONSTANTS USED IN CONVECTION TERMS
      convection_loop: DO JA = 1, 4
         NELMA = ICMREF(NCL, JA + 4)
         ISBDY(JA) = (NELMA == 0)

         IF (.NOT. ISBDY(JA)) THEN
            IF (ICMREF(NELMA, 1) == 3) THEN
               NWORK(JA) = ICMREF(NELMA, JA + 4)
            ELSE
               NWORK(JA) = NELMA
            END IF
         ELSE
            NWORK(JA) = NCL
            !                     ASSUME MIRROR IMAGE IF FACE IS AT THE
            !                     BOUNDARY OF CATCHMENT
         END IF
      END DO convection_loop

      !                             SET NWORKj TO THE NUMBER FOR THE COLUMN
      !                             ADJACENT TO FACE j

!+++++ MAIN LOOP FOR COLUMN FACES +++++*
!______________________________________*

      main_face_loop: DO JA = 1, 4
         QQ(NCEBOT - 1:NCETOP + 1, JA) = zero
         QQ1(NCEBOT - 1:NCETOP + 1, JA) = zero
         DUMMY(NCEBOT - 1:NCETOP + 1) = zero

         IF (JA == JFLINK) THEN
            !                     IS INSIDE FACE OF BANK
            DO NCE = NCEBOT, NHBED(NLINKA, JBK)
               NCEA = NCE + NDIFF
               JB = 1 + MOD(JA + 1, 4)
               Q1(NCE) = .5D0*(QVSH(JA, NCEA, NLINKA) - QVSH(JB, NCEA, NLINKA))
            END DO

            Q1(NHBED(NLINKA, JBK) + 1:NCETOP) = QVSH(JA, NHBED(NLINKA, JBK) + 1:NCETOP, NCL)
         ELSE
            !                     neighbour is a land element
            Q1(NCEBOT:NCETOP) = QVSH(JA, NCEBOT:NCETOP, NCL)

            NCLA = ICMREF(NCL, JA + 4)
            IF (ISBK .AND. NCLA > 0) THEN
               IF (ICMREF(NCLA, 1) == 1 .OR. ICMREF(NCLA, 1) == 2) THEN
                  !             add extra flow for end-to-end banks
                  DO NCE = NCEBOT, NHBED(NLINKA, JBK)
                     NCEA = NCE + NDIFF
                     Q1(NCE) = Q1(NCE) + .5D0*QVSH(JA, NCEA, NLINKA)
                  END DO
               END IF
            END IF
         END IF

         !                         SET THE LATERAL FLOW RATES Q1 FOR THE
         !                         ENTIRE DEPTH OF FACE JA OF THE
         !                         CURRENT COLUMN NCL (incl L-shaped banks)
         DO NCE = NCEBOT, NCETOP
            QQ1(NCE, JA) = Q1(NCE)*(ZONE1*ROH(NCE)/KSP(NCE))
            QQ(NCE, JA) = QQO(NCL, NCE, JA)
            QQO(NCL, NCE, JA) = QQ1(NCE, JA)
         END DO
         !                         SET THE OLD AND NEW LATERAL FLOW RATES
         !                         FOR THE SATURATED SECTIONS OF THE FACES
         !                         OF THE CURRENT COLUMN
      END DO main_face_loop
      !                             ++++++++++++ END OF MAIN LOOP ++++++++++++

!__________________________*
      DO JDUM = 1, 2
         QQQSW(JDUM) = QQQSWO(NCL, JDUM)
         QQQSW(JDUM + 2) = QQQSWO(NCL, JDUM + 2)
         QQQSW1(JDUM) = -QOC(NCL, JDUM)
         QQQSWO(NCL, JDUM) = QQQSW1(JDUM)
         QQQSW1(JDUM + 2) = QOC(NCL, JDUM + 2)
         QQQSWO(NCL, JDUM + 2) = QQQSW1(JDUM + 2)
      END DO

      !                             SET RATE OF LATERAL SURFACE WATER FLOW
      !                             INTO THE FOUR FACES OF THE COLUMN

! Boundary Conditions *
!_____________________*
      NCWELL = NVSWLT(NCL)
      IF (NCWELL /= 0) THEN
         QQQWEL = -RSZWLO(NCWELL)*AREA(NCWELL)
         QQQWL1 = -QVSWEL(NCWELL)*AREA(NCWELL)
      ELSE
         QQQWEL = zero
         QQQWL1 = zero
      END IF

      !                             irrigation onto grids
      QI = QIO(NCL)
      QI1 = -PNETTO(NCL)*AREA(NCL)
      QIO(NCL) = QI1

      !                             SET RATE OF RAIN WATER INFLOW (NEGATIVE
      !                             TO CONFORM TO POSITIVE UPWARDS CONVENTION)
      WELDRA(NAQU:NCETOP) = zero
      IW = NVSWLI(NCL)
      IF (IW /= 0) THEN
         WELDRA(NWELBT(NCL):NWELTP(NCL)) = QVSWLI(NWELBT(NCL):NWELTP(NCL), IW)
      END IF

      !                             SET THE RATE OF WELL WITHDRAWL FROM
      !                             INDIVIDUAL CELLS
      QQRV(1:NCETOP) = zero

      IF (ISBK) QQRV(NCEAB(NLINKA, JBK)) = QBKB(NLINKA, JBK)
      !                             SET RATE OF FLOW INTO BANK CELLS FROM
      !                             STREAM WATER. FLOW TAKES PLACE ONLY OVER
      !                             THE SATURATED DEPTH BETWEEN CELL NCEAB AND
      !                             THE EFFECTIVE BED OF THE CHANNEL

!################### temporary code for calc vertical vels. JE 18/9/91
! re-used by GP 24/1/96
! emult: fraction of the error correction which is removed at each cell
      EMULT(MAX(1, NCETOP - 4):NCETOP) = zero
      EMULT(MAX(1, NCETOP - 7):NCETOP - 5) = 0.1D0
      EMULT(MAX(1, NCETOP - 19):NCETOP - 8) = half
      EMULT(NCEBOT:NCETOP - 20) = ONE

      UIN = (DDDSW1 - DDDSW)/(Z2SQOD*TSE)
      DUM = SUM(QQQSW1(1:4))

      UUAJP1(NCETOP) = UIN + EEVAP(NCL) + (QI1 - DUM)/AREA(NCL)

      DO NCE = NCETOP, NCEBOT, -1
         DUM0 = KSP(NCE)/(ROH(NCE)*ZONE1)
         DUM = KSP(NCE)*(TTHET1(NCE) - TTHET(NCE))/(ROH(NCE)*Z2OD*TSE)
         DUM = DUM + WELDRA(NCE) + TRAN1(NCE)
         DUM1 = QQRV(NCE) + DUM0*(QQ1(NCE, 1) + QQ1(NCE, 2) + QQ1(NCE, 3) + QQ1(NCE, 4))
         UUOLD = UUAJP1(NCE - 1)
         UUNEW = (DUM - DUM1/AREA(NCL) + VELDUM(NCE)*UUAJP1(NCE))/VELDUM(NCE - 1)
         ERRDUM = UUNEW - UUOLD
         UUAJP1(NCE - 1) = UUNEW - ERRDUM*EMULT(NCE)
         UUAJPO(NCL, NCE - 1) = UUAJP1(NCE - 1)
      END DO
!################### end of temporary code

      QQRF = QQRFO(NCL)
      QQRF1 = AREA(NCL)*UUAJP1(NCEBOT - 1)
      QQRFO(NCL) = QQRF1
      !                             set rate of flow through base of column

   END SUBROUTINE COLMW

!> @brief Returns the effective longitudinal soil-water dispersion coefficient.
!>
!> This pure placeholder ignores contaminant `NCONT`, soil `JSOIL`, water
!> content `THETA`, and the bounding velocities `UM`/`UP`, and always returns
!> `3.0D-8` m2/s. [[colmsm]] divides the result by reference dispersion `D0`.
!>
!> @warning The manual's `CM59` diffusion and `CM61` dispersivity data are
!> currently discarded by [[cmrd]] and have no effect here.
!> @endwarning
   PURE FUNCTION DISP(NCONT, JSOIL, THETA, UM, UP) RESULT(res)

      IMPLICIT NONE

      ! Dummy arguments
      INTEGER, INTENT(IN) :: NCONT !! Contaminant number; currently unused.
      INTEGER, INTENT(IN) :: JSOIL !! Soil-type number; currently unused.
      DOUBLE PRECISION, INTENT(IN) :: THETA !! Volumetric water content; currently unused.
      DOUBLE PRECISION, INTENT(IN) :: UM !! Velocity below the cell; currently unused (m/s).
      DOUBLE PRECISION, INTENT(IN) :: UP !! Velocity above the cell; currently unused (m/s).

      ! Return variable
      DOUBLE PRECISION :: res !! Constant effective longitudinal dispersion (m2/s).

      ! ########## SOIL INFO NEEDED HERE #########
      res = 3.0D-8

   END FUNCTION DISP

!> @brief Prepares and updates every contaminant in one channel link.
!>
!> For `NLINK`, this routine loads the preceding concentrations of the deep
!> bed, bed surface, and stream water; gathers adjacent-link or boundary
!> concentrations; normalises deposited and suspended sediment fractions; and
!> calls [[fret]] for each storage compartment. A link with `USCP<=0.5` starts
!> from `CCAPIN` and omits stream/bed-surface infiltration; a wet link uses its
!> old stream concentration.
!>
!> The main scaled source terms are
!>
!> \[
!> ICP1=-IIICF\,AREA/(D0\,CLENTH),
!> \]
!> \[
!> QCP1=\frac{(QQQSL1-QQQDUM)CCAPI+QQQDUM\,C_{well}}
!>             {D0\,Z2\,KS},
!> \]
!>
!> and channel-bed exchange uses
!> \(ACSBD1=CWIDTH\,ALPHBD/D0\) and
!> \(ACSBS1=CWIDTH\,ALPHBS/D0\). [[link]] returns the three updated
!> concentrations, which are stored in cells `NCETOP-2:NCETOP`. Their
!> linearised retardation and concentration values are retained for the next
!> contaminant in the decay chain.
!>
!> @warning `FCPSW1(JBK)` indexes `CCPBK(JBK,NCONT)` as though the contaminant
!> number were a bank-cell number. This can select the wrong cell and can exceed
!> the cell extent when `NCONT` is large; behaviour is retained unchanged.
!> @endwarning
!>
!> @note Both deep-bed and bed-surface infiltration magnitudes currently use
!> `SUMD`, the total `GINFD` rate. `SUMS` is used only to normalise `FBTAS`
!> from `GINFS`; this potentially surprising current distinction is retained.
!> @endnote
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-23 | SvB | - | All contaminants see the change of the sediment fractions in a step; before, only the first one did. |
!> @endhistory
   SUBROUTINE LINKSM(NLINK)

      USE CONT_CC
      USE SED_CS
      ! USE CONT_CC ! (Duplicate removed)
      USE COLM_C1
      USE LINK_CC
      USE LINK_CW
      USE SED_CO
      USE PLANT_CC

      IMPLICIT NONE

      ! Input arguments
      INTEGER, INTENT(IN) :: NLINK !! Active channel-link element number.

      ! Locals, etc
      INTEGER :: NCONT, NCE, JLEND, JDUM, JLA, JSED, NA, LFONE, LDUM, LA, JBK

      DOUBLE PRECISION :: FBTAD(NSEDEE), FBTAS(NSEDEE), KDDUM(NSEDEE)
      DOUBLE PRECISION :: SSBED1(NSEDEE), SSBED(NSEDEE), SSD1(NSEDEE), SSD(NSEDEE)
      DOUBLE PRECISION :: SSF1(NSEDEE), SSF(NSEDEE)

      DOUBLE PRECISION :: CCPBD, CCPBS, QCDUM, SUMD, SUMS, DDDSUM, PB, FDUM, FDUMC
      DOUBLE PRECISION :: FDUMT, DUM, ARL, ARP, CCPSF, DDDUM, DSDUM, CCPBD1, CCPBS1
      DOUBLE PRECISION :: CCPSF1, DUMX

      !----------------------------------------------------------------------*

      CCBD1Q = ZERO
      CCBS1Q = ZERO
      CCSF1Q = ZERO
      FCBD1Q = ZERO
      FCBS1Q = ZERO
      FCSF1Q = ZERO
      GCPLAQ = ZERO

      ! SEDIMENT FRACTIONS AT THE START OF THE STEP, THE SAME FOR ALL CONTAMINANTS
      DO JSED = 1, NSED
         SSBED(JSED) = FBBEDO(NLINK, JSED)
         SSF(JSED) = FDELO(NLINK, JSED)
         SSD(JSED) = FBTSDO(NLINK, JSED)
      END DO

      ! SET PARENT CONCENTRATIONS AND RETARDATION
      ! VARIABLES TO O FOR 1ST PASS OF THE CONTAMINANT LOOP
      cont_loop: DO NCONT = 1, NCON

         bank_loop: DO JBK = 1, 2
            CCPBK(JBK, 1) = CCCCO(NBK(JBK), 1, NCONT)
            ! THIS ELEMENT OF ARRAY CCCCO IS USED TO HOLD THE EFFECTIVE
            ! CONCENTRATION IN THE FLOW ENTERING THE STREAM VIA THE STREAM BED

            cell_loop: DO NCE = NCEBK(JBK), NCETOP
               CCPBK(JBK, NCE) = CCCCO(NBK(JBK), NCE, NCONT)
               SCPBK(JBK, NCE) = SSSSO(NBK(JBK), NCE, NCONT)
            END DO cell_loop

            CCPGS1(JBK) = CCCC(NBK(JBK), NCETOP, NCONT)
         END DO bank_loop

         CCPBD = CCCCO(NLINK, NCETOP - 2, NCONT)
         CCPBS = CCCCO(NLINK, NCETOP - 1, NCONT)

         IF (USCP > HALF) THEN
            CCPSF = CCCCO(NLINK, NCETOP, NCONT)
         ELSE
            ! IF THERE IS NO WATER IN LINK
            CCPSF = CCAPIN(NCONT)
         END IF

         end_loop: DO JLEND = 1, 2
            IF (ISLK(JLEND)) THEN
               ! THERE ARE OTHER LINKS ASSOCIATED WITH END JLEND OF THE CURRENT LINK
               adj_loop: DO JDUM = 1, 3
                  JLA = (JLEND - 1)*3 + JDUM
                  LA = LWORK(JLA)
                  IF (LA /= 0) THEN
                     CCSFA1(JLA) = CCCC(LA, NCETOP, NCONT)
                     FCSFA1(JLA) = FSF(LA, NCONT) + FSFT(LA, NCONT)*TSE + &
                                   FSFC(LA, NCONT)*(CCSFA1(JLA) - CCCCO(LA, NCETOP, NCONT))
                  ELSE
                     CCSFA1(JLA) = ZERO
                     FCSFA1(JLA) = ZERO
                  END IF
               END DO adj_loop
            ELSE
               ! END JLEND OF LINK IS AT CATCHMENT BOUNDARY
               ! THE HEAD OF A STREAM, OR A SPRING
               JLA = (JLEND - 1)*3 + 1
               CCSFA1(JLA) = CCAPE(NLINK, NCONT)
               FCSFA1(JLA) = ONE
               ! FOR FLOW INTO CATCHMENT OR SPRING
               adj_zero_loop: DO JDUM = 2, 3
                  JLA = (JLEND - 1)*3 + JDUM
                  CCSFA1(JLA) = ZERO
                  FCSFA1(JLA) = ZERO
               END DO adj_zero_loop
            END IF
         END DO end_loop

         ! SET LINK AND BANK CONCENTRATIONS.
         ! NB: IF THE STREAM IS DRY, THE STREAM WATER CONCENTRATION
         ! SET TO THE CONCENTRATION IN RAIN WATER
         ICP1 = -IIICF(NCONT)*AREA(NLINK)/(D0*CLENTH(NLINK))

         !#######################################################################
         QCDUM = (QQQSL1 - QQQDUM)*CCAPI(NCONT)
         IF (NWELL /= 0) QCDUM = QCDUM + QQQDUM*CCCCW(NWELL, NCONT)

         QCP1 = QCDUM/(D0*Z2*KS)
         ! QCP1 = QQQSL1*CCAPI(NCONT)/(D0*Z2*KS)

         ! SET VARIABLES FOR WET AND DRY INPUT OF CONTAMINANT FROM ABOVE
         !######## temporary code for inclusion of irrigation water in rain water
         SUMD = ZERO
         SUMS = ZERO

         sum_loop: DO JSED = 1, NSED
            SUMD = SUMD + GINFD(NLINK, JSED)
            SUMS = SUMS + GINFS(NLINK, JSED)
            KDDUM(JSED) = KDDLS(JSED, NCONT)
         END DO sum_loop

         IF (ISZERO(SUMD)) THEN
            DDDUM = ONE
         ELSE
            DDDUM = SUMD
         END IF

         IF (ISZERO(SUMS)) THEN
            DSDUM = ONE
         ELSE
            DSDUM = SUMS
         END IF

         scale_loop: DO JSED = 1, NSED
            FBTAD(JSED) = GINFD(NLINK, JSED)/DDDUM
            FBTAS(JSED) = GINFS(NLINK, JSED)/DSDUM
         END DO scale_loop

         ! SCALE RATES OF INFLITRATION TO GIVE THE FRACTIONS IN EACH GROUP OF
         ! AN EFFECTIVE SOIL. THE EFFECTIVE SOIL IS THAT WHICH IF ERODED AT A
         ! RATE EQUAL TO THE TOTAL RATE OF INFILTRATION WOULD RELEASE THE CORRECT
         ! AMOUNT OF SEDIMENTS FOR INFILTRATION

         PB = PBSED(NLINK)
         FDUM = ZERO
         FDUMC = ZERO
         FDUMT = ZERO

         CALL FRET(CCPBS, GNN(NCONT), PB, PB, FBTAD, FBTAD, KDDUM, PB, PB, PB, &
                   FDUM, FDUMC, FDUMT, TSE, NSED, ISADNL)

         DUM = SUMD*CCPBS/CLENTH(NLINK)
         ICPSBD = (FDUM - PB)*DUM
         ICSBDC = FDUMC*DUM + ICPSBD
         ICSBDT = FDUMT*DUM

         ! SET INFILTRATION VARIABLES FOR BED DEEP LAYER
         IF (USCP < HALF) THEN
            ! THERE IS NO WATER IN LINK
            ICPSBS = ZERO
            ICSBSC = ZERO
            ICSBST = ZERO
         ELSE
            CALL FRET(CCPSF, GNN(NCONT), ONE, ONE, FBTAS, FBTAS, KDDUM, ZERO, ZERO, ZERO, &
                      FDUM, FDUMC, FDUMT, TSE, NSED, ISADNL)
            DUM = SUMD*CCPSF/CLENTH(NLINK)
            ICPSBS = (FDUM - PB)*DUM
            ICSBSC = FDUMC*DUM + ICPSBS
            ICSBST = FDUMT*DUM
         END IF

         ! SET INFILTRATION VARIABLES FOR BED SURFACE LAYER
         ARL = DLS(NLINK)*CWIDTH(NLINK)
         ! X-SECIONAL AREA OF LOOSE SEDIMENTS IN BED
         ARP = (ACPBD1 - ACPBS)*Z2SQ
         ! X-SECTIONAL AREA OF NON-ERODED PARENT MATERIAL WITHIN BED DEEP LAYER

         DUM = ONE/(ARL + ARP)

         bed_loop: DO JSED = 1, NSED
            SSBED1(JSED) = DUM*(ARL*FBETA(NLINK, JSED) + ARP*SOSDFN(NSOBED(NLINK), JSED))
            SSF1(JSED) = FDEL(NLINK, JSED)
            SSD1(JSED) = FBTSD(NLINK, JSED)
         END DO bed_loop

         CALL FRET(CCPBD, GNN(NCONT), THBEDO(NLINK), THBED(NLINK), SSBED, SSBED1, &
                   KDDUM, PB, PB, PB, FCPBD, FCPBDC, FCPBDT, TSE, NSED, ISADNL)

         CALL FRET(CCPBS, GNN(NCONT), THBEDO(NLINK), THBED(NLINK), SSBED, SSBED1, &
                   KDDUM, PB, PB, PB, FCPBS, FCPBSC, FCPBST, TSE, NSED, ISADNL)

         CALL FRET(CCPSF, GNN(NCONT), ONE, ONE, SSF, SSF1, KDDUM, ZERO, ZERO, ZERO, &
                   FCPSF, FCPSFC, FCPSFT, TSE, NSED, ISADNL)

         FSF(NLINK, NCONT) = FCPSF
         FSFC(NLINK, NCONT) = FCPSFC
         FSFT(NLINK, NCONT) = FCPSFT
         ! save retardation factors for con

         CALL FRET(CCPSF, GNN(NCONT), ONE, ONE, SSD, SSD1, KDDUM, ZERO, ZERO, ZERO, &
                   FCPSD, FCPSDC, FCPSDT, TSE, NSED, ISADNL)

         ! SET REATRDATION VARIABLES FOR THE BED DEEP LAYER, BED SURFACE LAYER,
         ! STREAM WATER, AND NEWLY DEPOSITED SEDIMENTS

         ret_bank_loop: DO JBK = 1, 2
            NA = NBK(JBK)
            FCPSW1(JBK) = RSW(NA, NCONT) + RSWT(NA, NCONT)*TSE + &
                          RSWC(NA, NCONT)*(CCCC(NA, NCETOP, NCONT) - CCPBK(JBK, NCONT))

            ret_cell_loop: DO NCE = NCEBK(JBK), NCETOP
               FCPBK(JBK, NCE) = FCPBKO(NLINK, JBK, NCE, NCONT)
               GCPBK(JBK, NCE) = GCPBKO(NLINK, JBK, NCE, NCONT)
            END DO ret_cell_loop
            ! NB: FCPBKO AND GCPBKO CALCULATED IN COLMSM
         END DO ret_bank_loop

         ! SET RETRDATION VARIABLES FOR THE DYNAMIC AND DEAD SPACE REGIONS OF THE ERODING BANK SOIL
         ECPBD = ZERO
         ECPBDC = ZERO
         ECPBDT = ZERO
         ECPBS = ZERO
         ECPBSC = ZERO
         ECPBST = ZERO
         ECPSF = ZERO
         ECPSFC = ZERO
         ECPSFT = ZERO

         ! SET RATES OF PLANT UPTAKE
         DUM = CWIDTH(NLINK)/D0
         ACSBD1 = DUM*ALPHBD(NCONT)
         ACSBS1 = DUM*ALPHBS(NCONT)
         GCPLAL = GCPLA(NCONT)

         ! SET CONTAMINANT INFILTRATION RATE WITH SEDIMENT; AND CONTAMINANT DECAY RATE
         CCPBD1 = ZERO
         CCPBS1 = ZERO
         CCPSF1 = ZERO

         ! CALCULATES AND RETURNS UPDATED CONCENTRATIONS
         CALL LINK(CCPBD, CCPBD1, CCPBS, CCPBS1, CCPSF, CCPSF1, TSE, NCETOP)

         CCCC(NLINK, NCETOP - 2, NCONT) = CCPBD1
         CCCC(NLINK, NCETOP - 1, NCONT) = CCPBS1
         CCCC(NLINK, NCETOP, NCONT) = CCPSF1

         ! SAVE UPDATED CONCENTRATIONS IN THE GLOBAL ARRAYS
         CCBD1Q = CCPBD1
         CCBS1Q = CCPBS1
         CCSF1Q = CCPSF1
         FCBD1Q = FCPBD + FCPBDT*TSE + FCPBDC*(CCPBD1 - CCPBD)
         FCBS1Q = FCPBS + FCPBST*TSE + FCPBSC*(CCPBS1 - CCPBS)
         FCSF1Q = FCPSF + FCPSFT*TSE + FCPSFC*(CCPSF1 - CCPSF)
         GCPLAQ = GCPLAL

         ! SET CONCENTRATIONS, RETARDATION, AND DECAY VARIABLES FOR PARENT
         ! CONTAMINANT FOR NEXT PASS OF CONTAMINANT LOOP

      END DO cont_loop

      ! OLD SEDIMENT FRACTIONS FOR THE NEXT STEP
      DO JSED = 1, NSED
         FBBEDO(NLINK, JSED) = SSBED1(JSED)
         FDELO(NLINK, JSED) = SSF1(JSED)
         FBTSDO(NLINK, JSED) = SSD1(JSED)
      END DO

   END SUBROUTINE LINKSM

!> @brief Maps hydrology, topology, banks, and sediment geometry into the link workspace.
!>
!> `LINKW` is called immediately before [[linksm]] for `NLINK`. It maps the
!> link's two ends onto up to six adjacent links, identifies the two bank
!> columns, non-dimensionalises stream and bed storage, and prepares link-end,
!> bank-subsurface, bank-surface, rainfall, and bed-exchange flows. `KS` is the
!> half-link scale `CLENTH/Z2` used by the subsequent equations.
!>
!> A link is treated as wet only when `ACPSF1=ARXL/Z2SQ` is nonzero. The wet
!> path calculates `ACPBDT`, `ACPSFT`, and `WCPBD1`; the dry path zeros those
!> derivatives, its end-flow Peclet terms, and both `QBKB` bank flows. End and
!> bank terms use the current sign/scaling conventions
!>
!> \[
!> PCSFM1=QLINK_1/(D0\,Z2\,ACPSF1),\qquad
!> PCSFP1=QLINK_2/(D0\,Z2\,ACPSF1),
!> \]
!> \[
!> PCPBK1_{b,k}=-QVSH_{b,k}/(D0\,Z2\,KS),\qquad
!> PCPSB1_b=-QBKB_b/(D0\,Z2\,KS).
!> \]
!>
!> It also recalculates `THBED` as a thickness-weighted mean of the adjacent
!> bank water contents, including fractional end cells, capped at `PBSED`.
!> `QQQSL1=-PNETTO*AREA` is the effective rainfall input using the contaminant
!> convention that upward water flow is positive.
!>
!> @warning During the final bed-moisture loop, both banks start from the single
!> `NDUM` left by the preceding loop (the bank-2 value). When bank base cells
!> differ, bank 1 is consequently integrated from bank 2's base. The final
!> `SUM/SUMK` also has no zero guard.
!> @endwarning
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1997-02-18 | RAH | 4.1 | Swapped the `QVSH`, `DELTAZ`, and `VSTHE` subscripts. |
!> @endhistory
   SUBROUTINE LINKW(NLINK)

      USE SED_CS
      USE COLM_C1
      USE COLM_CG
      USE COLM_CO
      !####################temporary, for irrigation
      USE LINK_CC
      USE LINK_CW
      USE BK_CW
      USE PLANT_CC

      IMPLICIT NONE

      ! Input arguments
      INTEGER, INTENT(IN) :: NLINK !! Active channel-link element number.

      ! Locals
      INTEGER :: JLEND, JDUM, LFONE, LDUM, JLA, JFDUM, JFDUMB, NCE, JVEGBK
      INTEGER :: NDUM, LA, JBK

      ! NB: NWELL and QQQDUM (irrigation well-to-stream hand-off) are module
      ! variables read by [[linksm]] and must not be redeclared here.

      DOUBLE PRECISION :: DUMX, DUM, DUMA, DMULT, SUMK, SUM, DUMK

      !----------------------------------------------------------------------*

      IF (LINKNS(NLINK)) THEN
         LENDA(1) = 2
         LENDA(2) = 2
         LENDA(3) = 1
         LENDA(4) = 1
         LENDA(5) = 1
         LENDA(6) = 2
      ELSE
         LENDA(1) = 1
         LENDA(2) = 2
         LENDA(3) = 2
         LENDA(4) = 2
         LENDA(5) = 1
         LENDA(6) = 1
      END IF

      ! SET POINTERS FOR THE END OF THE LINKS WHICH CAN BE ATTACHED TO A GIVEN LINK

      ACPBD1 = ACPBI(NLINK) + ARBDEP(NLINK)/Z2SQ
      ACPBS = ACPBSG(NLINK)
      ACPSF1 = ARXL(NLINK)/Z2SQ

      IF (ACPSF1 < 1.0D-20) THEN
         USCP = ZERO
         ACPBDT = ZERO
         ACPSFT = ZERO
         QBKB(NLINK, 1) = ZERO
         QBKB(NLINK, 2) = ZERO
         ! ENSURES BED LAYER CALCULATIONS ARE CORRECT IF THERE IS NO WATER IN LINK
      ELSE
         USCP = ONE
         ACPBDT = (ACPBD1 - ACPBDO(NLINK))/TSE
         ACPSFT = (ACPSF1 - ACPSFO(NLINK))/TSE
      END IF

      ACPBDO(NLINK) = ACPBD1
      ACPSFO(NLINK) = ACPSF1
      WCPBD1 = Z2SQOD*ACPBDT/ACPBD1
      VCPBK1 = Z2OD*GNUBK(NLINK)

      ! SET SCALED VARIABLES FOR AREA AND EROSION
      NBK(1) = NBANK(NLINK, 1)
      NBK(2) = NBANK(NLINK, 2)
      NCEBK(1) = NHBED(NLINK, 1) + 1
      NCEBK(2) = NHBED(NLINK, 2) + 1

      ! SET LOCAL BANK NUMBERS AND NUMBERS FOR THE BOTTOM CELLS FOR THE
      ! EXPOSED PART OF THE BANK SOIL COLUMNS

      IF (LINKNS(NLINK)) THEN
         LFONE = 2
      ELSE
         LFONE = 1
      END IF

      ! SET NUMBER FOR THE FACE OF THE LINK WHICH IS AT END ONE OF THE LINK

      LDUM = ICMREF(NLINK, LFONE + 4)
      IF (LDUM > 0) THEN
         ! THERE IS ONLY ONE OTHER LINK ASSOCIATED WITH END ONE OF THE CURRENT LINK
         ISLK(1) = .TRUE.
         LWORK(1) = 0
         LWORK(2) = 0
         LWORK(3) = 0

         IF (LINKNS(NLINK)) THEN
            IF (ICMREF(NLINK, 10) == 3) LWORK(1) = LDUM
            IF (ICMREF(NLINK, 10) == 4) LWORK(2) = LDUM
            IF (ICMREF(NLINK, 10) == 1) LWORK(3) = LDUM
         ELSE
            IF (ICMREF(NLINK, 9) == 2) LWORK(1) = LDUM
            IF (ICMREF(NLINK, 9) == 3) LWORK(2) = LDUM
            IF (ICMREF(NLINK, 9) == 4) LWORK(3) = LDUM
         END IF
         ! LWORK HOLDS THE NUMBERS OF THE LINKS ASSOCIATED WITH THE CURRENT LINK

      ELSE IF (LDUM < 0) THEN
         ! THERE IS MORE THAN ONE LINK ASSOCIATED WITH END ONE OF THE CURRENT LINK
         ISLK(1) = .TRUE.
         LWORK(1) = ICMRF2(-LDUM, 3)
         LWORK(2) = ICMRF2(-LDUM, 2)
         LWORK(3) = ICMRF2(-LDUM, 1)
      ELSE
         ! THERE ARE NO LINKS ASSOCIATED WITH END ONE OF THE CURRENT LINK
         ISLK(1) = .FALSE.
         LWORK(1) = 0
         LWORK(2) = 0
         LWORK(3) = 0
      END IF

      LDUM = ICMREF(NLINK, LFONE + 6)
      IF (LDUM > 0) THEN
         ! THERE IS ONLY ONE OTHER LINK ASSOCIATED WITH END TWO OF THE CURRENT LINK
         ISLK(2) = .TRUE.
         LWORK(4) = 0
         LWORK(5) = 0
         LWORK(6) = 0

         IF (LINKNS(NLINK)) THEN
            IF (ICMREF(NLINK, 12) == 1) LWORK(4) = LDUM
            IF (ICMREF(NLINK, 12) == 2) LWORK(5) = LDUM
            IF (ICMREF(NLINK, 12) == 3) LWORK(6) = LDUM
         ELSE
            IF (ICMREF(NLINK, 11) == 4) LWORK(4) = LDUM
            IF (ICMREF(NLINK, 11) == 1) LWORK(5) = LDUM
            IF (ICMREF(NLINK, 11) == 2) LWORK(6) = LDUM
         END IF
         ! LWORK HOLDS THE NUMBERS OF THE LINKS ASSOCIATED WITH THE CURRENT LINK

      ELSE IF (LDUM < 0) THEN
         ! THERE IS MORE THAN ONE LINK ASSOCIATED WITH END TWO OF THE CURRENT LINK
         ISLK(2) = .TRUE.
         LWORK(4) = ICMRF2(-LDUM, 3)
         LWORK(5) = ICMRF2(-LDUM, 2)
         LWORK(6) = ICMRF2(-LDUM, 1)
      ELSE
         ! THERE ARE NO LINKS ASSOCIATED WITH END TWO OF THE CURRENT LINK
         ISLK(2) = .FALSE.
         LWORK(4) = 0
         LWORK(5) = 0
         LWORK(6) = 0
      END IF

      ! SET LWORK, THE ARRAY HOLDING THE NUMBERS OF THE LINKS ASSOCIATED WITH THE CURRENT LINK

      DUMX = ONE/(D0*Z2)

      end_links_loop: DO JLEND = 1, 2
         IF (ISLK(JLEND)) THEN
            ! THERE ARE OTHER LINKS ASSOCIATED WITH END JLEND OF THE CURRENT LINK
            adj_links_loop: DO JDUM = 1, 3
               JLA = (JLEND - 1)*3 + JDUM
               LA = LWORK(JLA)
               IF (LA /= 0) THEN
                  ACSFA1(JLA) = MAX(1.0D-6, ACPSFO(LA))
                  DUM = ZERO
                  PCSFA1(JLA) = DUMX*(-QLINK(LA, LENDA(JLA)) - QDEFF(LA, LENDA(JLA))*DUM)/ACSFA1(JLA)
                  ! NB: CONVECTION WITH DISPERSED SEDIMENTS NEGLECTED
               ELSE
                  ACSFA1(JLA) = ZERO
                  PCSFA1(JLA) = ZERO
               END IF
            END DO adj_links_loop
         ELSE
            ! END JLEND OF LINK IS AT CATCHMENT BOUNDARY THE HEAD OF A STREAM, OR A SPRING
            JLA = (JLEND - 1)*3 + 1
            ACSFA1(JLA) = MAX(1.0D-6, ACPSFO(NLINK))
            PCSFA1(JLA) = DUMX*QLINK(NLINK, JLEND)/ACSFA1(JLA)
            ! FOR FLOW INTO CATCHMENT OR FROM SPRING

            boundary_links_loop: DO JDUM = 2, 3
               JLA = (JLEND - 1)*3 + JDUM
               ACSFA1(JLA) = ZERO
               PCSFA1(JLA) = ZERO
            END DO boundary_links_loop
         END IF
      END DO end_links_loop

      IF (USCP < HALF) THEN
         PCSFM1 = ZERO
         PCSFP1 = ZERO
      ELSE
         DUM = DUMX/ACPSF1
         DUMA = ZERO
         PCSFM1 = DUM*(QLINK(NLINK, 1) + DUMA*QDEFF(NLINK, 1))
         PCSFP1 = DUM*(QLINK(NLINK, 2) + DUMA*QDEFF(NLINK, 2))
      END IF

      ! SET AREA AND PECLET NUMBER FOR THE LINKS ASSOCIATED WITH THE CURRENT LINKS

      QQQSL1 = -PNETTO(NLINK)*AREA(NLINK)
      ! -VE RATE OF RAIN ARRIVAL AT LINK (+VE UPWARDS TO CONFORM TO CONVENTION)

      !#######################################################################
      NWELL = NVSWLT(NLINK)
      IF (NWELL /= 0) THEN
         QQQDUM = -RSZWLO(NWELL)*AREA(NWELL)
      ELSE
         QQQDUM = ZERO
      END IF
      !###########temporary, qqqdum is rate of input of well water to stream##

      KS = CLENTH(NLINK)/Z2
      ! SET SCALED LENGTH OF LINK
      DUM = DUMX/KS

      banks_loop: DO JBK = 1, 2
         JFDUM = 2*JBK - LFONE + 1
         ! FACE NUMBER FOR LINK, ACROSS WHICH WATER ENTERS FROM BANK JBK
         JFDUMB = ICMREF(NLINK, JFDUM + 8)
         ! FACE NUMBER FOR BANK, POINTING TOWARDS L

         bank_cells_loop: DO NCE = NCEBK(JBK), NCETOP
            PCPBK1(JBK, NCE) = -DUM*QVSH(JFDUMB, NCE, NBK(JBK))
         END DO bank_cells_loop

         PCPSB1(JBK) = -DUM*QBKB(NLINK, JBK)
         DMULT = DBLE(2*JBK - 3)
         ! MULTIPLIER USED TO OBTAIN CORRECT SIGN FOR FLOWS INTO THE LINK

         PCPSW1(JBK) = DMULT*DUM*QOC(NLINK, JFDUM)
         JVEGBK = NVC(NBK(JBK))
         NDUM = NCEBD(NLINK, JBK) + 1

         ! KSPBK IS ONLY USED FOR THE CELLS AT OR ABOVE THE LEVEL OF THE BOTTOM OF THE BED DEEP LAYER
         kspbk_loop: DO NCE = NDUM, NCETOP
            KSPBK(JBK, NCE) = DELTAZ(NCE, NBK(JBK))/Z2
         END DO kspbk_loop

      END DO banks_loop

      ! SET VALUES OF VARIABLES ASSOCIATED WITH THE ADJACENT STREAM BANKS

      SUMK = ZERO
      SUM = ZERO

      bed_cells_loop: DO JBK = 1, 2
         NCE = NDUM
         DUMK = (ONE - FNCEBD(NLINK, JBK))*KSPBK(JBK, NCE)
         SUMK = SUMK + DUMK
         SUM = SUM + VSTHE(NCE, NBK(JBK))*DUMK

         inner_bed_loop: DO NCE = NDUM + 1, NHBED(NLINK, JBK)
            DUMK = KSPBK(JBK, NCE)
            SUMK = SUMK + DUMK
            SUM = SUM + VSTHE(NCE, NBK(JBK))*DUMK
         END DO inner_bed_loop

         NCE = NHBED(NLINK, JBK) + 1
         DUMK = FHBED(NLINK, JBK)*KSPBK(JBK, NCE)
         SUMK = SUMK + DUMK
         SUM = SUM + VSTHE(NCE, NBK(JBK))*DUMK
      END DO bed_cells_loop

      THBEDO(NLINK) = THBED(NLINK)
      THBED(NLINK) = MIN(PBSED(NLINK), SUM/SUMK)

      ! SET MOISTURE CONTENT IN STREAM BED, AS THE WEIGHTED AVERAGE FOR THE CELLS,
      ! OF BOTH BANKS, LYING WITHIN THE BED SURFACE AND BED DEEP LAYERS

   END SUBROUTINE LINKW

!> @brief Solves the fully implicit three-compartment contaminant balance for one link.
!>
!> Shared coefficients prepared by [[linkw]] and [[linksm]] couple stream
!> water, bed surface, deeper bed, both banks, adjacent links, sediment,
!> rainfall/well input, decay/generation, and external sinks. The unknowns are
!> rates `WMESF`, `WMEBS`, and `WMEBD`, used after the solve as
!>
!> \[
!> C_{sf}^{n+1}=C_{sf}^n+TSE\,W_{sf},\quad
!> C_{bs}^{n+1}=C_{bs}^n+TSE\,W_{bs},\quad
!> C_{bd}^{n+1}=C_{bd}^n+TSE\,W_{bd}.
!> \]
!>
!> The coefficient groups `ALT`, `BLT`, `DLT`, `ELT`, `FLT`, `HLT`, and
!> `GYLT` and their nonlinear starred forms are mapped onto [[snl3]]'s system
!>
!> \[
!> (A+A_sX_1)X_1-(B+B_sX_2)X_2-CX_3=P,
!> \]
!> \[
!> -(D+D_sX_1)X_1+(E+E_sX_2)X_2-(F+F_sX_3)X_3=Q,
!> \]
!> \[
!> -(H+H_sX_2)X_2+(Y+Y_sX_3)X_3=S.
!> \]
!>
!> For a wet link (`USCP>=0.5`) all three equations are solved. For a dry link,
!> the first row is replaced by `WMESF=0`; the bed-surface and deep-bed
!> equations remain coupled and continue to advance.
   SUBROUTINE LINK(CCPBD, CCPBD1, CCPBS, CCPBS1, CCPSF, CCPSF1, TSE, NCETOP)

      USE LINK_CC
      USE LINK_CC1

      IMPLICIT NONE

      ! Dummy Arguments
      INTEGER, INTENT(IN) :: NCETOP !! Top VSS cell and stream-water compartment index.
      DOUBLE PRECISION, INTENT(IN) :: CCPBD !! Old deep-bed concentration.
      DOUBLE PRECISION, INTENT(IN) :: CCPBS !! Old bed-surface concentration.
      DOUBLE PRECISION, INTENT(IN) :: CCPSF !! Old stream-water concentration.
      DOUBLE PRECISION, INTENT(IN) :: TSE !! Dimensionless contaminant timestep.
      DOUBLE PRECISION, INTENT(OUT) :: CCPBD1 !! Updated deep-bed concentration.
      DOUBLE PRECISION, INTENT(OUT) :: CCPBS1 !! Updated bed-surface concentration.
      DOUBLE PRECISION, INTENT(OUT) :: CCPSF1 !! Updated stream-water concentration.

      ! Locals
      INTEGER :: NC, NK, NJDA
      DOUBLE PRECISION :: DUMA1, DUMA2, DUMA3, DUMA4, DUMA5, DUMA6, DUMA7
      DOUBLE PRECISION :: DUMP5, DUMP6, DUMB1, DUMB2, DUMB3, DUMB3A, DUMB3B
      DOUBLE PRECISION :: DUMP1, DUMP2, DUMP3, DUMP4, DUMP7, DSUM, SUM
      DOUBLE PRECISION :: SUM1, SUM2, SUM3, SUM4, SUM5
      DOUBLE PRECISION :: ALT, ALTSTR, BLT, BLTSTR, DLT, DLTSTR, ELT, ELTSTR, ELTDA, DLTDA
      DOUBLE PRECISION :: DUMF1, FLT, FLTSTR, FLTDA, HLT, HLTSTR, HLTDA
      DOUBLE PRECISION :: PLT, DUMQ1, QLT, QLTDA, SLT, SLTDA
      DOUBLE PRECISION :: GYLT, GYLTDA, GYLTSR, WMESF, WMEBS, WMEBD

      !----------------------------------------------------------------------*

      DUMA1 = (MAX(ZERO, -PCSFP1) + MAX(ZERO, -PCSFM1))/KS
      DUMA2 = FCPSF + TSE*FCPSFT + FCPSFC*CCPSF
      DUMA3 = MAX(ZERO, WCPBD1)
      DUMA4 = FCPSD + TSE*FCPSDT + FCPSDC*CCPSF

      SUM3 = ZERO
      SUM4 = ZERO
      SUM5 = ZERO

      bank_loop: DO NK = 1, 2
         SUM1 = ZERO
         SUM2 = ZERO

         cell_loop: DO NC = NCEBK(NK), NCETOP
            SUM1 = SUM1 + MAX(ZERO, -PCPBK1(NK, NC))
            SUM2 = SUM2 + MAX(ZERO, PCPBK1(NK, NC))*CCPBK(NK, NC)
            SUM3 = SUM3 + (FCPBK(NK, NC)*CCPBK(NK, NC) + GCPBK(NK, NC)*SCPBK(NK, NC))*KSPBK(NK, NC)
         END DO cell_loop

         SUM4 = SUM4 + SUM1
         SUM5 = SUM5 + SUM2
      END DO bank_loop

      DUMA5 = SUM4
      DUMP5 = VCPBK1*SUM3
      DUMP6 = SUM5
      DUMA6 = MAX(ZERO, -PCPSW1(1)) + MAX(ZERO, -PCPSW1(2))
      DUMA7 = MAX(ZERO, -PCPSB1(1)) + MAX(ZERO, -PCPSB1(2))

      ALT = ACPSF1*(ONE + TSE*(DUMA1 + GCPLAL))*DUMA2 + TSE* &
            (DUMA3*ACPBD1*DUMA4 + ICSBSC + ECPSFC) + TSE*(DUMA5 + DUMA6*DUMA2 + DUMA7)

      ALTSTR = TSE*((ACPSF1*(ONE + TSE*(DUMA1 + GCPLAL)) + TSE*DUMA6)* &
                    FCPSFC + TSE*DUMA3*ACPBD1*FCPSDC)
      ! SET a AND a*

      DUMB1 = MAX(ZERO, -WCPBD1)
      DUMB2 = FCPBS + TSE*FCPBST + FCPBSC*CCPBS
      DUMB3A = MAX(ZERO, PCPSB1(1))
      DUMB3B = MAX(ZERO, PCPSB1(2))
      DUMB3 = DUMB3A + DUMB3B

      BLT = -TSE*(DUMB1*ACPBD1*DUMB2 + DUMB3)
      BLTSTR = -TSE*TSE*DUMB1*ACPBD1*FCPBSC
      ! SET b AND b*

      DLT = -TSE*(DUMA3*ACPBD1*DUMA4 + ICSBSC + DUMA7)
      DLTSTR = -TSE*TSE*DUMA3*ACPBD1*FCPSDC
      DLTDA = -TSE*USCP*ACSBS1
      ! SET d, d*, AND d'

      ELT = (ACPBS + TSE*(GCPLAL*ACPBS + (DUMA3 + DUMB1)*ACPBD1))* &
            DUMB2 + TSE*(ICSBDC + ECPBSC + DUMA7 + DUMB3)
      ELTSTR = TSE*(ACPBS + TSE*(GCPLAL*ACPBS + (DUMA3 + DUMB1)*ACPBD1))*FCPBSC
      ELTDA = TSE*(USCP*ACSBS1 + ACSBD1)
      ! SET e, e*, AND e'

      DUMF1 = FCPBD + TSE*FCPBDT + FCPBDC*CCPBD
      FLT = -TSE*(DUMB1*ACPBD1*DUMF1 + DUMB3)
      FLTSTR = -TSE*TSE*DUMB1*ACPBD1*FCPBDC
      FLTDA = -TSE*ACSBD1
      ! SET f, f*, AND f'

      HLT = -TSE*(DUMA3*ACPBD1*DUMB2 + DUMA7 + ICSBDC)
      HLTSTR = -TSE*TSE*DUMA3*ACPBD1*FCPBSC
      HLTDA = -TSE*ACSBD1
      ! SET h, h*, AND h'

      DUMP1 = (FCPSF + TSE*FCPSFT)*CCPSF
      DUMP2 = (FCPSD + TSE*FCPSDT)*CCPSF
      DUMP3 = (FCPBS + TSE*FCPBST)*CCPBS
      DSUM = ZERO
      SUM = ZERO
      SUM1 = ZERO

      IF (PCSFM1 > ZERO) THEN
         upstream_loop: DO NJDA = 1, 3
            SUM = SUM + ACSFA1(NJDA)*MAX(ZERO, PCSFA1(NJDA))*FCSFA1(NJDA)*CCSFA1(NJDA)
            SUM1 = SUM1 + ACSFA1(NJDA)*PCSFA1(NJDA)
         END DO upstream_loop
         IF (NOTZERO(SUM1)) DSUM = ACPSF1*PCSFM1*SUM/SUM1
      END IF

      SUM = ZERO
      SUM1 = ZERO

      IF (PCSFP1 > ZERO) THEN
         downstream_loop: DO NJDA = 4, 6
            SUM = SUM + ACSFA1(NJDA)*MAX(ZERO, PCSFA1(NJDA))*FCSFA1(NJDA)*CCSFA1(NJDA)
            SUM1 = SUM1 + ACSFA1(NJDA)*PCSFA1(NJDA)
         END DO downstream_loop
         IF (NOTZERO(SUM1)) DSUM = DSUM + ACPSF1*PCSFP1*SUM/SUM1
      END IF

      DUMP4 = DSUM/KS
      SUM = ZERO

      bank_sum_loop: DO NK = 1, 2
         SUM = SUM + MAX(ZERO, PCPSW1(NK))*FCPSW1(NK)*CCPGS1(NK)
      END DO bank_sum_loop
      DUMP7 = SUM

      PLT = -(ACPSF1*FCPSFT + ACPSFT*FCPSF)*CCPSF - ACPSF1*(DUMA1 + GCPLAL)*DUMP1 + &
            DUMP4 + DUMP5 - DUMA3*ACPBD1*DUMP2 + DUMB1*ACPBD1*DUMP3 - USCP*(QCP1 + ICP1) - &
            ICPSBS - TSE*ICSBST + GCPLAQ*ACPSF1*FCSF1Q*CCSF1Q - ECPSF - TSE*ECPSFT + &
            DUMP6 - DUMA5*CCPSF + DUMP7 - DUMA6*DUMP1 + DUMB3*CCPBS - DUMA7*CCPSF
      ! SET p

      DUMQ1 = (FCPBD + TSE*FCPBDT)*CCPBD
      QLT = -ACPBS*FCPBST*CCPBS - (GCPLAL*ACPBS + (DUMA3 + DUMB1)*ACPBD1)*DUMP3 + &
            DUMA3*ACPBD1*DUMP2 + DUMB1*ACPBD1*DUMQ1 - (ONE - USCP)*(QCP1 + ICP1) + &
            ICPSBS - ICPSBD - ECPBS + TSE*(ICSBST - ICSBDT - ECPBST) + GCPLAQ*ACPBS* &
            FCBS1Q*CCBS1Q + DUMB3*(CCPBD - CCPBS) - DUMA7*(CCPBS - CCPSF)
      QLTDA = USCP*ACSBS1*(CCPSF - CCPBS) - ACSBD1*(CCPBS - CCPBD)
      ! SET q AND q'

      SLT = -(ACPBD1*FCPBDT + ACPBDT*FCPBD)*CCPBD - ((GCPLAL + DUMB1)*DUMQ1 - DUMA3*DUMP3)* &
            ACPBD1 + ICPSBD - ECPBD + TSE*(ICSBDT - ECPBDT) + GCPLAQ*ACPBD1*FCBD1Q*CCBD1Q + &
            DUMB3A*(CCPBK(1, 1) - CCPBD) + DUMB3B*(CCPBK(2, 1) - CCPBD) - DUMA7*(CCPBD - CCPBS)
      SLTDA = ACSBD1*(CCPBS - CCPBD)
      ! SET s AND s'

      GYLT = ACPBD1*(ONE + TSE*(GCPLAL + DUMB1))*DUMF1 + TSE*(ECPBDC + DUMA7 + DUMB3)
      GYLTSR = TSE*ACPBD1*(ONE + TSE*(GCPLAL + DUMB1))*FCPBDC
      GYLTDA = TSE*ACSBD1
      ! SET y, y*, AND Y'

      IF (USCP < HALF) THEN
         ! SPECIAL CASE: NO WATER IN LINK
         CALL SNL3(ONE, ZERO, ZERO, ZERO, ZERO, -DLT - DLTDA, -DLTSTR, &
                   ELT + ELTDA, ELTSTR, -FLT - FLTDA, -FLTSTR, -HLT - HLTDA, -HLTSTR, &
                   ZERO, QLT + QLTDA, SLT + SLTDA, WMESF, WMEBS, WMEBD, GYLT + GYLTDA, GYLTSR)
      ELSE
         CALL SNL3(ALT - DLTDA, ALTSTR, -BLT + ELTDA + HLTDA, -BLTSTR, ZERO, &
                   -DLT - DLTDA, -DLTSTR, ELT + ELTDA, ELTSTR, -FLT - FLTDA, -FLTSTR, &
                   -HLT - HLTDA, -HLTSTR, PLT - QLTDA - SLTDA, QLT + QLTDA, SLT + SLTDA, &
                   WMESF, WMEBS, WMEBD, GYLT + GYLTDA, GYLTSR)
      END IF

      ! SOLVE THE DIFFERENCE EQUATIONS AND UPDATE THE CONCENTRATIONS
      CCPBD1 = CCPBD + TSE*WMEBD
      CCPBS1 = CCPBS + TSE*WMEBS
      CCPSF1 = CCPSF + TSE*WMESF

   END SUBROUTINE LINK

!> @brief Returns the fraction of soil water treated as mobile.
!>
!> This pure placeholder ignores soil type `JSOIL` and water content `THETA`
!> and always returns `0.5D0`. [[colmw]] uses the result for both old and new
!> water states.
!>
!> @warning The `CM57` mobile-water fractions are read into a local array by
!> [[cmrd]] and discarded, so they do not affect this function.
!> @endwarning
   PURE FUNCTION PHI(JSOIL, THETA) RESULT(res)

      IMPLICIT NONE

      ! Dummy arguments
      INTEGER, INTENT(IN) :: JSOIL !! Soil-type number; currently unused.
      DOUBLE PRECISION, INTENT(IN) :: THETA !! Volumetric water content; currently unused.

      ! Return variable
      DOUBLE PRECISION :: res !! Constant mobile-water fraction.

      ! Modernization Fix: Native declaration of numeric constant
      DOUBLE PRECISION, PARAMETER :: HALF = 0.5D0

      !----------------------------------------------------------------------*

      ! ########## SOIL INFO NEEDED HERE #########
      res = HALF

   END FUNCTION PHI

!> @brief Calculates plant uptake and advances plant concentrations for one column and contaminant.
!>
!> For every plant type present in `NCL`, rooted cells run from
!> `NCETOP-NRD(JPLTY)` through `NCETOP`. The current mobile and dead-space
!> contributions are
!>
!> \[
!> C_d=XXI\,PPHI\,COLCAP,\qquad
!> C_s=(1-XXI\,PPHI)SOLCAP,\qquad C_t=C_d+C_s.
!> \]
!>
!> Root distribution `PDZF3`, canopy factor `PFTWO/PF2MAX`, maximum uptake
!> `PKMAX`, and `PFONE` distribute uptake into the `EDCAP` and `ESCAP` source
!> terms consumed by [[colm]]. Total uptake is partitioned into the two plant
!> compartments as
!>
!> \[
!> Q=\frac{\sum_k U_k}
!> {PMASS[(1-DELONE)+DELTHR\,DELONE\,PFTWO/PF2MAX]},
!> \]
!> \[
!> QCPAA=(1-DELONE)Q,\qquad
!> QCPBB=DELTHR\,DELONE(PFTWO/PF2MAX)Q.
!> \]
!>
!> Loss of compartment-B mass is recycled to the rooted soil cells before
!> [[plant]] advances `BCPAA` and `BCPBB`. On contaminant 1, parent-generation
!> work arrays are reset for the new chain.
!>
!> @warning The rooted-cell uptake expression divides by `TDUM=C_d+C_s`
!> without a zero guard, and also assumes nonzero `KSP`, `PF2MAX`, `PMASS`, and
!> the uptake-partition denominator.
!> @endwarning
   SUBROUTINE PLCOLM(NCL, NCONT)

      USE CONT_CC
      USE COLM_C1
      ! NB COLM.C1 includes AL.P
      USE COLM_C2
      USE COLM_CC
      USE PLANT_CC

      ! Include parameter statements, water/contaminant
      ! interface COMMON blocks, and plant COMMON blocks
      ! called just before routine COLM

      IMPLICIT NONE

      ! Dummy arguments
      INTEGER, INTENT(IN) :: NCL !! Active land-column element number.
      INTEGER, INTENT(IN) :: NCONT !! Active contaminant number in decay-chain order.

      ! Locals
      INTEGER :: JPLANT, NCE, JPLTY, NRBOT
      DOUBLE PRECISION :: D1DUM, D2DUM, D3DUM, D4DUM, O2DUM, F1DUM, F2DUM, PKDUM
      DOUBLE PRECISION :: PMDUM, SUM, Z2DUM, XDUM, CDUM, SDUM, TDUM, DUM, EDDUM
      DOUBLE PRECISION :: QDUM, BCDUM, DUM1, DUM3, BCPAA1, BCPBB1

      !----------------------------------------------------------------------*

      IF (NCONT == 1) THEN
         ! Set generation variables to zero if call is for first contaminant
         init_gen_loop: DO JPLANT = 1, NPL(NCL)
            GENAA(JPLANT) = ZERO
            GENBB(JPLANT) = ZERO
         END DO init_gen_loop
      END IF

      ! Set uptake variables to zero in preparation for summing net uptake
      ! over all plant types on column NCL
      init_uptake_loop: DO NCE = 1, NCETOP
         EDCAP(NCE) = ZERO
         EDCAPC(NCE) = ZERO
         EDCAPT(NCE) = ZERO
         ESCAP(NCE) = ZERO
         ESCAPS(NCE) = ZERO
         ESCAPT(NCE) = ZERO
      END DO init_uptake_loop

      ! Main calculation loops
      plant_type_loop: DO JPLANT = 1, NPL(NCL)
         ! For each plant type on soil column NCL

         JPLTY = NPLTYP(NCL, JPLANT)
         ! Plant type number

         NRBOT = NCETOP - NRD(JPLTY)
         ! Number of bottom rooted cell

         D1DUM = DELONE(JPLTY)
         D2DUM = DELTWO(JPLTY)
         D3DUM = DELTHR(JPLTY)
         D4DUM = DELFOU(JPLTY)
         O2DUM = ONE - D2DUM
         F1DUM = PFONE(NCL, JPLANT)
         F2DUM = PFTWO(JPLTY)/PF2MAX(JPLTY)
         PKDUM = PKMAX(JPLTY, NCONT)
         PMDUM = PMASS(JPLTY)

         GCPL = GCPLA(NCONT)
         ! Non dimensioned decay variable, set up in MUZ

         GMCPAA = (ONE - D1DUM)
         GMCPBB = F2DUM*D1DUM
         SUM = ZERO
         Z2DUM = Z2SQOD*F2DUM*PKDUM

         rooted_cell_loop: DO NCE = NRBOT, NCETOP
            XDUM = XXI*PPHI(NCE)
            CDUM = XDUM*COLCAP(NCE)
            SDUM = (ONE - XDUM)*SOLCAP(NCE)
            TDUM = CDUM + SDUM
            DUM = Z2DUM*PDZF3(NCL, NCE, JPLANT)*TDUM
            SUM = SUM + DUM

            EDDUM = DUM*F1DUM/(TDUM*(Z2*KSP(NCE)))
            EDCAP(NCE) = EDCAP(NCE) + CDUM*EDDUM
            ESCAP(NCE) = ESCAP(NCE) + SDUM*EDDUM

            ! Set net scaled uptake rates for use in routine COLM
            ! ----- NB sums up over all plant types
            ! ----- NB THE RECYLING TERMS FOR EDCAP AND ESCAP ARE ADDED BELOW
         END DO rooted_cell_loop

         QDUM = SUM/(PMDUM*(GMCPAA + (D3DUM*GMCPBB)))
         QCPAA = GMCPAA*QDUM
         QCPBB = D3DUM*GMCPBB*QDUM

         ! Evaluate scaled values for Qa and Qb using equations in section 3 of WRSRU/TR/9107/12
         GMCBBD = (GMCPBB - GMCBBO(NCL, JPLANT))/TSE
         GMCBBO(NCL, JPLANT) = GMCPBB

         IF (LTZERO(GMCBBD)) THEN
            BCDUM = BCPBB(NCL, JPLANT, NCONT)
            DUM1 = F1DUM*D4DUM*BCDUM*GMCBBD
            DUM3 = O2DUM*PDZF3(NCL, NCETOP, JPLANT)

            EDCAP(NCETOP) = EDCAP(NCETOP) + DUM1*(D2DUM + DUM3)/(Z2*KSP(NCETOP)*RHOPL)

            recycling_loop: DO NCE = NRBOT, NCETOP - 1
               EDCAP(NCE) = EDCAP(NCE) + DUM1*DUM3/(Z2*KSP(NCE)*RHOPL)
            END DO recycling_loop
         END IF

         ! Call solve routine and update concentrations
         CALL PLANT(JPLANT, BCPAA(NCL, JPLANT, NCONT), BCPAA1, &
                    BCPBB(NCL, JPLANT, NCONT), BCPBB1, TSE)

         BCPAA(NCL, JPLANT, NCONT) = BCPAA1
         BCPBB(NCL, JPLANT, NCONT) = BCPBB1

      END DO plant_type_loop

   END SUBROUTINE PLCOLM

!> @brief Solves the coupled mobile/dead-space equations for one column.
!>
!> [[colm]] supplies `N` rows. Eliminating the dead-space rate gives
!>
!> \[
!> \epsilon_i=(QLT_i+TLT_i\Omega_i)/PLT_i,
!> \]
!> \[
!> FLT_i\Omega_{i-1}+
!> \left(ELT_i-\frac{GLT_iTLT_i}{PLT_i}\right)\Omega_i+
!> DLT_i\Omega_{i+1}=SLT_i+\frac{GLT_iQLT_i}{PLT_i}.
!> \]
!>
!> `TRIDAG` solves this reduced system. If nonlinear adsorption is enabled,
!> ten fixed Picard-style updates replace `PLT` by
!> `PLT+PLTSTR*EPS` and add `ELTSTR*OME` to the diagonal before repeating the
!> solve. There is no convergence test or adaptive iteration count.
!>
!> @warning The routine divides by `PLT`/`PLTE` without a local zero guard.
!> @endwarning
   SUBROUTINE SLVCLM(n)

      USE COLM_CC1

      IMPLICIT NONE

      ! Dummy arguments
      INTEGER, INTENT(IN) :: n !! Number of active column-equation rows.

      ! Locals
      INTEGER :: loop
      DOUBLE PRECISION :: ELTE(LLEE), PLTE(LLEE), RHTD(LLEE)

      !----------------------------------------------------------------------*

      ! ALLOCATE WORKSPACE
      ! Modernization Fix: Replaced DO 1 loop with high-performance array slices
      ELTE(1:n) = ELT(1:n) - GLT(1:n)*TLT(1:n)/PLT(1:n)
      RHTD(1:n) = SLT(1:n) + GLT(1:n)*QLT(1:n)/PLT(1:n)

      CALL TRIDAG(FLT, ELTE, DLT, RHTD, OME, n)

      ! ESTIMATE OMEGA AND EPSILON VECTORS
      ! Modernization Fix: Replaced DO 2 loop with array slice
      EPS(1:n) = (QLT(1:n) + TLT(1:n)*OME(1:n))/PLT(1:n)

      IF (ISADNL) THEN
         ! GO ROUND LOOP ONLY IF THERE IS NONLINEAR ADSORPTION
         picard_iteration_loop: DO loop = 1, 10

            ! SET 'NON-LINEAR' COEFFICIENTS
            ! Modernization Fix: Replaced DO 4 loop with array slices
            PLTE(1:n) = PLT(1:n) + PLTSTR(1:n)*EPS(1:n)
            ELTE(1:n) = ELT(1:n) + ELTSTR(1:n)*OME(1:n) - GLT(1:n)*TLT(1:n)/PLTE(1:n)
            RHTD(1:n) = SLT(1:n) + GLT(1:n)*QLT(1:n)/PLTE(1:n)

            ! ESTIMATE OMEGA VECTOR
            CALL TRIDAG(FLT, ELTE, DLT, RHTD, OME, n)

            ! ESTIMATE EPSILON VECTOR
            ! Modernization Fix: Replaced DO 5 loop with array slice
            EPS(1:n) = (QLT(1:n) + TLT(1:n)*OME(1:n))/PLTE(1:n)

         END DO picard_iteration_loop
      END IF

   END SUBROUTINE SLVCLM

!> @brief Calculates ground-surface retardation and its linearisation derivatives.
!>
!> This pure helper forms old and new particle-weighted distribution
!> coefficients \(K_o=\sum FRNO_jKDREF_j\) and
!> \(K_n=\sum FRN_jKDREF_j\). For linear adsorption it returns
!>
!> \[
!> R=1+K_o/THO,\qquad R_C=0,\qquad
!> R_T=(K_n/TH-K_o/THO)/DT.
!> \]
!>
!> For nonlinear adsorption, with
!> \(D_o=(K_o/THO)C^{GN-2}\) and \(D_n=(K_n/TH)C^{GN-2}\), it returns
!>
!> \[
!> R=1+D_oC,\qquad R_C=(GN-1)D_o,\qquad
!> R_T=(D_n-D_o)C/DT.
!> \]
!>
!> @warning The routine assumes positive/nonzero `THO`, `TH`, and `DT`.
!> Unlike [[fret]], the nonlinear branch does not special-case `C=0` before
!> evaluating `C**(GN-2)`.
!> @endwarning
   PURE SUBROUTINE RET(C, GN, THO, TH, FRNO, FRN, KDREF, R, RC, RT, DT, NSED, ISNL)

      IMPLICIT NONE

      ! Dummy arguments
      INTEGER, INTENT(IN) :: NSED !! Active sediment-fraction count.
      LOGICAL, INTENT(IN) :: ISNL !! True for nonlinear Freundlich adsorption.
      DOUBLE PRECISION, INTENT(IN) :: C !! Current surface-water concentration.
      DOUBLE PRECISION, INTENT(IN) :: GN !! Freundlich isotherm power.
      DOUBLE PRECISION, INTENT(IN) :: THO !! Old surface moisture/storage content.
      DOUBLE PRECISION, INTENT(IN) :: TH !! New surface moisture/storage content.
      DOUBLE PRECISION, INTENT(IN) :: DT !! Dimensionless contaminant timestep.

      ! Modernization Fix: Changed (*) to (NSED) to allow vector operations
      DOUBLE PRECISION, INTENT(IN) :: FRNO(NSED) !! Old sediment-size fractions.
      DOUBLE PRECISION, INTENT(IN) :: FRN(NSED) !! New sediment-size fractions.
      DOUBLE PRECISION, INTENT(IN) :: KDREF(NSED) !! Reference distribution coefficients by fraction.

      DOUBLE PRECISION, INTENT(OUT) :: R !! Retardation/storage factor at the old state.
      DOUBLE PRECISION, INTENT(OUT) :: RC !! Concentration derivative of the retardation factor.
      DOUBLE PRECISION, INTENT(OUT) :: RT !! Timestep derivative of the retardation factor.

      ! Locals
      DOUBLE PRECISION :: DUMO, DUM, SUMO, SUMN, CDUM, DUMKO, DUMK

      !----------------------------------------------------------------------*

      DUMO = ONE/THO
      DUM = ONE/TH

      ! Modernization Fix: Replaced DO loop with highly optimized DOT_PRODUCT
      SUMO = DOT_PRODUCT(FRNO(1:NSED), KDREF(1:NSED))
      SUMN = DOT_PRODUCT(FRN(1:NSED), KDREF(1:NSED))

      IF (.NOT. ISNL) THEN
         ! IS LINEAR ADSORPTION
         R = ONE + SUMO*DUMO
         RT = (SUMN*DUM - SUMO*DUMO)/DT
         RC = ZERO
      ELSE
         ! NON-LINEAR ADSORPTION
         CDUM = C**(GN - TWO)
         DUMKO = SUMO*DUMO*CDUM
         DUMK = SUMN*DUM*CDUM

         R = ONE + DUMKO*C
         RT = (DUMK - DUMKO)*C/DT
         RC = (GN - ONE)*DUMKO
      END IF

   END SUBROUTINE RET

!> @brief Solves the three-variable nonlinear link system by fixed-point iteration.
!>
!> The equations and unknown rates are
!>
!> \[
!> (A+ASX_1)X_1-(B+BSX_2)X_2-CX_3=P,
!> \]
!> \[
!> -(D+DSX_1)X_1+(E+ESX_2)X_2-(F+FSX_3)X_3=Q,
!> \]
!> \[
!> -(H+HSX_2)X_2+(AY+AYSX_3)X_3=S.
!> \]
!>
!> Starting from zero, the routine applies exactly 100 Gauss--Seidel-style
!> fixed-point updates. It checks legacy lower bounds for the nonlinear
!> convergence region, then performs three more updates and compares their
!> cumulative change with the state after iteration 100. Finally it substitutes
!> the solution into all three equations and sums their normalised residuals.
!>
!> | Diagnostic | Trigger and effect |
!> |:-----------|:-------------------|
!> | Error 1 | A solution lies below a computed convergence-region bound; text is printed. |
!> | Error 2 | A post-solve update changes the combined state by more than `1.0D-2`; text is printed. |
!> | Error 3 | The normalised residual sum is at least `1.0D-2`; messages 1--9
!> are printed and occurrence 10 announces suppression. |
!>
!> @warning Despite the word `FATAL` in diagnostics 1 and 2, this routine does
!> not call `STOP` or `ERROR`. It also has no denominator guards and returns the
!> last iterate even after any diagnostic. The saved error-3 counter makes calls
!> stateful and non-thread-safe.
!> @endwarning
   SUBROUTINE SNL3(A, AS, B, BS, C, D, DS, E, ES, F, FS, H, HS, P, &
                   Q, S, X1, X2, X3, AY, AYS)

      IMPLICIT NONE

      ! Input arguments
      DOUBLE PRECISION, INTENT(IN) :: &
         A, AS, B, BS, C !! Linear/nonlinear coefficients of the first equation.
      DOUBLE PRECISION, INTENT(IN) :: &
         D, DS, E, ES, F, FS !! Linear/nonlinear coefficients of the second equation.
      DOUBLE PRECISION, INTENT(IN) :: &
         H, HS, AY, AYS !! Linear/nonlinear coefficients of the third equation.
      DOUBLE PRECISION, INTENT(IN) :: P, Q, S !! Right-hand sides of equations one, two, and three.

      ! Output arguments
      DOUBLE PRECISION, INTENT(OUT) :: X1, X2, X3 !! Returned stream, bed-surface, and deep-bed concentration rates.

      ! Locals
      INTEGER :: NJ, NJTEST
      DOUBLE PRECISION :: X1MIN, X2MIN, X3MIN, X1OLD, X2OLD, X3OLD
      DOUBLE PRECISION :: XREF, PERR, QERR, SERR

      INTEGER, SAVE :: COUNT = 0 !! Persistent count of residual failures used to suppress repeated messages.

      !----------------------------------------------------------------------*

      X1 = zero
      X2 = zero
      X3 = zero

      ! Find roots using fixed iteration
      iteration_loop: DO NJ = 1, 100
         X1 = (P + (B + BS*X2)*X2 + C*X3)/(A + AS*X1)
         X2 = (Q + (D + DS*X1)*X1 + (F + FS*X3)*X3)/(E + ES*X2)
         X3 = (S + (H + HS*X2)*X2)/(AY + AYS*X3)
      END DO iteration_loop

      ! CHECK SOLUTION IS WITHIN THE CONVERGENCE REGION
      IF (ISZERO(AS)) THEN
         X1MIN = X1
      ELSE
         X1MIN = (-A + ABS(B + two*BS*X2) + C)/(two*AS)
      END IF

      IF (ISZERO(ES)) THEN
         X2MIN = X2
      ELSE
         X2MIN = (-E + ABS(D + two*DS*X1) + ABS(F + two*FS*X3))/(two*ES)
      END IF

      IF (ISZERO(AYS)) THEN
         X3MIN = X3
      ELSE
         X3MIN = (-AY + ABS(H + two*HS*X2))/(two*AYS)
      END IF

      IF ((X1 < X1MIN) .OR. (X2 < X2MIN) .OR. (X3 < X3MIN)) THEN
         PRINT '(A40)', ' LINK: FATAL CONVERGENCE ERROR 1 IN SNL3'
         PRINT '(A33)', '       ^^^^^^^^^^^^^^^^^^^^^^^^^'
      END IF

      ! RUN THREE FURTHER ITERATION STEPS TO SEE IF THE SOLUTION IS STABLE
      X1OLD = X1
      X2OLD = X2
      X3OLD = X3

      stability_loop: DO NJTEST = 1, 3
         X1 = (P + (B + BS*X2)*X2 + C*X3)/(A + AS*X1)
         X2 = (Q + (D + DS*X1)*X1 + (F + FS*X3)*X3)/(E + ES*X2)
         X3 = (S + (H + HS*X2)*X2)/(AY + AYS*X3)

         XREF = ABS(X1) + ABS(X2) + ABS(X3)

         IF (NOTZERO(XREF)) THEN
            IF ((ABS(X1 - X1OLD) + ABS(X2 - X2OLD) + ABS(X3 - X3OLD))/XREF > 1.0D-2) THEN
               PRINT '(A40)', ' LINK: FATAL CONVERGENCE ERROR 2 IN SNL3'
               PRINT '(A33)', '       ^^^^^^^^^^^^^^^^^^^^^^^^^'
            END IF
         END IF
      END DO stability_loop

      ! CHECK THE SOLUTION IS ACCURATE (Residual calculation)
      IF (ISZERO(P)) THEN
         PERR = zero
      ELSE
         PERR = ((A + AS*X1)*X1 - (B + BS*X2)*X2 - C*X3 - P)/P
      END IF

      IF (ISZERO(Q)) THEN
         QERR = zero
      ELSE
         QERR = (-(D + DS*X1)*X1 + (E + ES*X2)*X2 - (F + FS*X3)*X3 - Q)/Q
      END IF

      IF (ISZERO(S)) THEN
         SERR = zero
      ELSE
         SERR = (-(H + HS*X2)*X2 + (AY + AYS*X3)*X3 - S)/S
      END IF

      ! Check combined fractional error
      IF ((ABS(PERR) + ABS(QERR) + ABS(SERR)) >= 1.0D-2) THEN
         COUNT = COUNT + 1
         IF (COUNT < 10) THEN
            PRINT '(A35)', ' LINK: CONVERGENCE ERROR 3 IN SNL3'
         ELSE IF (COUNT == 10) THEN
            PRINT '(A)', ' LINK: CONVERGENCE ERROR 3 IN SNL3 - MESSAGES NOW SUPPRESSED'
         END IF
      END IF

   END SUBROUTINE SNL3

!> @brief Calculates link-compartment retardation and its linearisation derivatives.
!>
!> For zero concentration this pure helper returns water storage alone:
!> \(F=THO\), \(F_C=0\), and \(F_T=(TH-THO)/DT\). Otherwise it corrects the
!> old/new particle-weighted distribution coefficients for porosity,
!>
!> \[
!> J_o=\frac{1-PO}{1-PREF}\sum_j FRNO_jKDREF_j,\qquad
!> J_n=\frac{1-P}{1-PREF}\sum_j FRN_jKDREF_j.
!> \]
!>
!> Linear adsorption returns
!> \(F=THO+J_o\), \(F_C=0\), and
!> \(F_T=(TH-THO+J_n-J_o)/DT\). For nonlinear adsorption, defining
!> \(D_o=J_oC^{GN-2}\) and \(D_n=J_nC^{GN-2}\), it returns
!>
!> \[
!> F=TH+D_oC,\qquad F_C=(GN-1)D_o,\qquad
!> F_T=[TH-THO+(D_n-D_o)C]/DT.
!> \]
!>
!> @warning Nonzero-concentration calls assume `PREF/=1` and `DT/=0`; no local
!> validation is performed.
!> @endwarning
   PURE SUBROUTINE FRET(C, GN, THO, TH, FRNO, FRN, KDREF, PO, P, PREF, F, &
                        FC, FT, DT, NSED, ISNL)

      IMPLICIT NONE

      ! Dummy arguments
      INTEGER, INTENT(IN) :: NSED !! Active sediment-fraction count.
      LOGICAL, INTENT(IN) :: ISNL !! True for nonlinear Freundlich adsorption.
      DOUBLE PRECISION, INTENT(IN) :: C !! Current compartment concentration.
      DOUBLE PRECISION, INTENT(IN) :: GN !! Freundlich isotherm power.
      DOUBLE PRECISION, INTENT(IN) :: THO !! Old compartment moisture content.
      DOUBLE PRECISION, INTENT(IN) :: TH !! New compartment moisture content.
      DOUBLE PRECISION, INTENT(IN) :: PO !! Old compartment porosity.
      DOUBLE PRECISION, INTENT(IN) :: P !! New compartment porosity.
      DOUBLE PRECISION, INTENT(IN) :: PREF !! Reference sediment porosity.
      DOUBLE PRECISION, INTENT(IN) :: DT !! Dimensionless contaminant timestep.

      ! Modernization Fix: Changed (*) to explicit shape (NSED) for vector math
      DOUBLE PRECISION, INTENT(IN) :: FRNO(NSED) !! Old sediment-size fractions.
      DOUBLE PRECISION, INTENT(IN) :: FRN(NSED) !! New sediment-size fractions.
      DOUBLE PRECISION, INTENT(IN) :: KDREF(NSED) !! Reference distribution coefficients by fraction.

      DOUBLE PRECISION, INTENT(OUT) :: F !! Retardation/storage factor.
      DOUBLE PRECISION, INTENT(OUT) :: FC !! Concentration derivative of the retardation factor.
      DOUBLE PRECISION, INTENT(OUT) :: FT !! Timestep derivative of the retardation factor.

      ! Locals
      DOUBLE PRECISION :: DUMA, DUMO, DUM, SUMO, SUM, DUMJO, DUMJ, CDUM, DUMKO, DUMK

      !----------------------------------------------------------------------*

      IF (ISZERO(C)) THEN
         F = THO
         FC = ZERO
         FT = (TH - THO)/DT
      ELSE
         DUMA = ONE/(ONE - PREF)
         DUMO = (ONE - PO)*DUMA
         DUM = (ONE - P)*DUMA

         ! Modernization Fix: Replaced DO loop with highly optimized DOT_PRODUCT
         SUMO = DOT_PRODUCT(FRNO(1:NSED), KDREF(1:NSED))
         SUM = DOT_PRODUCT(FRN(1:NSED), KDREF(1:NSED))

         DUMJO = DUMO*SUMO
         DUMJ = DUM*SUM

         IF (.NOT. ISNL) THEN
            ! IS LINEAR ADSORPTION
            F = THO + DUMJO
            FC = ZERO
            FT = (TH - THO + DUMJ - DUMJO)/DT
         ELSE
            ! IS NON-LINEAR ADSORPTION
            CDUM = C**(GN - TWO)
            DUMKO = DUMJO*CDUM
            DUMK = DUMJ*CDUM

            F = TH + DUMKO*C
            FC = (GN - ONE)*DUMKO
            FT = (TH - THO + (DUMK - DUMKO)*C)/DT
         END IF
      END IF

   END SUBROUTINE FRET

!> @brief Advances the two plant contaminant compartments for one plant type.
!>
!> This is the legacy two-compartment difference model identified by the source
!> as WRSRU/TR/9107/12 section 4.
!>
!> Shared values prepared by [[plcolm]] define scaled compartment masses
!> `GMCPAA`/`GMCPBB`, uptake rates `QCPAA`/`QCPBB`, decay `GCPL`, and the
!> compartment-B mass derivative `GMCBBD`. For positive A mass,
!>
!> \[
!> W_A=\frac{RHOPL\,QCPAA+GMCPAA(GENAA-GCPL\,BCAA)}
!> {GMCPAA(1+GCPL\,TSE)},\qquad BCAA1=BCAA+TSE\,W_A.
!> \]
!>
!> Compartment B uses the same decay/generation balance. Nonnegative mass
!> change subtracts `BCBB*GMCBBD` from its numerator; negative mass change
!> subtracts `GMCBBD*TSE` from its denominator. A missing compartment, or a
!> zero B denominator, produces zero concentration. At exit `GENAA` and `GENBB`
!> retain decay from the old concentrations for the next contaminant in the
!> numeric parent/product chain.
   SUBROUTINE PLANT(JPLANT, BCAA, BCAA1, BCBB, BCBB1, TSE)

      USE PLANT_CC

      IMPLICIT NONE

      ! Dummy arguments
      INTEGER, INTENT(IN) :: JPLANT !! Plant occurrence index within the current column.
      DOUBLE PRECISION, INTENT(IN) :: BCAA !! Old compartment-A concentration.
      DOUBLE PRECISION, INTENT(IN) :: BCBB !! Old compartment-B concentration.
      DOUBLE PRECISION, INTENT(IN) :: TSE !! Dimensionless contaminant timestep.
      DOUBLE PRECISION, INTENT(OUT) :: BCAA1 !! Updated compartment-A concentration.
      DOUBLE PRECISION, INTENT(OUT) :: BCBB1 !! Updated compartment-B concentration.

      ! Locals
      DOUBLE PRECISION :: GDUM, WCPAA, TOPDUM, BOTDUM, WCPBB

      !----------------------------------------------------------------------*

      GDUM = ONE + GCPL*TSE

      IF (GTZERO(GMCPAA)) THEN
         WCPAA = (RHOPL*QCPAA + GMCPAA*(GENAA(JPLANT) - GCPL*BCAA))/(GMCPAA*GDUM)
         BCAA1 = BCAA + WCPAA*TSE
      ELSE
         ! No plant mass in compartment A
         BCAA1 = ZERO
      END IF

      IF (GTZERO(GMCPBB)) THEN
         TOPDUM = RHOPL*QCPBB + GMCPBB*(GENBB(JPLANT) - GCPL*BCBB)
         BOTDUM = GMCPBB*GDUM

         IF (GEZERO(GMCBBD)) THEN
            TOPDUM = TOPDUM - BCBB*GMCBBD
         ELSE
            BOTDUM = BOTDUM - GMCBBD*TSE
         END IF

         IF (NOTZERO(BOTDUM)) THEN
            WCPBB = TOPDUM/BOTDUM
            BCBB1 = BCBB + WCPBB*TSE
         ELSE
            BCBB1 = ZERO
         END IF
      ELSE
         ! No mass in compartment B
         BCBB1 = ZERO
      END IF

      ! Decay generation values to be used for next contaminant
      GENAA(JPLANT) = GCPL*BCAA
      GENBB(JPLANT) = GCPL*BCBB

   END SUBROUTINE PLANT

!> @brief Prepares canopy-dependent plant factors for the current timestep.
!>
!> For every plant type, current leaf-area index is copied to `PFTWO`, whose
!> ratio to `PF2MAX` scales uptake in [[plcolm]]. `DELFOU` is set to one while
!> `CLAI` is nonzero and to residual fraction `FLEFT` after canopy loss:
!>
!> \[
!> PFTWO_p=CLAI_p,\qquad
!> DELFOU_p=\begin{cases}1,&CLAI_p\ne0,\\FLEFT_p,&CLAI_p=0.\end{cases}
!> \]
   SUBROUTINE PLPREP

      USE PLANT_CC
      ! Include parameter statements, water/contaminant
      ! interface COMMON blocks, and plant COMMON blocks

      IMPLICIT NONE

      ! Locals
      INTEGER :: JPLTY

      !----------------------------------------------------------------------*

      ! Set f2 delta4 for each plant type
      plant_type_loop: DO JPLTY = 1, NPLT

         PFTWO(JPLTY) = CLAI(JPLTY)

         IF (NOTZERO(PFTWO(JPLTY))) THEN
            DELFOU(JPLTY) = ONE
         ELSE
            DELFOU(JPLTY) = FLEFT(JPLTY)
         END IF

      END DO plant_type_loop

   END SUBROUTINE PLPREP

end MODULE CMmod
