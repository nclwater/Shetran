!> @brief Miscellaneous run-control, meteorological input, and water-balance routines.
!>
!> `rest` collects legacy routines that do not naturally belong to one of the
!> process-specific modules. [[extra_output]] writes the end-of-run error
!> summary and spatially averaged water-balance totals to the `.pri` output.
!> [[balwat]] maintains the per-column/link cumulative water-balance
!> diagnostic `WBERR`. [[tmstep]] computes the next model timestep, subject to
!> soft-start, snowmelt, rain depth, and runtime-error-driven limits, and reads
!> the meteorological forcing for it (precipitation, potential evaporation,
!> radiation, wind, temperature, and time-varying vegetation parameters). The
!> met files are series of [[mod_time_series]].
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2005-01-25 | SB | - | Added spatially averaged cumulative-flux and end-of-run storage summary output to `extra_output`. |
!> | 2008-12 | JE | 4.3.5F90 | Created during Fortran 90 conversion, to collect `.F` routines without another natural module home. |
!> | 2020-07-07 | SB | - | Added timestep reduction in `TMSTEP` after selected flow errors (1024, 1030, 1060). |
!> | 2026-03-19 | SB | 4.6.1 | Added optional date-aware (ISO 8601) precipitation, potential-evaporation, and max/min-temperature file input (`BMETDATES`) to `METIN` and `TMSTEP`. |
!> | 2026-04-05 | SvB | 4.6.1 | Replaced the `ALINIT` call in `BALWAT` with a direct array-slice assignment. |
!> | 2026-04-06 | SvB | 4.6.1 | Replaced `GOTO`-driven control flow in `METIN` and `TMSTEP` with named `DO`/`CYCLE`/`EXIT` constructs. |
!> | 2026-05-10 | SvB | - | Removed interactive "press enter to continue" prompts after fatal read errors in `METIN`/`TMSTEP`; replaced with `ERROR STOP`. |
!> | 2026-08-22 | SvB | - | Added `READ_DATED_RECORD`, which reads dated meteorological records through a buffer sized to the record instead of a fixed 100000-character line. |
!> | 2026-09-07 | SvB | - | Replaced the bare `STOP 'Error reading ...'` checks on the undated PET/temperature reads in `METIN` with [[mod_error:errstat_read]], which reports `IOSTAT`/`IOMSG`. |
!> | 2026-12-23 | SvB | - | A met file that ends before the run stops it with error 1075 instead of continuing with zero rain and evaporation and 10 C. Read errors in `MED` are reported. |
!> @endhistory
MODULE rest
   USE SGLOBAL
!USE SGLOBAL,    ONLY : NELEE, NVEE
   USE mod_time_control, ONLY: UZNEXT, DTUZ, NSTEP, TIMEUZ, UZNOW, TIH, TTH, PMAX, n_repeats, &
      step_end, time_start_step, time_shorten_step, time_step_is_valid, time_commit_step
   USE AL_G, ONLY: icmref
   USE AL_C, ONLY: ARXL, CWIDTH, CLAI, DELTAZ, EEVAP, ERUZ, &
      NLYRBT, NV, &
      PLAI, PNETTO, QVSBF, QVSWEL, QBKF, QOC, QVSH, VSTHE, WBERR
   USE AL_D, ONLY: flerrc, balanc, syerrc, cmerrc, carea, DTMET2, &
      EPD, NM, PRD, NRAIN, DTMET3, PE, DTMET, MED, RN, OBSPE, &
      U, TA, VPD, VHT, SD, BEXSM, precip_m_per_s, NRAINC, &
      tah, tal, ista
   USE ETmod, ONLY: MODECS, CSTCAP, RELCST, TIMCST, NCTCST, CSTCA1, MODEPL, RELPLA, TIMPLA, NCTPLA, &
      PLAI1, MODECL, RELCLA, TIMCLA, NCTCLA, CLAI1, MODEVH, RELVHT, TIMVHT, NCTVHT, &
      VHT1, BMETP, BMETAL, BMETDATES, MEASPE, del, NROWCST, NROWPLA, NROWCLA, NROWVHT
   USE SMmod, ONLY: report_slug_store
   USE UTILSMOD, ONLY: TERPO1
   USE mod_state_store, ONLY: state_store
   USE mod_time_series, ONLY: time_series, SERIES_DEPTH, SERIES_STATE, SERIES_RATE

   USE MOD_PARAMETERS, ONLY: LENGTH_LINE, I_P, R8P
   USE MOD_ERROR, ONLY: errstat_alloc, FID_logfile

   USE OCmod2, ONLY: GETHRF
   USE mod_zq_network, ONLY: zq_choose_goals, zq_step_limit, zq_print_totals

!USE PERTURBATIONS, ONLY : GETSPACETIME1
   IMPLICIT NONE

   LOGICAL :: FIRST_balwat = .TRUE. !! `.TRUE.` until `BALWAT` has initialised `STORW_balwat` on its first call.
   DOUBLEPRECISION :: STORW_balwat(NELEE) = zero !! Water storage depth for each element/link at the previous `BALWAT` call (m).
   DOUBLE PRECISION :: printed_until = zero !! End of the last met record that was printed (h).
   LOGICAL :: is_printing_met = .TRUE. !! Print the met data of the step; `.FALSE.` if it is computed again.
   DOUBLE PRECISION :: METIME = zero !! End of the current precipitation or full-met record (h).
   DOUBLE PRECISION :: MELAST = zero !! Start of the current precipitation or full-met record (h).

   ! Met series, see open_met_series -------------------------------------------
   INTEGER(KIND=I_P), PARAMETER :: N_MED_STATES = 6 !! Values for each met station in a `MED` record, see [[read_med_record]].
   LOGICAL           :: is_met_open = .FALSE. !! `.TRUE.` once the met series are open.
   TYPE(time_series) :: series_rain !! `PRD`, or `MED` with all met values.
   TYPE(time_series) :: series_pe !! `EPD`.
   TYPE(time_series) :: series_ta_high !! `TAH`.
   TYPE(time_series) :: series_ta_low !! `TAL`.
   REAL(KIND=R8P), ALLOCATABLE :: pinp(:) !! Current rain by rain station (mm/h).
   REAL(KIND=R8P), ALLOCATABLE :: pein(:) !! PE at the end of the step by met station (mm/h); only for printing.
   REAL(KIND=R8P), ALLOCATABLE :: ta_high(:) !! Maximum temperature at the end of the step by met station (C).
   REAL(KIND=R8P), ALLOCATABLE :: ta_low(:) !! Minimum temperature at the end of the step by met station (C).

   PRIVATE

   PUBLIC :: BALWAT, TMSTEP, set_step_forcing, EXTRA_OUTPUT, balance_error_state

CONTAINS

!> Writes end-of-run error counts and spatially averaged water-balance summaries.
!>
!> `extra_output` is called once after the simulation loop completes. It
!> prints the `FLERRC`/`SYERRC`/`CMERRC` flow, sediment, and contaminant error
!> counters (indices 0-100, offset by 1000/2000/3000 respectively for the
!> printed error number), the normal-completion line to standard output, and
!> catchment-averaged cumulative-flux and end-of-run storage totals to the
!> `.pri` output, using [[al_d]]'s `BALANC` accumulator and `CAREA`:
!>
!> | `BALANC` index | Quantity |
!> |:---------------|:---------|
!> | 7 | Cumulative precipitation |
!> | 8 | Cumulative canopy evaporation |
!> | 9 | Cumulative soil/surface evaporation |
!> | 10 | Cumulative transpiration |
!> | 11 | Cumulative aquifer flow |
!> | 12 | Cumulative discharge |
!> | 13 | Canopy storage |
!> | 14 | Snow storage |
!> | 15 | Subsurface storage |
!> | 16 | Surface storage |
!> | 17 | Channel storage |
!>
!> Each total is printed as `BALANC(i) * 1000 / CAREA` (mm), converting the
!> volume accumulator (m^3) to a depth over the catchment plan area (m^2).
!>
!> @note
!> As documented on [[al_d]], no current routine assigns `FLERRC`, `SYERRC`,
!> or `CMERRC`; the error-count section of this output is therefore always
!> zero in the current build.
!> @endnote
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2005-01-25 | SB | - | Added the spatially averaged cumulative-flux and storage summary output. |
!> | 2026-12-23 | SvB | - | Added the highest number of meltwater slugs. |
!> | 2026-12-30 | SvB | - | Added the movements of the gates of ZQ connections. |
!> @endhistory
   SUBROUTINE extra_output()
      INTEGER :: i
      DOUBLEPRECISION    :: car
      WRITE (FID_logfile, 1400)
      DO I = 0, 100
         IF (FLERRC(I) .GT. 0) WRITE (FID_logfile, 1500) I + 1000, FLERRC(I)
      END DO
      DO I = 0, 100
         IF (SYERRC(I) .GT. 0) WRITE (FID_logfile, 1500) I + 2000, SYERRC(I)
      END DO
      DO I = 0, 100
         IF (CMERRC(I) .GT. 0) WRITE (FID_logfile, 1500) I + 3000, CMERRC(I)
      END DO
      WRITE (FID_logfile, 1600)
1400  FORMAT(//'Error message asummary'/)
1500  FORMAT('No. of occurences of error number ', I4, ': ', I6)

1600  FORMAT(/'End of error message asummary')
!<<<
      WRITE (FID_logfile, '(////)')
      WRITE (FID_logfile, 9900) UZNOW, NSTEP

      ! number of irregular time stamps
      IF (is_met_open .AND. BMETAL) THEN
         CALL series_rain%report()
         CALL series_pe%report()
         IF (ISTA) CALL series_ta_high%report()
         IF (ISTA) CALL series_ta_low%report()
      END IF
      IF (BEXSM) CALL report_slug_store()
      IF (n_repeats > 0) WRITE (FID_logfile, '(/, A, I0)') 'Repeats of time steps without a valid solution: ', n_repeats
      CALL zq_print_totals()
!
      WRITE (*, *)

      WRITE (*, *) 'Normal completion of SHETRAN run'

!^^^^^sb 250105 mass balnce output
      WRITE (FID_logfile, '(////)')
      WRITE (FID_logfile, *) ' Spatially Averaged Totals (mm) over the simulation'
      WRITE (FID_logfile, '(A20,F10.2)') 'Cum Prec = ', balanc(7)*1000/ &
         carea
      WRITE (FID_logfile, '(A20,F10.2)') 'Cum Can. Evap = ', balanc(8)*1000/ &
         carea
      car = carea
      WRITE (FID_logfile, '(A20,F10.2)') 'Cum Soil+Sur Evp = ', balanc(9) &
         *1000/car
      WRITE (FID_logfile, '(A20,F10.2)') 'Cum Trans = ', balanc(10)*1000/ &
         carea
      WRITE (FID_logfile, '(A20,F10.2)') 'Cum Aqu. Flow = ', balanc(11) &
         *1000/carea

      WRITE (FID_logfile, '(A20,F10.2)') 'Cum Discharge = ', balanc(12) &
         *1000/carea
      WRITE (FID_logfile, '(//)')
      WRITE (FID_logfile, *) ' Storage totals (mm) at the end of the simulation'
      WRITE (FID_logfile, '(A20,F10.2)') 'Canopy Stor = ', balanc(13)*1000/ &
         carea
      WRITE (FID_logfile, '(A20,F10.2)') 'Snow Store = ', balanc(14)*1000/ &
         carea
      WRITE (FID_logfile, '(A20,F10.2)') 'Subsur Stor = ', balanc(15)*1000/ &
         carea
      WRITE (FID_logfile, '(A20,F10.2)') 'Surface Stor = ', balanc(16)*1000/ &
         carea
      WRITE (FID_logfile, '(A20,F10.2)') 'Channel Stor = ', balanc(17)*1000/ &
         carea
9900  FORMAT('Normal completion of SHETRAN run: ', F10.2, ' hours, ', &
      &        I7, ' steps.'/)
   END SUBROUTINE extra_output

!> Updates the cumulative water-balance error [[al_c]]`:WBERR` for each column or link.
!>
!> The routine computes the change in stored surface/subsurface water since
!> the previous call and compares it with the net supplied depth over the
!> last timestep (precipitation, evaporation, subsurface exchange, well flow,
!> overland flow, and lateral subsurface advection). The residual is
!> accumulated in `WBERR` as a diagnostic depth in metres.
!>
!> The stored depth used by the balance is
!>
!> \[
!> S_{iel} =
!> \begin{cases}
!> ARXL_{iel}/CWIDTH_{iel}, & \text{channel links (}ICMREF(iel,1)=3\text{)},\\
!> HRF_{iel}-ZGRUND_{iel}, & \text{otherwise},
!> \end{cases}
!> + \sum_{k=NLYRBT(iel,1)}^{LL} \Delta z_{k,iel}\,\theta_{k,iel},
!> \]
!>
!> where \(\theta\) is `VSTHE` and `HRF` is read through [[ocmod2:gethrf]].
!> The storage change is \(\Delta S = S_{iel}-S^{old}_{iel}\), where
!> \(S^{old}\) is the previous call's `STORW_balwat`. On the first call
!> (`FIRST_balwat`) `STORW_balwat` is
!> primed with \(S\), but no residual is added because no previous storage
!> state is available.
!>
!> On subsequent calls the supplied rate depth before timestep conversion is
!>
!> \[
!> I_{iel} =
!> PNETTO_{iel} - EEVAP_{iel} + QVSBF_{iel} - QVSWEL_{iel}
!> - \sum_k ERUZ_{iel,k}
!> + \frac{Q_{adv}}{AREA_{iel}},
!> \]
!>
!> with channel-bank exchange \(Q_{adv} = -QBKF_{iel,1}-QBKF_{iel,2}\) for
!> channel links, and zero otherwise, before the paired face-direction terms
!> are added for \(j=1,2\):
!>
!> \[
!> Q_{adv} \leftarrow Q_{adv}
!> - QOC_{iel,j} + QOC_{iel,j+2}
!> + \sum_k \left(QVSH_{j,k,iel}+QVSH_{j+2,k,iel}\right).
!> \]
!>
!> The timestep input depth is `DEPTHI = I * DTUZ`, and the diagnostic update
!> is
!>
!> \[
!> WBERR_{iel} \leftarrow WBERR_{iel} + \Delta S - DEPTHI .
!> \]
!>
!> @note
!> This routine has no dummy arguments. It reads and updates shared grid,
!> geometry, flow, and water-level state from `SGLOBAL`, `AL_C`, `AL_D`, and
!> `AL_G`, and calls [[ocmod2:gethrf]] for the current surface water level.
!> @endnote
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1994-10-03 | RAH | 3.4.1 | Standard header, explicit declarations, extra comments, and first-pass storage initialisation. |
!> | 1995-02-20 | GP | 4.0 | Updated for the VSS module and revised subsurface flow variables. |
!> | 1997-02-17 | RAH | 4.1 | Swapped array subscripts for `QVSH`, `DELTAZ`, and `VSTHE`; renamed local counters. |
!> | 2026-04-05 | SvB | 4.6.1 | Replaced the `ALINIT` call with a direct `WBERR` array-slice assignment and replaced the `GOTO 400` skip on the first call with the `IF (.NOT. FIRST_balwat)` block. |
!> | 2026-12-23 | SvB | - | [[frmod:frinit]] sets `WBERR` to zero, so that a hotstart can set it before the first step. |
!> @endhistory
   SUBROUTINE BALWAT
      IMPLICIT NONE

      DOUBLE PRECISION :: DELSTO, DEPTHI, DEPTHS, asum, asumQ
      INTEGER          :: ITYPE, JDUM, CELL, IEL

      !----------------------------------------------------------------------*
      ! Initialization
      ! --------------

      ! Loop Over Columns
      ! -----------------
      DO IEL = 1, total_no_elements
         ITYPE = ICMREF(IEL, 1)

         ! Calculate depth of water stored and change since previous step
         ! --------------------------------------------------------------
         ! * surface
         IF (ITYPE == 3) THEN
            asum = ARXL(IEL)/CWIDTH(IEL)
         ELSE
            asum = GETHRF(IEL) - ZGRUND(IEL)
         END IF

         ! * sub-surface
         DO CELL = NLYRBT(IEL, 1), top_cell_no
            asum = asum + DELTAZ(CELL, IEL)*VSTHE(CELL, IEL)
         END DO

         DEPTHS = asum

         ! * net increase this timestep
         DELSTO = DEPTHS - STORW_balwat(IEL)

         ! * save new value for use next timestep
         STORW_balwat(IEL) = DEPTHS

         ! Calculate net depth of water supplied over the previous step
         ! ------------------------------------------------------------
         ! * ... but only if we have a bona fide value for DELSTO

         IF (.NOT. FIRST_balwat) THEN

            ! * sources and sinks
            asum = PNETTO(IEL) - EEVAP(IEL) + QVSBF(IEL) - QVSWEL(IEL)
            DO CELL = NLYRBT(IEL, 1), top_cell_no
               asum = asum - ERUZ(IEL, CELL)
            END DO

            ! * advection
            IF (ITYPE == 3) THEN
               asumQ = -QBKF(IEL, 1) - QBKF(IEL, 2)
            ELSE
               asumQ = ZERO
            END IF

            DO JDUM = 1, 2
               asumQ = asumQ - QOC(IEL, JDUM) + QOC(IEL, JDUM + 2)
               DO CELL = NLYRBT(IEL, 1), top_cell_no
                  asumQ = asumQ + QVSH(JDUM, CELL, IEL) + QVSH(JDUM + 2, CELL, IEL)
               END DO
            END DO

            asum = asum + asumQ/cellarea(IEL)

            ! * convert from rate to depth
            DEPTHI = asum*DTUZ

            ! Update the cumulative water balance error as a depth
            ! ----------------------------------------------------
            WBERR(IEL) = WBERR(IEL) + DELSTO - DEPTHI

         END IF

      END DO

      ! Epilogue
      ! --------
      FIRST_balwat = .FALSE.

   END SUBROUTINE BALWAT

   !> Writes or reads the state of the local balance error, see [[balwat]].
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Initial version. |
   !> @endhistory
   SUBROUTINE balance_error_state(store)
      TYPE(state_store), INTENT(INOUT) :: store !! Hotstart file.

      CALL store%item('balance/stored_water', STORW_balwat(1:total_no_elements))
      CALL store%item('balance/error', WBERR(1:total_no_elements))
      IF (store%is_reading()) FIRST_balwat = .FALSE.

   END SUBROUTINE balance_error_state

   !> Opens the met series at the start of the run.
   !>
   !> | `BMETAL` | Series |
   !> |:---------|:-------|
   !> | `.TRUE.` | `PRD`, `EPD`, and `TAH` and `TAL` if `ISTA`; with time stamps if `BMETDATES` |
   !> | `.FALSE.` | `MED` with all values, see [[read_med_record]] |
   !>
   !> [[frmod:INET]] has read the first line of each file. After a hotstart, the
   !> series move to the simulation time in [[TMSTEP]], before the rain limit of the
   !> first step.
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Initial version. |
   !> @endhistory
   SUBROUTINE open_met_series()

      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      LOGICAL :: is_rain(NRAIN + N_MED_STATES*NM) !! Values of a `MED` record that are rain.

      !----------------------------------------------------------------------*

      ALLOCATE (pinp(NRAIN), pein(NM), ta_high(NM), ta_low(NM), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, 'pinp, pein, ta_high, ta_low', 'rest:open_met_series', emsg, sim_time=UZNOW)
      pinp = 0.0_R8P
      pein = 0.0_R8P
      ta_high = 0.0_R8P
      ta_low = 0.0_R8P

      IF (BMETAL) THEN
         CALL series_rain%open(PRD, 'precipitation', SERIES_DEPTH, NRAIN, DTMET2, TIH, TTH, BMETDATES)
         CALL series_pe%open(EPD, 'potential evaporation', SERIES_DEPTH, NM, DTMET3, TIH, TTH, BMETDATES, &
                             is_zero_after_end=SPREAD(.FALSE., 1, NM))
         IF (ISTA) THEN
            CALL series_ta_high%open(TAH, 'maximum temperature', SERIES_STATE, NM, DTMET3, TIH, TTH, BMETDATES)
            CALL series_ta_low%open(TAL, 'minimum temperature', SERIES_STATE, NM, DTMET3, TIH, TTH, BMETDATES)
         END IF
      ELSE
         is_rain = .FALSE.
         is_rain(1:NRAIN) = .TRUE.
         CALL series_rain%open(MED, 'full meteorological data', SERIES_RATE, SIZE(is_rain), DTMET, TIH, TTH, .FALSE., &
                               read_med_record, is_rain)
      END IF

      is_met_open = .TRUE.

   END SUBROUTINE open_met_series

   !> Reads one record of the full meteorological file `MED`.
   !>
   !> The fixed formats follow the user manual. Blank fields are read as zero.
   !>
   !> | Stations | Order in the file |
   !> |:---------|:------------------|
   !> | `NM` = `NRAIN` | For each station: rain, `RN`, `U`, pressure, `TA`, `DEL`, `VPD` on two lines, then measured PE if `MEASPE` = 1 |
   !> | `NM` /= `NRAIN` | For each met station: the same without rain. Then rain, one line for each rain station |
   !>
   !> `values` holds the rain of all stations (mm/h), then `N_MED_STATES` values for
   !> each met station: `RN`, `U`, `TA`, `DEL`, `VPD` and PE (mm/h). The pressure is
   !> not used.
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Initial version, from `METIN`. |
   !> @endhistory
   SUBROUTINE read_med_record(fid, values, ios, emsg)

      ! Arguments
      INTEGER, INTENT(IN)             :: fid !! Unit of the file.
      REAL(KIND=R8P), INTENT(INOUT)   :: values(:) !! Values of the record.
      INTEGER, INTENT(OUT)            :: ios !! `IOSTAT=` of the read.
      CHARACTER(LEN=*), INTENT(INOUT) :: emsg !! `IOMSG=` of the read.

      ! Locals
      INTEGER        :: i !! Station.
      INTEGER        :: k !! Position before the values of a met station.
      INTEGER        :: site, nn, idata !! Station, count and quality indicator in the file; not used.
      REAL(KIND=R8P) :: pressure !! Atmospheric pressure; not used.

      !----------------------------------------------------------------------*

      values = 0.0_R8P

      met_station_loop: DO i = 1, NM
         k = NRAIN + (i - 1)*N_MED_STATES

         IF (NRAIN == NM) THEN
            READ (fid, '(2I6, 4G12.6, /, 12X, 3G12.6, I12)', IOSTAT=ios, IOMSG=emsg) &
               site, nn, values(i), values(k + 1), values(k + 2), pressure, values(k + 3:k + 5), idata
         ELSE
            READ (fid, '(2I6, 12X, 3G12.6, /, 12X, 3G12.6, I12)', IOSTAT=ios, IOMSG=emsg) &
               site, nn, values(k + 1), values(k + 2), pressure, values(k + 3:k + 5), idata
         END IF
         IF (ios /= 0) RETURN

         IF (MEASPE(i) /= 0) THEN
            READ (fid, '(12X, G12.6)', IOSTAT=ios, IOMSG=emsg) values(k + 6)
            IF (ios /= 0) RETURN
         END IF
      END DO met_station_loop

      IF (NRAIN /= NM) THEN
         rain_station_loop: DO i = 1, NRAIN
            READ (fid, '(2I6, G12.6, 24X, I12)', IOSTAT=ios, IOMSG=emsg) site, nn, values(i), idata
            IF (ios /= 0) RETURN
         END DO rain_station_loop
      END IF

   END SUBROUTINE read_med_record

   !> Takes over a record of the rain series as current input.
   !>
   !> Sets the rain rate `pinp`. A record of `MED` also sets the other met values.
   !> For a record that has not been used before, the values are printed if `BMETP`.
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Initial version, from `METIN`. |
   !> @endhistory
   SUBROUTINE use_met_record(position)

      ! Arguments
      INTEGER(KIND=I_P), INTENT(IN) :: position !! Position in the buffer of the series.

      ! Locals
      INTEGER                       :: i !! Station.
      INTEGER                       :: k !! Position before the values of a met station.
      REAL(KIND=R8P)                :: record_end !! End of the record (h).
      REAL(KIND=R8P)                :: record(NRAIN + MERGE(0, N_MED_STATES*NM, BMETAL)) !! Values of the record.

      !----------------------------------------------------------------------*

      CALL series_rain%get_record(position, MELAST, record_end, record)
      METIME = record_end
      pinp = record(1:NRAIN)

      IF (.NOT. BMETAL .AND. METIME > 0.0_R8P) THEN
         DO i = 1, NM
            k = NRAIN + (i - 1)*N_MED_STATES
            RN(i) = record(k + 1)
            U(i) = record(k + 2)
            TA(i) = record(k + 3)
            DEL(i) = record(k + 4)
            VPD(i) = record(k + 5)
            IF (MEASPE(i) /= 0) OBSPE(i) = record(k + 6)/3600.0_R8P ! mm/h to mm/s
         END DO
      END IF

      IF (BMETP .AND. is_printing_met .AND. METIME > printed_until) THEN
         CALL print_met_record()
         printed_until = METIME
      END IF

   END SUBROUTINE use_met_record

   !> Prints the current met input to the PRI file (`BMETP`).
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Initial version, from `METIN`. |
   !> @endhistory
   SUBROUTINE print_met_record()

      INTEGER :: i !! Station.

      !----------------------------------------------------------------------*

      IF (BMETAL) THEN
         WRITE (FID_logfile, "(//, 1X, 'MET DATA -  TIME :', F8.2, /, ' STATION           RAINFALL      POT. EVAP.(MM/HR)')") METIME
         DO i = 1, NM
            WRITE (FID_logfile, '(4X, I2, 9X, F10.3, 9X, F10.3)') i, pinp(MIN(i, NRAIN)), pein(i)
         END DO
      ELSE
         WRITE (FID_logfile, "(//, 1X, 'MET DATA - SITE    TIME      NET RADN    WIND SPEED     AIR TEMP          DEL          VPD')")
         DO i = 1, NM
            WRITE (FID_logfile, "('0', 8X, I6, F8.2, 5X, 5(F12.6, 1X))") i, METIME, RN(i), U(i), TA(i), DEL(i), VPD(i)
         END DO
         WRITE (FID_logfile, "(//, 1X, 'RAIN DATA - SITE    TIME      RAINFALL')")
         DO i = 1, NRAIN
            WRITE (FID_logfile, "('0', 9X, I6, F8.2, 5X, F12.6)") i, METIME, pinp(i)
         END DO
      END IF

   END SUBROUTINE print_met_record

   !> Sets the time-varying vegetation parameters for the current step.
   !>
   !> Interpolates `CSTCAP`, `PLAI`, `CLAI` and `VHT` in their tables
   !> ([[utilsmod:terpo1]]) at the start of the step, for each vegetation type that has
   !> a table (`MODECS`, `MODEPL`, `MODECL`, `MODEVH`).
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Initial version, from `METIN`. |
   !> @endhistory
   SUBROUTINE update_vegetation()

      INTEGER :: k !! Vegetation type.

      !----------------------------------------------------------------------*

      DO k = 1, NV
         IF (MODECS(k) /= 0) CALL TERPO1(CSTCAP, TIMEUZ, RELCST, TIMCST, NROWCST, NCTCST, CSTCA1, NV, k)
         IF (MODEPL(k) /= 0) CALL TERPO1(PLAI, TIMEUZ, RELPLA, TIMPLA, NROWPLA, NCTPLA, PLAI1, NV, k)
         IF (MODECL(k) /= 0) CALL TERPO1(CLAI, TIMEUZ, RELCLA, TIMCLA, NROWCLA, NCTCLA, CLAI1, NV, k)
         IF (MODEVH(k) /= 0) CALL TERPO1(VHT, TIMEUZ, RELVHT, TIMVHT, NROWVHT, NCTVHT, VHT1, NV, k)
      END DO

   END SUBROUTINE update_vegetation

!> Computes the next simulation timestep and reads any required meteorological data.
!>
!> `TMSTEP` is called once per model step. It determines the length of the step
!> with the routines of [[mod_time_control]], which hold the rules, and reads the
!> meteorological data needed for it. This routine is the main point where
!> meteorological file timing and hydrological stability controls meet before
!> the next model step is taken.
!>
!> The first estimate ([[mod_time_control:time_start_step]]) is limited by the
!> length of the last step, which it can at most double, the soft start, and 0.5 h if
!> snow is present and any met station has `TA>0`. The length is `TMAX`/2^k.
!>
!> The met files are series of [[mod_time_series]]. The first call opens them
!> ([[open_met_series]]). In files with dates (`BMETDATES`), the time stamps give
!> the times of the records. Each step first moves them to its start and releases the
!> records before it, also after a hotstart.
!>
!> The depth of rain in the step is the sum over the records \(m\) in it:
!>
!> \[
!> PTOT_i = \sum_m \Delta t_m\,PINP_{i,m}.
!> \]
!>
!> If the total of any station would exceed `PMAX`, the step is halved until it does
!> not ([[mod_time_control:time_shorten_step]]). A step below
!> \(5\times10^{-5}\) h is a fatal error (1025), since this normally indicates
!> a data problem.
!>
!> [[set_step_forcing]] then sets the rain, PE, temperature and vegetation of the step.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1993-07 | GP | 3.4 | Reworked `UZNEXT` algorithm and added soft-start controls. |
!> | 1994-10-03 | RAH | 3.4.1 | Added legacy double-precision typing. |
!> | 1996-07-17 | GP | 4.0 | Limited timestep during snowmelt. |
!> | 1998-10-20 | RAH | 4.2 | Reworked control flow and initialisation. |
!> | 2020-07-07 | SB | - | Added timestep reduction after selected runtime errors. |
!> | 2026-03-19 | SB | 4.6.1 | Added date-aware checks for meteorological forcing files. |
!> | 2026-04-06 | SvB | 4.6.1 | Replaced `GOTO`-driven control flow with named `DO`/`CYCLE`/`EXIT` loop constructs. |
!> | 2026-12-23 | SvB | - | Moved the rules for the length of the step to [[mod_time_control]]. |
!> | 2026-12-23 | SvB | - | The met files are read with [[mod_time_series]]. After a hotstart they are positioned before the rain limit of the first step. |
!> | 2026-12-23 | SvB | - | The vegetation tables are used in every step, also in full-met mode, where they waited for a new `MED` record. |
!> | 2026-12-23 | SvB | - | Steps of `TMAX`/2^k: the rain limit takes the longest one with at most `PMAX`. |
!> | 2026-12-23 | SvB | - | Moved the forcing to [[set_step_forcing]], so that a step can be computed again. |
!> | 2026-12-30 | SvB | - | Checks and movements of outlets with ZQ tables ([[mod_zq_network]]). |
!> @endhistory
   SUBROUTINE TMSTEP
      IMPLICIT NONE

! Locals, etc
      INTEGER             :: I
      DOUBLE PRECISION    :: TSOFT, PTOT(NRAIN)
      REAL(KIND=R8P)      :: total(NRAIN + MERGE(0, N_MED_STATES*NM, BMETAL)) !! Rain (mm); other values of `MED`.
      REAL(KIND=R8P), PARAMETER :: RAIN_ROUNDING = 1.0E-9_R8P !! Relative tolerance of `PMAX`, for steps that just reach it.
      LOGICAL             :: is_melt_possible
!----------------------------------------------------------------------*

! ----------------------------------------------------------------------
!  1.  COMPUTE EXPECTED TiMeSTEP
! ----------------------------------------------------------------------
      ! snow can melt if there is snow and any station is above 0 degrees C
      is_melt_possible = .FALSE.
      IF (BEXSM) THEN
         IF (ANY(TA(1:NM) > 0.0D0)) is_melt_possible = ANY(SD(total_no_links + 1:total_no_elements) > 0.0D0)
      END IF

      ! outlets with ZQ tables: new goals at the time of a check, and a shorter step during a movement
      CALL zq_choose_goals()
      CALL time_start_step(is_melt_possible, TSOFT, zq_step_limit())

! ----------------------------------------------------------------------
!  2.  READ METEOROLOGICAL DATA AND REDUCE TMSTEP IF NECESSARY
! ----------------------------------------------------------------------
      IF (.NOT. is_met_open) CALL open_met_series()

      ! the start of the step; after a hotstart, this skips the records before it
      CALL series_rain%move_to(UZNOW)
      IF (BMETAL) THEN
         CALL series_pe%move_to(UZNOW)
         IF (ISTA) CALL series_ta_high%move_to(UZNOW)
         IF (ISTA) CALL series_ta_low%move_to(UZNOW)
      END IF

      ! the longest step with at most PMAX of rain at every station
      DO
         CALL series_rain%get_sum(UZNOW, step_end, total)
         IF (ALL(total(1:NRAIN) <= PMAX*(1.0_R8P + RAIN_ROUNDING)) .OR. .NOT. time_step_is_valid()) EXIT
         CALL time_shorten_step()
      END DO
      PTOT = total(1:NRAIN)

! check for invalid timestep (could be a result of data errors)
      IF (.NOT. time_step_is_valid()) THEN
         CALL use_met_records()
         WRITE (FID_logfile, "(////'UZNEXT = ',G14.6, /' TSOFT = ',G14.6, /'MELAST = ',G14.6, "// &
            "/'METIME = ',G14.6 /, 'PREC.STN.   PINP        PTOT'/)") &
            UZNEXT, TSOFT, MELAST, METIME
         WRITE (FID_logfile, "(4X,I4,2G14.6)") (I, PINP(I), PTOT(I), I=1, NRAIN)
      END IF
      CALL time_commit_step()

   END SUBROUTINE TMSTEP

   !> Sets the forcing of the current step: rain, PE, temperature and vegetation.
   !>
   !> The rain is averaged over the step,
   !>
   !> \[
   !> precip\_m\_per\_s(e) = \frac{PTOT_{NRAINC(e)}}{UZNEXT\,3.6\times10^6}.
   !> \]
   !>
   !> PE is averaged as well. The temperature is taken at the end of the step, and
   !> [[update_vegetation]] sets the vegetation parameters from their tables. The other
   !> variables of full-met mode are those of the last record in the step.
   !>
   !> It only depends on the start and the end of the step, so it can be called again
   !> after [[mod_time_control:time_restart_step]].
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Initial version, from [[TMSTEP]]. |
   !> @endhistory
   SUBROUTINE set_step_forcing(is_printing)

      LOGICAL, INTENT(IN) :: is_printing !! Print the met data (`BMETP`); not if the step is computed again.

      INTEGER             :: IEL
      REAL(KIND=R8P)      :: PETOT(NM) !! PE in the step (mm).
      REAL(KIND=R8P)      :: total(NRAIN + MERGE(0, N_MED_STATES*NM, BMETAL)) !! Rain (mm); other values of `MED`.

      !----------------------------------------------------------------------*

      is_printing_met = is_printing
      CALL use_met_records()
      CALL series_rain%get_sum(UZNOW, step_end, total)

      ! calculate average value over timestep (& convert mm/h to m/s)
      DO IEL = 1, total_no_elements
         precip_m_per_s(IEL) = total(NRAINC(IEL))/UZNEXT/3.6E6
      END DO

      ! average PE of the step; the temperature is the value at the end of the step
      IF (BMETAL) THEN
         CALL series_pe%get_sum(UZNOW, step_end, PETOT)
         OBSPE(1:NM) = PETOT/UZNEXT/3600.0D0

         IF (ISTA) THEN
            CALL series_ta_high%get_value(step_end, ta_high)
            CALL series_ta_low%get_value(step_end, ta_low)
         END IF
         TA(1:NM) = (ta_high + ta_low)/2.0D0

         IF (BMETP .AND. is_printing_met) THEN
            CALL series_pe%get_value(step_end, pein)
            CALL print_met_record()
         END IF
      END IF

      CALL update_vegetation()

   END SUBROUTINE set_step_forcing

   !> Uses the records of the rain series up to the end of the step, see [[use_met_record]].
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Initial version, from [[TMSTEP]]. |
   !> @endhistory
   SUBROUTINE use_met_records()

      INTEGER(KIND=I_P) :: position !! Position of a record in the buffer of the series.

      !----------------------------------------------------------------------*

      position = 0
      DO
         position = position + 1
         CALL use_met_record(position)
         IF (METIME >= step_end) EXIT
      END DO

   END SUBROUTINE use_met_records

END MODULE rest
