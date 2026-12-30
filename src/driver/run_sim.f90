!> @brief Main SHETRAN simulation time-step driver.
!>
!> `run_sim` contains [[simulation]], the top-level loop that advances the
!> model from the configured start time to the end time. It coordinates the
!> process modules rather than implementing a numerical method itself:
!> selecting the current time step, running the land-hydrology and
!> surface-routing components, conditionally running the sediment and
!> contaminant components, maintaining water/sediment mass-balance
!> diagnostics, and writing hotstart/result/progress output.
!>
!> The main loop uses this high-level order:
!>
!> | Stage | Main calls/state updates |
!> |:------|:-------------------------|
!> | Timestep selection | [[rest:tmstep]]. A step without a valid solution is undone and computed again with half the length. |
!> | Land hydrology | [[etmod:etsim]], then [[vsmod:vssim]]. |
!> | Time advance | [[mod_time_control:time_advance]]; channel rainfall, evaporation, and well-transfer terms are updated for links. |
!> | Surface routing | [[ocmod:ocsim]], then [[mod_time_control:time_finish_oc]]. |
!> | Optional sediment | [[symod:symain]] when `BEXSY`, from the start time `TSH`. |
!> | Optional contaminants | [[frmod:incm]] on the first active contaminant step, then [[cmmod:cmsim]] on later active steps. |
!> | Output and balances | [[rest:balwat]], [[frmod:frmb]], optional [[symod:balsed]], result/time-counter output, visualisation, and [[frmod:froutput]]. |
!> | Hotstart | State dump at the end of the step. |
!>
!> @note Contaminant setup is intentionally split: contaminant and column
!> helper arrays are allocated before the loop when `BEXCM` is true, but
!> [[frmod:incm]] is called on the first active contaminant timestep and
!> `CMSIM` is called only on subsequent active timesteps.
!> @endnote
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1999-01-28 | SB | - | Incorporated sediment output into the `AIOSTO` result-type selection. |
!> | 2006-03-08 | SB | - | Made mass-balance output (`FRMB`) a daily call. |
!> | 2007-05-02 | SB | - | Added an additional `FROUTPUT('main ')` call. |
!> | 2008-12 | JE | 4.3.5F90 | Created during the Fortran 90 conversion by extracting the computational core from `shetrn.f`. |
!> | 2026-03-19 | SB | 4.6.1 | Added `DATE_FROM_HOUR`-based reporting of the simulation start/end dates, and added the contaminant/column-array allocation and cleanup calls (`initialise_cont_cc`, `initialise_colm_cg`, `initialise_colm_co`, `deallocate_colm_cg`). |
!> | 2026-04-03 | SvB | 4.6.1 | Replaced `OPEN(UNIT=6, ..., carriagecontrol='fortran')` with `OPEN(UNIT=OUTPUT_UNIT, ...)` from `iso_fortran_env` (portable output-unit handling) as part of a wider restructuring of the main loop. |
!> | 2026-04-23 | SB | 4.6.1 | Added elapsed/remaining wall-clock time reporting (`cpu_time`) to the progress line, and reordered the run-configuration diagnostics printed at start-up. |
!> | 2026-04-28 | SB | 4.6.1 | Reworded the progress-line format and added the line that clears the progress display once the simulation loop exits. |
!> | 2026-05-02 | SvB | 4.6.1 | Removed the pre-loop "Length of Simulation" message during a branch merge; the `9750`/`9900` `FORMAT` labels are no longer referenced by any `WRITE`. |
!> | 2026-05-03 | SvB | 4.6.1 | Changed the sediment-yield elevation buffer `hrf` from a fixed-size array to `ALLOCATABLE`, allocated only when sediment yield (`BEXSY`) is active, to reduce static memory use. |
!> @endhistory
!>
!> @note The module has a large dependency surface because it orchestrates
!> most SHETRAN process modules and shared state arrays. Changes here should
!> be checked against component ordering, mass-balance output, hotstart
!> output, and visualisation side effects.
!> @endnote
!>
MODULE run_sim

   USE SGLOBAL
   USE mod_time_control, ONLY: UZNEXT, DTUZ, NSTEP, UZNOW, TIH, TTH, first_time, time_advance, time_finish_oc, &
                               time_run_is_complete, time_restart_step, time_reject_step, &
                               time_step_has_failed, time_since_start

   USE MOD_PARAMETERS, ONLY: LENGTH_LINE, I_P
   USE MOD_ERROR, ONLY: errstat_alloc, errstat_dealloc, errstat_fileopen, errstat_rewind, errstat_write, RAISE_ERROR, &
                        ERRLVL_fatal, err_hold_messages, err_drop_held_messages, err_print_held_messages

!USE SGLOBAL, ONLY : nxee, nyee, nlfee, nvee, nelee, &
!                 llee, NVSEE, NLYREE, NOCTAB, NXSCEE !NEEDED ONLY FOR AD
   USE AL_C, ONLY: pnetto, arxl, eevap, nvswlt, qvswel, cmp

   USE AL_D, ONLY: eswa, epot, nmc, obspe, &
      bexsm, bexsy, bexcm, precip_m_per_s, &
      mbflag, bhotrd, tim
   USE FRmod, ONLY: tsh, tch, bstore, btime
   USE VSmod, ONLY: VSSIM, spring_inflow, vss_state, vss_report_state, &
      icsoilsv !THESE NEEDED ONLY FOR AD
   USE CMmod, ONLY: CMSIM  !"JE"
   USE ETmod, ONLY: ETSIM, et_state, et_report_state, &
      psi4, uzalfa !TH,ESE NEEDED ONLY FOR AD
   USE rest, ONLY: BALWAT, TMSTEP, set_step_forcing
   USE mod_state_store, ONLY: state_store
   USE SMmod, ONLY: snow_state, snow_report_state
   !start_impact_window, end_impact_window, per_rain, mx_cnt_rain, cnt_rain !these here only for AD
   USE FRmod, ONLY: FRINIT, start_contaminants, cm_has_started
   USE mod_hotstart, ONLY: start_from_hotstart, write_hotstart
   USE OCmod, ONLY: OCSIM, oc_state, print_oc_step
   USE OCQDQMOD, ONLY: STRXX, STRYY
   USE OCmod2, ONLY: HRFZZ !HRFZZ NEEDED ONLY FOR AD
   USE FRmod, ONLY: FRSORT, FROUTPUT, FRMB, FRRESP, DATE_FROM_HOUR
   USE SYmod, ONLY: sy_step, BALSED  !"JE"
   USE VISUALISATION_INTERFACE_RIGHT, ONLY: RECORD_VISUALISATION_DATA         !VISVISVIS
   USE VISUALISATION_INTERFACE_LEFT, ONLY: GET_NSED_EARLY, GET_NCON_EARLY    !VISVISVIS
!NEEDED ONLY FOR AD
   USE AL_C, ONLY: eruz
   USE AL_D, ONLY: mblink, mbface, ae, s, erz, esoil, eint, pnet, drain, sf, pe, u, vht, rn, vpd, ta
   USE colm_c1, ONLY: z2sq   !"JE"
   USE OCQDQMOD, ONLY: hocnow, qocf, xafull !, firstocqdq
   USE OCmod2, ONLY: hrfzz, qsazz !NEEDED ONLY FOR AD
   USE vsmod, ONLY: rlfdum, firstvssim, vsaijsv, jcbcsv, rlhdum, rlgdum, &
      wlnow, vskr, rlfnow, rbfnow, ivssto, rlhnow, rbhnow
   USE SMmod, ONLY: rhos, smelt, tmelt
   USE al_c, ONLY: qh, qvswli, vsthe, vspsi, qvsh, qvsv, qbkb, qbkf, esoila, eruz
   USE ETmod, ONLY: rc, ra, cstcap, del, &
      nctcst, nctvht, nctcla, nctpla !these here only for AD
   USE SYmod, ONLY: issyok_symain  !"JE"
   USE CONT_CC, ONLY: initialise_cont_cc
   USE COLM_CG, ONLY: initialise_colm_cg
   USE COLM_CO, ONLY: initialise_colm_co
!USE PERTURBATIONS, ONLY : LOAD_PERTURBATIONS, spatial1
   IMPLICIT NONE

   PRIVATE
   PUBLIC :: simulation

   TYPE(state_store) :: saved_step !! State at the start of the step, see [[step_state]].

CONTAINS

!> Runs the SHETRAN simulation from the configured start time to end time.
!>
!> `SIMULATION` is the top-level time-stepping routine called after the
!> model has been configured (see [[shetran]]). It initializes framework and
!> output state, enters the main time loop, asks [[rest:tmstep]] for the next
!> time step, calls the process modules in the required order, writes daily
!> and event-driven output, and exits when `UZNOW` reaches `TTH - TIH`.
!>
!> The routine has no dummy arguments. It operates through module variables
!> imported from `SGLOBAL`, `AL_C`, `AL_D`, `FRmod`, `ETmod`, `VSmod`,
!> `OCmod`, `SYmod`, `CMmod`, `rest`, the visualisation interfaces, and
!> supporting parameter modules.
!>
!> Main loop sequence:
!>
!> | Step | Action |
!> |:-----|:-------|
!> | Select timestep | `TMSTEP` sets `UZNEXT`, `DTUZ`, `OCNEXT` and `NSTEP` through [[mod_time_control]]. |
!> | Forcing | [[rest:set_step_forcing]] sets rain, PE, temperature and vegetation. |
!> | Water flow | [[compute_step]], the next three rows. If a component reports a failure, the step is undone and computed again with half the length. |
!> | Land hydrology | `ETSIM` runs first, then `VSSIM`; only after both does `UZNOW` advance. |
!> | Link forcing | Channel/link `EPOT`, `PNETTO`, `ESWA`, `EEVAP`, and well additions are updated. |
!> | Surface routing | `OCSIM` advances overland/channel hydraulics, then `OCNOW` is set to `UZNOW`. |
!> | Sediment and contaminants | `FRSORT` refreshes ordering; [[symod:sy_step]] runs when sediment is active; [[frmod:start_contaminants]] runs only on the first active contaminant step, with `CMSIM` on later active steps. |
!> | Output | Water balance, monthly balance, optional sediment balance, result output, visualisation, `FROUTPUT('main ')` and progress are written. |
!> | Hotstart | [[mod_hotstart:write_hotstart]] at the end of the step, after all output. |
!>
!> Progress is reported once per simulated day (`icounter3` tracks the next
!> reporting time in hours) as a single self-overwriting line, using
!> `ACHAR(13)` (carriage return) with `ADVANCE='NO'` and an explicit `FLUSH`,
!> and includes the elapsed and estimated remaining wall-clock time from
!> `cpu_time`.
!>
!> @note Component ordering is hydrologically significant: ET and VSS are
!> run before the model time is advanced; overland/channel flow is run after
!> rainfall, evaporation, and well transfers are updated; sediment and
!> contaminant calls are gated by their configured start times.
!> @endnote
!>
!> @note The locals `ptub` and `elapsed_time` are declared but not
!> referenced in the current routine body.
!> @endnote
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 1999-01-28 | SB | - | Incorporated sediment output into the `AIOSTO` result-type selection. |
!> | 2006-03-08 | SB | - | Made mass-balance output (`FRMB`) a daily call. |
!> | 2007-05-02 | SB | - | Added an additional `FROUTPUT('main ')` call. |
!> | 2008-12 | JE | 4.3.5F90 | Extracted the timestep loop from the legacy `shetrn.f` main program into this Fortran 90 computational core. |
!> | 2026-03-19 | SB | 4.6.1 | Added human-readable simulation start/end dates and contaminant allocation setup/cleanup calls. |
!> | 2026-04-03 | SvB | 4.6.1 | Restructured the routine to use `OUTPUT_UNIT` for all console output instead of the non-standard `carriagecontrol='fortran'` unit-6 open. |
!> | 2026-04-23 | SB | 4.6.1 | Added elapsed/remaining wall-clock progress reporting via `cpu_time`. |
!> | 2026-05-03 | SvB | 4.6.1 | Changed `hrf` to an allocatable array, allocated only when sediment yield is active. |
!> | 2026-09-05 | SvB | - | Added STAT= and ERRMSG= reporting for all (de)allocations. |
!> | 2026-09-06 | SvB | - | Checked the `OUTPUT_UNIT` open through [[mod_error:errstat_fileopen]]. |
!> | 2026-09-07 | SvB | - | Status-checked the hotstart state-dump `WRITE` through [[mod_error:errstat_write]]. |
!> | 2026-12-23 | SvB | - | The hotstart is in [[mod_hotstart]]. It is read after the initialisation, and written at the end of the step instead of before the last output. |
!> | 2026-12-23 | SvB | - | The first step of sediment and contaminants is in [[symod:sy_step]] and [[frmod:start_contaminants]], for the hotstart. |
!> | 2026-12-23 | SvB | - | Moved the water flow to [[compute_step]]. A step can be undone. |
!> | 2026-12-23 | SvB | - | Failed steps are repeated with half the length, also if the subsurface does not converge. |
!> | 2026-12-27 | SvB | - | The start times of sediment and contaminants are rounded like the ends of the steps. |
!> @endhistory
!>
   SUBROUTINE SIMULATION
      USE, INTRINSIC :: iso_fortran_env, ONLY: OUTPUT_UNIT

      ! Locals
      INTEGER :: ptub, j, k
      REAL(KIND=4), PARAMETER :: rzero = 0.0e0
      INTEGER, PARAMETER :: niosto = 50
      LOGICAL :: bsy, bcm
      CHARACTER(LEN=niosto) :: aiosto
      INTEGER, SAVE :: icounter3 = 0
      INTEGER :: c(6)
      CHARACTER(LEN=128) :: dum
      REAL :: start_time, current_time, elapsed_time
      CHARACTER(LEN=8) :: test_undo !! Value of the environment variable `SHETRAN_TEST_UNDO`.
      LOGICAL :: is_first_attempt !! The step has not been repeated.
      LOGICAL :: is_testing_undo !! Compute and undo a half step before each step.

      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg !! ERRMSG=/IOMSG= text from a failed (de)allocation or open.

      !-----------------------------------------------------------------
      !                     INITIALISATION
      !-----------------------------------------------------------------

      ! Open standard output (Unit 6 is conventionally OUTPUT_UNIT)
      OPEN (UNIT=OUTPUT_UNIT, FORM='formatted', IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileopen(ios, 'standard output', emsg)

      CALL FRINIT
      CALL RECORD_VISUALISATION_DATA(rzero) ! Visualisation data record
      CALL FRSORT
      IF (bexsy) THEN
         CALL GET_NSED_EARLY()     !VISVISVIS
      END IF
      IF (bexcm) then
         CALL GET_NCON_EARLY()     !VISVISVIS
         call initialise_cont_cc()  !dynamically allocate contaminnant tranport arrays
         call initialise_colm_cg()  ! dynamically allocate FACE OVERLAP AND LATERALTRANSMISIVITY VALUES
         call initialise_colm_co()  ! dynamically allocate WATER VARIABLES USED IN  THE PREPARATION FOR RUNNING SUBROUTINE COLM
      end if
      mbflag = 1 ! daily balance output (sb 8/3/06)
      CALL FROUTPUT('start')  ! Initialization output (sb 08/03/06)
      IF (BHOTRD) THEN
         CALL start_from_hotstart()
         AIOSTO = '11111111111111111111'
         IF (BSTORE) CALL FRRESP(AIOSTO, UZNOW, .FALSE.)
      END IF

      ! Format and print the simulation start date
      c = DATE_FROM_HOUR(tih)
      WRITE (dum, '(I4.4,A1,I2.2,A1,I2.2,A1,I2.2,A1,I2.2,A1,I2.2)') &
         c(1), '-', c(2), '-', c(3), ' ', c(4), ':', c(5), ':', c(6)
      WRITE (OUTPUT_UNIT, '(A,A)') ' Simulation Start Date = ', TRIM(dum)

      ! Format and print the simulation end date
      c = DATE_FROM_HOUR(tth)
      WRITE (dum, '(I4.4,A1,I2.2,A1,I2.2,A1,I2.2,A1,I2.2,A1,I2.2)') &
         c(1), '-', c(2), '-', c(3), ' ', c(4), ':', c(5), ':', c(6)
      WRITE (OUTPUT_UNIT, '(A,A)') ' Simulation End Date   = ', TRIM(dum)

      write (OUTPUT_UNIT, '(A)') ' SHETRAN file folder = '
      write (OUTPUT_UNIT, '(1X,A)') DIRQQ
      write (OUTPUT_UNIT, '(A)') ' SHETRAN rundata name = '
      write (OUTPUT_UNIT, '(A)') ' rundata_'//trim(cnam)//'.txt'
      write (OUTPUT_UNIT, *)
      write (OUTPUT_UNIT, *)
      write (OUTPUT_UNIT, *)

      CALL GET_ENVIRONMENT_VARIABLE('SHETRAN_TEST_UNDO', test_undo)
      is_testing_undo = test_undo == '1'

      call cpu_time(start_time)

      !------------------------------------------------------------------
      !                     MAIN SIMULATION LOOP
      !------------------------------------------------------------------
      CALL RECORD_VISUALISATION_DATA(REAL(UZNOW, KIND=4)) !VISVISVIS

      DO
         CALL TMSTEP   !set timestep
         IF (is_testing_undo) CALL try_half_step()
         CALL save_step()
         is_first_attempt = .TRUE.
         DO
            CALL set_step_forcing(is_printing=is_first_attempt)
            CALL err_hold_messages()
            CALL compute_step()
            IF (.NOT. time_step_has_failed()) EXIT
            CALL time_reject_step() ! stops the run if the step cannot be shorter
            CALL err_drop_held_messages()
            CALL restore_step()
            is_first_attempt = .FALSE.
         END DO
         CALL err_print_held_messages()
         CALL print_oc_step()
         !-----------------------------------
         !         SY/CM COMPONENTS
         !-----------------------------------
         BSY = BEXSY .AND. UZNOW >= time_since_start(TSH)
         BCM = BEXCM .AND. UZNOW >= time_since_start(TCH)
         ! Call sort routine, if required
         !970616      IF ( BSY .OR. BCM ) CALL FRSORT
         CALL FRSORT
         !^^^^^^
         ! CALL SEDIMENT AND CONTAMINANT ROUTINES, IF REQUESTED
         IF (BSY) CALL sy_step()
         IF (BCM) THEN
            IF (BEXSY .AND. (.NOT. BSY)) CALL RAISE_ERROR(ERRLVL_fatal, 1041, CMP, 0, 0, &
               'Start-time for sediment is later than for contaminants', UZNOW)
            IF (.NOT. cm_has_started) THEN
               CALL start_contaminants()
               AIOSTO = '00000000000000000000000000000001111111111'
               IF (BSTORE) CALL FRRESP(AIOSTO, ZERO, .FALSE.)
            ELSE
               CALL CMSIM(BEXSY, MAX(TCH - TIH, first_time))
            END IF
         END IF
         !-----------------------------------
         !         RESULTS OUTPUT
         !-----------------------------------
         ! mass balance errors
         CALL BALWAT
         CALL FRMB
         IF (BSY) CALL BALSED    !"JE"
         ! unformatted 'RES' file output
         ! !testcc temporary code to NOT output data type 46 here
         ! sb 990128 incorporate sediment output
         !      AIOSTO = '1111111111111111111111111111111111111111111111111'
         !      AIOSTO = '1111111111111111111100000000000111111111111111111'
         !      AIOSTO = '1111111111111111111100000000000111111111111011111'
         ! sb 990128
         AIOSTO = '1111111111111111111111111111111111111111111111111'
         ! !testcc end of temporary code
         ! dsat specific - for contaminant averaging
         IF (BSTORE) CALL FRRESP(AIOSTO, UZNOW, .FALSE.)
         ! time-couter file
         IF (BTIME) THEN
            REWIND (TIM, IOSTAT=ios, IOMSG=emsg)
            CALL errstat_rewind(ios, fid=TIM, iomsg=emsg, sim_time=UZNOW)
            WRITE (TIM, 9800) UZNOW, NSTEP
         END IF
         CALL RECORD_VISUALISATION_DATA(REAL(uznow, KIND=4))  !VISVISVIS
         CALL FROUTPUT('main ')  !sb 02/05/07 additional output
         IF (uznow >= icounter3) then
            call cpu_time(current_time)
            write(OUTPUT_UNIT,9751,advance="no") achar(13), uznow, min(100*uznow/(TTH - TIH),100.00),int(current_time - start_time), int((current_time - start_time)/(uznow/(TTH - TIH))-(current_time - start_time))
            call flush (OUTPUT_UNIT)
            icounter3 = icounter3 + 24
         end if
         CALL write_hotstart() ! after everything that belongs to the step
         IF (time_run_is_complete()) EXIT
      END DO

      ! this line is to clear the progress line after the simulation has finished
      WRITE (OUTPUT_UNIT,'(A)') '                                                                                                                                '

9750  FORMAT(' Length of Simulation =', F12.2, ' hours '//)
9751  FORMAT(A, 'Simulation = ', F0.1, ' hrs, % Compl. = ', f0.2, ', Elapsed/Remaining = ', I0, ' / ', I0, ' sec. ')
9800  FORMAT('Current time = ', F10.2, ' hours. Number of steps = ', I7/)
9900  FORMAT('Normal completion of SHETRAN run: ', F10.2, ' hours, ', I7, ' steps.'/)
   END SUBROUTINE simulation

   !> summary: Computes the water flow of the current step: ET with snow, subsurface, overland and channels.
   !>
   !> Everything that this routine changes can be undone with [[step_state]]. If the subsurface fails, the
   !> clock and the channels are not advanced.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[SIMULATION]]. |
   !> | 2026-12-30 | SvB | Added the water of springs to the rain on channels. |
   !> @endhistory
   SUBROUTINE compute_step()

      INTEGER :: IEL

      !-----------------------------------
      !         ET COMPONENT
      !-----------------------------------
      CALL ETSIM
      !-----------------------------------
      !         VSS COMPONENT
      !-----------------------------------
      CALL VSSIM
      IF (time_step_has_failed()) RETURN ! the step is computed again, and the channel flow must not use this solution
      CALL time_advance()
      ! post-processing
      ! CALCULATE RAINFALL INTO THE CHANNEL, INCLUDING ANY CONJUNCTIVE USE
      ! TRANSFER OF WATER FROM WELLS
      DO IEL = 1, total_no_links
         EPOT(IEL) = OBSPE(NMC(IEL))/1000.
         !PNETTO (IEL) = precip_m_per_s(NMC (IEL) )
         PNETTO(IEL) = precip_m_per_s(iel)
         !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
         ESWA(IEL) = MIN(EPOT(IEL), ARXL(IEL)/(cellarea(IEL)*DTUZ))
         EEVAP(IEL) = ESWA(IEL)
         !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
         IF (NVSWLT(IEL) .NE. 0) PNETTO(IEL) = PNETTO(IEL) + QVSWEL( &
            NVSWLT(IEL))*cellarea(NVSWLT(IEL))/cellarea(IEL)
         PNETTO(IEL) = PNETTO(IEL) + spring_inflow(IEL)
      END DO
      !-----------------------------------
      !         OC COMPONENT
      !-----------------------------------
      CALL OCSIM
      CALL time_finish_oc()

   END SUBROUTINE compute_step

   !> summary: Saves or restores the state that [[compute_step]] changes.
   !>
   !> These are the lists of the hotstart file, see [[mod_hotstart]]. Sediment, contaminants, balance and output
   !> follow after the step is accepted, so they are not needed.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE step_state(store)
      TYPE(state_store), INTENT(INOUT) :: store !! Copy in memory.

      CALL et_state(store)
      IF (BEXSM) CALL snow_state(store)
      CALL vss_state(store)
      CALL oc_state(store)

      ! not in the hotstart file
      CALL et_report_state(store)
      CALL snow_report_state(store)
      CALL vss_report_state(store)

   END SUBROUTINE step_state

   !> summary: Computes a step of half the length and undoes it, as a test of [[step_state]].
   !>
   !> The results must not change. The test is switched on with the environment variable
   !> `SHETRAN_TEST_UNDO=1`, see `test/README.md`.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE try_half_step()

      CALL save_step()
      CALL time_restart_step(1)
      CALL set_step_forcing(is_printing=.FALSE.) ! its messages are about the input, which is read once
      CALL err_hold_messages()
      CALL compute_step()
      CALL err_drop_held_messages()

      CALL restore_step()
      CALL time_restart_step(-1)

   END SUBROUTINE try_half_step

   !> summary: Saves the state at the start of the step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE save_step()

      CALL saved_step%start_save(UZNOW)
      CALL step_state(saved_step)
      CALL saved_step%finish_save()

   END SUBROUTINE save_step

   !> summary: Sets the state back to the start of the step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE restore_step()

      CALL saved_step%start_restore()
      CALL step_state(saved_step)
      CALL saved_step%finish_restore()

   END SUBROUTINE restore_step

END MODULE run_sim
