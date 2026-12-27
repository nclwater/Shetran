!> summary: Writes the hotstart file, and starts a run from it.
!> author: Sven Berendsen, Southampton University
!>
!> | Routine | When |
!> |:--------|:-----|
!> | [[start_from_hotstart]] | After the initialisation of all components, before the first step |
!> | [[write_hotstart]] | At the end of each step; writes a dump if one is due |
!>
!> **State.** [[model_state]] calls one routine per component, which lists the variables of the
!> component for a [[mod_state_store(module):state_store(type)]]. The same list writes and reads.
!> A restarted run therefore continues exactly like the run that wrote the dump. Values that a
!> dump does not contain keep the value of the normal initialisation, and warning 1081 names them.
!>
!> **Modes** (FR26). `BHOTTI` selects the dump in all of them.
!>
!> | Mode | The run | Reads | Starts | Totals |
!> |:-----|:--------|:------|:-------|:-------|
!> | 0 | Continues the run that wrote the dump | Everything | At the time of the dump | Continue |
!> | 1 | Uses the dump as initial state | Water levels, pressure heads, canopy storage, snow | At `TIH` | From zero |
!> | 2 | Uses the dump as initial state | As mode 1 | At `hotstart_date` | From zero |
!>
!> In modes 1 and 2, everything else starts as in a run without a hotstart: steps, schedules,
!> sediment, contaminants and nitrate. `TOTALS_AFTER_HOTSTART` can change the rule for the totals.
!>
!> **Input files** are not part of the state. Their readers move to the simulation time.
!>
!> **Dump times.** Multiples of `BHOTST` (FR26), at the end of the first step that reaches them,
!> and the end of the run. With `BHOTST` = 0 there is only the dump at the end. A restarted run
!> writes at the same times as the continuous run.
!>
!> **Output.** The output files of a restarted run are new, and contain only the time after the
!> restart. Totals, schedules and the sums of an unfinished interval continue.
!>
!> **Files before version 2** hold the water and the snow, but not all of the state. [[read_old_dump]]
!> reads them, with warning 1081 in mode 0.
!>
!> **One file for reading and writing.** In mode 0, the dumps up to the one that was read are kept,
!> later ones are removed. In modes 1 and 2 the dumps belong to another simulation, so the run
!> writes them to a new file with `_new` at the end of its name.
!>
!> | Code | Severity | Meaning |
!> |:-----|:---------|:--------|
!> | 1080 | Fatal | No usable dump, or it does not fit the model |
!> | 1081 | Warning | The run is not an exact continuation, or does not use all of the initial state |
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-23 | SvB | - | Initial version. The reader for old files is from [[frmod:FRINIT]], the time of the dumps from [[run_sim:SIMULATION]]. |
!> | 2026-12-27 | SvB | - | The times of dates are rounded like the ends of the steps. |
!> @endhistory
MODULE mod_hotstart

   USE MOD_PARAMETERS, ONLY: I_P, R8P, LENGTH_FILEPATH, LENGTH_LINE
   USE mod_error, ONLY: RAISE_ERROR, ERRLVL_fatal, ERRLVL_warn, FID_logfile, errstat_alloc, errstat_fileclose, &
                        errstat_fileopen, errstat_read
   USE mod_state_store, ONLY: state_store, dump_info, STORE_VERSION, STORE_VERSION_OLD
   USE mod_time_control, ONLY: UZNOW, UZNEXT, NSTEP, TIH, TTH, TMAX, PALFA, PMAX, first_time, time_restore, &
                               time_start_at, time_run_is_complete, time_since_start, clock_state
   USE UTILSMOD, ONLY: DATE_FROM_HOUR, TIME_TOLERANCE
   USE SGLOBAL, ONLY: total_no_elements, total_no_links, top_cell_no
   USE AL_G, ONLY: NGDBGN, NX, NY
   USE AL_C, ONLY: NS, NV, VSPSI, ISORT, QOC, WBERR
   USE AL_D, ONLY: HOT, BHOTRD, BHOTPR, BHOTTI, BHOTST, hotstart_mode, hotstart_date, BEXSM, BEXSY, BEXCM, iszq, CSTORE, SD, TS, &
                   NSMC, BALANC
   USE IS_CC, ONLY: ISMN
   USE ETmod, ONLY: et_state, BMETDATES
   USE SMmod, ONLY: snow_state, initialise_smmod, SMELT, TMELT
   USE VSmod, ONLY: vss_state, start_from_psi
   USE OCmod, ONLY: oc_state
   USE OCmod2, ONLY: GETHRF, SETHRF
   USE SYmod, ONLY: sy_state
   USE CMmod, ONLY: cm_state, start_nitrate
   USE MNmod, ONLY: mn_state, reset_budget, MNISINITIALISED
   USE FRmod, ONLY: FRSORT, start_output_schedule, output_state, start_contaminants, cm_has_started, TSH, TCH
   USE rest, ONLY: balance_error_state
   USE VISUALISATION_METADATA, ONLY: visualisation_state

   IMPLICIT NONE
   PRIVATE

   PUBLIC :: start_from_hotstart, write_hotstart

   INTEGER(KIND=I_P), PARAMETER :: MODE_CONTINUE = 0 !! `hotstart_mode`: continue the run.
   INTEGER(KIND=I_P), PARAMETER :: MODE_AT_START = 1 !! `hotstart_mode`: initial state at `TIH`.
   INTEGER(KIND=I_P), PARAMETER :: MODE_AT_DATE = 2 !! `hotstart_mode`: initial state at `hotstart_date`.

   INTEGER(KIND=I_P), PARAMETER :: TOTALS_BY_MODE = 0 !! Mode 0 continues the totals, modes 1 and 2 start at zero.
   INTEGER(KIND=I_P), PARAMETER :: TOTALS_CONTINUE = 1 !! Always continue the totals of the balance.
   INTEGER(KIND=I_P), PARAMETER :: TOTALS_FROM_ZERO = 2 !! Always start the totals of the balance at zero.
   INTEGER(KIND=I_P), PARAMETER :: TOTALS_AFTER_HOTSTART = TOTALS_BY_MODE !! What a run does with the totals of the dump.
   LOGICAL, PARAMETER :: DUMP_AFTER_FIRST_STEP = .FALSE. !! `.TRUE.` also writes a dump after the first step of a run.

   !> Settings of the run that wrote a dump, to check them against those of this run.
   TYPE :: run_info
      REAL(KIND=R8P) :: time = 0.0_R8P !! Simulation time [h], also in the first line of the dump.
      INTEGER(KIND=I_P) :: start_date(5) = 0 !! Start of the simulation: year, month, day, hour, minute.
      INTEGER(KIND=I_P) :: dimensions(7) = 0 !! See `DIMENSION_NAMES`.
      LOGICAL :: components(5) = .FALSE. !! See `COMPONENT_NAMES`.
      REAL(KIND=R8P) :: step_settings(3) = 0.0_R8P !! See `STEP_NAMES`.
      REAL(KIND=R8P) :: component_starts(2) = 0.0_R8P !! Start of sediment and contaminants [h]; 0 if they are off.
   END TYPE run_info

   CHARACTER(LEN=*), PARAMETER :: DIMENSION_NAMES(7) = [CHARACTER(LEN=20) :: 'columns (NX)', 'rows (NY)', 'elements', &
                                                        'channel links', 'cells in a column', 'soil types', 'vegetation types']
   CHARACTER(LEN=*), PARAMETER :: COMPONENT_NAMES(5) = [CHARACTER(LEN=20) :: 'snow', 'sediment', 'contaminants', &
                                                        'nitrate', 'sluice (ZQ) tables']
   CHARACTER(LEN=*), PARAMETER :: STEP_NAMES(3) = [CHARACTER(LEN=5) :: 'TMAX', 'PALFA', 'PMAX']

   REAL(KIND=R8P) :: next_dump = -1.0_R8P !! Time of the next regular dump [h]; negative before the first step.

CONTAINS

   !> Writes a dump, if one is due at the end of the current step.
   SUBROUTINE write_hotstart()

      LOGICAL :: is_due
      TYPE(state_store) :: store

      IF (.NOT. BHOTPR) RETURN

      is_due = time_run_is_complete()
      IF (DUMP_AFTER_FIRST_STEP .AND. NSTEP == 1) is_due = .TRUE.
      IF (BHOTST > 0.0_R8P) THEN
         IF (next_dump < 0.0_R8P) next_dump = BHOTST
         IF (UZNOW >= next_dump - TIME_TOLERANCE) THEN
            is_due = .TRUE.
            next_dump = following_dump(UZNOW)
         END IF
      END IF
      IF (.NOT. is_due) RETURN

      CALL store%start_write(HOT, UZNOW, UZNEXT, top_cell_no)
      CALL run_state(store)
      CALL model_state(store)
      CALL store%finish_write()

   END SUBROUTINE write_hotstart

   !> First multiple of `BHOTST` after a time.
   PURE REAL(KIND=R8P) FUNCTION following_dump(time)
      REAL(KIND=R8P), INTENT(IN) :: time !! [h]

      following_dump = BHOTST*(AINT((time + TIME_TOLERANCE)/BHOTST) + 1.0_R8P)

   END FUNCTION following_dump

   !> Sets the state and the clock from the first dump at or after `BHOTTI`.
   SUBROUTINE start_from_hotstart()

      CHARACTER(LEN=LENGTH_FILEPATH) :: file_name
      CHARACTER(LEN=LENGTH_LINE) :: message
      INTEGER(KIND=I_P) :: i_dump
      TYPE(state_store) :: store

      CALL open_for_reading(file_name)
      CALL store%scan(HOT)
      i_dump = find_dump(store%dumps)

      ASSOCIATE (dump => store%dumps(i_dump))
         IF (dump%n_cells /= top_cell_no) CALL stop_different('cells in a column', dump%n_cells, top_cell_no)

         IF (hotstart_mode == MODE_CONTINUE) THEN
            CALL continue_run(store, i_dump)
            CALL open_for_writing(file_name, dump%last_line)
         ELSE
            CALL start_new_run(store, i_dump)
            CALL open_new_file(file_name)
            WRITE (message, '(A,F0.2,A)') 'The initial state is that of ', dump%time, ' h in the hotstart file.'
            WRITE (FID_logfile, '(/A)') TRIM(message)
         END IF
      END ASSOCIATE

      next_dump = following_dump(UZNOW)
      WRITE (FID_logfile, '(// A, F10.2, A /)') ' ^^^ HOTSTART OF SIMULATION AT TIME ', UZNOW, ' ^^^'

   END SUBROUTINE start_from_hotstart

   !> Mode 0: continues the run that wrote a dump.
   SUBROUTINE continue_run(store, i_dump)
      TYPE(state_store), INTENT(INOUT) :: store
      INTEGER(KIND=I_P), INTENT(IN) :: i_dump !! Number of the dump.

      TYPE(dump_info) :: dump

      dump = store%dumps(i_dump)
      IF (dump%version == STORE_VERSION_OLD) THEN
         CALL time_restore(dump%time, dump%step)
         CALL start_output_schedule()
         CALL read_old_dump(dump)
         CALL sort_elements()
         CALL RAISE_ERROR(ERRLVL_warn, 1081, FID_logfile, 0, 0, &
            'The run is not an exact continuation, because the hotstart file has an old format with water and snow only. All '// &
            'other values start as at the start of the simulation, for example the totals of the balance. There is no soft '// &
            'start.', UZNOW)
      ELSE
         CALL store%start_read(i_dump)
         CALL run_state(store, dump%time)
         CALL time_restore(dump%time, dump%step)
         CALL start_output_schedule()
         CALL model_state(store)
         CALL store%finish_read()
         IF (LEN(store%missing) > 0) CALL RAISE_ERROR(ERRLVL_warn, 1081, FID_logfile, 0, 0, &
            'The run is not an exact continuation. The hotstart file does not contain these items, which keep their initial '// &
            'values: '//store%missing//'.', UZNOW)
      END IF

      IF (TOTALS_AFTER_HOTSTART == TOTALS_FROM_ZERO) CALL reset_totals()

   END SUBROUTINE continue_run

   !> Modes 1 and 2: starts a new run with the water and the snow of a dump.
   SUBROUTINE start_new_run(store, i_dump)
      TYPE(state_store), INTENT(INOUT) :: store
      INTEGER(KIND=I_P), INTENT(IN) :: i_dump !! Number of the dump.

      CHARACTER(LEN=LENGTH_LINE) :: message
      INTEGER(KIND=I_P) :: i
      REAL(KIND=R8P) :: shift !! Time of this run minus time in the dump [h].
      TYPE(dump_info) :: dump

      dump = store%dumps(i_dump)
      IF (hotstart_mode == MODE_AT_DATE) THEN
         IF (hotstart_date < TIH - TIME_TOLERANCE .OR. hotstart_date >= TTH) THEN
            WRITE (message, '(A,5(1X,I0),A)') 'The start date of hotstart mode 2 (FR26),', date_of(hotstart_date), &
               ', is not within the simulation (FR4 to FR6).'
            CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, TRIM(message), UZNOW)
         END IF
         CALL time_start_at(MAX(time_since_start(hotstart_date), 0.0_R8P))
         CALL start_output_schedule()
      END IF

      IF (dump%version == STORE_VERSION_OLD) THEN
         CALL read_old_dump(dump)
      ELSE
         CALL store%start_read(i_dump)
         CALL run_state(store)
         CALL initial_state(store)
         CALL store%finish_read()
         IF (LEN(store%missing) > 0) CALL RAISE_ERROR(ERRLVL_warn, 1081, FID_logfile, 0, 0, &
            'The hotstart file does not contain these items, which keep the initial values of the input files: '// &
            store%missing//'.', UZNOW)
      END IF
      IF (BEXSY .OR. BEXCM) CALL RAISE_ERROR(ERRLVL_warn, 1081, FID_logfile, 0, 0, &
         'With a hotstart in mode 1 or 2, sediment, contaminants and nitrate start from their input files, not from the '// &
         'hotstart file.', UZNOW)

      CALL start_from_psi()
      CALL sort_elements()
      IF (BEXSM) THEN ! water in transit in the snow has absolute times
         shift = UZNOW - dump%time
         DO i = NGDBGN, total_no_elements
            TMELT(1:NSMC(i), i) = TMELT(1:NSMC(i), i) + shift
         END DO
      END IF

   END SUBROUTINE start_new_run

   !> Sorts the elements by the water level, as at the start of a run. The result also depends on the
   !> order before.
   SUBROUTINE sort_elements()

      INTEGER(KIND=I_P) :: i

      ISORT(1:total_no_elements) = [(i, i=1, total_no_elements)]
      CALL FRSORT()

   END SUBROUTINE sort_elements

   !> Date of an absolute hour count: year, month, day, hour, minute.
   FUNCTION date_of(hour) RESULT(date)
      REAL(KIND=R8P), INTENT(IN) :: hour !! [h]
      INTEGER(KIND=I_P) :: date(5)

      INTEGER(KIND=I_P) :: full(6)

      full = DATE_FROM_HOUR(hour)
      date = full(1:5)

   END FUNCTION date_of

   ! ==================================================================
   ! State
   ! ==================================================================

   !> Writes or reads the state of all components.
   SUBROUTINE model_state(store)
      TYPE(state_store), INTENT(INOUT) :: store

      CALL clock_state(store)
      CALL et_state(store)
      IF (BEXSM) CALL snow_state(store)
      CALL vss_state(store)
      CALL oc_state(store)
      IF (BEXSY) CALL sy_state(store)
      IF (BEXCM) CALL contaminant_state(store)
      CALL balance_error_state(store)
      CALL output_state(store)
      CALL visualisation_state(store)

   END SUBROUTINE model_state

   !> Reads the part of the state that a new run can use as its initial state. The names are those of
   !> [[et_state]], [[oc_state]] and [[vss_state]].
   SUBROUTINE initial_state(store)
      TYPE(state_store), INTENT(INOUT) :: store

      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I_P) :: i
      INTEGER(KIND=I_P) :: ios
      REAL(KIND=R8P) :: volumes(19)
      REAL(KIND=R8P), ALLOCATABLE :: level(:) !! Water level by element [m].

      ALLOCATE (level(total_no_elements), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, 'level', 'mod_hotstart:initial_state', emsg, sim_time=UZNOW)

      CALL store%item('et/canopy_storage', CSTORE(NGDBGN:total_no_elements))
      IF (BEXSM) CALL snow_state(store)
      CALL store%item('vss/psi', VSPSI(:, 1:total_no_elements))
      level = [(GETHRF(i), i=1, total_no_elements)]
      CALL store%item('oc/water_level', level)
      DO i = 1, total_no_elements
         CALL SETHRF(i, level(i))
      END DO

      IF (TOTALS_AFTER_HOTSTART /= TOTALS_CONTINUE) RETURN
      volumes = 0.0_R8P
      CALL store%item('balance/volumes', volumes)
      BALANC(7:12) = volumes(7:12)
      BALANC(19) = volumes(19)
      CALL store%item('balance/error', WBERR(1:total_no_elements))

   END SUBROUTINE initial_state

   !> Writes or reads the state of the contaminants and the nitrate. If they had started before the
   !> dump, reading initialises them first.
   SUBROUTINE contaminant_state(store)
      TYPE(state_store), INTENT(INOUT) :: store

      LOGICAL :: has_started

      has_started = cm_has_started
      CALL store%item('contaminants/has_started', has_started)
      IF (.NOT. has_started) RETURN
      IF (store%is_reading()) CALL start_contaminants()
      CALL cm_state(store)

      IF (.NOT. ISMN) RETURN
      has_started = MNISINITIALISED()
      CALL store%item('nitrate/has_started', has_started)
      IF (.NOT. has_started) RETURN
      IF (store%is_reading()) CALL start_nitrate(MAX(TCH - TIH, first_time))
      CALL mn_state(store)

   END SUBROUTINE contaminant_state

   !> Starts the totals of the balance at zero.
   SUBROUTINE reset_totals()

      BALANC(7:12) = 0.0_R8P
      BALANC(19) = 0.0_R8P
      WBERR(1:total_no_elements) = 0.0_R8P
      CALL reset_budget()

   END SUBROUTINE reset_totals

   !> Writes the settings of the run, or reads and checks them.
   SUBROUTINE run_state(store, header_time)
      TYPE(state_store), INTENT(INOUT) :: store
      REAL(KIND=R8P), INTENT(IN), OPTIONAL :: header_time !! Time in the first line of the dump [h], if it is read.

      INTEGER(KIND=I_P) :: i
      CHARACTER(LEN=LENGTH_LINE) :: message
      TYPE(run_info) :: this
      TYPE(run_info) :: run

      this = current_run()
      run = this
      CALL store%item('run/time', run%time)
      CALL store%item('run/start_date', run%start_date)
      CALL store%item('run/dimensions', run%dimensions)
      CALL store%item('run/components', run%components)
      CALL store%item('run/step_settings', run%step_settings)
      CALL store%item('run/component_starts', run%component_starts)
      IF (.NOT. store%is_reading()) RETURN
      CALL check_dimensions(run%dimensions, this%dimensions)
      IF (hotstart_mode /= MODE_CONTINUE) THEN
         IF (run%components(1) .AND. .NOT. this%components(1)) CALL RAISE_ERROR(ERRLVL_warn, 1081, FID_logfile, 0, 0, &
            'The snow in the hotstart file is not used, because this run has no snow component (FR24).', UZNOW)
         IF (hotstart_mode == MODE_AT_START .AND. .NOT. BMETDATES .AND. ANY(run%start_date /= this%start_date)) &
            CALL RAISE_ERROR(ERRLVL_warn, 1081, FID_logfile, 0, 0, &
            'The met files have no dates (ET1, BMETDATES), and the start date (FR4) is not that of the run that wrote the '// &
            'hotstart file. The met files are read from their first record. If they still begin at the old start date, use '// &
            'hotstart mode 2 (FR26).', UZNOW)
         RETURN
      END IF

      IF (PRESENT(header_time)) THEN
         IF (ABS(run%time - header_time) > 0.0_R8P) THEN
            WRITE (message, '(2(A,F0.4),A)') 'The time in the first line of the hotstart dump was changed from ', run%time, &
               ' h to ', header_time, ' h, but its other values belong to the original time. To start at another date, use '// &
               'hotstart mode 1 or 2 (FR26).'
            CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, TRIM(message), UZNOW)
         END IF
      END IF

      IF (ANY(run%start_date /= this%start_date)) THEN
         WRITE (message, '(2(A,I0,4(1X,I0)),A)') 'The hotstart file belongs to a run with another start date (FR4): ', &
            run%start_date, ', this run: ', this%start_date, '.'
         CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, TRIM(message), UZNOW)
      END IF

      DO i = 1, SIZE(COMPONENT_NAMES)
         IF (run%components(i) .NEQV. this%components(i)) CALL RAISE_ERROR(ERRLVL_warn, 1081, FID_logfile, 0, 0, &
            'The run is not an exact continuation. Only one of the two runs has '//TRIM(COMPONENT_NAMES(i))//'.', UZNOW)
      END DO
      DO i = 1, SIZE(STEP_NAMES)
         IF (ABS(run%step_settings(i) - this%step_settings(i)) > 0.0_R8P) THEN
            WRITE (message, '(3A,2(G0.6,A))') 'The run is not an exact continuation. ', TRIM(STEP_NAMES(i)), ' (FR20) was ', &
               run%step_settings(i), ' in the first run and is ', this%step_settings(i), ' now.'
            CALL RAISE_ERROR(ERRLVL_warn, 1081, FID_logfile, 0, 0, TRIM(message), UZNOW)
         END IF
      END DO
      DO i = 1, 2 ! sediment and contaminants
         IF (.NOT. (run%components(i + 1) .AND. this%components(i + 1))) CYCLE
         IF (ABS(run%component_starts(i) - this%component_starts(i)) > 0.0_R8P) THEN
            WRITE (message, '(3A,2(F0.2,A))') 'The run is not an exact continuation. The start of ', TRIM(COMPONENT_NAMES(i + 1)), &
               ' was at ', run%component_starts(i), ' h in the first run and is at ', this%component_starts(i), ' h now.'
            CALL RAISE_ERROR(ERRLVL_warn, 1081, FID_logfile, 0, 0, TRIM(message), UZNOW)
         END IF
      END DO

   END SUBROUTINE run_state

   !> Stops a run whose model has other dimensions than the one that wrote the dump.
   SUBROUTINE check_dimensions(in_file, in_model)
      INTEGER(KIND=I_P), INTENT(IN) :: in_file(:) !! Dimensions in the hotstart file.
      INTEGER(KIND=I_P), INTENT(IN) :: in_model(:) !! Dimensions of this run.

      INTEGER(KIND=I_P) :: i

      DO i = 1, SIZE(DIMENSION_NAMES)
         IF (in_file(i) /= in_model(i)) CALL stop_different(TRIM(DIMENSION_NAMES(i)), in_file(i), in_model(i))
      END DO

   END SUBROUTINE check_dimensions

   !> Settings of this run.
   FUNCTION current_run() RESULT(run)
      TYPE(run_info) :: run

      run%time = UZNOW
      run%start_date = date_of(TIH)
      run%dimensions = [NX, NY, total_no_elements, total_no_links, top_cell_no, NS, NV]
      run%components = [BEXSM, BEXSY, BEXCM, BEXCM .AND. ISMN, iszq]
      run%step_settings = [TMAX, PALFA, PMAX]
      IF (BEXSY) run%component_starts(1) = TSH - TIH
      IF (BEXCM) run%component_starts(2) = TCH - TIH

   END FUNCTION current_run

   ! ==================================================================
   ! Files before version 2
   ! ==================================================================

   !> Reads the water and the snow from a dump without named items.
   !>
   !> The flows (`QOC`) only matter for the first record of the visualisation. The flows of the
   !> solver (`QSA`) and their derivatives are skipped, because every step computes them.
   SUBROUTINE read_old_dump(dump)
      TYPE(dump_info), INTENT(IN) :: dump

      CHARACTER(LEN=*), PARAMETER :: EXPECTED(12) = [CHARACTER(LEN=8) :: 'cstore=', 'HRF=', 'QSA=', 'QOC=', 'DQ0ST=', 'DQIST=', &
                                                     'DQIST2=', 'SD=', 'TS=', 'NSMC=', 'SMELT=', 'TMELT=']
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I_P) :: i, k
      INTEGER(KIND=I_P) :: ios
      INTEGER(KIND=I_P) :: n_cells
      CHARACTER(LEN=8) :: name(13)
      REAL(KIND=R8P) :: time, step
      REAL(KIND=R8P), ALLOCATABLE :: flows(:, :)
      REAL(KIND=R8P), ALLOCATABLE :: level(:) !! Water level by element [m].

      ALLOCATE (level(total_no_elements), flows(total_no_elements, 4), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, 'level, flows', 'mod_hotstart:read_old_dump', emsg)
      CALL initialise_smmod()

      READ (HOT, *, POS=dump%position, IOSTAT=ios, IOMSG=emsg) name(1), time, step, n_cells, &
         name(1), CSTORE(NGDBGN:total_no_elements), name(2), level, name(3), flows, &
         name(4), QOC(1:total_no_elements, 1:4), name(5), flows, name(6), flows, &
         name(7), flows(1:NGDBGN - 1, 1:3), name(8), SD(NGDBGN:total_no_elements), name(9), TS(NGDBGN:total_no_elements), &
         name(10), NSMC(NGDBGN:total_no_elements), &
         name(11), ((SMELT(k, i), k=1, NSMC(i)), i=NGDBGN, total_no_elements), &
         name(12), ((TMELT(k, i), k=1, NSMC(i)), i=NGDBGN, total_no_elements), name(13), VSPSI(1:top_cell_no, 1:total_no_elements)
      IF (ios == 0 .AND. ANY(name(1:12) /= EXPECTED)) THEN
         ios = 1
         emsg = 'the names of the variables are not where they are expected.'
      END IF
      IF (ios /= 0) CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, &
         'The hotstart file is damaged, or belongs to a model with other dimensions: '//TRIM(emsg), UZNOW)

      DO i = 1, total_no_elements
         CALL SETHRF(i, level(i))
      END DO

   END SUBROUTINE read_old_dump

   ! ==================================================================
   ! File and checks
   ! ==================================================================

   !> Opens the file again for stream input.
   SUBROUTINE open_for_reading(file_name)
      CHARACTER(LEN=LENGTH_FILEPATH), INTENT(OUT) :: file_name

      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I_P) :: ios
      LOGICAL :: is_open

      INQUIRE (UNIT=HOT, OPENED=is_open)
      IF (.NOT. is_open) CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, &
         'The run needs a hotstart file (FR26), but the rundata file has none (entry 28).', UZNOW)

      INQUIRE (UNIT=HOT, NAME=file_name)
      CLOSE (HOT, IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileclose(ios, filename=file_name, iomsg=emsg)
      OPEN (UNIT=HOT, FILE=file_name, STATUS='OLD', ACTION='READ', ACCESS='STREAM', FORM='FORMATTED', IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileopen(ios, file_name, emsg)

   END SUBROUTINE open_for_reading

   !> Opens the file again for output after the dump that was read, if this run writes dumps.
   SUBROUTINE open_for_writing(file_name, n_lines)
      CHARACTER(LEN=*), INTENT(IN) :: file_name
      INTEGER(KIND=I_P), INTENT(IN) :: n_lines !! Lines to keep.

      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I_P) :: i
      INTEGER(KIND=I_P) :: ios

      CLOSE (HOT, IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileclose(ios, filename=file_name, iomsg=emsg)
      IF (.NOT. BHOTPR) RETURN

      OPEN (UNIT=HOT, FILE=file_name, STATUS='OLD', IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileopen(ios, file_name, emsg)
      DO i = 1, n_lines
         READ (HOT, '(A)', IOSTAT=ios, IOMSG=emsg)
         CALL errstat_read(ios, 'mod_hotstart:open_for_writing', emsg, filename=file_name, linenumber=i)
      END DO

   END SUBROUTINE open_for_writing

   !> Opens a new file for the dumps of a run that does not continue the old one.
   SUBROUTINE open_new_file(file_name)
      CHARACTER(LEN=*), INTENT(IN) :: file_name !! File with the initial state.

      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I_P) :: i_end !! Last character before the file type.
      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=:), ALLOCATABLE :: new_name

      CLOSE (HOT, IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileclose(ios, filename=file_name, iomsg=emsg)
      IF (.NOT. BHOTPR) RETURN

      i_end = LEN_TRIM(file_name)
      ASSOCIATE (i_dot => INDEX(file_name, '.', BACK=.TRUE.), i_folder => SCAN(file_name, '/\', BACK=.TRUE.))
         IF (i_dot > i_folder + 1) i_end = i_dot - 1
      END ASSOCIATE
      new_name = file_name(1:i_end)//'_new'//TRIM(file_name(i_end + 1:))
      OPEN (UNIT=HOT, FILE=new_name, STATUS='REPLACE', IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileopen(ios, new_name, emsg)
      WRITE (FID_logfile, '(/2A)') 'This run writes its hotstart dumps to a new file: ', new_name

   END SUBROUTINE open_new_file

   !> First complete dump at or after `BHOTTI`. Stops the run if there is none.
   FUNCTION find_dump(dumps) RESULT(i_dump)
      TYPE(dump_info), INTENT(IN) :: dumps(:)
      INTEGER(KIND=I_P) :: i_dump

      LOGICAL :: is_usable(SIZE(dumps))
      CHARACTER(LEN=LENGTH_LINE) :: message

      is_usable = dumps%is_complete .AND. dumps%version >= STORE_VERSION_OLD

      DO i_dump = 1, SIZE(dumps)
         IF (is_usable(i_dump) .AND. dumps(i_dump)%time >= BHOTTI - TIME_TOLERANCE) EXIT
      END DO

      IF (i_dump > SIZE(dumps)) THEN
         WRITE (message, '(A,F0.2,A,I0,A)') 'The hotstart file has no complete dump at or after the start time ', &
            BHOTTI, ' h (FR26). Complete dumps: ', COUNT(is_usable), '.'
         IF (ANY(is_usable)) WRITE (message(LEN_TRIM(message) + 1:), '(A,F0.2,A)') ' Latest time: ', &
            MAXVAL(dumps%time, MASK=is_usable), ' h.'
         CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, TRIM(message), UZNOW)
      END IF

      IF (dumps(i_dump)%version > STORE_VERSION) CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, &
         'The hotstart file was written by a later version of SHETRAN.', UZNOW)

      IF (hotstart_mode == MODE_CONTINUE .AND. dumps(i_dump)%time >= time_since_start(TTH)) THEN
         WRITE (message, '(2(A,F0.2),A)') 'The time of the hotstart dump, ', dumps(i_dump)%time, &
            ' h, is not before the end of the run (FR6), ', TTH - TIH, ' h.'
         CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, TRIM(message), UZNOW)
      END IF

   END FUNCTION find_dump

   !> Stops a restart of a model with other dimensions.
   SUBROUTINE stop_different(name, in_file, in_model)
      CHARACTER(LEN=*), INTENT(IN) :: name !! What differs.
      INTEGER(KIND=I_P), INTENT(IN) :: in_file !! Number in the hotstart file.
      INTEGER(KIND=I_P), INTENT(IN) :: in_model !! Number in this run.

      CHARACTER(LEN=LENGTH_LINE) :: message

      WRITE (message, '(3A,2(I0,A))') 'The hotstart file does not fit this model. Number of ', name, ' in the file: ', in_file, &
         ', in the model: ', in_model, '.'
      CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, TRIM(message), UZNOW)

   END SUBROUTINE stop_different

END MODULE mod_hotstart
