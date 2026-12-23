!> summary: Time step, simulation clock and run window, and the rules that change them.
!> author: Sven Berendsen, Southampton University
!>
!> The state is `PROTECTED`: other modules read it, but only the routines of this
!> module change it. This module depends only on [[mod_parameters]] and
!> [[mod_error]], so it can be tested without the model.
!>
!> Order of the calls in one time step:
!>
!> | Call | From | Effect |
!> |:-----|:-----|:-------|
!> | [[time_start_step]] | [[rest:TMSTEP]] | First estimate of the step |
!> | [[time_limit_rain_current]], [[time_limit_rain_record]] | [[rest:TMSTEP]] | Shorten the step to at most `PMAX` of rain |
!> | [[time_commit_step]] | [[rest:TMSTEP]] | The step is fixed |
!> | [[time_advance_et]] | [[etmod:ETSIM]] | `TIMEUZ` to the end of the step |
!> | [[time_advance]] | [[run_sim:SIMULATION]] | `UZNOW` to the end of the step |
!> | [[time_request_reduction]] | [[ocmod2:OCFIX]] | Cut of the next step, if necessary |
!> | [[time_finish_oc]] | [[run_sim:SIMULATION]] | `OCNOW` to the end of the step |
!>
!> Rules:
!>
!> * The step grows only in [[time_start_step]]. All other changes go through
!>   [[limit_step]], which cannot lengthen it.
!> * A requested cut stays pending until the next step uses it. The largest
!>   divisor counts; the order of the requests and messages in between have no
!>   effect.
!> * After [[time_commit_step]] the step cannot change. A later limit is a fatal
!>   error (1071).
!>
!> @note
!> `OCNEXT` always equals `UZNEXT`. `TIMEUZ` and `OCNOW` equal `UZNOW` at the end
!> of a step. They are kept, because the components read them under these names.
!> @endnote
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-23 | SvB | - | Initial version. State from `AL_C`, `AL_D`, [[sglobal]] and [[frmod]]; rules from [[rest:TMSTEP]]. |
!> @endhistory
MODULE mod_time_control

   USE MOD_PARAMETERS, ONLY: I_P, R8P, LENGTH_LINE
   USE mod_error, ONLY: RAISE_ERROR, ERRLVL_fatal, ERRLVL_warn, FID_logfile
   USE mod_state_store, ONLY: state_store

   IMPLICIT NONE
   PRIVATE

   PUBLIC :: time_set_window, time_configure, time_restore, time_start_at, clock_state
   PUBLIC :: time_request_reduction
   PUBLIC :: time_start_step, time_limit_rain_current, time_limit_rain_record
   PUBLIC :: time_step_is_valid, time_commit_step
   PUBLIC :: time_advance_et, time_advance, time_finish_oc, time_run_is_complete

   ! --------------------------------------------------------------------
   ! Run window
   ! --------------------------------------------------------------------
   REAL(KIND=R8P), PUBLIC, PROTECTED :: TIH = 0.0_R8P !! Start of the simulation, absolute hour count [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: TTH = 0.0_R8P !! End of the simulation, absolute hour count [h].

   ! --------------------------------------------------------------------
   ! Settings (FR20)
   ! --------------------------------------------------------------------
   REAL(KIND=R8P), PUBLIC, PROTECTED :: TMAX = 0.0_R8P !! Longest step [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: PALFA = 0.0_R8P !! Largest relative growth from one step to the next [-].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: PMAX = 0.0_R8P !! Largest depth of rain in one step [mm].
   LOGICAL, PUBLIC, PROTECTED :: BSOFT = .FALSE. !! Soft start: short steps at the start of the run.

   ! --------------------------------------------------------------------
   ! Current step
   ! --------------------------------------------------------------------
   REAL(KIND=R8P), PUBLIC, PROTECTED :: UZNEXT = 0.0_R8P !! Length of the current step [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: DTUZ = 0.0_R8P !! Length of the current step [s].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: OCNEXT = 0.0_R8P !! Length of the current overland and channel step [h].
   INTEGER(KIND=I_P), PUBLIC, PROTECTED :: NSTEP = 0 !! Number of steps, including the current one.

   ! --------------------------------------------------------------------
   ! Simulation clock, in hours since `TIH`
   ! --------------------------------------------------------------------
   REAL(KIND=R8P), PUBLIC, PROTECTED :: UZNOW = 0.0_R8P !! Simulation time [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: OCNOW = 0.0_R8P !! Time reached by the overland and channel flow [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: TIMEUZ = 0.0_R8P !! Time reached by evapotranspiration, snow and subsurface [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: first_time = 0.0_R8P !! Time at which the simulation started [h]; above 0 in hotstart mode 2.

   ! --------------------------------------------------------------------
   ! Limits of the step selection
   ! --------------------------------------------------------------------
   REAL(KIND=R8P), PARAMETER :: STEP_LIMIT_TMAX = 2.0_R8P !! Largest `TMAX` [h].
   REAL(KIND=R8P), PARAMETER :: STEP_LIMIT_MELT = 0.5_R8P !! Longest step while snow can melt [h].
   REAL(KIND=R8P), PARAMETER :: STEP_FLOOR_REDUCTION = 0.0003_R8P !! A requested cut does not go below this step [h].
   REAL(KIND=R8P), PARAMETER :: STEP_SMALLEST = 5.0E-5_R8P !! Shorter steps are invalid [h].
   INTEGER(KIND=I_P), PARAMETER :: SOFT_START_STEPS = 102 !! Last value of `NSTEP` with a soft start limit.
   REAL(KIND=R8P), PARAMETER :: SOFT_START_FRACTION = 0.05_R8P !! First step of the soft start, as fraction of `TMAX`.
   REAL(KIND=R8P), PARAMETER :: SOFT_START_GROWTH = 1.03_R8P !! Growth of the soft start limit per step.

   ! --------------------------------------------------------------------
   ! Private state
   ! --------------------------------------------------------------------
   REAL(KIND=R8P) :: pending_divisor = 1.0_R8P !! Requested cut of the next step; 1 means none.
   LOGICAL :: is_selecting_step = .FALSE. !! Between `time_start_step` and `time_commit_step`.

CONTAINS

   !> summary: Sets start and end of the simulation.
   !>
   !> An end that is not after the start is a fatal error (1070).
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[frmod:INFR]]. |
   !> @endhistory
   SUBROUTINE time_set_window(hour_start, hour_end)
      REAL(KIND=R8P), INTENT(IN) :: hour_start !! Start of the simulation, absolute hour count [h].
      REAL(KIND=R8P), INTENT(IN) :: hour_end !! End of the simulation, absolute hour count [h].

      CHARACTER(LEN=LENGTH_LINE) :: message

      IF (hour_end <= hour_start) THEN
         WRITE (message, '(A,G0.6,A)') 'The end of the simulation (FRD, FR6) must be after its start (FR4). Length of the run: ', &
            hour_end - hour_start, ' h.'
         CALL RAISE_ERROR(ERRLVL_fatal, 1070, FID_logfile, 0, 0, TRIM(message), UZNOW)
      END IF

      TIH = hour_start
      TTH = hour_end

   END SUBROUTINE time_set_window

   !> summary: Sets the step settings (FR20) and the first step.
   !>
   !> The first estimate of the first step is `TMAX`.
   !>
   !> | Condition | Reaction | Reason |
   !> |:----------|:---------|:-------|
   !> | `TMAX` <= 0 or > 2 h | Fatal 1070 | No valid step, or longer than the components allow |
   !> | `PMAX` <= 0 | Fatal 1070 | The first rain gives a step of 0 |
   !> | `PALFA` < 0 | Fatal 1070 | Every step is shorter than the last one |
   !> | `PALFA` = 0 | Warning 1072 | The step never grows again after a cut or the soft start |
   !> | `PALFA` >= 1 | Warning 1072 | The step can double each time, so its growth is not limited in practice |
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[frmod:INFR]] and [[run_sim:SIMULATION]]. |
   !> @endhistory
   SUBROUTINE time_configure(step_longest, growth, rain_largest, use_soft_start)
      REAL(KIND=R8P), INTENT(IN) :: step_longest !! `TMAX` [h].
      REAL(KIND=R8P), INTENT(IN) :: growth !! `PALFA` [-].
      REAL(KIND=R8P), INTENT(IN) :: rain_largest !! `PMAX` [mm].
      LOGICAL, INTENT(IN) :: use_soft_start !! `BSOFT`.

      IF (step_longest <= 0.0_R8P .OR. step_longest > STEP_LIMIT_TMAX) &
         CALL report_setting(ERRLVL_fatal, 'TMAX', step_longest, 'The longest step must be above 0 and at most 2 h.')
      IF (rain_largest <= 0.0_R8P) &
         CALL report_setting(ERRLVL_fatal, 'PMAX', rain_largest, 'The largest depth of rain in one step must be above 0 mm.')
      IF (growth < 0.0_R8P) &
         CALL report_setting(ERRLVL_fatal, 'PALFA', growth, 'The growth of the step must not be negative.')
      IF (.NOT. growth > 0.0_R8P) &
         CALL report_setting(ERRLVL_warn, 'PALFA', growth, 'The step cannot grow again after the soft start or after a cut.')
      IF (growth >= 1.0_R8P) &
         CALL report_setting(ERRLVL_warn, 'PALFA', growth, 'The step can at least double each time. A usual value is 0.15.')

      TMAX = step_longest
      PALFA = growth
      PMAX = rain_largest
      BSOFT = use_soft_start

      UZNEXT = TMAX

   END SUBROUTINE time_configure

   !> summary: Continues at the time and with the step of a hotstart file.
   !>
   !> The soft start is switched off. Files that contain the flag set it again ([[clock_state]]).
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[frmod:FRINIT]] and [[rest:TMSTEP]]. |
   !> @endhistory
   SUBROUTINE time_restore(time, step)
      REAL(KIND=R8P), INTENT(IN) :: time !! Simulation time of the hotstart dump [h].
      REAL(KIND=R8P), INTENT(IN) :: step !! Length of the last step before it [h].

      UZNOW = time
      OCNOW = time
      TIMEUZ = time
      UZNEXT = step
      BSOFT = .FALSE.

   END SUBROUTINE time_restore

   !> summary: Starts the simulation later than at `TIH`.
   !>
   !> The settings of the first step do not change. The soft start is used if it is set.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, for hotstart mode 2. |
   !> @endhistory
   SUBROUTINE time_start_at(time)
      REAL(KIND=R8P), INTENT(IN) :: time !! Start of the simulation [h since `TIH`].

      UZNOW = time
      OCNOW = time
      TIMEUZ = time
      first_time = time

   END SUBROUTINE time_start_at

   !> summary: Writes or reads the state that decides the next step, except its time and length.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE clock_state(store)
      TYPE(state_store), INTENT(INOUT) :: store !! Hotstart file.

      CALL store%item('clock/step_number', NSTEP)
      CALL store%item('clock/soft_start', BSOFT)
      CALL store%item('clock/pending_divisor', pending_divisor)
      CALL store%item('clock/first_time', first_time)

   END SUBROUTINE clock_state

   !> summary: Requests a cut of the next step.
   !>
   !> The largest divisor counts, until the next [[time_start_step]] uses it.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, replaces the two flags that [[mod_error:RAISE_ERROR]] set and cleared. |
   !> @endhistory
   SUBROUTINE time_request_reduction(divisor)
      REAL(KIND=R8P), INTENT(IN) :: divisor !! The next step is divided by this (> 1).

      pending_divisor = MAX(pending_divisor, divisor)

   END SUBROUTINE time_request_reduction

   !> summary: First estimate of the next step.
   !>
   !> The step is the smallest of the last step times `1 + PALFA`, the soft start
   !> limit, `TMAX`, and 0.5 h if snow can melt:
   !>
   !> \[
   !> \Delta t_{soft} = 0.05\,T_{MAX}\,1.03^{NSTEP}, \qquad NSTEP \le 102.
   !> \]
   !>
   !> Then a pending cut is applied, which does not go below 0.0003 h.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[rest:TMSTEP]]. A cut no longer lengthens a step below 0.0003 h. |
   !> @endhistory
   SUBROUTINE time_start_step(is_melt_possible, step_soft_start)
      LOGICAL, INTENT(IN) :: is_melt_possible !! Snow is present and the air temperature is above 0 degrees C.
      REAL(KIND=R8P), INTENT(OUT) :: step_soft_start !! Soft start limit, otherwise `TMAX` [h].

      REAL(KIND=R8P) :: step_snow

      IF (is_selecting_step) CALL raise_sequence_error('time_start_step')
      is_selecting_step = .TRUE.

      step_soft_start = TMAX
      IF (BSOFT .AND. NSTEP <= SOFT_START_STEPS) &
         step_soft_start = TMAX*SOFT_START_FRACTION*SOFT_START_GROWTH**NSTEP

      step_snow = TMAX
      IF (is_melt_possible) step_snow = STEP_LIMIT_MELT

      ! the only place where the step can grow
      UZNEXT = MIN(UZNEXT*(1.0_R8P + PALFA), step_soft_start, step_snow)

      IF (pending_divisor > 1.0_R8P) THEN
         CALL limit_step(MAX(STEP_FLOOR_REDUCTION, UZNEXT/pending_divisor))
         pending_divisor = 1.0_R8P
      END IF

   END SUBROUTINE time_start_step

   !> summary: Limits the step to at most `PMAX` of rain, with the current record.
   !>
   !> `depth` is the rain from the start of the step to its end, or to the end of
   !> the record if that comes first.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[rest:TMSTEP]]. |
   !> @endhistory
   SUBROUTINE time_limit_rain_current(record_end, rate, depth, is_limited)
      REAL(KIND=R8P), INTENT(IN) :: record_end !! End of the current rain record [h].
      REAL(KIND=R8P), INTENT(IN) :: rate(:) !! Rain rate per station [mm/h].
      REAL(KIND=R8P), INTENT(OUT) :: depth(:) !! Rain in the step per station [mm].
      LOGICAL, INTENT(OUT) :: is_limited !! The step ends when a station reaches `PMAX`.

      INTEGER(KIND=I_P) :: i

      is_limited = .FALSE.
      depth = (MIN(UZNOW + UZNEXT, record_end) - UZNOW)*rate

      DO i = 1, SIZE(rate)
         IF (depth(i) > PMAX) THEN
            is_limited = .TRUE.
            CALL limit_step(PMAX/rate(i))
         END IF
      END DO

      IF (is_limited) depth = (MIN(UZNOW + UZNEXT, record_end) - UZNOW)*rate

   END SUBROUTINE time_limit_rain_current

   !> summary: Limits the step to at most `PMAX` of rain, with one more record.
   !>
   !> Adds the rain of the record to `depth`, up to the end of the step or of the
   !> record.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[rest:TMSTEP]]. |
   !> @endhistory
   SUBROUTINE time_limit_rain_record(record_start, record_end, rate, depth, is_limited)
      REAL(KIND=R8P), INTENT(IN) :: record_start !! Start of the record [h].
      REAL(KIND=R8P), INTENT(IN) :: record_end !! End of the record [h].
      REAL(KIND=R8P), INTENT(IN) :: rate(:) !! Rain rate per station [mm/h].
      REAL(KIND=R8P), INTENT(INOUT) :: depth(:) !! Rain in the step per station [mm].
      LOGICAL, INTENT(OUT) :: is_limited !! The step ends when a station reaches `PMAX`.

      INTEGER(KIND=I_P) :: i

      is_limited = .FALSE.

      DO i = 1, SIZE(rate)
         IF (depth(i) + (record_end - record_start)*rate(i) > PMAX) THEN
            is_limited = .TRUE.
            CALL limit_step(record_start - UZNOW + (PMAX - depth(i))/rate(i))
         END IF
      END DO

      depth = depth + (MIN(UZNOW + UZNEXT, record_end) - record_start)*rate

   END SUBROUTINE time_limit_rain_record

   !> summary: Whether the step is long enough.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[rest:TMSTEP]]. |
   !> @endhistory
   PURE LOGICAL FUNCTION time_step_is_valid() RESULT(is_valid)

      is_valid = UZNEXT >= STEP_SMALLEST

   END FUNCTION time_step_is_valid

   !> summary: Fixes the step; from here on it cannot change.
   !>
   !> An invalid step is a fatal error (1025), usually caused by wrong input data.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[rest:TMSTEP]], [[etmod:ETSIM]] and [[run_sim:SIMULATION]]. |
   !> @endhistory
   SUBROUTINE time_commit_step()

      IF (.NOT. is_selecting_step) CALL raise_sequence_error('time_commit_step')
      IF (.NOT. time_step_is_valid()) CALL RAISE_ERROR(ERRLVL_fatal, 1025, FID_logfile, 0, 0, 'INVALID TIMESTEP', UZNOW)

      is_selecting_step = .FALSE.
      DTUZ = UZNEXT*3600.0_R8P
      OCNEXT = UZNEXT
      NSTEP = NSTEP + 1

   END SUBROUTINE time_commit_step

   !> summary: Moves `TIMEUZ` to the end of the step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[etmod:ETSIM]]. |
   !> @endhistory
   SUBROUTINE time_advance_et()

      IF (is_selecting_step) CALL raise_sequence_error('time_advance_et')
      TIMEUZ = TIMEUZ + UZNEXT

   END SUBROUTINE time_advance_et

   !> summary: Moves the simulation time to the end of the step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[run_sim:SIMULATION]]. |
   !> @endhistory
   SUBROUTINE time_advance()

      IF (is_selecting_step) CALL raise_sequence_error('time_advance')
      UZNOW = UZNOW + UZNEXT

   END SUBROUTINE time_advance

   !> summary: Moves the time of the overland and channel flow to the simulation time.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[run_sim:SIMULATION]]. |
   !> @endhistory
   SUBROUTINE time_finish_oc()

      OCNOW = UZNOW

   END SUBROUTINE time_finish_oc

   !> summary: Whether the simulation has reached its end.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[run_sim:SIMULATION]]. |
   !> @endhistory
   PURE LOGICAL FUNCTION time_run_is_complete() RESULT(is_complete)

      is_complete = UZNOW >= TTH - TIH

   END FUNCTION time_run_is_complete

   !> summary: Reports a questionable or invalid step setting (FR20).
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE report_setting(severity, name, value, reason)
      INTEGER(KIND=I_P), INTENT(IN) :: severity !! `ERRLVL_fatal` (1070) or `ERRLVL_warn` (1072).
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the setting.
      REAL(KIND=R8P), INTENT(IN) :: value !! Its value.
      CHARACTER(LEN=*), INTENT(IN) :: reason !! What is wrong with it.

      CHARACTER(LEN=LENGTH_LINE) :: message

      WRITE (message, '(3A,G0.6,2A)') 'Step setting ', name, ' = ', value, ' (FRD, FR20). ', reason
      CALL RAISE_ERROR(severity, MERGE(1070, 1072, severity == ERRLVL_fatal), FID_logfile, 0, 0, TRIM(message), UZNOW)

   END SUBROUTINE report_setting

   !> summary: Shortens the current step to `limit`; never lengthens it.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE limit_step(limit)
      REAL(KIND=R8P), INTENT(IN) :: limit !! Upper bound of the current step [h].

      IF (.NOT. is_selecting_step) CALL raise_sequence_error('limit_step')
      UZNEXT = MIN(UZNEXT, limit)

   END SUBROUTINE limit_step

   !> summary: Stops the run, because a routine was called in the wrong phase of the step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE raise_sequence_error(routine)
      CHARACTER(LEN=*), INTENT(IN) :: routine !! Name of the routine that was called.

      CHARACTER(LEN=:), ALLOCATABLE :: phase

      phase = 'after the step was fixed'
      IF (is_selecting_step) phase = 'before the step was fixed'
      CALL RAISE_ERROR(ERRLVL_fatal, 1071, FID_logfile, 0, 0, &
         'Time control called out of sequence: '//routine//' '//phase//'.', UZNOW)

   END SUBROUTINE raise_sequence_error

END MODULE mod_time_control
