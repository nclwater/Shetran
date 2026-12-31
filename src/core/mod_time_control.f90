!> summary: Time step, simulation clock and run window, and the rules that change them.
!> author: Sven Berendsen, Southampton University
!>
!> The state is `PROTECTED`: other modules read it, but only the routines of this
!> module change it. This module depends only on [[mod_parameters]], [[mod_error]]
!> and [[mod_state_store]], so it can be tested without the model.
!>
!> Order of the calls in one time step:
!>
!> | Call | From | Effect |
!> |:-----|:-----|:-------|
!> | [[time_limit_longest_step]] | Before the first step | `TMAX` gets shorter |
!> | [[time_start_step]] | [[rest:TMSTEP]] | First choice of the step |
!> | [[time_shorten_step]] | [[rest:TMSTEP]] | Next shorter step, until it has at most `PMAX` of rain |
!> | [[time_commit_step]] | [[rest:TMSTEP]] | The step is fixed |
!> | [[time_reject_step]] | [[run_sim:SIMULATION]] | Back to the start of the step with half the length, if it failed |
!> | [[time_advance_et]] | [[etmod:ETSIM]] | `TIMEUZ` to the end of the step |
!> | [[time_advance]] | [[run_sim:SIMULATION]] | `UZNOW` to the end of the step |
!> | [[time_report_failure]] | [[vsmod:VSSIM]], [[ocmod2:OCFIX]], [[ocmod:OCSIM]] | The step has no valid solution |
!> | [[time_finish_oc]] | [[run_sim:SIMULATION]] | `OCNOW` to the end of the step |
!>
!> **Blocks and levels.** The run is divided into blocks. A block ends at the next
!> multiple of `TMAX`, or at the end of the run. In a block of length \(L\) the step
!> of level \(k\) is \(L/2^k\), and it starts at a multiple of its own length:
!>
!> ```text
!> time     0           1           2           3           4           5  (x TMAX)
!> level    |-----0-----|--1--|--1--|-----0-----|--1--|-2|-2|-----0-----|
!> ```
!>
!> Every multiple of `TMAX` is therefore the end of a step. The position in the
!> block is an integer, so rounding errors do not add up.
!>
!> Rules:
!>
!> * The step may get shorter at any time. It gets longer only in
!>   [[time_start_step]], by one level, if the longer step starts at a multiple of
!>   its length, and if the last `n_wait` steps had no repeat:
!>   \(n = \lceil \ln 2/\ln(1 + PALFA) \rceil\). It also needs low computed values in the
!>   last step ([[values_are_low]]), or `n_wait` steps of the same level. Without the second
!>   condition, values that do not shrink with the step would block it for ever.
!> * Limits are lengths. The step is the longest one that keeps them.
!> * A step without a valid solution is computed again with half the length. If it is
!>   already as short as allowed, the run stops with error 1073.
!> * After [[time_commit_step]] the step cannot change. A later limit is a fatal
!>   error (1071).
!> * A date becomes a simulation time only with [[time_since_start]]. The difference of two absolute
!>   hour counts has a rounding error of some 10⁻¹¹ h, but steps end exactly at whole hours.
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
!> | 2026-12-23 | SvB | - | Steps of `TMAX`/2^k in blocks; every multiple of `TMAX` is the end of a step. |
!> | 2026-12-23 | SvB | - | Failed steps are repeated. Replaces the cut of the next step. |
!> | 2026-12-23 | SvB | - | The step can double earlier if the computed values are low. |
!> | 2026-12-27 | SvB | - | Added [[time_since_start]]. The end of the run could be slightly before the whole hour. |
!> | 2026-12-30 | SvB | - | Further limit of a step from the caller; `TMAX` can be reduced before the run. |
!> @endhistory
MODULE mod_time_control

   USE MOD_PARAMETERS, ONLY: I_P, R8P, LENGTH_LINE
   USE mod_error, ONLY: RAISE_ERROR, ERRLVL_fatal, ERRLVL_warn, FID_logfile
   USE mod_state_store, ONLY: state_store

   IMPLICIT NONE
   PRIVATE

   PUBLIC :: time_set_window, time_configure, time_restore, time_start_at, clock_state
   PUBLIC :: time_report_value, time_step_value, time_report_failure, time_step_has_failed
   PUBLIC :: STEP_DEPTH_CREATED, STEP_ITERATIONS, STEP_CHANNEL_FLOW, STEP_LEVEL_CHANGE
   PUBLIC :: time_start_step, time_shorten_step
   PUBLIC :: time_step_is_valid, time_commit_step, time_restart_step, time_reject_step
   PUBLIC :: time_advance_et, time_advance, time_finish_oc, time_run_is_complete
   PUBLIC :: time_since_start, time_limit_longest_step, time_is_multiple

   ! --------------------------------------------------------------------
   ! Run window
   ! --------------------------------------------------------------------
   REAL(KIND=R8P), PUBLIC, PROTECTED :: TIH = 0.0_R8P !! Start of the simulation, absolute hour count [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: TTH = 0.0_R8P !! End of the simulation, absolute hour count [h].

   ! --------------------------------------------------------------------
   ! Settings (FR20)
   ! --------------------------------------------------------------------
   REAL(KIND=R8P), PUBLIC, PROTECTED :: TMAX = 0.0_R8P !! Longest step [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: PALFA = 0.0_R8P !! Average relative growth per step while the step waits to double [-].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: PMAX = 0.0_R8P !! Largest depth of rain in one step [mm].
   LOGICAL, PUBLIC, PROTECTED :: BSOFT = .FALSE. !! Soft start: short steps at the start of the run.

   ! --------------------------------------------------------------------
   ! Current step
   ! --------------------------------------------------------------------
   REAL(KIND=R8P), PUBLIC, PROTECTED :: UZNEXT = 0.0_R8P !! Length of the current step [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: DTUZ = 0.0_R8P !! Length of the current step [s].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: OCNEXT = 0.0_R8P !! Length of the current overland and channel step [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: step_end = 0.0_R8P !! End of the current step [h].
   INTEGER(KIND=I_P), PUBLIC, PROTECTED :: NSTEP = 0 !! Number of steps, including the current one.
   INTEGER(KIND=I_P), PUBLIC, PROTECTED :: n_repeats = 0 !! Number of repeats of failed steps in this run.

   ! --------------------------------------------------------------------
   ! Simulation clock, in hours since `TIH`
   ! --------------------------------------------------------------------
   REAL(KIND=R8P), PUBLIC, PROTECTED :: UZNOW = 0.0_R8P !! Simulation time [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: OCNOW = 0.0_R8P !! Time reached by the overland and channel flow [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: TIMEUZ = 0.0_R8P !! Time reached by evapotranspiration, snow and subsurface [h].
   REAL(KIND=R8P), PUBLIC, PROTECTED :: first_time = 0.0_R8P !! Start of the simulation [h]; above 0 in hotstart mode 2.

   ! --------------------------------------------------------------------
   ! Limits of the step selection
   ! --------------------------------------------------------------------
   REAL(KIND=R8P), PARAMETER :: STEP_LIMIT_TMAX = 2.0_R8P !! Largest `TMAX` [h].
   REAL(KIND=R8P), PARAMETER :: STEP_LIMIT_MELT = 0.5_R8P !! Longest step while snow can melt [h].
   REAL(KIND=R8P), PARAMETER :: STEP_SHORTEST_REPEAT = 0.0003_R8P !! A failed step is not repeated with a shorter step [h].
   REAL(KIND=R8P), PARAMETER :: STEP_SMALLEST = 5.0E-5_R8P !! Shorter steps are invalid [h].
   INTEGER(KIND=I_P), PARAMETER :: SOFT_START_STEPS = 102 !! Last value of `NSTEP` with a soft start limit.
   REAL(KIND=R8P), PARAMETER :: SOFT_START_FRACTION = 0.05_R8P !! First step of the soft start, as fraction of `TMAX`.
   REAL(KIND=R8P), PARAMETER :: SOFT_START_GROWTH = 1.03_R8P !! Growth of the soft start limit per step.
   REAL(KIND=R8P), PARAMETER :: ROUNDING = 1.0E-9_R8P !! Relative tolerance of a limit.
   REAL(KIND=R8P), PARAMETER :: SAME_LENGTH = 1.0E-3_R8P !! Relative difference of steps in blocks of nearly the same length.
   REAL(KIND=R8P), PARAMETER :: BLOCK_PARTS = 1.0E9_R8P !! Block ends and times of dates are rounded to 1/`BLOCK_PARTS` h.

   ! --------------------------------------------------------------------
   ! Values that the components report for a step, see [[time_report_value]]
   ! --------------------------------------------------------------------
   INTEGER(KIND=I_P), PARAMETER :: STEP_DEPTH_CREATED = 1 !! Depth of water created by a correction of the flow [m].
   INTEGER(KIND=I_P), PARAMETER :: STEP_ITERATIONS = 2 !! Iterations of the subsurface.
   INTEGER(KIND=I_P), PARAMETER :: STEP_CHANNEL_FLOW = 3 !! Channel flow as fraction of `QMAX`.
   INTEGER(KIND=I_P), PARAMETER :: STEP_LEVEL_CHANGE = 4 !! Change of the water level in a channel [m].
   REAL(KIND=R8P), PARAMETER :: LARGEST_FOR_DOUBLING(4) = [1.0E-6_R8P, 7.0_R8P, 0.5_R8P, 0.05_R8P] !! Limits of `values_are_low`.
   REAL(KIND=R8P) :: step_values(4) = 0.0_R8P !! Largest value of each kind in the current step.
   LOGICAL :: has_failed = .FALSE. !! The current step has no valid solution.
   INTEGER(KIND=I_P) :: failed_element = 0 !! Element of the first failure; 0 if it has none.
   CHARACTER(LEN=:), ALLOCATABLE :: failure !! Reason of the first failure.

   ! --------------------------------------------------------------------
   ! Private state
   ! --------------------------------------------------------------------
   REAL(KIND=R8P) :: run_length = 0.0_R8P !! End of the run [h since `TIH`].
   LOGICAL :: is_selecting_step = .FALSE. !! Between `time_start_step` and `time_commit_step`.

   INTEGER(KIND=I_P), PARAMETER :: LEVEL_FINEST = 20 !! Shorter steps than `STEP_SMALLEST` for every valid `TMAX`.
   INTEGER(KIND=I_P), PARAMETER :: BLOCK_UNITS = 2**LEVEL_FINEST !! Length of a block, in steps of the finest level.
   REAL(KIND=R8P) :: block_start = 0.0_R8P !! Start of the block [h].
   REAL(KIND=R8P) :: block_end = 0.0_R8P !! End of the block [h].
   INTEGER(KIND=I_P) :: position = BLOCK_UNITS !! Simulation time in the block, in units; `BLOCK_UNITS` at its end.
   INTEGER(KIND=I_P) :: level = 0 !! Level of the current step.
   INTEGER(KIND=I_P) :: last_level = 0 !! Level of the step before.
   INTEGER(KIND=I_P) :: steps_at_level = 0 !! Number of steps in sequence with this level.
   INTEGER(KIND=I_P) :: steps_since_repeat = HUGE(1_I_P) !! Steps since the last repeated one, which counts; `HUGE`: none.
   INTEGER(KIND=I_P) :: steps_before = 0 !! `steps_at_level` before the current step.
   REAL(KIND=R8P) :: step_begin = 0.0_R8P !! Start of the current step [h].
   INTEGER(KIND=I_P) :: position_begin = 0 !! Start of the current step in the block, in units.
   INTEGER(KIND=I_P) :: n_wait = 1 !! Number of steps with one level before the step may double.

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
      run_length = time_since_start(TTH)

   END SUBROUTINE time_set_window

   !> summary: Simulation time of an absolute hour count, for example of a date.
   !>
   !> It is rounded like the ends of the blocks. Otherwise a step that ends at that date could be
   !> 10⁻¹¹ h before it, and whatever waits for the date would come one step late.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-27 | SvB | Initial version. |
   !> @endhistory
   PURE REAL(KIND=R8P) FUNCTION time_since_start(hour) RESULT(time)
      REAL(KIND=R8P), INTENT(IN) :: hour !! Absolute hour count [h].

      time = ANINT((hour - TIH)*BLOCK_PARTS)/BLOCK_PARTS

   END FUNCTION time_since_start

   !> summary: Sets the step settings (FR20) and the first step.
   !>
   !> The first estimate of the first step is `TMAX`.
   !>
   !> | Condition | Reaction | Reason |
   !> |:----------|:---------|:-------|
   !> | `TMAX` <= 0 or > 2 h | Fatal 1070 | No valid step, or longer than the components allow |
   !> | `PMAX` <= 0 | Fatal 1070 | The first rain gives a step of 0 |
   !> | `PALFA` < 0 | Fatal 1070 | No number of steps to wait before the step doubles |
   !> | `PALFA` = 0 | Warning 1072 | The step never grows again after it was halved, or after the soft start |
   !> | `PALFA` >= 1 | Warning 1072 | The step can double each time, so there is no waiting time |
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

      n_wait = HUGE(n_wait)
      IF (PALFA > 0.0_R8P) n_wait = MAX(1, CEILING(MIN(LOG(2.0_R8P)/LOG(1.0_R8P + PALFA) - ROUNDING, 1.0E9_R8P)))
      UZNEXT = TMAX
      level = 0
      steps_at_level = 0

   END SUBROUTINE time_configure

   !> summary: Reduces `TMAX` before the first step. A limit that is not below `TMAX` changes nothing.
   !>
   !> If `TMAX` is a multiple of the limit, all ends of the blocks remain. The caller writes the message. A call
   !> after the first step is a fatal error (1071).
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE time_limit_longest_step(limit)
      REAL(KIND=R8P), INTENT(IN) :: limit !! New `TMAX` [h].

      IF (is_selecting_step .OR. UZNOW > first_time) CALL raise_sequence_error('time_limit_longest_step')
      IF (limit <= 0.0_R8P) CALL report_setting(ERRLVL_fatal, 'TMAX', limit, 'The longest step must be above 0.')
      IF (limit >= TMAX) RETURN
      TMAX = limit
      UZNEXT = TMAX
      level = 0

   END SUBROUTINE time_limit_longest_step

   !> summary: Whether a time is a multiple of `TMAX`, so that a step always ends there.
   !>
   !> The rounding is that of [[end_of_block]].
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION time_is_multiple(time) RESULT(is_multiple)
      REAL(KIND=R8P), INTENT(IN) :: time !! Time since the start [h].

      is_multiple = ABS(ANINT(ANINT(time/TMAX)*TMAX*BLOCK_PARTS) - ANINT(time*BLOCK_PARTS)) < 0.5_R8P

   END FUNCTION time_is_multiple

   !> summary: Continues at the time and with the step of a hotstart file.
   !>
   !> The soft start is switched off, and a new block starts. Files that contain the soft start and the
   !> block set them again ([[clock_state]]).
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
      position = BLOCK_UNITS
      level = level_for(step, TMAX)
      steps_at_level = 0
      step_values = HUGE(1.0_R8P) ! not known if the file does not contain them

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
      position = BLOCK_UNITS

   END SUBROUTINE time_start_at

   !> summary: Writes or reads the state that decides the next step, except its time and length.
   !>
   !> A restart continues in the block of the first run. If its end does not fit any more, a new block starts.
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
      CALL store%item('clock/first_time', first_time)
      CALL store%item('clock/block_start', block_start)
      CALL store%item('clock/block_end', block_end)
      CALL store%item('clock/position', position)
      CALL store%item('clock/level', level)
      CALL store%item('clock/steps_at_level', steps_at_level)
      CALL store%item('clock/steps_since_repeat', steps_since_repeat)
      CALL store%item('clock/step_values', step_values)

      ! the block does not fit if TMAX has changed, or if it was cut at the end of the first run
      IF (store%is_reading() .AND. position < BLOCK_UNITS) THEN
         IF (ABS(end_of_block(block_start) - block_end)*BLOCK_PARTS > 1.0_R8P) position = BLOCK_UNITS
      END IF

   END SUBROUTINE clock_state

   !> summary: Chooses the level of the next step, without the limit for rain.
   !>
   !> The step keeps these limits, and the rules at the top of this module:
   !>
   !> | Limit | Value |
   !> |:------|:------|
   !> | Soft start | \( 0.05\,T_{MAX}\,1.03^{NSTEP} \) for \( NSTEP \le 102 \) |
   !> | Snow can melt | 0.5 h |
   !> | `step_limit` | From the caller, for example while an outlet moves |
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[rest:TMSTEP]]. |
   !> | 2026-12-30 | SvB | Added `step_limit`. |
   !> @endhistory
   SUBROUTINE time_start_step(is_melt_possible, step_soft_start, step_limit)
      LOGICAL, INTENT(IN) :: is_melt_possible !! Snow is present and the air temperature is above 0 degrees C.
      REAL(KIND=R8P), INTENT(OUT) :: step_soft_start !! Soft start limit, otherwise `TMAX` [h].
      REAL(KIND=R8P), INTENT(IN), OPTIONAL :: step_limit !! Further limit of the step [h].

      REAL(KIND=R8P) :: block_length, limit

      IF (is_selecting_step) CALL raise_sequence_error('time_start_step')
      is_selecting_step = .TRUE.

      IF (position == BLOCK_UNITS) THEN
         block_start = UZNOW
         block_end = end_of_block(block_start)
         position = 0
         ! blocks can differ in length, so keep the length of the step, not its level
         IF (UZNEXT < TMAX*(1.0_R8P - SAME_LENGTH)) &
            level = level_for(UZNEXT*(1.0_R8P + SAME_LENGTH), block_end - block_start)
      END IF
      block_length = block_end - block_start

      step_soft_start = TMAX
      IF (BSOFT .AND. NSTEP <= SOFT_START_STEPS) &
         step_soft_start = TMAX*SOFT_START_FRACTION*SOFT_START_GROWTH**NSTEP

      limit = step_soft_start
      IF (limit >= TMAX) limit = MAX(TMAX, block_length) ! the last block can be slightly longer
      IF (is_melt_possible) limit = MIN(limit, STEP_LIMIT_MELT)
      IF (PRESENT(step_limit)) limit = MIN(limit, step_limit)

      ! the only place where the step can get longer
      last_level = level
      IF (PALFA > 0.0_R8P .AND. steps_since_repeat >= n_wait .AND. (values_are_low() .OR. steps_at_level >= n_wait)) &
         level = MAX(level - 1, 0)
      DO WHILE (MOD(position, units_of(level)) /= 0)
         level = level + 1
      END DO
      level = MAX(level, level_for(limit, block_length))

      CALL set_step()

   END SUBROUTINE time_start_step

   !> summary: Takes the next shorter step.
   !>
   !> For limits that depend on the end of the step, such as the depth of rain.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. Replaces the calculation of the step from the rate of the rain. |
   !> @endhistory
   SUBROUTINE time_shorten_step()

      IF (.NOT. is_selecting_step) CALL raise_sequence_error('time_shorten_step')
      level = level + 1
      CALL set_step()

   END SUBROUTINE time_shorten_step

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
      NSTEP = NSTEP + 1
      IF (steps_since_repeat < HUGE(1_I_P)) steps_since_repeat = steps_since_repeat + 1
      step_begin = UZNOW
      position_begin = position
      steps_before = steps_at_level
      CALL use_step()

   END SUBROUTINE time_commit_step

   !> summary: Goes back to the start of the step and changes its length.
   !>
   !> The state of the components has to be restored separately. The number of the step does not
   !> change.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE time_restart_step(level_change)
      INTEGER(KIND=I_P), INTENT(IN) :: level_change !! 1 halves the step, −1 doubles it again.

      IF (is_selecting_step) CALL raise_sequence_error('time_restart_step')
      UZNOW = step_begin
      OCNOW = step_begin
      TIMEUZ = step_begin
      position = position_begin
      level = level + level_change
      CALL set_step()
      CALL use_step()

   END SUBROUTINE time_restart_step

   !> summary: Goes back to the start of a failed step and halves its length.
   !>
   !> If the step would be shorter than `STEP_SHORTEST_REPEAT`, the run stops with error 1073. The
   !> message names the reason from [[time_report_failure]].
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE time_reject_step()

      CHARACTER(LEN=2*LENGTH_LINE) :: message

      IF (0.5_R8P*UZNEXT < STEP_SHORTEST_REPEAT) THEN
         WRITE (message, '(2(A,G0.6),3A)') 'The time step that starts at ', step_begin, ' h has no valid solution, even with a length of ', &
            UZNEXT, ' h. Reason: ', failure, '. The results up to this time are valid.'
         CALL RAISE_ERROR(ERRLVL_fatal, 1073, FID_logfile, failed_element, 0, TRIM(message), step_begin)
      END IF
      n_repeats = n_repeats + 1
      steps_since_repeat = 1
      CALL time_restart_step(1)

   END SUBROUTINE time_reject_step

   !> summary: Sets the values that follow from the length of the step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[time_commit_step]]. |
   !> @endhistory
   SUBROUTINE use_step()

      DTUZ = UZNEXT*3600.0_R8P
      OCNEXT = UZNEXT
      steps_at_level = MERGE(steps_before + 1, 1, level == last_level)
      step_values = 0.0_R8P
      has_failed = .FALSE.

   END SUBROUTINE use_step

   !> summary: Reports a computed value of the current step. The largest one of each kind counts.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE time_report_value(kind, value)
      INTEGER(KIND=I_P), INTENT(IN) :: kind !! `STEP_DEPTH_CREATED`, `STEP_ITERATIONS`, ...
      REAL(KIND=R8P), INTENT(IN) :: value

      step_values(kind) = MAX(step_values(kind), value)

   END SUBROUTINE time_report_value

   !> summary: Largest value of a kind that was reported for the current step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   PURE REAL(KIND=R8P) FUNCTION time_step_value(kind) RESULT(value)
      INTEGER(KIND=I_P), INTENT(IN) :: kind !! `STEP_DEPTH_CREATED`, `STEP_ITERATIONS`, ...

      value = step_values(kind)

   END FUNCTION time_step_value

   !> summary: Whether the computed values of the last step allow a longer one.
   !>
   !> | Value | Limit | Reason |
   !> |:------|:------|:-------|
   !> | Depth created by a correction of the flow | 10⁻⁶ m | 1/10 of the depth that makes a step fail |
   !> | Iterations of the subsurface | 7 | The step fails after 10 |
   !> | Channel flow | 0.5 `QMAX` | The step fails above `QMAX` |
   !> | Change of the level in a channel | 0.05 m | Accuracy |
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION values_are_low() RESULT(is_low)

      is_low = ALL(step_values <= LARGEST_FOR_DOUBLING)

   END FUNCTION values_are_low

   !> summary: Reports that the current step has no valid solution. The first report counts.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE time_report_failure(reason, element)
      CHARACTER(LEN=*), INTENT(IN) :: reason !! For the message if no length of the step helps.
      INTEGER(KIND=I_P), INTENT(IN) :: element !! Number of the element, or 0.

      IF (has_failed) RETURN
      has_failed = .TRUE.
      failure = reason
      failed_element = element

   END SUBROUTINE time_report_failure

   !> summary: Whether a component has reported a failure for the current step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION time_step_has_failed() RESULT(is_failed)

      is_failed = has_failed

   END FUNCTION time_step_has_failed

   !> summary: Moves `TIMEUZ` to the end of the step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[etmod:ETSIM]]. |
   !> @endhistory
   SUBROUTINE time_advance_et()

      IF (is_selecting_step) CALL raise_sequence_error('time_advance_et')
      TIMEUZ = step_end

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
      UZNOW = step_end
      position = position + units_of(level)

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

      is_complete = UZNOW >= run_length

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

   !> summary: End of the block that starts at a given time.
   !>
   !> The block ends at the next multiple of `TMAX`, or at the end of the run. A rest below 0.0003 h
   !> does not get a block of its own. The multiple is rounded, because for example 100 x 0.29 is slightly
   !> below 29 and the output tests whole hours.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   PURE REAL(KIND=R8P) FUNCTION end_of_block(time) RESULT(time_end)
      REAL(KIND=R8P), INTENT(IN) :: time !! Start of the block [h].

      REAL(KIND=R8P) :: n !! Number of the block.

      n = AINT(time/TMAX)
      DO
         n = n + 1.0_R8P
         time_end = ANINT(n*TMAX*BLOCK_PARTS)/BLOCK_PARTS
         IF (time_end - time >= STEP_SHORTEST_REPEAT) EXIT
      END DO
      IF (time_end > run_length - STEP_SHORTEST_REPEAT) time_end = run_length

   END FUNCTION end_of_block

   !> summary: Coarsest level with a step that is not longer than a limit.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   PURE INTEGER(KIND=I_P) FUNCTION level_for(limit, block_length) RESULT(k)
      REAL(KIND=R8P), INTENT(IN) :: limit !! Longest step [h].
      REAL(KIND=R8P), INTENT(IN) :: block_length !! Length of the block [h].

      k = 0
      DO WHILE (k < LEVEL_FINEST .AND. block_length/2.0_R8P**k > limit*(1.0_R8P + ROUNDING))
         k = k + 1
      END DO

   END FUNCTION level_for

   !> summary: Length of a step in units of the finest level.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   PURE INTEGER(KIND=I_P) FUNCTION units_of(k) RESULT(units)
      INTEGER(KIND=I_P), INTENT(IN) :: k !! Level.

      units = 2**(LEVEL_FINEST - MIN(k, LEVEL_FINEST))

   END FUNCTION units_of

   !> summary: Sets length and end of the step from the level.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE set_step()

      INTEGER(KIND=I_P) :: position_end !! End of the step, in units.

      UZNEXT = (block_end - block_start)/2.0_R8P**level
      position_end = position + units_of(level)
      step_end = block_end
      IF (position_end < BLOCK_UNITS) &
         step_end = block_start + (block_end - block_start)*(REAL(position_end, R8P)/BLOCK_UNITS)

   END SUBROUTINE set_step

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
