!> Tests the rules for the length of the time step and the simulation clock in
!> [[mod_time_control]]. The module keeps its state, so each case runs in its own
!> process: the case is the command-line argument. See `test/README.md`.
PROGRAM test_time_control

   USE MOD_PARAMETERS, ONLY: R8P, I_P
   USE mod_error, ONLY: FID_logfile
   USE mod_time_control
   USE mod_state_store, ONLY: state_store
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   REAL(KIND=R8P), PARAMETER :: RUN_END = 1.0E5_R8P !! Length of the run, if it does not matter (h).

   CHARACTER(LEN=32) :: case_name
   REAL(KIND=R8P) :: step_soft_start
   REAL(KIND=R8P) :: level_change = 1.0_R8P !! Value reported by each step (m); above the limit, so that the waiting time counts.

   CALL GET_COMMAND_ARGUMENT(1, case_name)
   OPEN (UNIT=FID_logfile, FILE='time_control_'//TRIM(case_name)//'.log', STATUS='REPLACE')
   IF (case_name /= 'window') CALL time_set_window(100.0_R8P, 100.0_R8P + RUN_END)

   SELECT CASE (case_name)
   CASE ('growth')
      CALL test_growth()
   CASE ('soft_start')
      CALL test_soft_start()
   CASE ('melt')
      CALL test_melt()
   CASE ('shorten')
      CALL test_shorten()
   CASE ('blocks')
      CALL test_blocks()
   CASE ('dates')
      CALL test_dates()
   CASE ('restart')
      CALL test_restart()
   CASE ('repeats')
      CALL test_repeats()
   CASE ('doubling')
      CALL test_doubling()
   CASE ('no_solution')
      CALL stop_no_solution()
   CASE ('undo')
      CALL test_undo()
   CASE ('hotstart')
      CALL test_hotstart()
   CASE ('clock')
      CALL test_clock()
   CASE ('warnings')
      CALL test_warnings()
   CASE ('step_limit')
      CALL test_step_limit()
   CASE ('reduced_tmax')
      CALL test_reduced_tmax()
   CASE ('multiples')
      CALL test_multiples()
   CASE ('late_tmax')
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL do_step()
      CALL time_limit_longest_step(1.0_R8P)
   CASE ('late_limit')
      CALL stop_late_limit()
   CASE ('commit_twice')
      CALL stop_commit_twice()
   CASE ('invalid_step')
      CALL stop_invalid_step()
   CASE ('tmax_zero')
      CALL time_configure(0.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
   CASE ('tmax_large')
      CALL time_configure(2.001_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
   CASE ('pmax_zero')
      CALL time_configure(2.0_R8P, 0.15_R8P, 0.0_R8P, .FALSE.)
   CASE ('palfa_negative')
      CALL time_configure(2.0_R8P, -0.01_R8P, 5.0_R8P, .FALSE.)
   CASE ('window')
      CALL time_set_window(100.0_R8P, 100.0_R8P)
   CASE DEFAULT
      ERROR STOP 'unknown test case'
   END SELECT

   CLOSE (FID_logfile)
   CALL finish_tests()

CONTAINS

   !> Exact comparison: the rules must reproduce the arithmetic, not only the value.
   SUBROUTINE assert_same(actual, expected, name)
      REAL(KIND=R8P), INTENT(IN) :: actual, expected
      CHARACTER(LEN=*), INTENT(IN) :: name
      CHARACTER(LEN=100) :: detail

      WRITE (detail, '(A,ES24.16,A,ES24.16)') 'expected ', expected, ', actual ', actual
      CALL assert_true(.NOT. (actual < expected .OR. actual > expected), name, detail)
   END SUBROUTINE assert_same

   !> One complete step without rain.
   SUBROUTINE do_step(is_melt_possible, step_limit)
      LOGICAL, INTENT(IN), OPTIONAL :: is_melt_possible
      REAL(KIND=R8P), INTENT(IN), OPTIONAL :: step_limit
      LOGICAL :: is_melt

      is_melt = .FALSE.
      IF (PRESENT(is_melt_possible)) is_melt = is_melt_possible
      CALL time_start_step(is_melt, step_soft_start, step_limit)
      CALL time_commit_step()
      CALL time_report_value(STEP_LEVEL_CHANGE, level_change)
      CALL time_advance_et()
      CALL time_advance()
      CALL time_finish_oc()
   END SUBROUTINE do_step

   !> One step that is halved `n` times, because it fails.
   SUBROUTINE do_failing_step(n)
      INTEGER, INTENT(IN) :: n
      INTEGER :: i

      CALL time_start_step(.FALSE., step_soft_start)
      CALL time_commit_step()
      DO i = 1, n
         CALL time_advance_et()
         CALL time_advance()
         CALL time_finish_oc()
         CALL time_report_failure('test', 0)
         CALL time_reject_step()
      END DO
      CALL time_report_value(STEP_LEVEL_CHANGE, level_change)
      CALL time_advance_et()
      CALL time_advance()
      CALL time_finish_oc()
   END SUBROUTINE do_failing_step

   !> `n` steps without rain, all with the length `expected`.
   SUBROUTINE do_steps(n, expected, name)
      INTEGER, INTENT(IN) :: n
      REAL(KIND=R8P), INTENT(IN) :: expected
      CHARACTER(LEN=*), INTENT(IN) :: name
      INTEGER :: i

      DO i = 1, n
         CALL do_step()
         CALL assert_same(UZNEXT, expected, name)
      END DO
   END SUBROUTINE do_steps

   !> After a cut, the step doubles after 5 steps for PALFA = 0.15, if the longer step fits the grid.
   SUBROUTINE test_growth()
      REAL(KIND=R8P), PARAMETER :: GROWTHS(3) = [0.05_R8P, 0.25_R8P, 1.0_R8P] !! `PALFA`.
      INTEGER, PARAMETER :: N_EXPECTED(3) = [16, 4, 2] !! Waiting times 15, 4 and 1, up to an even number of steps.
      INTEGER :: n !! Steps with a length.
      INTEGER :: k
      REAL(KIND=R8P) :: step

      CALL time_configure(1.5_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL do_steps(1, 1.5_R8P, 'first step is TMAX')
      CALL do_failing_step(7)
      CALL assert_same(UZNEXT, 1.5_R8P/128, 'halved seven times')

      ! 6 steps, because the sixth ends at a multiple of the next length; then 5, 5, 5, ... as the grid allows
      n = 1
      step = 1.5_R8P/128
      DO
         CALL do_step()
         IF (UZNEXT > step) THEN
            CALL assert_same(UZNEXT, 2.0_R8P*step, 'the step doubles')
            CALL assert_true(n >= 5 .AND. n <= 6, 'number of steps before it doubles')
            step = UZNEXT
            n = 0
         END IF
         CALL assert_same(UZNEXT, step, 'the step does not get shorter')
         CALL assert_true(is_multiple(UZNOW - 1.5_R8P, step), 'the step ends at a multiple of its length')
         n = n + 1
         IF (step >= 1.5_R8P) EXIT
      END DO
      CALL assert_true(is_multiple(UZNOW, 1.5_R8P), 'full step on its grid')

      ! waiting time for other values of PALFA, from a level where the grid does not matter
      DO k = 1, 3
         CALL time_configure(2.0_R8P, GROWTHS(k), 5.0_R8P, .FALSE.)
         CALL time_start_at(0.0_R8P)
         CALL do_failing_step(10)
         step = UZNEXT
         n = 1
         DO
            CALL do_step()
            IF (UZNEXT > step) EXIT
            n = n + 1
         END DO
         CALL assert_equal_integer(n, N_EXPECTED(k), 'steps before the first doubling')
      END DO

      CALL start_again()
      CALL do_failing_step(2)
      CALL do_steps(100, 0.5_R8P, 'no growth without PALFA')
   END SUBROUTINE test_growth

   !> Whether `time` is a multiple of `step`, exactly.
   LOGICAL FUNCTION is_multiple(time, step)
      REAL(KIND=R8P), INTENT(IN) :: time, step

      is_multiple = ABS(time/step - ANINT(time/step)) <= 0.0_R8P
   END FUNCTION is_multiple

   !> The step is the longest one below the limit of the soft start, up to NSTEP = 102.
   SUBROUTINE test_soft_start()
      INTEGER, PARAMETER :: N_STEPS(6) = [8, 24, 24, 23, 23, 1] !! Steps of TMAX/32, TMAX/16, ..., TMAX.
      INTEGER :: i, k, n
      REAL(KIND=R8P) :: limit

      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .TRUE.)
      i = 0
      DO k = 1, 6
         DO n = 1, N_STEPS(k)
            CALL assert_equal_integer(NSTEP, i, 'number of steps before the step')
            CALL do_step()
            limit = 2.0_R8P*0.05_R8P*1.03_R8P**i
            IF (i <= 102) CALL assert_same(step_soft_start, limit, 'soft start limit')
            CALL assert_true(UZNEXT <= limit, 'step below the limit')
            CALL assert_same(UZNEXT, 2.0_R8P/2**(6 - k), 'step in the soft start')
            i = i + 1
         END DO
      END DO
      CALL do_steps(1, 2.0_R8P, 'no soft start limit after step 102')
   END SUBROUTINE test_soft_start

   !> With possible melt the step is at most 0.5 h.
   SUBROUTINE test_melt()
      CALL time_configure(1.5_R8P, 1.0_R8P, 5.0_R8P, .FALSE.)
      CALL do_step(is_melt_possible=.TRUE.)
      CALL assert_same(UZNEXT, 0.375_R8P, 'step with melt')
      CALL do_steps(1, 0.375_R8P, 'the longer step is not on its grid')
      CALL do_steps(1, 0.75_R8P, 'step after the melt')
      CALL do_steps(1, 1.5_R8P, 'back at TMAX')

      CALL time_configure(0.25_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_at(0.0_R8P)
      CALL do_step(is_melt_possible=.TRUE.)
      CALL assert_same(UZNEXT, 0.25_R8P, 'TMAX below the melt limit')
   END SUBROUTINE test_melt

   !> The step is the longest one that keeps the limit of the caller, also in the middle of a block.
   SUBROUTINE test_step_limit()
      REAL(KIND=R8P), PARAMETER :: LIMITS(6) = [2.0_R8P, 1.999_R8P, 1.0_R8P, 0.999_R8P, 0.4995_R8P, 0.01665_R8P] !! (h)
      REAL(KIND=R8P), PARAMETER :: STEPS(6) = [2.0_R8P, 1.0_R8P, 1.0_R8P, 0.5_R8P, 0.25_R8P, 0.015625_R8P] !! (h)
      INTEGER :: i

      DO i = 1, SIZE(LIMITS)
         CALL time_configure(2.0_R8P, 1.0_R8P, 5.0_R8P, .FALSE.)
         CALL time_start_at(0.0_R8P)
         CALL do_step(step_limit=LIMITS(i))
         CALL assert_same(UZNEXT, STEPS(i), 'step with a limit')
      END DO

      ! the limit begins at 1 h and ends at 1.5 h: the step grows again on its grid, and the block ends at 2 h
      CALL time_configure(2.0_R8P, 1.0_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_at(0.0_R8P)
      CALL do_step(step_limit=1.0_R8P)
      CALL do_step(step_limit=0.3_R8P)
      CALL assert_same(UZNEXT, 0.25_R8P, 'limit in the middle of a block')
      CALL do_step(step_limit=0.3_R8P)
      CALL assert_same(UZNOW, 1.5_R8P, 'end of the limit')
      CALL do_step()
      CALL assert_same(UZNEXT, 0.5_R8P, 'one level longer')
      CALL assert_same(UZNOW, 2.0_R8P, 'end of the block')
      CALL do_steps(1, 1.0_R8P, 'the next level needs another step')
      CALL do_step(is_melt_possible=.TRUE., step_limit=0.9_R8P)
      CALL assert_same(UZNEXT, 0.5_R8P, 'the shorter one of two limits counts')
      CALL do_step(step_limit=HUGE(1.0_R8P))
      CALL assert_same(UZNOW, 4.0_R8P, 'no limit')

   END SUBROUTINE test_step_limit

   !> All ends of the old blocks remain if `TMAX` is divided by a whole number, also in hotstart mode 2.
   SUBROUTINE test_reduced_tmax()
      REAL(KIND=R8P), PARAMETER :: LONGEST(4) = [0.29_R8P, 0.9_R8P, 1.0_R8P/3.0_R8P, 2.0_R8P] !! `TMAX` (h).
      REAL(KIND=R8P), PARAMETER :: STARTS(2) = [0.0_R8P, 24.35_R8P] !! Start of the run (h).
      INTEGER, PARAMETER :: PARTS(3) = [2, 3, 60]
      REAL(KIND=R8P) :: old_end !! End of a block without the reduction (h).
      INTEGER :: i, j, k, n

      DO i = 1, SIZE(LONGEST)
         DO j = 1, SIZE(PARTS)
            DO k = 1, SIZE(STARTS)
               CALL time_configure(LONGEST(i), 0.15_R8P, 5.0_R8P, .FALSE.)
               CALL time_start_at(STARTS(k))
               CALL time_limit_longest_step(3.0_R8P)
               CALL assert_same(TMAX, LONGEST(i), 'a longer limit changes nothing')
               CALL time_limit_longest_step(LONGEST(i)/PARTS(j))
               DO n = INT(STARTS(k)/LONGEST(i)) + 1, INT(STARTS(k)/LONGEST(i)) + 12
                  old_end = ANINT(n*LONGEST(i)*1.0E9_R8P)/1.0E9_R8P
                  DO WHILE (UZNOW < old_end)
                     CALL time_start_step(.FALSE., step_soft_start)
                     CALL assert_true(UZNEXT <= LONGEST(i)/PARTS(j)*(1.0_R8P + 1.0E-6_R8P), 'step with the reduced TMAX')
                     CALL finish_step()
                  END DO
                  CALL assert_same(UZNOW, old_end, 'the end of the old block remains')
               END DO
            END DO
         END DO
      END DO

   END SUBROUTINE test_reduced_tmax

   !> Times that are the end of a block.
   SUBROUTINE test_multiples()

      CALL time_configure(0.29_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL assert_true(time_is_multiple(29.0_R8P), '100 x 0.29 h')
      CALL assert_true(time_is_multiple(0.0_R8P), 'start of the run')
      CALL assert_true(.NOT. time_is_multiple(24.0_R8P), '24 h with 0.29 h')
      CALL time_configure(0.9_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL assert_true(time_is_multiple(9.0_R8P), '9 h with 0.9 h')
      CALL assert_true(.NOT. time_is_multiple(24.0_R8P), '24 h with 0.9 h')
      CALL time_configure(1.0_R8P/3.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL assert_true(time_is_multiple(24.0_R8P), '24 h with 1/3 h')
      CALL assert_true(.NOT. time_is_multiple(24.5_R8P), '24.5 h with 1/3 h')
      CALL time_configure(0.333_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL assert_true(.NOT. time_is_multiple(24.0_R8P), '24 h with 0.333 h')
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL assert_true(time_is_multiple(24.0_R8P), '24 h with 2 h')
      CALL assert_true(.NOT. time_is_multiple(1.0_R8P), '1 h with 2 h')

   END SUBROUTINE test_multiples

   !> A shorter step for the rain. The next step may be longer only after the waiting time, but a step
   !> that the rain keeps short does not start it again.
   SUBROUTINE test_shorten()
      INTEGER :: i

      CALL time_configure(2.0_R8P, 0.25_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_step(.FALSE., step_soft_start)
      CALL assert_same(step_end, 2.0_R8P, 'end of the full step')
      CALL time_shorten_step()
      CALL time_shorten_step()
      CALL time_shorten_step()
      CALL assert_same(UZNEXT, 0.25_R8P, 'three levels shorter')
      CALL assert_same(step_end, 0.25_R8P, 'end of the short step')
      CALL finish_step()
      CALL do_steps(3, 0.25_R8P, 'waiting time of four steps')

      ! the step could double now, but the rain does not allow it
      DO i = 1, 4
         CALL time_start_step(.FALSE., step_soft_start)
         IF (UZNEXT > 0.25_R8P) CALL time_shorten_step()
         CALL assert_same(UZNEXT, 0.25_R8P, 'kept short by the rain')
         CALL finish_step()
      END DO
      CALL do_steps(4, 0.5_R8P, 'doubles as soon as the rain allows it')
      CALL do_steps(1, 1.0_R8P, 'next level')
   END SUBROUTINE test_shorten

   !> Fixes the step and moves the clock.
   SUBROUTINE finish_step()
      CALL time_commit_step()
      CALL time_report_value(STEP_LEVEL_CHANGE, level_change)
      CALL time_advance_et()
      CALL time_advance()
      CALL time_finish_oc()
   END SUBROUTINE finish_step

   !> Block ends are exact, also for a TMAX without an exact multiple. The last block is shorter.
   SUBROUTINE test_blocks()
      INTEGER :: i

      CALL time_set_window(100.0_R8P, 142.0_R8P)
      CALL time_configure(0.29_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      DO i = 1, 100
         IF (MOD(i, 7) == 0) CALL do_failing_step(2)
         DO
            CALL do_step()
            IF (UZNOW >= 0.29_R8P*i - 1.0E-9_R8P) EXIT
         END DO
         CALL assert_true(ABS(UZNOW - 0.29_R8P*i) < 1.0E-12_R8P, 'every multiple of TMAX is reached')
      END DO
      CALL assert_same(UZNOW, 29.0_R8P, '100 times 0.29')
      CALL assert_equal_integer(INT(UZNOW), 29, 'whole hour')

      DO WHILE (.NOT. time_run_is_complete())
         CALL do_step()
      END DO
      CALL assert_same(UZNOW, 42.0_R8P, 'end of the run')
      CALL assert_same(TIMEUZ, 42.0_R8P, 'end of the run, TIMEUZ')

      ! 144 * 0.29 = 41.76; the block of 0.24 h is shorter, and its steps too
      CALL time_configure(0.29_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_at(41.47_R8P)
      CALL do_steps(1, 41.76_R8P - 41.47_R8P, 'last full block')
      CALL do_step()
      CALL assert_same(UZNOW, 42.0_R8P, 'one step in the last block')

      ! a rest of 0.0002 h does not get a block of its own
      CALL time_set_window(0.0_R8P, 4.0002_R8P)
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_at(2.0_R8P)
      CALL do_step()
      CALL assert_same(UZNOW, 4.0002_R8P, 'slightly longer last block')
      CALL assert_true(time_run_is_complete(), 'run complete')
   END SUBROUTINE test_blocks

   !> Dates give whole hours, although the difference of two hour counts is not exact.
   SUBROUTINE test_dates()
      REAL(KIND=R8P), PARAMETER :: OFFSET = 0.0000028_R8P !! Part of the hour count in `hour_from_date` (h).
      REAL(KIND=R8P), PARAMETER :: START_1964 = 130056.0_R8P + OFFSET !! 1964-11-01 (h).
      REAL(KIND=R8P), PARAMETER :: START_1979 = 260784.0_R8P + OFFSET !! 1979-10-01 (h).

      ! the end of the run would be before the whole hour, and its last output would be missing
      CALL time_set_window(START_1964, 131520.0_R8P + OFFSET)
      CALL assert_true(TTH - TIH < 1464.0_R8P, 'the difference is below the whole hour')
      CALL time_configure(1.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      DO WHILE (.NOT. time_run_is_complete())
         CALL do_step()
      END DO
      CALL assert_same(UZNOW, 1464.0_R8P, 'end of the run at the whole hour')

      ! the date would be after the end of the step at this hour
      CALL time_set_window(START_1979, 262248.0_R8P + OFFSET)
      CALL assert_true(262152.0_R8P + OFFSET - TIH > 1368.0_R8P, 'the difference is above the whole hour')
      CALL assert_same(time_since_start(262152.0_R8P + OFFSET), 1368.0_R8P, 'time of a date')
      CALL assert_same(time_since_start(TIH + 5.0_R8P/60.0_R8P), 0.083333333_R8P, 'time of a date with minutes')
   END SUBROUTINE test_dates

   !> A half step that is undone before each step changes neither the clock nor the later steps.
   SUBROUTINE test_undo()
      REAL(KIND=R8P), PARAMETER :: EXPECTED(9) = [0.5_R8P, 0.5_R8P, 0.5_R8P, 0.5_R8P, 1.0_R8P, 1.0_R8P, 1.0_R8P, 1.0_R8P, 2.0_R8P]
      REAL(KIND=R8P) :: time
      INTEGER :: i

      CALL time_configure(2.0_R8P, 0.25_R8P, 5.0_R8P, .FALSE.)
      time = 0.0_R8P
      DO i = 1, SIZE(EXPECTED)
         CALL time_start_step(i == 1, step_soft_start) ! melt limits the first step
         CALL time_commit_step()

         CALL time_restart_step(1)
         CALL assert_same(UZNEXT, 0.5_R8P*EXPECTED(i), 'half step')
         CALL assert_same(DTUZ, 1800.0_R8P*EXPECTED(i), 'half step in seconds')
         CALL time_advance_et()
         CALL time_advance()
         CALL time_finish_oc()
         CALL assert_same(UZNOW, time + 0.5_R8P*EXPECTED(i), 'end of the half step')
         CALL time_report_failure('test', 0)
         CALL time_restart_step(-1)
         CALL assert_true(.NOT. time_step_has_failed(), 'the failure is undone')

         CALL assert_same(UZNOW, time, 'UZNOW is back')
         CALL assert_same(OCNOW, time, 'OCNOW is back')
         CALL assert_same(TIMEUZ, time, 'TIMEUZ is back')
         CALL assert_same(UZNEXT, EXPECTED(i), 'full step')
         CALL assert_equal_integer(NSTEP, i, 'number of the step')
         CALL time_report_value(STEP_LEVEL_CHANGE, level_change)
         CALL time_advance_et()
         CALL time_advance()
         CALL time_finish_oc()
         time = time + EXPECTED(i)
         CALL assert_same(UZNOW, time, 'end of the step')
      END DO
   END SUBROUTINE test_undo

   !> Low values allow the step to double without the waiting time, but not shortly after a repeat.
   SUBROUTINE test_doubling()
      REAL(KIND=R8P), PARAMETER :: LIMITS(4) = [1.0E-6_R8P, 7.0_R8P, 0.5_R8P, 0.05_R8P]
      INTEGER(KIND=I_P), PARAMETER :: KINDS(4) = [STEP_DEPTH_CREATED, STEP_ITERATIONS, STEP_CHANNEL_FLOW, STEP_LEVEL_CHANGE]
      INTEGER :: k, n

      ! melt gives steps of 0.5 h without a repeat; they fill half a block of 2 h
      DO k = 1, 4
         DO n = 0, 1 ! value at the limit, value above it
            CALL time_configure(2.0_R8P, 0.05_R8P, 5.0_R8P, .FALSE.)
            CALL time_start_at(0.0_R8P)
            level_change = 0.0_R8P
            CALL do_step(is_melt_possible=.TRUE.)
            CALL time_start_step(.TRUE., step_soft_start)
            CALL time_commit_step()
            CALL time_report_value(KINDS(k), LIMITS(k)*(1.0_R8P + 0.01_R8P*n))
            CALL time_advance_et()
            CALL time_advance()
            CALL time_finish_oc()
            CALL do_step()
            CALL assert_same(UZNEXT, MERGE(1.0_R8P, 0.5_R8P, n == 0), 'doubling at the limit of a value')
         END DO
      END DO

      ! waiting time of four steps after a repeat, then one level per step as the grid allows
      CALL time_configure(2.0_R8P, 0.25_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_at(0.0_R8P)
      CALL do_failing_step(4)
      CALL do_steps(3, 0.125_R8P, 'waiting time after a repeat')
      CALL do_steps(2, 0.25_R8P, 'first doubling')
      CALL do_steps(2, 0.5_R8P, 'second doubling')
      CALL do_steps(1, 2.0_R8P/2, 'third doubling')

      ! without growth in the settings, low values have no effect
      CALL time_configure(2.0_R8P, 0.0_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_at(0.0_R8P)
      CALL do_step(is_melt_possible=.TRUE.)
      CALL do_steps(9, 0.5_R8P, 'no growth without PALFA')
   END SUBROUTINE test_doubling

   !> A failed step goes back to its start, with half the length. The next one waits before it doubles.
   SUBROUTINE test_repeats()
      CALL time_configure(2.0_R8P, 0.25_R8P, 5.0_R8P, .FALSE.)
      CALL do_steps(1, 2.0_R8P, 'first step')
      CALL time_start_step(.FALSE., step_soft_start)
      CALL time_commit_step()
      CALL time_report_value(STEP_LEVEL_CHANGE, 0.3_R8P)
      CALL time_report_value(STEP_LEVEL_CHANGE, 0.1_R8P)
      CALL assert_same(time_step_value(STEP_LEVEL_CHANGE), 0.3_R8P, 'the largest value counts')
      CALL time_advance_et()
      CALL time_advance()
      CALL time_finish_oc()
      CALL assert_true(.NOT. time_step_has_failed(), 'no failure yet')
      CALL time_report_failure('test', 0)
      CALL assert_true(time_step_has_failed(), 'failure')
      CALL time_reject_step()

      CALL assert_true(.NOT. time_step_has_failed(), 'the repeat starts without a failure')
      CALL assert_same(time_step_value(STEP_LEVEL_CHANGE), 0.0_R8P, 'the repeat starts without values')
      CALL assert_same(UZNOW, 2.0_R8P, 'UZNOW is back')
      CALL assert_same(TIMEUZ, 2.0_R8P, 'TIMEUZ is back')
      CALL assert_same(OCNOW, 2.0_R8P, 'OCNOW is back')
      CALL assert_same(UZNEXT, 1.0_R8P, 'half the length')
      CALL assert_same(DTUZ, 3600.0_R8P, 'half the length in seconds')
      CALL assert_same(step_end, 3.0_R8P, 'end of the step')
      CALL assert_equal_integer(NSTEP, 2, 'the number of the step does not change')
      CALL assert_equal_integer(n_repeats, 1, 'number of repeats')
      CALL time_advance_et()
      CALL time_advance()
      CALL time_finish_oc()
      CALL do_steps(3, 1.0_R8P, 'waiting time of four steps')
      CALL do_steps(1, 2.0_R8P, 'full step again')
   END SUBROUTINE test_repeats

   !> Start of a run with steps of 2 h that do not grow.
   SUBROUTINE start_again()
      CALL time_configure(2.0_R8P, 0.0_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_at(0.0_R8P)
   END SUBROUTINE start_again

   !> A restart from an old file continues the clock and the step without a soft start. A later start changes
   !> only the clock. In both cases the first block ends at the next multiple of TMAX.
   SUBROUTINE test_hotstart()
      CALL time_configure(2.0_R8P, 1.0_R8P, 5.0_R8P, .TRUE.)
      CALL time_restore(240.5_R8P, 1.0_R8P)
      CALL assert_same(UZNOW, 240.5_R8P, 'UZNOW')
      CALL assert_same(OCNOW, 240.5_R8P, 'OCNOW')
      CALL assert_same(TIMEUZ, 240.5_R8P, 'TIMEUZ')
      CALL assert_true(.NOT. BSOFT, 'soft start is off')
      CALL do_steps(2, 0.75_R8P, 'level of the last step in a block of 1.5 h')
      CALL assert_same(UZNOW, 242.0_R8P, 'next multiple of TMAX')
      CALL do_steps(2, 1.0_R8P, 'not more than twice the step before the block')
      CALL do_steps(1, 2.0_R8P, 'full step')

      ! a new run that starts later keeps the soft start and the first step
      CALL time_configure(2.0_R8P, 0.5_R8P, 5.0_R8P, .TRUE.)
      CALL time_start_at(48.0_R8P)
      CALL assert_same(UZNOW, 48.0_R8P, 'UZNOW of a later start')
      CALL assert_same(OCNOW, 48.0_R8P, 'OCNOW of a later start')
      CALL assert_same(TIMEUZ, 48.0_R8P, 'TIMEUZ of a later start')
      CALL assert_same(first_time, 48.0_R8P, 'start of the run')
      CALL assert_same(UZNEXT, 2.0_R8P, 'first step')
      CALL assert_true(BSOFT, 'soft start stays on')
   END SUBROUTINE test_hotstart

   !> A restart within a block takes the same steps as the run that wrote the file.
   SUBROUTINE test_restart()
      INTEGER, PARAMETER :: N_AFTER = 60 !! Steps after the dump.
      INTEGER(KIND=I_P), PARAMETER :: UNIT_DUMP = 77
      REAL(KIND=R8P) :: times(N_AFTER), dump_time, dump_step
      INTEGER :: i
      TYPE(state_store) :: store

      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL do_step()
      CALL do_failing_step(5)
      DO i = 1, 8
         CALL do_step()
      END DO
      CALL assert_true(.NOT. is_multiple(UZNOW, 2.0_R8P), 'dump within a block')

      dump_time = UZNOW
      dump_step = UZNEXT
      OPEN (UNIT=UNIT_DUMP, FILE='time_control_restart.txt', STATUS='REPLACE')
      CALL store%start_write(UNIT_DUMP, UZNOW, UZNEXT, 1)
      CALL clock_state(store)
      CALL store%finish_write()
      CLOSE (UNIT_DUMP)

      DO i = 1, N_AFTER
         CALL do_step()
         times(i) = UZNOW
      END DO

      CALL read_dump(dump_time, dump_step)
      DO i = 1, N_AFTER
         CALL do_step()
         CALL assert_same(UZNOW, times(i), 'step after the restart')
      END DO

      ! with another TMAX the block does not fit, so a new one starts
      CALL time_configure(1.5_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL read_dump(dump_time, dump_step)
      DO WHILE (UZNOW < 3.0_R8P)
         CALL do_step()
      END DO
      CALL assert_same(UZNOW, 3.0_R8P, 'next multiple of the new TMAX')
   END SUBROUTINE test_restart

   !> Continues at the dump of [[test_restart]].
   SUBROUTINE read_dump(time, step)
      REAL(KIND=R8P), INTENT(IN) :: time, step
      INTEGER(KIND=I_P), PARAMETER :: UNIT_DUMP = 77
      TYPE(state_store) :: store

      OPEN (UNIT=UNIT_DUMP, FILE='time_control_restart.txt', STATUS='OLD', ACTION='READ', ACCESS='STREAM', FORM='FORMATTED')
      CALL store%scan(UNIT_DUMP)
      CALL store%start_read(1)
      CALL time_restore(time, step)
      CALL clock_state(store)
      CALL store%finish_read()
      CLOSE (UNIT_DUMP)
   END SUBROUTINE read_dump

   !> Clock, derived values and end of the run.
   SUBROUTINE test_clock()
      CALL time_set_window(100.0_R8P, 104.0_R8P)
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_step(.FALSE., step_soft_start)
      CALL time_commit_step()
      CALL assert_same(DTUZ, 7200.0_R8P, 'step in seconds')
      CALL assert_same(OCNEXT, UZNEXT, 'step of the channel flow')
      CALL time_advance_et()
      CALL assert_same(TIMEUZ, 2.0_R8P, 'TIMEUZ moves first')
      CALL assert_same(UZNOW, 0.0_R8P, 'UZNOW does not move with it')
      CALL time_advance()
      CALL assert_same(OCNOW, 0.0_R8P, 'OCNOW does not move with UZNOW')
      CALL time_finish_oc()
      CALL assert_same(OCNOW, 2.0_R8P, 'OCNOW')
      CALL assert_true(.NOT. time_run_is_complete(), 'run not complete')
      CALL do_step()
      CALL assert_true(time_run_is_complete(), 'run complete')
   END SUBROUTINE test_clock

   !> Unusual values of PALFA are accepted with a warning, usual ones without.
   SUBROUTINE test_warnings()
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL assert_equal_integer(count_warnings(), 0, 'usual values')
      CALL time_configure(2.0_R8P, 0.0_R8P, 5.0_R8P, .FALSE.)
      CALL assert_equal_integer(count_warnings(), 1, 'PALFA = 0')
      CALL time_configure(2.0_R8P, 1.0_R8P, 5.0_R8P, .FALSE.)
      CALL assert_equal_integer(count_warnings(), 2, 'PALFA = 1')
      CALL time_configure(1.0E-3_R8P, 0.999_R8P, 1.0E-3_R8P, .FALSE.)
      CALL assert_equal_integer(count_warnings(), 2, 'small but valid values')
   END SUBROUTINE test_warnings

   !> Number of warnings 1072 in the log so far.
   INTEGER FUNCTION count_warnings() RESULT(n)
      CHARACTER(LEN=200) :: line
      INTEGER :: ios

      n = 0
      REWIND (FID_logfile)
      DO
         READ (FID_logfile, '(A)', IOSTAT=ios) line
         IF (ios /= 0) EXIT
         IF (INDEX(line, 'WARNING 1072') > 0) n = n + 1
      END DO
      BACKSPACE (FID_logfile)
   END FUNCTION count_warnings

   !> Must stop with 1071.
   SUBROUTINE stop_late_limit()
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_step(.FALSE., step_soft_start)
      CALL time_commit_step()
      CALL time_shorten_step()
   END SUBROUTINE stop_late_limit

   !> Must stop with 1071.
   SUBROUTINE stop_commit_twice()
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL do_step()
      CALL time_commit_step()
   END SUBROUTINE stop_commit_twice

   !> Must stop with 1073, when the step is 2 h/2**12.
   SUBROUTINE stop_no_solution()
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL do_failing_step(12)
      CALL assert_same(UZNEXT, 2.0_R8P/2**12, 'last length that is allowed')
      CALL time_report_failure('no solution', 17)
      CALL time_reject_step()
   END SUBROUTINE stop_no_solution

   !> Must stop with 1025.
   SUBROUTINE stop_invalid_step()
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_step(.FALSE., step_soft_start)
      DO WHILE (time_step_is_valid())
         CALL time_shorten_step()
      END DO
      CALL assert_same(UZNEXT, 2.0_R8P/2**16, 'first step that is too short')
      CALL time_commit_step()
   END SUBROUTINE stop_invalid_step

END PROGRAM test_time_control
