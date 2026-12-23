!> Tests the rules for the length of the time step and the simulation clock in
!> [[mod_time_control]]. The module keeps its state, so each case runs in its own
!> process: the case is the command-line argument. See `test/README.md`.
PROGRAM test_time_control

   USE MOD_PARAMETERS, ONLY: R8P, I_P
   USE mod_error, ONLY: RAISE_ERROR, ERRLVL_warn, FID_logfile
   USE mod_time_control
   USE mod_state_store, ONLY: state_store
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   REAL(KIND=R8P), PARAMETER :: RUN_END = 1.0E5_R8P !! Length of the run, if it does not matter (h).

   CHARACTER(LEN=32) :: case_name
   REAL(KIND=R8P) :: step_soft_start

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
   CASE ('restart')
      CALL test_restart()
   CASE ('requests')
      CALL test_requests()
   CASE ('floor')
      CALL test_floor()
   CASE ('undo')
      CALL test_undo()
   CASE ('hotstart')
      CALL test_hotstart()
   CASE ('clock')
      CALL test_clock()
   CASE ('warnings')
      CALL test_warnings()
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
   SUBROUTINE do_step(is_melt_possible)
      LOGICAL, INTENT(IN), OPTIONAL :: is_melt_possible
      LOGICAL :: is_melt

      is_melt = .FALSE.
      IF (PRESENT(is_melt_possible)) is_melt = is_melt_possible
      CALL time_start_step(is_melt, step_soft_start)
      CALL time_commit_step()
      CALL time_advance_et()
      CALL time_advance()
      CALL time_finish_oc()
   END SUBROUTINE do_step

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
      CALL time_request_reduction(100.0_R8P)
      CALL do_steps(1, 1.5_R8P/128, 'cut to at most 1/100')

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
         CALL time_request_reduction(1.0E3_R8P)
         CALL do_step()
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
      CALL time_request_reduction(4.0_R8P)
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
         IF (MOD(i, 7) == 0) CALL time_request_reduction(3.0_R8P)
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
         CALL time_request_reduction(100.0_R8P)
         CALL time_restart_step(-1)

         CALL assert_same(UZNOW, time, 'UZNOW is back')
         CALL assert_same(OCNOW, time, 'OCNOW is back')
         CALL assert_same(TIMEUZ, time, 'TIMEUZ is back')
         CALL assert_same(UZNEXT, EXPECTED(i), 'full step')
         CALL assert_equal_integer(NSTEP, i, 'number of the step')
         CALL time_advance_et()
         CALL time_advance()
         CALL time_finish_oc()
         time = time + EXPECTED(i)
         CALL assert_same(UZNOW, time, 'end of the step')
      END DO
   END SUBROUTINE test_undo

   !> The largest request counts, in any order, and messages do not cancel it.
   SUBROUTINE test_requests()
      CALL start_again()
      CALL time_request_reduction(100.0_R8P)
      CALL time_request_reduction(10.0_R8P)
      CALL do_steps(1, 2.0_R8P/128, 'order 100, 10')

      CALL start_again()
      CALL time_request_reduction(10.0_R8P)
      CALL time_request_reduction(100.0_R8P)
      CALL do_steps(2, 2.0_R8P/128, 'order 10, 100; used once')

      CALL start_again()
      CALL time_request_reduction(100.0_R8P)
      CALL RAISE_ERROR(ERRLVL_warn, 1072, FID_logfile, 0, 0, 'An unrelated warning.', UZNOW)
      CALL do_steps(1, 2.0_R8P/128, 'request survives a message')

      ! a message alone does not cut the step
      CALL start_again()
      CALL RAISE_ERROR(ERRLVL_warn, 1060, FID_logfile, 0, 0, 'OC flow criteria could not be met', UZNOW)
      CALL do_steps(1, 2.0_R8P, 'message without a request')
   END SUBROUTINE test_requests

   !> Start of a run with steps of 2 h that do not grow.
   SUBROUTINE start_again()
      CALL time_configure(2.0_R8P, 0.0_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_at(0.0_R8P)
   END SUBROUTINE start_again

   !> A cut does not go below 0.0003 h, and never lengthens a step that is shorter.
   SUBROUTINE test_floor()
      CALL time_configure(2.0_R8P, 0.0_R8P, 5.0_R8P, .FALSE.)
      CALL time_restore(0.0_R8P, 2.0_R8P/2**10)
      CALL time_request_reduction(100.0_R8P)
      CALL do_steps(1, 2.0_R8P/2**12, 'last level above 0.0003 h')

      CALL time_restore(0.0_R8P, 2.0_R8P/2**14)
      CALL time_request_reduction(10.0_R8P)
      CALL do_steps(1, 2.0_R8P/2**14, 'step below the floor is not lengthened')
   END SUBROUTINE test_floor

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
      CALL time_request_reduction(30.0_R8P)
      DO i = 1, 9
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
