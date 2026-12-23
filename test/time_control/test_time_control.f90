!> Tests the rules for the length of the time step and the simulation clock in
!> [[mod_time_control]]. The module keeps its state, so each case runs in its own
!> process: the case is the command-line argument. See `test/README.md`.
PROGRAM test_time_control

   USE MOD_PARAMETERS, ONLY: R8P
   USE mod_error, ONLY: RAISE_ERROR, ERRLVL_warn, FID_logfile
   USE mod_time_control
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   REAL(KIND=R8P), PARAMETER :: NO_RAIN(1) = [0.0_R8P]
   REAL(KIND=R8P), PARAMETER :: FAR = 1.0E6_R8P !! End of a rain record that never ends (h).

   CHARACTER(LEN=32) :: case_name
   REAL(KIND=R8P) :: step_soft_start

   CALL GET_COMMAND_ARGUMENT(1, case_name)
   OPEN (UNIT=FID_logfile, FILE='time_control_'//TRIM(case_name)//'.log', STATUS='REPLACE')

   SELECT CASE (case_name)
   CASE ('growth')
      CALL test_growth()
   CASE ('soft_start')
      CALL test_soft_start()
   CASE ('melt')
      CALL test_melt()
   CASE ('rain_current')
      CALL test_rain_current()
   CASE ('rain_record')
      CALL test_rain_record()
   CASE ('requests')
      CALL test_requests()
   CASE ('floor')
      CALL test_floor()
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

   !> After a cut, the step grows by 1 + PALFA per step, up to TMAX.
   SUBROUTINE test_growth()
      REAL(KIND=R8P) :: expected
      INTEGER :: i

      CALL time_configure(1.5_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL assert_same(UZNEXT, 1.5_R8P, 'first estimate is TMAX')
      CALL do_step()
      CALL assert_same(UZNEXT, 1.5_R8P, 'no growth beyond TMAX')

      CALL time_request_reduction(100.0_R8P)
      CALL do_step()
      expected = 1.5_R8P/100.0_R8P
      CALL assert_same(UZNEXT, expected, 'cut by 100')
      DO i = 1, 60
         CALL do_step()
         expected = MIN(expected*(1.0_R8P + 0.15_R8P), 1.5_R8P)
         CALL assert_same(UZNEXT, expected, 'growth by 1 + PALFA')
      END DO
      CALL assert_same(UZNEXT, 1.5_R8P, 'back at TMAX')
   END SUBROUTINE test_growth

   !> The soft start limit holds up to NSTEP = 102.
   SUBROUTINE test_soft_start()
      INTEGER :: i
      REAL(KIND=R8P) :: limit

      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .TRUE.)
      DO i = 0, 102
         CALL assert_equal_integer(NSTEP, i, 'number of steps before the step')
         limit = 2.0_R8P*0.05_R8P*1.03_R8P**i
         CALL do_step()
         CALL assert_same(step_soft_start, limit, 'soft start limit')
         CALL assert_same(UZNEXT, MIN(limit, 2.0_R8P), 'step in the soft start')
      END DO
      CALL do_step()
      CALL assert_same(step_soft_start, 2.0_R8P, 'no soft start limit after step 102')
   END SUBROUTINE test_soft_start

   !> With possible melt the step is at most 0.5 h, also for the next steps to grow from.
   SUBROUTINE test_melt()
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL do_step(is_melt_possible=.TRUE.)
      CALL assert_same(UZNEXT, 0.5_R8P, 'step with melt')
      CALL do_step()
      CALL assert_same(UZNEXT, 0.5_R8P*(1.0_R8P + 0.15_R8P), 'step after the melt')

      CALL time_configure(0.25_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL do_step(is_melt_possible=.TRUE.)
      CALL assert_same(UZNEXT, 0.25_R8P, 'TMAX below the melt limit')
   END SUBROUTINE test_melt

   !> The current record alone reaches PMAX: the station with the highest rate decides.
   SUBROUTINE test_rain_current()
      REAL(KIND=R8P) :: depth(2)
      LOGICAL :: is_limited

      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_step(.FALSE., step_soft_start)
      CALL time_limit_rain_current(FAR, [1.0_R8P, 2.0_R8P], depth, is_limited)
      CALL assert_true(.NOT. is_limited, 'rain below PMAX')
      CALL assert_same(UZNEXT, 2.0_R8P, 'step not limited')
      CALL assert_same(depth(2), 4.0_R8P, 'depth of station 2')
      CALL time_limit_rain_current(FAR, [10.0_R8P, 20.0_R8P], depth, is_limited)
      CALL assert_true(is_limited, 'rain above PMAX')
      CALL assert_same(UZNEXT, 0.25_R8P, 'step to PMAX of station 2')
      CALL assert_same(depth(1), 2.5_R8P, 'depth of station 1')
      CALL assert_same(depth(2), 5.0_R8P, 'depth of station 2 is PMAX')
      CALL time_commit_step()

      ! the record ends before the step does
      CALL time_restore(10.0_R8P, 2.0_R8P)
      CALL time_start_step(.FALSE., step_soft_start)
      CALL time_limit_rain_current(10.5_R8P, [2.0_R8P, 0.0_R8P], depth, is_limited)
      CALL assert_same(depth(1), 1.0_R8P, 'depth up to the end of the record')
      CALL assert_same(UZNEXT, 2.0_R8P, 'step goes on after the record')
   END SUBROUTINE test_rain_current

   !> PMAX is reached in a further record.
   SUBROUTINE test_rain_record()
      REAL(KIND=R8P) :: depth(1)
      LOGICAL :: is_limited

      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_step(.FALSE., step_soft_start)
      CALL time_limit_rain_current(0.5_R8P, [2.0_R8P], depth, is_limited)
      CALL assert_same(depth(1), 1.0_R8P, 'first record')
      CALL time_limit_rain_record(0.5_R8P, 1.0_R8P, [4.0_R8P], depth, is_limited)
      CALL assert_true(.NOT. is_limited, 'second record below PMAX')
      CALL assert_same(depth(1), 3.0_R8P, 'second record')
      CALL time_limit_rain_record(1.0_R8P, 1.5_R8P, [8.0_R8P], depth, is_limited)
      CALL assert_true(is_limited, 'third record reaches PMAX')
      CALL assert_same(UZNEXT, 1.25_R8P, 'step to PMAX')
      CALL assert_same(depth(1), 5.0_R8P, 'depth is PMAX')
   END SUBROUTINE test_rain_record

   !> The largest request counts, in any order, and messages do not cancel it.
   SUBROUTINE test_requests()
      CALL time_configure(2.0_R8P, 0.0_R8P, 5.0_R8P, .FALSE.)
      CALL time_request_reduction(100.0_R8P)
      CALL time_request_reduction(10.0_R8P)
      CALL do_step()
      CALL assert_same(UZNEXT, 0.02_R8P, 'order 100, 10')

      CALL time_configure(2.0_R8P, 0.0_R8P, 5.0_R8P, .FALSE.)
      CALL time_request_reduction(10.0_R8P)
      CALL time_request_reduction(100.0_R8P)
      CALL do_step()
      CALL assert_same(UZNEXT, 0.02_R8P, 'order 10, 100')
      CALL do_step()
      CALL assert_same(UZNEXT, 0.02_R8P, 'a request is used once')

      CALL time_configure(2.0_R8P, 0.0_R8P, 5.0_R8P, .FALSE.)
      CALL time_request_reduction(100.0_R8P)
      CALL RAISE_ERROR(ERRLVL_warn, 1072, FID_logfile, 0, 0, 'An unrelated warning.', UZNOW)
      CALL do_step()
      CALL assert_same(UZNEXT, 0.02_R8P, 'request survives a message')

      ! a message alone does not cut the step
      CALL time_configure(2.0_R8P, 0.0_R8P, 5.0_R8P, .FALSE.)
      CALL RAISE_ERROR(ERRLVL_warn, 1060, FID_logfile, 0, 0, 'OC flow criteria could not be met', UZNOW)
      CALL do_step()
      CALL assert_same(UZNEXT, 2.0_R8P, 'message without a request')
   END SUBROUTINE test_requests

   !> A cut goes down to 0.0003 h, and never lengthens a step that is shorter.
   SUBROUTINE test_floor()
      CALL time_configure(2.0_R8P, 0.0_R8P, 5.0_R8P, .FALSE.)
      CALL time_restore(0.0_R8P, 0.001_R8P)
      CALL time_request_reduction(100.0_R8P)
      CALL do_step()
      CALL assert_same(UZNEXT, 0.0003_R8P, 'floor of a cut')

      CALL time_restore(0.0_R8P, 0.0002_R8P)
      CALL time_request_reduction(10.0_R8P)
      CALL do_step()
      CALL assert_same(UZNEXT, 0.0002_R8P, 'step below the floor is not lengthened')
   END SUBROUTINE test_floor

   !> A restart continues the clock and the step without a soft start. A later start changes only the clock.
   SUBROUTINE test_hotstart()
      CALL time_configure(2.0_R8P, 0.5_R8P, 5.0_R8P, .TRUE.)
      CALL time_restore(240.0_R8P, 1.0_R8P)
      CALL assert_same(UZNOW, 240.0_R8P, 'UZNOW')
      CALL assert_same(OCNOW, 240.0_R8P, 'OCNOW')
      CALL assert_same(TIMEUZ, 240.0_R8P, 'TIMEUZ')
      CALL assert_true(.NOT. BSOFT, 'soft start is off')
      CALL do_step()
      CALL assert_same(UZNEXT, 1.5_R8P, 'step grows from the last one')
      CALL assert_same(UZNOW, 241.5_R8P, 'time after the step')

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
      REAL(KIND=R8P) :: depth(1)
      LOGICAL :: is_limited

      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_step(.FALSE., step_soft_start)
      CALL time_commit_step()
      CALL time_limit_rain_current(FAR, [100.0_R8P], depth, is_limited)
   END SUBROUTINE stop_late_limit

   !> Must stop with 1071.
   SUBROUTINE stop_commit_twice()
      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL do_step()
      CALL time_commit_step()
   END SUBROUTINE stop_commit_twice

   !> Must stop with 1025.
   SUBROUTINE stop_invalid_step()
      REAL(KIND=R8P) :: depth(1)
      LOGICAL :: is_limited

      CALL time_configure(2.0_R8P, 0.15_R8P, 5.0_R8P, .FALSE.)
      CALL time_start_step(.FALSE., step_soft_start)
      CALL time_limit_rain_current(FAR, NO_RAIN + 1.0E9_R8P, depth, is_limited)
      CALL assert_true(.NOT. time_step_is_valid(), 'step too short')
      CALL time_commit_step()
   END SUBROUTINE stop_invalid_step

END PROGRAM test_time_control
