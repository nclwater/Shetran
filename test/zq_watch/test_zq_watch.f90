!> Unit test for [[mod_zq_watch]]: when a gate that goes back and forth is reported.
PROGRAM test_zq_watch

   USE mod_parameters, ONLY: I_P, R8P
   USE mod_zq_watch, ONLY: zq_watch, SERIES_TO_REPORT, CHECKS_BETWEEN
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CALL assert_equal_integer(SERIES_TO_REPORT, 10, 'reversals that are reported')
   CALL assert_equal_integer(CHECKS_BETWEEN, 2, 'checks between two changes')

   ! each case: change of the opening at each check
   ! the first change is no reversal, so 10 changes have 9 reversals
   CALL check_series([1, -1, 1, -1, 1, -1, 1, -1, 1, -1], 9, 0, 'nine reversals')
   CALL check_series([1, -1, 1, -1, 1, -1, 1, -1, 1, -1, 1], 10, 11, 'ten reversals')
   CALL check_series([1, -1, 1, -1, 1, -1, 1, -1, 1, -1, 1, -1, 1, -1, 1], 14, 11, 'reported only once')
   CALL check_series([1, 0, -1, 0, 1, 0, -1, 0, 1, 0, -1, 0, 1, 0, -1, 0, 1, 0, -1, 0, 1], 10, 21, 'each change 2 checks later')
   CALL check_series([1, 0, 0, -1, 0, 0, 1, 0, 0, -1, 0, 0, 1, 0, 0, -1, 0, 0, 1, 0, 0, -1, 0, 0, 1, 0, 0, -1, 0, 0, 1], 0, 0, &
                     'each change 3 checks later')
   CALL check_series([1, -1, 1, -1, 1, -1, 0, 0, 1, -1, 1, -1, 1, -1, 1], 6, 0, 'a pause of 3 checks ends the series')
   CALL check_series([1, -1, 1, -1, 1, -1, 0, 1, -1, 1, -1, 1], 10, 12, 'a pause of 2 checks does not')
   CALL check_series([1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1], 0, 0, 'steady opening through several states')
   CALL check_series([1, -1, 1, -1, 1, 1, -1, 1, -1, 1, -1, 1], 6, 0, 'a second change in the same direction ends the series')
   CALL check_series([0, 0, 0, 0], 0, 0, 'no change')

   CALL test_moving_time()
   CALL finish_tests()

CONTAINS

   !> Counts the changes, and compares the longest series and the check with the warning (0: none).
   SUBROUTINE check_series(changes, longest, reported_at, name)
      INTEGER(KIND=I_P), INTENT(IN) :: changes(:)
      INTEGER(KIND=I_P), INTENT(IN) :: longest
      INTEGER(KIND=I_P), INTENT(IN) :: reported_at
      CHARACTER(LEN=*), INTENT(IN) :: name

      TYPE(zq_watch) :: watch
      REAL(KIND=R8P) :: goal
      INTEGER(KIND=I_P) :: i, n_reports, found_at
      LOGICAL :: must_report

      goal = 5.0_R8P
      n_reports = 0
      found_at = 0
      DO i = 1, SIZE(changes)
         CALL watch%note_check(goal, goal + changes(i), must_report)
         goal = goal + changes(i)
         IF (.NOT. must_report) CYCLE
         n_reports = n_reports + 1
         found_at = i
      END DO
      CALL assert_equal_integer(watch%longest_series, longest, 'longest series: '//name)
      CALL assert_equal_integer(found_at, reported_at, 'check with the warning: '//name)
      CALL assert_equal_integer(n_reports, MERGE(1, 0, reported_at > 0), 'number of warnings: '//name)
      CALL assert_equal_integer(watch%n_changes, COUNT(changes /= 0), 'changes: '//name)

   END SUBROUTINE check_series

   !> The time of the movement, not that of the steps.
   SUBROUTINE test_moving_time()
      TYPE(zq_watch) :: watch

      CALL watch%note_step(0.0_R8P, 0.5_R8P, 1800.0_R8P)
      CALL watch%note_step(0.5_R8P, 0.5_R8P, 1800.0_R8P)
      CALL watch%note_step(0.5_R8P, 0.2_R8P, 1800.0_R8P)
      CALL assert_true(ABS(watch%moving_s - 1440.0_R8P) < 1.0E-9_R8P, 'time of the movements')
      CALL assert_true(watch%n_changes == 0, 'a step is no check')

   END SUBROUTINE test_moving_time

END PROGRAM test_zq_watch
