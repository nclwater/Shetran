!> Tests the readers of boundary series in [[utilsmod]], in particular at the end
!> of a series. See `test/README.md`.
PROGRAM test_input_series

   USE MOD_PARAMETERS, ONLY: R8P
   USE SGLOBAL, ONLY: MARKER999
   USE UTILSMOD, ONLY: FINPUT, HINPUT, HOUR_FROM_DATE, TIME_TOLERANCE
   USE shetran_test_support, ONLY: assert_close_real, assert_true, finish_tests

   IMPLICIT NONE

   REAL(KIND=R8P) :: run_start !! Start of the run (hours since the reference date).

   run_start = HOUR_FROM_DATE(1980, 1, 1, 0, 0)

   CALL test_flux_average()
   CALL test_flux_overshoot()
   CALL test_flux_rounded_run_end()
   CALL test_flux_too_short()
   CALL test_head_interpolation()
   CALL test_head_overshoot()
   CALL test_head_too_short()

   CALL finish_tests()

CONTAINS

   !> Opens a scratch file with a series of hourly records from 01:00 on; record
   !> *i* has the value *i*.
   FUNCTION open_series(n_records) RESULT(fid)
      INTEGER, INTENT(IN) :: n_records !! Number of records.
      INTEGER             :: fid !! Unit of the file.
      INTEGER             :: i

      OPEN (NEWUNIT=fid, STATUS='SCRATCH', ACTION='READWRITE')
      DO i = 1, n_records
         WRITE (fid, '(5(I0,1X),F0.1)') 1980, 1, 1, i, 0, REAL(i)
      END DO
      REWIND (fid)
   END FUNCTION open_series

   !> The flux is the average of the piecewise constant series over the step.
   SUBROUTINE test_flux_average()
      INTEGER        :: fid
      REAL(KIND=R8P) :: last, next, stored(1), flux(1)

      fid = open_series(5)
      last = 0.0_R8P
      next = 0.0_R8P
      stored = 0.0_R8P
      CALL FINPUT(fid, run_start, 0.0_R8P, 0.5_R8P, 5.0_R8P, last, next, stored, 1, flux)
      CALL assert_close_real(REAL(flux(1)), 1.0, 1.0E-5, 'flux: within the first record')
      CALL FINPUT(fid, run_start, 0.5_R8P, 1.0_R8P, 5.0_R8P, last, next, stored, 1, flux)
      CALL assert_close_real(REAL(flux(1)), 1.5, 1.0E-5, 'flux: half of two records')
      CALL FINPUT(fid, run_start, 1.5_R8P, 2.5_R8P, 5.0_R8P, last, next, stored, 1, flux)
      CALL assert_close_real(REAL(flux(1)), 3.2, 1.0E-5, 'flux: over three records')
      CLOSE (fid)
   END SUBROUTINE test_flux_average

   !> The series reaches the end of the run; the last step ends after it.
   SUBROUTINE test_flux_overshoot()
      INTEGER        :: fid
      REAL(KIND=R8P) :: last, next, stored(1), flux(1)

      fid = open_series(3)
      last = 0.0_R8P
      next = 0.0_R8P
      stored = 0.0_R8P
      CALL FINPUT(fid, run_start, 0.0_R8P, 2.5_R8P, 3.0_R8P, last, next, stored, 1, flux)
      CALL FINPUT(fid, run_start, 2.5_R8P, 2.0_R8P, 3.0_R8P, last, next, stored, 1, flux)
      CALL assert_close_real(REAL(flux(1)), 3.0, 1.0E-5, 'flux: last record holds in the overshoot')
      CALL FINPUT(fid, run_start, 4.5_R8P, 1.0_R8P, 3.0_R8P, last, next, stored, 1, flux)
      CALL assert_close_real(REAL(flux(1)), 3.0, 1.0E-5, 'flux: no further read after the overshoot')
      CLOSE (fid)
   END SUBROUTINE test_flux_overshoot

   !> A run that is longer than the series by less than the tolerance.
   SUBROUTINE test_flux_rounded_run_end()
      INTEGER        :: fid
      REAL(KIND=R8P) :: last, next, stored(1), flux(1)

      fid = open_series(3)
      last = 0.0_R8P
      next = 0.0_R8P
      stored = 0.0_R8P
      CALL FINPUT(fid, run_start, 0.0_R8P, 3.5_R8P, 3.0_R8P + 0.5_R8P*TIME_TOLERANCE, last, next, stored, 1, flux)
      CALL assert_true(next > 3.5_R8P, 'flux: a rounded run end is no missing data')
      CLOSE (fid)
   END SUBROUTINE test_flux_rounded_run_end

   !> The series ends before the run does.
   SUBROUTINE test_flux_too_short()
      INTEGER        :: fid
      REAL(KIND=R8P) :: last, next, stored(1), flux(1)

      fid = open_series(3)
      last = 0.0_R8P
      next = 0.0_R8P
      stored = 0.0_R8P
      CALL FINPUT(fid, run_start, 0.0_R8P, 3.5_R8P, 4.0_R8P, last, next, stored, 1, flux)
      CALL assert_close_real(REAL(next), REAL(MARKER999), 1.0E-6, 'flux: a series that is too short is reported')
      CLOSE (fid)
   END SUBROUTINE test_flux_too_short

   !> The head is interpolated to the middle of the step.
   SUBROUTINE test_head_interpolation()
      INTEGER        :: fid
      REAL(KIND=R8P) :: last, next, stored_last(1), stored_next(1), head(1)

      fid = open_series(5)
      last = 0.0_R8P
      next = 0.0_R8P
      stored_last = 0.0_R8P
      stored_next = 0.0_R8P
      CALL HINPUT(fid, run_start, 0.0_R8P, 1.0_R8P, 5.0_R8P, last, next, stored_last, stored_next, 1, head)
      CALL assert_close_real(REAL(head(1)), 0.5, 1.0E-5, 'head: middle of the first interval')
      CALL HINPUT(fid, run_start, 1.0_R8P, 3.0_R8P, 5.0_R8P, last, next, stored_last, stored_next, 1, head)
      CALL assert_close_real(REAL(head(1)), 2.5, 1.0E-5, 'head: step over several records')
      CLOSE (fid)
   END SUBROUTINE test_head_interpolation

   !> The series reaches the end of the run; the middle of the last step is
   !> after it.
   SUBROUTINE test_head_overshoot()
      INTEGER        :: fid
      REAL(KIND=R8P) :: last, next, stored_last(1), stored_next(1), head(1)

      fid = open_series(3)
      last = 0.0_R8P
      next = 0.0_R8P
      stored_last = 0.0_R8P
      stored_next = 0.0_R8P
      CALL HINPUT(fid, run_start, 0.0_R8P, 2.5_R8P, 3.0_R8P, last, next, stored_last, stored_next, 1, head)
      CALL HINPUT(fid, run_start, 2.5_R8P, 2.0_R8P, 3.0_R8P, last, next, stored_last, stored_next, 1, head)
      CALL assert_close_real(REAL(head(1)), 3.0, 1.0E-5, 'head: last value holds in the overshoot')
      CALL assert_true(next > 4.5_R8P, 'head: no further read after the overshoot')
      CLOSE (fid)
   END SUBROUTINE test_head_overshoot

   !> The series ends before the run does.
   SUBROUTINE test_head_too_short()
      INTEGER        :: fid
      REAL(KIND=R8P) :: last, next, stored_last(1), stored_next(1), head(1)

      fid = open_series(3)
      last = 0.0_R8P
      next = 0.0_R8P
      stored_last = 0.0_R8P
      stored_next = 0.0_R8P
      CALL HINPUT(fid, run_start, 0.0_R8P, 3.5_R8P, 4.0_R8P, last, next, stored_last, stored_next, 1, head)
      CALL assert_close_real(REAL(next), REAL(MARKER999), 1.0E-6, 'head: a series that is too short is reported')
      CLOSE (fid)
   END SUBROUTINE test_head_too_short

END PROGRAM test_input_series
