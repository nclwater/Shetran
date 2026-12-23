!> Tests the readers of boundary series and the interpolation in vegetation
!> tables in [[utilsmod]], in particular at the end of a series or table. See
!> `test/README.md`.
PROGRAM test_input_series

   USE MOD_PARAMETERS, ONLY: R8P
   USE SGLOBAL, ONLY: MARKER999
   USE UTILSMOD, ONLY: FINPUT, HINPUT, HOUR_FROM_DATE, TERPO1, TIME_TOLERANCE
   USE shetran_test_support, ONLY: assert_close_real, assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   REAL(KIND=R8P) :: run_start !! Start of the run (hours since the reference date).

   run_start = HOUR_FROM_DATE(1980, 1, 1, 0, 0)

   CALL test_table_uneven()
   CALL test_table_jump()
   CALL test_table_after_last_row()
   CALL test_table_one_row()
   CALL test_table_other_types_unchanged()

   CALL test_flux_average()
   CALL test_flux_overshoot()
   CALL test_flux_rounded_run_end()
   CALL test_flux_too_short()
   CALL test_head_interpolation()
   CALL test_head_overshoot()
   CALL test_head_too_short()

   CALL finish_tests()

CONTAINS

   !> Interpolates in the table with rows at day 0, 10, 12 and 100, and relative
   !> values 1, 2, 4 and 0. The constant parameter is 10.
   SUBROUTINE interpolate(time, cursor, val)
      REAL(KIND=R8P), INTENT(IN)  :: time !! Time (hours).
      INTEGER, INTENT(INOUT)      :: cursor !! Position in the table.
      REAL(KIND=R8P), INTENT(OUT) :: val !! Interpolated value.

      REAL(KIND=R8P) :: current(1)
      REAL(KIND=R8P), PARAMETER :: times(1, 4) = RESHAPE([0.0_R8P, 10.0_R8P, 12.0_R8P, 100.0_R8P], [1, 4])
      REAL(KIND=R8P), PARAMETER :: values(1, 4) = RESHAPE([1.0_R8P, 2.0_R8P, 4.0_R8P, 0.0_R8P], [1, 4])
      INTEGER :: cursors(1)

      cursors = cursor
      current = -1.0_R8P
      CALL TERPO1(current, time, values, times, [4], cursors, [10.0_R8P], 1, 1)
      cursor = cursors(1)
      val = current(1)
   END SUBROUTINE interpolate

   !> Rows with different distances, passed one after the other.
   SUBROUTINE test_table_uneven()
      INTEGER        :: cursor
      REAL(KIND=R8P) :: val

      cursor = 1
      CALL interpolate(0.0_R8P, cursor, val)
      CALL assert_close_real(REAL(val), 10.0, 1.0E-6, 'table: first row')
      CALL interpolate(120.0_R8P, cursor, val)
      CALL assert_close_real(REAL(val), 15.0, 1.0E-6, 'table: first interval')
      CALL assert_equal_integer(cursor, 1, 'table: position in the first interval')
      CALL interpolate(240.0_R8P, cursor, val)
      CALL assert_close_real(REAL(val), 20.0, 1.0E-6, 'table: exactly at a row')
      CALL assert_equal_integer(cursor, 2, 'table: position exactly at a row')
      CALL interpolate(264.0_R8P, cursor, val)
      CALL assert_close_real(REAL(val), 30.0, 1.0E-6, 'table: short interval')
      CALL interpolate(1344.0_R8P, cursor, val)
      CALL assert_close_real(REAL(val), 20.0, 1.0E-6, 'table: long interval')
      CALL assert_equal_integer(cursor, 3, 'table: position in the last interval')
   END SUBROUTINE test_table_uneven

   !> One step passes several rows. The length of the first interval must not
   !> decide how many rows are passed.
   SUBROUTINE test_table_jump()
      INTEGER        :: cursor
      REAL(KIND=R8P) :: val

      cursor = 1
      CALL interpolate(1344.0_R8P, cursor, val)
      CALL assert_equal_integer(cursor, 3, 'table: position after a jump over two rows')
      CALL assert_close_real(REAL(val), 20.0, 1.0E-6, 'table: value after a jump over two rows')
   END SUBROUTINE test_table_jump

   !> The last value holds from the last row on.
   SUBROUTINE test_table_after_last_row()
      INTEGER        :: cursor, cursors(1)
      REAL(KIND=R8P) :: current(1)
      REAL(KIND=R8P) :: val

      cursor = 3
      CALL interpolate(2400.0_R8P, cursor, val)
      CALL assert_close_real(REAL(val), 0.0, 1.0E-6, 'table: at the last row')

      cursors = 1
      CALL TERPO1(current, 100.0_R8P, RESHAPE([1.0_R8P, 3.0_R8P], [1, 2]), RESHAPE([0.0_R8P, 1.0_R8P], [1, 2]), &
         [2], cursors, [10.0_R8P], 1, 1)
      CALL assert_close_real(REAL(current(1)), 30.0, 1.0E-6, 'table: after the last row')
   END SUBROUTINE test_table_after_last_row

   !> A table with one row is constant.
   SUBROUTINE test_table_one_row()
      REAL(KIND=R8P) :: current(1)
      INTEGER        :: cursors(1)

      cursors = 1
      CALL TERPO1(current, 0.0_R8P, RESHAPE([0.5_R8P], [1, 1]), RESHAPE([0.0_R8P], [1, 1]), [1], cursors, [10.0_R8P], 1, 1)
      CALL assert_close_real(REAL(current(1)), 5.0, 1.0E-6, 'table with one row: at the row')
      CALL TERPO1(current, 50.0_R8P, RESHAPE([0.5_R8P], [1, 1]), RESHAPE([0.0_R8P], [1, 1]), [1], cursors, [10.0_R8P], 1, 1)
      CALL assert_close_real(REAL(current(1)), 5.0, 1.0E-6, 'table with one row: after the row')
      CALL assert_equal_integer(cursors(1), 1, 'table with one row: position')
   END SUBROUTINE test_table_one_row

   !> Only the requested vegetation type is updated, with its own row count.
   SUBROUTINE test_table_other_types_unchanged()
      REAL(KIND=R8P) :: current(2), times(2, 3), values(2, 3)
      INTEGER        :: cursors(2)

      times(1, :) = [0.0_R8P, 1.0_R8P, 2.0_R8P]
      values(1, :) = [1.0_R8P, 1.0_R8P, 1.0_R8P]
      times(2, :) = [0.0_R8P, 1.0_R8P, -999.0_R8P]   ! third row not used
      values(2, :) = [1.0_R8P, 2.0_R8P, -999.0_R8P]
      current = 7.0_R8P
      cursors = 1
      CALL TERPO1(current, 60.0_R8P, values, times, [3, 2], cursors, [10.0_R8P, 10.0_R8P], 2, 2)
      CALL assert_close_real(REAL(current(1)), 7.0, 1.0E-6, 'two types: first type unchanged')
      CALL assert_equal_integer(cursors(1), 1, 'two types: position of the first type unchanged')
      CALL assert_close_real(REAL(current(2)), 20.0, 1.0E-6, 'two types: last value of the second type')
   END SUBROUTINE test_table_other_types_unchanged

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
