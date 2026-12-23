!> Tests the interpolation in vegetation tables in [[utilsmod]], in particular at the
!> end of a table. See `test/README.md`.
PROGRAM test_input_series

   USE MOD_PARAMETERS, ONLY: R8P
   USE UTILSMOD, ONLY: TERPO1
   USE shetran_test_support, ONLY: assert_close_real, assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CALL test_table_uneven()
   CALL test_table_jump()
   CALL test_table_after_last_row()
   CALL test_table_one_row()
   CALL test_table_other_types_unchanged()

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

END PROGRAM test_input_series
