!> Tests the tables with two axes, [[mod_table2d]]. The argument is the folder with the tables of the sample.
!> See `test/README.md`.
PROGRAM test_table2d

   USE mod_parameters, ONLY: I_P, R8P
   USE mod_table2d, ONLY: table2d, ORDER_FREE, ORDER_RISING, ORDER_STRICT, TABLE_INSIDE, TABLE_BELOW, TABLE_ABOVE
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CHARACTER(LEN=*), PARAMETER :: LF = NEW_LINE('A'), CR = ACHAR(13)
   CHARACTER(LEN=*), PARAMETER :: FN = 'table2d_test.txt'
   !> Unequal intervals, all cells rise, and the increases get larger in both directions.
   CHARACTER(LEN=*), PARAMETER :: SAMPLE = '# comment'//LF//'#'//LF//'3 4'//LF//'  10 11 13 14'//LF// &
      '1  0 1 2 4'//LF//'2  0 2 5 8'//LF//'5  0 4 9 14'//LF
   CHARACTER(LEN=512) :: folder

   CALL GET_COMMAND_ARGUMENT(1, folder)
   CALL test_inside()
   CALL test_outside()
   CALL test_slopes()
   CALL test_equal_rows()
   CALL test_falling_outside()
   CALL test_limits()
   CALL test_layout()
   CALL test_wrong_files()
   CALL test_order()
   CALL test_sample_tables()
   CALL finish_tests()

CONTAINS

   !> Writes a file as it is, without adding the end of a line.
   SUBROUTINE write_file(content)
      CHARACTER(LEN=*), INTENT(IN) :: content

      INTEGER(KIND=I_P) :: unit

      OPEN (NEWUNIT=unit, FILE=FN, STATUS='REPLACE', ACCESS='STREAM', FORM='UNFORMATTED')
      WRITE (unit) content
      CLOSE (unit)

   END SUBROUTINE write_file

   !> A table without errors.
   FUNCTION new_table(content) RESULT(table)
      CHARACTER(LEN=*), INTENT(IN) :: content
      TYPE(table2d) :: table

      CHARACTER(LEN=:), ALLOCATABLE :: errors

      CALL write_file(content)
      CALL table%read(FN, errors)
      CALL assert_true(errors == '', 'a correct table', errors)

   END FUNCTION new_table

   SUBROUTINE check_value(table, x, y, expected, status_expected, name)
      TYPE(table2d), INTENT(IN) :: table
      REAL(KIND=R8P), INTENT(IN) :: x, y, expected
      INTEGER(KIND=I_P), INTENT(IN) :: status_expected
      CHARACTER(LEN=*), INTENT(IN) :: name

      REAL(KIND=R8P) :: value, slope_x, slope_y
      INTEGER(KIND=I_P) :: status
      CHARACTER(LEN=80) :: detail

      CALL table%evaluate(x, y, value, slope_x, slope_y, status)
      WRITE (detail, '(A,G0,A,G0)') 'expected ', expected, ', actual ', value
      CALL assert_true(ABS(value - expected) < 1.0E-12_R8P, name, detail)
      CALL assert_equal_integer(status, status_expected, name//': status')

   END SUBROUTINE check_value

   SUBROUTINE test_inside()
      TYPE(table2d) :: table

      table = new_table(SAMPLE)
      CALL check_value(table, 10.0_R8P, 1.0_R8P, 0.0_R8P, TABLE_INSIDE, 'first node')
      CALL check_value(table, 13.0_R8P, 2.0_R8P, 5.0_R8P, TABLE_INSIDE, 'inner node')
      CALL check_value(table, 14.0_R8P, 5.0_R8P, 14.0_R8P, TABLE_INSIDE, 'last node')
      CALL check_value(table, 14.0_R8P, 1.0_R8P, 4.0_R8P, TABLE_INSIDE, 'last node of the first row')
      CALL check_value(table, 12.0_R8P, 2.0_R8P, 3.5_R8P, TABLE_INSIDE, 'between two columns')
      CALL check_value(table, 13.0_R8P, 1.5_R8P, 3.5_R8P, TABLE_INSIDE, 'between two rows')
      CALL check_value(table, 12.0_R8P, 3.5_R8P, 5.0_R8P, TABLE_INSIDE, 'middle of a cell')

   END SUBROUTINE test_inside

   SUBROUTINE test_outside()
      TYPE(table2d) :: table

      table = new_table(SAMPLE)
      CALL check_value(table, 9.9_R8P, 2.0_R8P, 0.0_R8P, TABLE_BELOW, 'below the first column')
      CALL check_value(table, 9.9_R8P, 9.0_R8P, 0.0_R8P, TABLE_BELOW, 'below the first column, above the last row')
      CALL check_value(table, 13.0_R8P, 0.5_R8P, 2.0_R8P, TABLE_BELOW, 'below the first row')
      CALL check_value(table, 16.0_R8P, 2.0_R8P, 14.0_R8P, TABLE_ABOVE, 'above the last column')
      CALL check_value(table, 16.0_R8P, 0.5_R8P, 8.0_R8P, TABLE_ABOVE, 'above the last column, below the first row')
      CALL check_value(table, 13.0_R8P, 8.0_R8P, 13.0_R8P, TABLE_ABOVE, 'above the last row')
      ! the increases are 5 per column and 6 per 3 rows
      CALL check_value(table, 16.0_R8P, 8.0_R8P, 30.0_R8P, TABLE_ABOVE, 'above both')

   END SUBROUTINE test_outside

   !> Both slopes agree with differences, in all cells and outside.
   SUBROUTINE test_slopes()
      REAL(KIND=R8P), PARAMETER :: H = 1.0E-4_R8P
      REAL(KIND=R8P), PARAMETER :: X(5) = [10.5_R8P, 12.2_R8P, 13.9_R8P, 14.7_R8P, 20.0_R8P]
      REAL(KIND=R8P), PARAMETER :: Y(5) = [0.3_R8P, 1.4_R8P, 3.1_R8P, 5.8_R8P, 9.0_R8P]
      TYPE(table2d) :: table
      REAL(KIND=R8P) :: value, slope_x, slope_y, dummy(2), before, after
      INTEGER(KIND=I_P) :: i, j, status
      CHARACTER(LEN=80) :: place

      table = new_table(SAMPLE)
      DO i = 1, SIZE(Y)
         DO j = 1, SIZE(X)
            WRITE (place, '(2(A,F0.1))') 'slope at x = ', X(j), ', y = ', Y(i)
            CALL table%evaluate(X(j), Y(i), value, slope_x, slope_y, status)
            CALL table%evaluate(X(j) - H, Y(i), before, dummy(1), dummy(2), status)
            CALL table%evaluate(X(j) + H, Y(i), after, dummy(1), dummy(2), status)
            CALL assert_true(ABS((after - before)/(2.0_R8P*H) - slope_x) < 1.0E-8_R8P, 'x '//place)
            CALL table%evaluate(X(j), Y(i) - H, before, dummy(1), dummy(2), status)
            CALL table%evaluate(X(j), Y(i) + H, after, dummy(1), dummy(2), status)
            CALL assert_true(ABS((after - before)/(2.0_R8P*H) - slope_y) < 1.0E-8_R8P, 'y '//place)
         END DO
      END DO

      CALL table%evaluate(9.0_R8P, 3.0_R8P, value, slope_x, slope_y, status)
      CALL assert_true(ABS(slope_x) + ABS(slope_y) <= 0.0_R8P, 'no slopes below the first column')
      CALL table%evaluate(12.0_R8P, 0.5_R8P, value, slope_x, slope_y, status)
      CALL assert_true(ABS(slope_x - 0.5_R8P) < 1.0E-12_R8P .AND. ABS(slope_y) <= 0.0_R8P, 'slopes below the first row')

      ! the value is continuous over all borders
      DO i = 1, SIZE(Y)
         CALL check_continuous(table, 11.0_R8P, Y(i))
         CALL check_continuous(table, 14.0_R8P, Y(i))
      END DO
      DO j = 1, SIZE(X)
         CALL check_continuous(table, X(j), 1.0_R8P)
         CALL check_continuous(table, X(j), 2.0_R8P)
         CALL check_continuous(table, X(j), 5.0_R8P)
      END DO

   END SUBROUTINE test_slopes

   !> No jump around a point, in any direction.
   SUBROUTINE check_continuous(table, x, y)
      TYPE(table2d), INTENT(IN) :: table
      REAL(KIND=R8P), INTENT(IN) :: x, y

      REAL(KIND=R8P), PARAMETER :: H = 1.0E-9_R8P
      REAL(KIND=R8P) :: low, high, slopes(2)
      INTEGER(KIND=I_P) :: status

      CALL table%evaluate(x - H, y - H, low, slopes(1), slopes(2), status)
      CALL table%evaluate(x + H, y + H, high, slopes(1), slopes(2), status)
      CALL assert_true(ABS(high - low) < 1.0E-6_R8P, 'continuous over a border')

   END SUBROUTINE check_continuous

   !> With equal rows, the lookup is the linear interpolation along the row.
   SUBROUTINE test_equal_rows()
      TYPE(table2d) :: table
      REAL(KIND=R8P) :: value, slope_x, slope_y
      INTEGER(KIND=I_P) :: status, i

      table = new_table('2 2'//LF//'100 101'//LF//'90 0 3'//LF//'95 0 3'//LF)
      DO i = 0, 12
         CALL table%evaluate(100.25_R8P, 88.0_R8P + i, value, slope_x, slope_y, status)
         CALL assert_true(ABS(value - 0.75_R8P) < 1.0E-12_R8P .AND. ABS(slope_x - 3.0_R8P) < 1.0E-12_R8P .AND. &
                          ABS(slope_y) < 1.0E-12_R8P, 'equal rows')
      END DO
      CALL assert_true(.NOT. table%falls_outside(), 'equal rows never fall outside')

   END SUBROUTINE test_equal_rows

   !> All cells rise, but the increase along the row gets smaller down the column. So the value falls above the end.
   SUBROUTINE test_falling_outside()
      TYPE(table2d) :: table
      REAL(KIND=R8P) :: upper, lower, slopes(2)
      INTEGER(KIND=I_P) :: status

      table = new_table('2 2'//LF//'0 1'//LF//'0 0 10'//LF//'1 8 11'//LF)
      CALL assert_true(table%falls_outside(), 'can fall outside')
      CALL table%evaluate(5.0_R8P, 0.0_R8P, upper, slopes(1), slopes(2), status)
      CALL table%evaluate(5.0_R8P, 1.0_R8P, lower, slopes(1), slopes(2), status)
      CALL assert_true(lower < upper, 'falls outside')
      ! above both, the increases are added; the bilinear formula would give -9 at (3, 3)
      CALL check_value(table, 3.0_R8P, 3.0_R8P, 19.0_R8P, TABLE_ABOVE, 'above both, falling increases')

      table = new_table(SAMPLE)
      CALL assert_true(.NOT. table%falls_outside(), 'cannot fall outside')
      ! the smaller increase is in a cell that does not touch the end
      table = new_table('3 3'//LF//'0 1 2'//LF//'0 0 5 5'//LF//'1 0 4 6'//LF//'2 0 4 7'//LF)
      CALL assert_true(.NOT. table%falls_outside(), 'only the cells at the end count')

   END SUBROUTINE test_falling_outside

   SUBROUTINE test_limits()
      TYPE(table2d) :: table

      table = new_table(SAMPLE)
      CALL assert_true(table%starts_at_zero(), 'first column is 0')
      CALL assert_true(ABS(table%first_row() - 1.0_R8P) <= 0.0_R8P, 'first row title')
      CALL assert_true(ABS(table%first_column() - 10.0_R8P) <= 0.0_R8P, 'first column header')
      table = new_table('2 2'//LF//'100 101'//LF//'90 0 3'//LF//'95 0.001 3'//LF)
      CALL assert_true(.NOT. table%starts_at_zero(), 'first column is not 0')

   END SUBROUTINE test_limits

   !> Different ways to write the same table.
   SUBROUTINE test_layout()
      TYPE(table2d) :: table
      INTEGER(KIND=I_P) :: i
      CHARACTER(LEN=:), ALLOCATABLE :: headers, cells

      table = new_table('2 2'//CR//LF//'100 101 '//CR//LF//'90 0 3'//CR//LF//'95 0 3'//CR//LF)
      CALL check_value(table, 100.5_R8P, 92.0_R8P, 1.5_R8P, TABLE_INSIDE, 'end of the lines from Windows')
      table = new_table('2 2'//LF//'100 101'//LF//'90 0 3'//LF//'95 0 3')
      CALL check_value(table, 100.5_R8P, 95.0_R8P, 1.5_R8P, TABLE_INSIDE, 'no end of the last line')
      table = new_table('2 2'//LF//'100 101'//LF//'90 0 3'//LF//'95 0 3'//LF//LF//'  '//LF)
      CALL check_value(table, 100.5_R8P, 95.0_R8P, 1.5_R8P, TABLE_INSIDE, 'empty lines at the end')

      ! 2000 columns, lines of 20 000 characters
      headers = ''
      cells = ''
      DO i = 1, 2000
         headers = headers//padded(REAL(i, R8P))
         cells = cells//padded(2.0_R8P*REAL(i - 1, R8P))
      END DO
      table = new_table('2 2000'//LF//headers//LF//'0 '//cells//LF//'1 '//cells//LF)
      CALL check_value(table, 1500.5_R8P, 0.5_R8P, 2999.0_R8P, TABLE_INSIDE, 'long lines')

   END SUBROUTINE test_layout

   !> A number in 10 characters.
   FUNCTION padded(value) RESULT(text)
      REAL(KIND=R8P), INTENT(IN) :: value
      CHARACTER(LEN=10) :: text

      WRITE (text, '(F10.3)') value

   END FUNCTION padded

   SUBROUTINE refuse(content, message, name)
      CHARACTER(LEN=*), INTENT(IN) :: content, message, name

      TYPE(table2d) :: table
      CHARACTER(LEN=:), ALLOCATABLE :: errors

      CALL write_file(content)
      CALL table%read(FN, errors)
      CALL assert_true(INDEX(errors, message) > 0, name, 'errors: '//errors)

   END SUBROUTINE refuse

   SUBROUTINE test_wrong_files()
      CHARACTER(LEN=*), PARAMETER :: START = '2 2'//LF//'100 101'//LF
      TYPE(table2d) :: table
      CHARACTER(LEN=:), ALLOCATABLE :: errors

      CALL table%read('no_such_table.txt', errors)
      CALL assert_true(INDEX(errors, 'cannot be opened') > 0, 'missing file', errors)
      CALL refuse('', 'the file has no table', 'empty file')
      CALL refuse('# only a comment'//LF, 'the file has no table', 'only comments')
      CALL refuse('2'//LF, 'line 1: 1 values instead of 2', 'one size')
      CALL refuse('1 2'//LF//'100 101'//LF//'90 0 3'//LF, 'at least two rows and two columns', 'one row')
      CALL refuse('2 1'//LF, 'at least two rows and two columns', 'one column')
      CALL refuse('2.5 2'//LF, 'whole numbers', 'size is not a whole number')
      CALL refuse('2 2'//LF, 'column headers is missing', 'no headers')
      CALL refuse('2 2'//LF//'100 101 102'//LF//'90 0 3'//LF//'95 0 3'//LF, 'line 2: 3 values instead of 2', 'too many headers')
      CALL refuse(START//'90 0 3'//LF, '2 rows are announced, but the file has only 1', 'too few rows')
      CALL refuse(START//'90 0'//LF//'95 0 3'//LF, 'line 3: 2 values instead of 3', 'too few values')
      CALL refuse(START//'90 0 3 4'//LF//'95 0 3'//LF, 'line 3: 4 values instead of 3', 'too many values')
      CALL refuse(START//'90 0 3'//LF//'95 0 3'//LF//'97 0 3'//LF, 'line 5: text after the last row', 'too many rows')
      CALL refuse(START//'90'//ACHAR(9)//'0 3'//LF//'95 0 3'//LF, 'line 3: a tab is not permitted', 'tab')
      CALL refuse(START//'90 0 3,5'//LF//'95 0 3'//LF, 'line 3: "3,5" is not a number', 'comma')
      CALL refuse(START//'90 0 x'//LF//'95 0 3'//LF, 'line 3: "x" is not a number', 'text')
      CALL refuse(START//'90 0 3'//LF//'# comment'//LF//'95 0 3'//LF, 'line 4: ', 'comment between the rows')

      ! all wrong lines are reported at once
      CALL write_file(START//'90 0 x'//LF//'95 0'//LF)
      CALL table%read(FN, errors)
      CALL assert_true(INDEX(errors, 'line 3') > 0 .AND. INDEX(errors, 'line 4') > 0, 'two errors in one run', errors)

      ! a table can be read again after an error
      CALL write_file(SAMPLE)
      CALL table%read(FN, errors)
      CALL assert_true(errors == '', 'read again', errors)

   END SUBROUTINE test_wrong_files

   !> All nine combinations of the two order settings, for four tables. Each number is that of the violations.
   SUBROUTINE test_order()
      CHARACTER(LEN=*), PARAMETER :: HEAD = '2 2'//LF//'0 1'//LF
      TYPE(table2d) :: table
      CHARACTER(LEN=:), ALLOCATABLE :: errors

      ! rows: along the row 'free', 'rising', 'strict'; columns: the same down the column
      CALL check_orders(HEAD//'0 0 1'//LF//'1 2 3'//LF, RESHAPE([0, 0, 0, 0, 0, 0, 0, 0, 0], [3, 3]), 'rising')
      CALL check_orders(HEAD//'0 1 1'//LF//'1 1 1'//LF, RESHAPE([0, 0, 2, 0, 0, 2, 2, 2, 4], [3, 3]), 'equal')
      CALL check_orders(HEAD//'0 5 4'//LF//'1 6 5'//LF, RESHAPE([0, 2, 2, 0, 2, 2, 0, 2, 2], [3, 3]), 'falls along the row')
      CALL check_orders(HEAD//'0 0 5'//LF//'1 0 4'//LF, RESHAPE([0, 0, 0, 1, 1, 1, 2, 2, 2], [3, 3]), 'falls down the column')

      ! the axes, and the text of a message
      table = new_table('3 2'//LF//'1 1'//LF//'5 0 2'//LF//'4 0 4'//LF//'6 0 3'//LF)
      CALL table%check(ORDER_RISING, ORDER_RISING, errors)
      CALL assert_true(errors == 'column headers, column 2: 1.00000 -> 1.00000'//LF// &
                       'row titles, row 2: 5.00000 -> 4.00000'//LF// &
                       'down the column, row 3 column 2: 4.00000 -> 3.00000'//LF, 'messages', errors)

   END SUBROUTINE test_order

   !> Checks a table with all nine combinations of the two order settings.
   SUBROUTINE check_orders(content, n_expected, name)
      CHARACTER(LEN=*), INTENT(IN) :: content, name
      INTEGER(KIND=I_P), INTENT(IN) :: n_expected(3, 3) !! (along the row, down the column)

      INTEGER(KIND=I_P), PARAMETER :: ORDERS(3) = [ORDER_FREE, ORDER_RISING, ORDER_STRICT]
      TYPE(table2d) :: table
      CHARACTER(LEN=:), ALLOCATABLE :: errors
      INTEGER(KIND=I_P) :: i, j

      table = new_table(content)
      DO j = 1, 3
         DO i = 1, 3
            CALL table%check(ORDERS(i), ORDERS(j), errors)
            CALL assert_equal_integer(count_lines(errors), n_expected(i, j), 'order: '//name)
         END DO
      END DO

   END SUBROUTINE check_orders

   PURE INTEGER(KIND=I_P) FUNCTION count_lines(text) RESULT(n)
      CHARACTER(LEN=*), INTENT(IN) :: text

      INTEGER(KIND=I_P) :: i

      n = 0
      DO i = 1, LEN(text)
         IF (text(i:i) == LF) n = n + 1
      END DO

   END FUNCTION count_lines

   !> The tables of the sample are read, have the order of ZQ tables, and give the values in their files.
   SUBROUTINE test_sample_tables()
      CHARACTER(LEN=*), PARAMETER :: NAMES(8) = [CHARACTER(LEN=24) :: 'crummock_from_96.00.txt', 'crummock_from_98.10.txt', &
         'crummock_from_98.50.txt', 'crummock_from_98.56.txt', 'loweswater_open.txt', 'loweswater_closed.txt', &
         'buttermere_open.txt', 'buttermere_closed.txt']
      TYPE(table2d) :: table
      CHARACTER(LEN=:), ALLOCATABLE :: errors
      INTEGER(KIND=I_P) :: i

      DO i = 1, SIZE(NAMES)
         CALL table%read(TRIM(folder)//'/'//TRIM(NAMES(i)), errors)
         CALL assert_true(errors == '', NAMES(i), errors)
         IF (errors /= '') CYCLE
         CALL table%check(ORDER_RISING, ORDER_RISING, errors)
         CALL assert_true(errors == '', TRIM(NAMES(i))//': order', errors)
         CALL assert_true(table%starts_at_zero(), TRIM(NAMES(i))//': starts at 0')
         CALL assert_true(.NOT. table%falls_outside(), TRIM(NAMES(i))//': never falls')
      END DO
      CALL table%read(TRIM(folder)//'/loweswater_open.txt', errors)
      CALL check_value(table, 120.95_R8P, 119.0_R8P, 2.0_R8P, TABLE_BELOW, 'Loweswater, 0.05 m above the crest')

   END SUBROUTINE test_sample_tables

END PROGRAM test_table2d
