!> summary: Table with two axes that reads, checks and evaluates itself.
!> author: Sven Berendsen, Southampton University
!>
!> The module does not know what the numbers mean, so any input file with a two-dimensional table can use it.
!>
!> **File.** Comment lines at the top, the numbers of rows and columns, the column headers, and one line per row with
!> its title and its cells. Only blanks separate the values:
!>
!> ```text
!> # any number of comment lines, only at the top
!> 2 3
!>           120.900  121.000  125.000
!>  119.400    0.000    4.000    4.000
!>  120.900    0.000    4.000    4.000
!> ```
!>
!> **Lookup.** Linear in both directions, with the column headers \(x\) and the row titles \(y\):
!>
!> | Position | Value | Status |
!> |:---------|:------|:-------|
!> | \(x\) below the first header | 0, and both slopes 0 | `TABLE_BELOW` |
!> | \(y\) below the first row title | That of the first row, no slope for \(y\) | `TABLE_BELOW` |
!> | Above the last header or row title | The last two entries are continued as a straight line | `TABLE_ABOVE` |
!> | Above both | The two increases are added | `TABLE_ABOVE` |
!> | Otherwise | Bilinear | `TABLE_INSIDE` |
!>
!> Above both ends, the bilinear formula itself would multiply the two increases, which can even give a decrease.
!> The slopes jump at each header and row title; there, the slope of the interval above counts. At the first header
!> and the first row title it is 0.
!>
!> If all cells increase, the value never falls inside of the table. Above its end it can: see `falls_outside`.
!>
!> The routines return errors and never stop the run, so that the caller can report the errors of several tables at
!> once. `errors` has one line per error and is empty if there is none.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-30 | SvB | - | Initial version. |
!> @endhistory
MODULE mod_table2d

   USE mod_parameters, ONLY: I_P, R8P, LENGTH_LINE
   USE mod_strict_number, ONLY: strict_real, strict_integer

   IMPLICIT NONE
   PRIVATE

   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: ORDER_FREE = 0   !! The cells may have any order.
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: ORDER_RISING = 1 !! The cells never fall; equal neighbours are permitted.
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: ORDER_STRICT = 2 !! Each cell is larger than the one before.

   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: TABLE_INSIDE = 0 !! Both arguments are within the axes.
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: TABLE_BELOW = 1  !! An argument is below the start of its axis.
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: TABLE_ABOVE = 2  !! The table was continued above its end.

   CHARACTER(LEN=*), PARAMETER :: TAB = ACHAR(9)              !! Not permitted in a table.
   CHARACTER(LEN=*), PARAMETER :: CARRIAGE_RETURN = ACHAR(13) !! End of a line in a file from Windows.

   !> A table with its axes. The cells are ordered by rows, `cell(column, row)`.
   TYPE, PUBLIC :: table2d
      PRIVATE
      REAL(KIND=R8P), ALLOCATABLE :: row(:)     !! Row titles, strictly increasing.
      REAL(KIND=R8P), ALLOCATABLE :: column(:)  !! Column headers, strictly increasing.
      REAL(KIND=R8P), ALLOCATABLE :: cell(:, :) !! Values, `cell(column, row)`.
   CONTAINS
      PROCEDURE, PUBLIC :: read => table_read !! Reads a file.
      PROCEDURE, PUBLIC :: check => table_check !! Lists all violations of the order.
      PROCEDURE, PUBLIC :: evaluate => table_evaluate !! Value and both slopes.
      PROCEDURE, PUBLIC :: starts_at_zero => table_starts_at_zero !! The whole first column is 0.
      PROCEDURE, PUBLIC :: falls_outside => table_falls_outside !! The value can fall above the end of the table.
      PROCEDURE, PUBLIC :: first_row => table_first_row !! First row title.
      PROCEDURE, PUBLIC :: first_column => table_first_column !! First column header.
   END TYPE table2d

CONTAINS

   !> summary: Reads a table. If there are errors, the table is not usable.
   !>
   !> The number of values is counted in each line. Reading a row with format `*` would continue in the next line
   !> if there are too few.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE table_read(self, filename, errors)
      CLASS(table2d), INTENT(INOUT) :: self !! The table; its old content is lost.
      CHARACTER(LEN=*), INTENT(IN) :: filename !! Name of the file.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(OUT) :: errors !! One line per error.

      INTEGER(KIND=I_P) :: unit, ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      errors = ''
      IF (ALLOCATED(self%row)) DEALLOCATE (self%row, self%column, self%cell)
      emsg = ''
      OPEN (NEWUNIT=unit, FILE=filename, STATUS='OLD', ACTION='READ', IOSTAT=ios, IOMSG=emsg)
      IF (ios /= 0) THEN
         CALL add_error(errors, 'the file cannot be opened: '//TRIM(emsg))
         RETURN
      END IF
      CALL read_content(self, unit, errors)
      CLOSE (unit, IOSTAT=ios) ! it was only read, so a failure does not matter

   END SUBROUTINE table_read

   !> summary: Reads the content of an open file.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE read_content(self, unit, errors)
      TYPE(table2d), INTENT(INOUT) :: self !! The table.
      INTEGER(KIND=I_P), INTENT(IN) :: unit !! Open unit.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(INOUT) :: errors !! One line per error.

      INTEGER(KIND=I_P) :: n_rows, n_columns, i, ios
      INTEGER(KIND=I_P) :: number !! Number of the present line.
      REAL(KIND=R8P) :: sizes(2)
      REAL(KIND=R8P), ALLOCATABLE :: values(:)
      CHARACTER(LEN=:), ALLOCATABLE :: line
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      LOGICAL :: is_ok

      number = 0
      DO
         CALL next_line(unit, line, number, ios)
         IF (ios /= 0) THEN
            CALL add_error(errors, 'the file has no table')
            RETURN
         END IF
         IF (INDEX(line, '#') /= 1) EXIT
      END DO

      CALL convert_line(line, number, sizes, 'the numbers of rows and columns', errors, is_ok)
      IF (.NOT. is_ok) RETURN
      IF (ANY(ABS(sizes - ANINT(sizes)) > 0.0_R8P) .OR. ANY(sizes < 2.0_R8P) .OR. ANY(sizes > 1.0E6_R8P)) THEN
         CALL add_error(errors, line_text(number)//'whole numbers of at least two rows and two columns are needed')
         RETURN
      END IF
      n_rows = NINT(sizes(1))
      n_columns = NINT(sizes(2))

      ALLOCATE (self%row(n_rows), self%column(n_columns), self%cell(n_columns, n_rows), values(n_columns + 1), &
                STAT=ios, ERRMSG=emsg)
      IF (ios /= 0) THEN
         CALL add_error(errors, 'the table is too large: '//TRIM(emsg))
         RETURN
      END IF
      self%row = 0.0_R8P
      self%column = 0.0_R8P
      self%cell = 0.0_R8P

      CALL next_line(unit, line, number, ios)
      IF (ios /= 0) THEN
         CALL add_error(errors, 'the line with the column headers is missing')
         RETURN
      END IF
      CALL convert_line(line, number, self%column, 'one header for each column', errors, is_ok)

      DO i = 1, n_rows
         CALL next_line(unit, line, number, ios)
         IF (ios /= 0) THEN
            CALL add_error(errors, integer_text(n_rows)//' rows are announced, but the file has only '//integer_text(i - 1))
            RETURN
         END IF
         CALL convert_line(line, number, values, 'the row title and one value for each column', errors, is_ok)
         self%row(i) = values(1)
         self%cell(:, i) = values(2:)
      END DO

      DO
         CALL next_line(unit, line, number, ios)
         IF (ios /= 0) EXIT
         IF (LEN_TRIM(line) == 0) CYCLE
         CALL add_error(errors, line_text(number)//'text after the last row; '//integer_text(n_rows)//' rows are announced')
         EXIT
      END DO

   END SUBROUTINE read_content

   !> summary: Reads a line of any length, without the end of a line from Windows.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE next_line(unit, line, number, ios)
      INTEGER(KIND=I_P), INTENT(IN) :: unit !! Open unit.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(OUT) :: line !! Content of the line.
      INTEGER(KIND=I_P), INTENT(INOUT) :: number !! Number of the line, for messages.
      INTEGER(KIND=I_P), INTENT(OUT) :: ios !! 0, or not 0 if there is no further line.

      CHARACTER(LEN=4096) :: part
      INTEGER(KIND=I_P) :: n

      line = ''
      DO
         n = 0
         READ (unit, '(A)', ADVANCE='NO', SIZE=n, IOSTAT=ios) part
         IF (n > 0) line = line//part(:n)
         IF (ios /= 0) EXIT
      END DO
      IF (IS_IOSTAT_EOR(ios)) ios = 0
      IF (IS_IOSTAT_END(ios) .AND. LEN(line) > 0) ios = 0 ! the last line has no end
      number = number + 1
      n = LEN(line)
      IF (n > 0) THEN
         IF (line(n:n) == CARRIAGE_RETURN) line = line(:n - 1)
      END IF

   END SUBROUTINE next_line

   !> summary: Converts a line with a known number of values.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE convert_line(line, number, values, content, errors, is_ok)
      CHARACTER(LEN=*), INTENT(IN) :: line !! Content of the line.
      INTEGER(KIND=I_P), INTENT(IN) :: number !! Number of the line.
      REAL(KIND=R8P), INTENT(OUT) :: values(:) !! The values; 0 if there is an error.
      CHARACTER(LEN=*), INTENT(IN) :: content !! What the line should contain, for messages.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(INOUT) :: errors !! One line per error.
      LOGICAL, INTENT(OUT) :: is_ok !! The line is correct.

      INTEGER(KIND=I_P) :: n !! Number of values in the line.
      INTEGER(KIND=I_P) :: first, last
      LOGICAL :: is_number

      values = 0.0_R8P
      is_ok = .FALSE.
      IF (INDEX(line, TAB) > 0) THEN
         CALL add_error(errors, line_text(number)//'a tab is not permitted, only blanks')
         RETURN
      END IF

      is_ok = .TRUE.
      n = 0
      last = 0
      DO
         first = VERIFY(line(last + 1:), ' ')
         IF (first == 0) EXIT
         first = last + first
         last = SCAN(line(first:), ' ')
         last = MERGE(LEN(line), first + last - 2, last == 0)
         n = n + 1
         IF (n > SIZE(values)) CYCLE
         CALL strict_real(line(first:last), values(n), is_number)
         IF (is_number) CYCLE
         is_ok = .FALSE.
         CALL add_error(errors, line_text(number)//'"'//line(first:last)//'" is not a number')
      END DO
      IF (n /= SIZE(values)) THEN
         is_ok = .FALSE.
         CALL add_error(errors, line_text(number)//integer_text(n)//' values instead of '// &
                        integer_text(SIZE(values, KIND=I_P))//' ('//content//')')
      END IF
      IF (.NOT. is_ok) values = 0.0_R8P

   END SUBROUTINE convert_line

   !> summary: Lists all places where the axes or the cells do not have the wanted order.
   !>
   !> The axes must always increase strictly. Rows and columns are counted without the titles.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE table_check(self, order_along_row, order_down_column, errors)
      CLASS(table2d), INTENT(IN) :: self !! A table that was read without errors.
      INTEGER(KIND=I_P), INTENT(IN) :: order_along_row !! `ORDER_...` from column to column.
      INTEGER(KIND=I_P), INTENT(IN) :: order_down_column !! `ORDER_...` from row to row.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(OUT) :: errors !! One line per violation.

      INTEGER(KIND=I_P) :: i, j

      errors = ''
      DO j = 2, SIZE(self%column)
         IF (.NOT. has_order(self%column(j - 1), self%column(j), ORDER_STRICT)) &
            CALL add_error(errors, 'column headers, column '//integer_text(j)//change_text(self%column(j - 1), self%column(j)))
      END DO
      DO i = 2, SIZE(self%row)
         IF (.NOT. has_order(self%row(i - 1), self%row(i), ORDER_STRICT)) &
            CALL add_error(errors, 'row titles, row '//integer_text(i)//change_text(self%row(i - 1), self%row(i)))
      END DO
      DO i = 1, SIZE(self%row)
         DO j = 2, SIZE(self%column)
            IF (.NOT. has_order(self%cell(j - 1, i), self%cell(j, i), order_along_row)) &
               CALL add_error(errors, 'along the row, '//place_text(i, j)//change_text(self%cell(j - 1, i), self%cell(j, i)))
         END DO
      END DO
      DO i = 2, SIZE(self%row)
         DO j = 1, SIZE(self%column)
            IF (.NOT. has_order(self%cell(j, i - 1), self%cell(j, i), order_down_column)) &
               CALL add_error(errors, 'down the column, '//place_text(i, j)//change_text(self%cell(j, i - 1), self%cell(j, i)))
         END DO
      END DO

   END SUBROUTINE table_check

   !> summary: Value and both slopes at a position, see the table at the top of this module.
   !>
   !> With the four corners \(a, b\) (upper row) and \(c, d\) (lower row) of the cell, and the position \(u, v\)
   !> in it, 0 to 1 and limited to this range as \(u', v'\):
   !>
   !> \[
   !> f = (1-v')\,[(1-u')\,a + u'\,b] + v'\,[(1-u')\,c + u'\,d] + s_x\,(u-u') + s_y\,(v-v')
   !> \]
   !>
   !> with the increases \(s_x=(1-v')(b-a)+v'(d-c)\) and \(s_y=(1-u')(c-a)+u'(d-b)\).
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE table_evaluate(self, x, y, value, slope_x, slope_y, status)
      CLASS(table2d), INTENT(IN) :: self !! The table.
      REAL(KIND=R8P), INTENT(IN) :: x !! Argument for the column headers.
      REAL(KIND=R8P), INTENT(IN) :: y !! Argument for the row titles.
      REAL(KIND=R8P), INTENT(OUT) :: value !! Interpolated or continued value.
      REAL(KIND=R8P), INTENT(OUT) :: slope_x !! Change of the value with `x`.
      REAL(KIND=R8P), INTENT(OUT) :: slope_y !! Change of the value with `y`.
      INTEGER(KIND=I_P), INTENT(OUT) :: status !! `TABLE_INSIDE`, `TABLE_BELOW` or `TABLE_ABOVE`.

      INTEGER(KIND=I_P) :: i, j !! Row and column at the start of the interval.
      REAL(KIND=R8P) :: width, height !! Size of the cell.
      REAL(KIND=R8P) :: u, v !! Position relative to the cell, above 1 beyond the end of the table.
      REAL(KIND=R8P) :: u_in, v_in !! The same, at most 1.
      REAL(KIND=R8P) :: increase_x, increase_y !! Increases over the cell.
      REAL(KIND=R8P) :: mixed !! Change of one increase in the other direction.

      value = 0.0_R8P
      slope_x = 0.0_R8P
      slope_y = 0.0_R8P
      status = TABLE_BELOW
      IF (x < self%column(1)) RETURN

      IF (y >= self%row(1)) status = TABLE_INSIDE
      IF (x > self%column(SIZE(self%column)) .OR. y > self%row(SIZE(self%row))) status = TABLE_ABOVE

      j = find_interval(self%column, x)
      i = find_interval(self%row, y)
      width = self%column(j + 1) - self%column(j)
      height = self%row(i + 1) - self%row(i)
      u = (x - self%column(j))/width
      v = MAX(0.0_R8P, (y - self%row(i))/height)
      u_in = MIN(u, 1.0_R8P)
      v_in = MIN(v, 1.0_R8P)

      ASSOCIATE (a => self%cell(j, i), b => self%cell(j + 1, i), c => self%cell(j, i + 1), d => self%cell(j + 1, i + 1))
         increase_x = (1.0_R8P - v_in)*(b - a) + v_in*(d - c)
         increase_y = (1.0_R8P - u_in)*(c - a) + u_in*(d - b)
         value = (1.0_R8P - v_in)*((1.0_R8P - u_in)*a + u_in*b) + v_in*((1.0_R8P - u_in)*c + u_in*d) &
                 + increase_x*(u - u_in) + increase_y*(v - v_in)
         ! above one end, the increase in this direction still depends on the position in the other one
         mixed = (d - c) - (b - a)
         IF (x > self%column(1)) THEN
            slope_x = increase_x
            IF (u < 1.0_R8P) slope_x = slope_x + mixed*(v - v_in)
            slope_x = slope_x/width
         END IF
         IF (y > self%row(1)) THEN
            slope_y = increase_y
            IF (v < 1.0_R8P) slope_y = slope_y + mixed*(u - u_in)
            slope_y = slope_y/height
         END IF
      END ASSOCIATE

   END SUBROUTINE table_evaluate

   !> summary: Whether the whole first column is 0, so that the value has no jump at its start.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION table_starts_at_zero(self) RESULT(is_zero)
      CLASS(table2d), INTENT(IN) :: self !! The table.

      is_zero = ALL(ABS(self%cell(1, :)) <= 0.0_R8P)

   END FUNCTION table_starts_at_zero

   !> summary: Whether the value can fall above the end of the table, although all cells increase.
   !>
   !> This happens if the increase in one direction gets smaller in the other direction, in a cell at the end of
   !> the table: \(d - c < b - a\).
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION table_falls_outside(self) RESULT(can_fall)
      CLASS(table2d), INTENT(IN) :: self !! The table.

      REAL(KIND=R8P), PARAMETER :: ROUNDING = 1.0E-12_R8P !! Relative; the differences of equal steps are not exact.
      REAL(KIND=R8P) :: limit
      INTEGER(KIND=I_P) :: i, j

      can_fall = .FALSE.
      limit = -ROUNDING*MAXVAL(ABS(self%cell))
      DO i = 1, SIZE(self%row) - 1
         DO j = 1, SIZE(self%column) - 1
            IF (i < SIZE(self%row) - 1 .AND. j < SIZE(self%column) - 1) CYCLE
            IF ((self%cell(j + 1, i + 1) - self%cell(j, i + 1)) - (self%cell(j + 1, i) - self%cell(j, i)) < limit) &
               can_fall = .TRUE.
         END DO
      END DO

   END FUNCTION table_falls_outside

   !> summary: First row title.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE REAL(KIND=R8P) FUNCTION table_first_row(self) RESULT(title)
      CLASS(table2d), INTENT(IN) :: self !! The table.

      title = self%row(1)

   END FUNCTION table_first_row

   !> summary: First column header.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE REAL(KIND=R8P) FUNCTION table_first_column(self) RESULT(header)
      CLASS(table2d), INTENT(IN) :: self !! The table.

      header = self%column(1)

   END FUNCTION table_first_column

   !> summary: Start of the interval of an axis that contains a value; the first or last one if it is outside.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE INTEGER(KIND=I_P) FUNCTION find_interval(axis, position) RESULT(low)
      REAL(KIND=R8P), INTENT(IN) :: axis(:) !! Strictly increasing, at least two values.
      REAL(KIND=R8P), INTENT(IN) :: position !! Value to find.

      INTEGER(KIND=I_P) :: high, middle

      low = 1
      high = SIZE(axis)
      DO WHILE (high - low > 1)
         middle = (low + high)/2
         IF (axis(middle) <= position) THEN
            low = middle
         ELSE
            high = middle
         END IF
      END DO

   END FUNCTION find_interval

   !> summary: Whether two neighbours have an order.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION has_order(before, after, order) RESULT(is_ok)
      REAL(KIND=R8P), INTENT(IN) :: before !! First one.
      REAL(KIND=R8P), INTENT(IN) :: after !! Second one.
      INTEGER(KIND=I_P), INTENT(IN) :: order !! `ORDER_...`

      SELECT CASE (order)
      CASE (ORDER_RISING)
         is_ok = after >= before
      CASE (ORDER_STRICT)
         is_ok = after > before
      CASE DEFAULT
         is_ok = .TRUE.
      END SELECT

   END FUNCTION has_order

   !> summary: Adds a line to a list of errors.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE add_error(errors, text)
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(INOUT) :: errors !! One line per error.
      CHARACTER(LEN=*), INTENT(IN) :: text !! New error.

      errors = errors//text//NEW_LINE('A')

   END SUBROUTINE add_error

   !> summary: Text for the number of a line at the start of a message.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE FUNCTION line_text(number) RESULT(text)
      INTEGER(KIND=I_P), INTENT(IN) :: number !! Number of the line.
      CHARACTER(LEN=:), ALLOCATABLE :: text

      text = 'line '//integer_text(number)//': '

   END FUNCTION line_text

   !> summary: Text for a cell.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE FUNCTION place_text(row, column) RESULT(text)
      INTEGER(KIND=I_P), INTENT(IN) :: row !! Number of the row.
      INTEGER(KIND=I_P), INTENT(IN) :: column !! Number of the column.
      CHARACTER(LEN=:), ALLOCATABLE :: text

      text = 'row '//integer_text(row)//' column '//integer_text(column)

   END FUNCTION place_text

   !> summary: Text for a change from one value to the next.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE FUNCTION change_text(before, after) RESULT(text)
      REAL(KIND=R8P), INTENT(IN) :: before !! First one.
      REAL(KIND=R8P), INTENT(IN) :: after !! Second one.
      CHARACTER(LEN=:), ALLOCATABLE :: text

      CHARACTER(LEN=64) :: buffer

      WRITE (buffer, '(2(A,G0.6))') ': ', before, ' -> ', after
      text = TRIM(buffer)

   END FUNCTION change_text

   !> summary: Text for a whole number.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE FUNCTION integer_text(number) RESULT(text)
      INTEGER(KIND=I_P), INTENT(IN) :: number !! The number.
      CHARACTER(LEN=:), ALLOCATABLE :: text

      CHARACTER(LEN=16) :: buffer

      WRITE (buffer, '(I0)') number
      text = TRIM(buffer)

   END FUNCTION integer_text

END MODULE mod_table2d
