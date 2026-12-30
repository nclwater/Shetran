!> Tests the reader of connection files, [[mod_zq_input]]. See `test/README.md`.
!>
!> Argument: the folder with the fixtures, or `show` and a file, which prints its errors.
PROGRAM test_zq_input

   USE mod_parameters, ONLY: I_P, R8P
   USE mod_field_rules, ONLY: field_rules
   USE mod_zq_connection, ONLY: zq_connection, MODE_SYMMETRIC, MODE_ASYMMETRIC, MODE_ONE_WAY
   USE mod_zq_gate, ONLY: CHECK_LEVEL, CHECK_DISCHARGE
   USE mod_zq_input, ONLY: read_zq_input, zq_table_file, zq_field_rules
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CHARACTER(LEN=*), PARAMETER :: LF = NEW_LINE('A')
   CHARACTER(LEN=*), PARAMETER :: FN = 'zq_input_test.yaml'
   CHARACTER(LEN=512) :: argument
   CHARACTER(LEN=:), ALLOCATABLE :: folder, errors, sample
   TYPE(zq_connection), ALLOCATABLE :: connections(:)
   TYPE(zq_table_file), ALLOCATABLE :: tables(:)
   INTEGER(KIND=I_P) :: i_table

   CALL GET_COMMAND_ARGUMENT(1, argument)
   IF (argument == 'show') THEN
      CALL GET_COMMAND_ARGUMENT(2, argument)
      CALL read_zq_input(TRIM(argument), connections, tables, errors)
      WRITE (*, '(A)', ADVANCE='NO') errors
      DO i_table = 1, SIZE(tables)
         WRITE (*, '(A)') tables(i_table)%filename//': '//tables(i_table)%errors
      END DO
      STOP
   END IF

   folder = TRIM(argument)//'/'
   sample = file_content(folder//'zq_sample.yaml')
   CALL test_rules()
   CALL test_sample()
   CALL test_variants()
   CALL test_fixtures_with_errors()
   CALL test_values()
   CALL test_defaults()
   CALL test_paths_and_tables()
   CALL finish_tests()

CONTAINS

   !> The whole content of a file.
   FUNCTION file_content(filename) RESULT(content)
      CHARACTER(LEN=*), INTENT(IN) :: filename
      CHARACTER(LEN=:), ALLOCATABLE :: content

      INTEGER(KIND=I_P) :: unit, length

      OPEN (NEWUNIT=unit, FILE=filename, STATUS='OLD', ACTION='READ', ACCESS='STREAM', FORM='UNFORMATTED')
      INQUIRE (UNIT=unit, SIZE=length)
      ALLOCATE (CHARACTER(LEN=length) :: content)
      READ (unit) content
      CLOSE (unit)

   END FUNCTION file_content

   SUBROUTINE write_text(filename, content)
      CHARACTER(LEN=*), INTENT(IN) :: filename, content

      INTEGER(KIND=I_P) :: unit

      OPEN (NEWUNIT=unit, FILE=filename, STATUS='REPLACE', ACCESS='STREAM', FORM='UNFORMATTED')
      WRITE (unit) content
      CLOSE (unit)

   END SUBROUTINE write_text

   !> Replaces the first occurrence of a text.
   FUNCTION replaced(text, old, new) RESULT(result_text)
      CHARACTER(LEN=*), INTENT(IN) :: text, old, new
      CHARACTER(LEN=:), ALLOCATABLE :: result_text

      INTEGER(KIND=I_P) :: k

      k = INDEX(text, old)
      CALL assert_true(k > 0, 'text to replace: '//old)
      result_text = text(:k - 1)//new//text(k + LEN(old):)

   END FUNCTION replaced

   SUBROUTINE assert_close(actual, expected, tolerance, name)
      REAL(KIND=R8P), INTENT(IN) :: actual, expected, tolerance
      CHARACTER(LEN=*), INTENT(IN) :: name

      CHARACTER(LEN=80) :: detail

      WRITE (detail, '(2(A,ES24.16))') 'expected ', expected, ', actual ', actual
      CALL assert_true(ABS(actual - expected) <= tolerance, name, detail)

   END SUBROUTINE assert_close

   PURE INTEGER(KIND=I_P) FUNCTION count_lines(text) RESULT(n)
      CHARACTER(LEN=*), INTENT(IN) :: text

      INTEGER(KIND=I_P) :: i

      n = COUNT([(text(i:i) == LF, i=1, LEN(text))])

   END FUNCTION count_lines

   PURE LOGICAL FUNCTION tables_are_valid()
      INTEGER(KIND=I_P) :: i

      tables_are_valid = .TRUE.
      DO i = 1, SIZE(tables)
         tables_are_valid = tables_are_valid .AND. LEN(tables(i)%errors) == 0
      END DO

   END FUNCTION tables_are_valid

   !> No field may occur twice in the rules.
   SUBROUTINE test_rules()
      INTEGER(KIND=I_P), PARAMETER :: MODES(3) = [MODE_SYMMETRIC, MODE_ASYMMETRIC, MODE_ONE_WAY]
      TYPE(field_rules) :: rules
      INTEGER(KIND=I_P) :: i, k

      DO k = 0, 1
         rules = zq_field_rules(k == 1)
         CALL assert_equal_integer(rules%n_repeated(), 0, 'rules of a direction')
         DO i = 1, SIZE(MODES)
            rules = zq_field_rules(k == 1, MODES(i))
            CALL assert_equal_integer(rules%n_repeated(), 0, 'rules of an entry')
         END DO
      END DO

   END SUBROUTINE test_rules

   SUBROUTINE test_sample()
      REAL(KIND=R8P) :: q, slopes(2)
      INTEGER(KIND=I_P) :: gate, above(2)

      CALL read_zq_input(folder//'zq_sample.yaml', connections, tables, errors)
      CALL assert_true(errors == '', 'sample', errors)
      CALL assert_true(tables_are_valid(), 'tables of the sample')
      CALL assert_equal_integer(SIZE(connections), 3, 'sample, connections')
      CALL assert_equal_integer(SIZE(tables), 6, 'sample, tables')

      ASSOCIATE (c => connections(1))
         CALL assert_true(c%name == 'Crummock', 'name')
         CALL assert_equal_integer(c%source, 37, 'source')
         CALL assert_equal_integer(c%target, 39, 'target')
         CALL assert_equal_integer(c%mode, MODE_SYMMETRIC, 'mode')
         CALL assert_true(c%replace_existing, 'replace_existing')
         CALL assert_equal_integer(SIZE(c%gates), 1, 'gates')
         ASSOCIATE (g => c%gates(1))
            CALL assert_equal_integer(g%check%element, 37, 'check, element')
            CALL assert_equal_integer(g%check%quantity, CHECK_LEVEL, 'check, quantity')
            CALL assert_equal_integer(g%check%interval_s, 86400, 'check, interval')
            CALL assert_equal_integer(g%check%time_of_day_s, 43200, 'check, time of the day')
            CALL assert_close(g%full_travel_s, 1800.0_R8P, 1.0E-12_R8P, 'full_travel_s')
            CALL assert_equal_integer(SIZE(g%states), 2, 'states')
            CALL assert_close(g%states(2)%opening, 0.333_R8P, 1.0E-12_R8P, 'opening')
            CALL assert_close(g%states(2)%value, 98.56_R8P, 1.0E-12_R8P, 'value')
            CALL assert_close(g%states(2)%value_return, 98.559_R8P, 1.0E-12_R8P, 'value_return')
            CALL assert_true(.NOT. g%is_started(), 'no state is chosen while reading')
         END ASSOCIATE
      END ASSOCIATE

      CALL connections(2)%gates(1)%start(121.0_R8P)
      CALL connections(2)%evaluate(121.0_R8P, 119.0_R8P, q, slopes(1), slopes(2), gate, above)
      CALL assert_close(q, 4.0_R8P, 1.0E-9_R8P, 'discharge of Loweswater')

   END SUBROUTINE test_sample

   SUBROUTINE test_variants()
      CHARACTER(LEN=*), PARAMETER :: NAMES(6) = [CHARACTER(LEN=12) :: 'one_way', 'uncontrolled', 'asymmetric', 'crlf', &
                                                 'flat_list', 'backslash']
      INTEGER(KIND=I_P) :: i

      DO i = 1, SIZE(NAMES)
         CALL read_zq_input(folder//TRIM(NAMES(i))//'.yaml', connections, tables, errors)
         CALL assert_true(errors == '', TRIM(NAMES(i)), errors)
         CALL assert_true(tables_are_valid(), TRIM(NAMES(i))//', tables')
         CALL assert_equal_integer(SIZE(connections), 3, TRIM(NAMES(i))//', connections')
         IF (SIZE(connections) /= 3) CYCLE
         CALL assert_equal_integer(connections(1)%gates(1)%check%time_of_day_s, 43200, TRIM(NAMES(i))//', time of the day')
         SELECT CASE (NAMES(i))
         CASE ('one_way')
            CALL assert_equal_integer(connections(3)%mode, MODE_ONE_WAY, 'one_way, mode')
         CASE ('uncontrolled')
            CALL assert_equal_integer(SIZE(connections(3)%gates(1)%states), 1, 'uncontrolled, states')
            CALL assert_true(connections(3)%gates(1)%is_started(), 'uncontrolled is ready at once')
         CASE ('asymmetric')
            CALL assert_equal_integer(connections(3)%mode, MODE_ASYMMETRIC, 'asymmetric, mode')
            CALL assert_equal_integer(SIZE(connections(3)%gates), 2, 'asymmetric, gates')
            CALL assert_equal_integer(SIZE(tables), 5, 'a table that is named twice is read once')
         END SELECT
      END DO

   END SUBROUTINE test_variants

   !> A file with errors: their number, and a text that must occur.
   SUBROUTINE check_fixture(name, n_errors, text)
      CHARACTER(LEN=*), INTENT(IN) :: name, text
      INTEGER(KIND=I_P), INTENT(IN) :: n_errors

      CALL read_zq_input(folder//name//'.yaml', connections, tables, errors)
      CALL assert_equal_integer(count_lines(errors), n_errors, name//': number of errors')
      CALL assert_true(INDEX(errors, text) > 0, name//': '//text, errors)

   END SUBROUTINE check_fixture

   SUBROUTINE test_fixtures_with_errors()

      CALL check_fixture('x_repeat_top', 1, 'target')
      CALL check_fixture('x_repeat_sub', 1, 'element')
      CALL check_fixture('x_repeat_state', 1, 'value')
      CALL check_fixture('x_repeat_crlf', 1, 'target')
      CALL check_fixture('x_missing', 1, 'line 31: Loweswater: the field target is missing')
      CALL check_fixture('x_unknown', 2, 'Crummock: the field mdoe is unknown')
      CALL check_fixture('x_both_times', 1, 'Crummock, check: exactly one of these fields is needed: daily_at, interval_s')
      CALL check_fixture('x_no_time', 1, 'Loweswater, check: exactly one of these fields is needed: daily_at, interval_s')
      CALL check_fixture('x_uncontrolled', 5, 'Crummock: the field table is missing')
      CALL check_fixture('x_asym_flat', 6, 'Crummock: the field forward is missing')
      CALL check_fixture('x_comma', 1, 'line 24: Crummock, state 2: value is not a number: 98,56')
      CALL check_fixture('x_source', 1, 'Loweswater: source is not a whole number above 0: 3x8')
      CALL check_fixture('x_empty', 1, 'Crummock: full_travel_s has no value')
      CALL check_fixture('x_quote', 1, 'quot')
      CALL check_fixture('x_tab', 2, 'line 32: a tab is not permitted')
      CALL check_fixture('x_order', 1, 'Crummock, state 2: opening is not strictly increasing')
      CALL check_fixture('x_dict', 1, 'a list of connections is needed')
      CALL check_fixture('x_state_empty', 1, 'Crummock, state 2: the field value is missing')
      CALL check_fixture('x_many', 4, 'Loweswater: the field target is missing')
      CALL assert_true(INDEX(errors, 'Crummock: full_travel_s must be at least 60') > 0, 'x_many: travel', errors)
      CALL assert_true(INDEX(errors, 'Crummock, state 2: value is not a number') > 0, 'x_many: number', errors)
      CALL assert_true(INDEX(errors, 'Buttermere: the field traget is unknown') > 0, 'x_many: unknown field', errors)

      CALL read_zq_input(folder//'missing.yaml', connections, tables, errors)
      CALL assert_true(INDEX(errors, 'cannot be opened') > 0, 'missing file', errors)
      CALL write_text(FN, '# nothing'//LF)
      CALL read_zq_input(FN, connections, tables, errors)
      CALL assert_true(INDEX(errors, 'is empty') > 0, 'empty file', errors)

   END SUBROUTINE test_fixtures_with_errors

   !> The sample with one replaced text; an empty `expected` means no error.
   SUBROUTINE check_change(old, new, expected)
      CHARACTER(LEN=*), INTENT(IN) :: old, new, expected

      CALL write_text(FN, replaced(sample, old, new))
      CALL read_zq_input(FN, connections, tables, errors)
      IF (expected == '') THEN
         CALL assert_true(errors == '', 'valid: '//new, errors)
      ELSE
         CALL assert_equal_integer(count_lines(errors), 1, new//': one error')
         CALL assert_true(INDEX(errors, expected) > 0, new//': '//expected, errors)
      END IF

   END SUBROUTINE check_change

   SUBROUTINE test_values()

      CALL check_change('name: Loweswater', 'name: Crummock', 'line 31: Crummock: another connection has the same name')
      CALL check_change('name: Crummock', 'name:', 'connection 1: name has no value')
      CALL check_change('name: Crummock', 'name: '//REPEAT('x', 60), '')
      CALL check_change('name: Crummock', 'name: '//REPEAT('x', 61), 'name is longer than 60 characters')
      CALL check_change('source: 37', 'source: 0', 'source is not a whole number above 0: 0')
      CALL check_change('source: 37', 'source: 37.0', 'source is not a whole number above 0: 37.0')
      CALL check_change('mode: symmetric', 'mode: Symmetric', 'mode must be symmetric, asymmetric or one_way')
      CALL check_change('mode: symmetric', 'mode:', 'mode has no value')
      CALL check_change('type: controlled', 'type: controled', 'type must be uncontrolled or controlled')
      CALL check_change('replace_existing: true', 'replace_existing: false', '')
      CALL check_change('replace_existing: true', 'replace_existing: yes', 'replace_existing must be true or false')
      CALL check_change('quantity: water_level', 'quantity: discharge', '')
      CALL check_change('quantity: water_level', 'quantity: level', 'quantity must be water_level or discharge')
      CALL check_change('daily_at: 12:00', 'daily_at: 23:59', '')
      CALL check_change('daily_at: 12:00', 'daily_at: 24:00', 'daily_at must be a time')
      CALL check_change('daily_at: 12:00', 'daily_at: 12:60', 'daily_at must be a time')
      CALL check_change('daily_at: 12:00', 'daily_at: 9:00', 'daily_at must be a time')
      CALL check_change('daily_at: 12:00', 'interval_s: 3600', '')
      CALL assert_equal_integer(connections(1)%gates(1)%check%interval_s, 3600, 'interval')
      CALL assert_equal_integer(connections(1)%gates(1)%check%time_of_day_s, -1, 'interval, no time of the day')
      CALL check_change('daily_at: 12:00', 'interval_s: 0', 'interval_s is not a whole number above 0')
      CALL check_change('daily_at: 12:00', 'interval_s: 0.5', 'interval_s is not a whole number above 0')
      CALL check_change('full_travel_s: 1800', 'full_travel_s: 60', '')
      CALL check_change('full_travel_s: 1800', 'full_travel_s: 59.9', 'full_travel_s must be at least 60')
      CALL check_change('opening_order: decreasing', 'opening_order: down', 'opening_order must be increasing or decreasing')
      CALL check_change('opening: 0.333', 'opening: -0.1', 'opening must be at least 0')
      CALL check_change('opening: 0.333', 'opening: 1.0', 'opening is not strictly decreasing')
      CALL check_change('value_return: 98.559', 'value_return: 98.56', '')
      CALL check_change('value_return: 98.559', 'value_return: 98.561', 'value_return is above value')
      CALL check_change('value_return: 98.559', 'value_return:', 'value_return has no value')
      CALL check_change('value: 96.00', 'value: 98.56', 'state 2: value is not strictly increasing')
      CALL check_change('value: 96.00', 'value: 96.00'//LF//'      value_return: 95', &
                        'state 1: the field value_return is unknown, or not permitted here')
      CALL check_change('check:'//LF//'    element: 37', 'check: noon'//LF//'  x:'//LF//'    element: 37', &
                        'Crummock: the field x is unknown')
      CALL check_change('      table: zq_tables/crummock_from_96.00.txt', '      table:', 'state 1: table has no value')

   END SUBROUTINE test_values

   !> Default of `value_return`, order of three states, and blocks of the wrong kind.
   SUBROUTINE test_defaults()
      CHARACTER(LEN=*), PARAMETER :: HEAD = '- name: a'//LF//'  source: 1'//LF//'  target: 2'//LF// &
                                     '  replace_existing: true'//LF//'  mode: symmetric'//LF//'  type: controlled'//LF// &
                                     '  full_travel_s: 60'//LF//'  opening_order: increasing'//LF
      CHARACTER(LEN=*), PARAMETER :: CHECK = '  check:'//LF//'    element: 1'//LF//'    interval_s: 60'//LF//'    quantity: '

      CALL write_text(FN, HEAD//CHECK//'water_level'//LF//'  states:'//LF//state('0', '1')//state('1', '2')// &
                      state('2.5', '3')//'      value_return: 2.5'//LF)
      CALL read_zq_input(FN, connections, tables, errors)
      CALL assert_true(errors == '', 'three states', errors)
      ASSOCIATE (states => connections(1)%gates(1)%states)
         CALL assert_close(states(2)%value_return, 1.999_R8P, 1.0E-12_R8P, 'default for a water level')
         CALL assert_close(states(3)%value_return, 2.5_R8P, 1.0E-12_R8P, 'given value')
         CALL assert_close(states(3)%opening, 2.5_R8P, 1.0E-12_R8P, 'opening above 1')
      END ASSOCIATE

      CALL write_text(FN, HEAD//CHECK//'discharge'//LF//'  states:'//LF//state('0', '1')//state('1', '2'))
      CALL read_zq_input(FN, connections, tables, errors)
      CALL assert_true(errors == '', 'check of a discharge', errors)
      ASSOCIATE (gate => connections(1)%gates(1))
         CALL assert_equal_integer(gate%check%quantity, CHECK_DISCHARGE, 'quantity')
         CALL assert_close(gate%states(2)%value_return, 2.0_R8P - 1.0E-6_R8P, 1.0E-12_R8P, 'default for a discharge')
      END ASSOCIATE

      CALL write_text(FN, HEAD//CHECK//'water_level'//LF//'  states:'//LF//state('0', '1')//state('1', '2')// &
                      state('2', '3')//'      value_return: 1.9'//LF)
      CALL expect_error('state 3: value_return is not strictly increasing')
      CALL write_text(FN, HEAD//CHECK//'water_level'//LF//'  states:'//LF//state('0', '1'))
      CALL expect_error('at least two states are needed')
      CALL write_text(FN, HEAD//CHECK//'water_level'//LF//'  states: open'//LF)
      CALL expect_error('states must be a list')
      CALL write_text(FN, HEAD//CHECK//'water_level'//LF//'  states:'//LF//'    - open'//LF//state('1', '2'))
      CALL expect_error('state 1: a block with fields is needed')
      CALL write_text(FN, HEAD//'  check: 12:00'//LF//'  states:'//LF//state('0', '1')//state('1', '2'))
      CALL expect_error('a, check: a block with fields is needed')
      CALL write_text(FN, '- a'//LF)
      CALL expect_error('connection 1: a block with fields is needed')

   END SUBROUTINE test_defaults

   FUNCTION state(opening, value) RESULT(text)
      CHARACTER(LEN=*), INTENT(IN) :: opening, value
      CHARACTER(LEN=:), ALLOCATABLE :: text

      text = '    - opening: '//opening//LF//'      value: '//value//LF//'      table: t.txt'//LF

   END FUNCTION state

   SUBROUTINE expect_error(expected)
      CHARACTER(LEN=*), INTENT(IN) :: expected

      CALL read_zq_input(FN, connections, tables, errors)
      CALL assert_equal_integer(count_lines(errors), 1, 'one error: '//expected)
      CALL assert_true(INDEX(errors, expected) > 0, expected, errors)

   END SUBROUTINE expect_error

   !> Absolute names, and errors of several tables in one run.
   SUBROUTINE test_paths_and_tables()
      CHARACTER(LEN=*), PARAMETER :: HEAD = '- name: a'//LF//'  source: 1'//LF//'  target: 2'//LF// &
                                     '  replace_existing: true'//LF//'  mode: asymmetric'//LF

      CALL write_text(FN, HEAD//'  forward:'//LF//'    table: /somewhere/else.txt'//LF//'  reverse:'//LF// &
                      '    table: C:\data\in.txt'//LF)
      CALL read_zq_input(FN, connections, tables, errors)
      CALL assert_true(errors == '', 'absolute names', errors)
      CALL assert_true(tables(1)%filename == '/somewhere/else.txt', 'absolute name', tables(1)%filename)
      CALL assert_true(tables(2)%filename == 'C:/data/in.txt', 'absolute name on Windows', tables(2)%filename)
      CALL assert_true(INDEX(tables(1)%errors, 'cannot be opened') > 0, 'missing table', tables(1)%errors)

      CALL write_text('zq_input_falls.txt', '2 3'//LF//' 1 2 3'//LF//'1 0 2 1'//LF//'2 0 3 1'//LF)
      CALL write_text('zq_input_jumps.txt', '2 2'//LF//' 1 2'//LF//'1 1 2'//LF//'2 1 2'//LF)
      CALL write_text(FN, HEAD//'  forward:'//LF//'    table: zq_input_falls.txt'//LF//'  reverse:'//LF// &
                      '    table: zq_input_jumps.txt'//LF)
      CALL read_zq_input(FN, connections, tables, errors)
      CALL assert_true(errors == '', 'errors of tables are kept with the tables', errors)
      CALL assert_equal_integer(count_lines(tables(1)%errors), 2, 'all places where a table falls')
      CALL assert_true(INDEX(tables(2)%errors, 'the first column must be 0') > 0, 'first column', tables(2)%errors)

   END SUBROUTINE test_paths_and_tables

END PROGRAM test_zq_input
