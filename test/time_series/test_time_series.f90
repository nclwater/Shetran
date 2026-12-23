!> Tests the reader for input series, [[mod_time_series]]. The argument names the
!> case; `all` runs all cases that do not stop the program. See `test/README.md`.
PROGRAM test_time_series

   USE MOD_PARAMETERS, ONLY: R8P
   USE mod_error, ONLY: FID_logfile
   USE SGLOBAL, ONLY: rootdir
   USE UTILSMOD, ONLY: HOUR_FROM_DATE
   USE mod_time_series, ONLY: time_series, SERIES_DEPTH, SERIES_STATE, SERIES_RATE
   USE shetran_test_support, ONLY: assert_close_real, assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CHARACTER(LEN=32) :: case_name
   REAL(KIND=R8P) :: run_start !! Start of the run (hours since the reference date).

   run_start = HOUR_FROM_DATE(1980, 1, 1, 0, 0)

   rootdir = '.'
   CALL GET_COMMAND_ARGUMENT(1, case_name)
   OPEN (UNIT=FID_logfile, FILE='time_series_'//TRIM(case_name)//'.log', STATUS='REPLACE')
   SELECT CASE (TRIM(case_name))
   CASE ('all')
      CALL test_sum()
      CALL test_repeated_interval()
      CALL test_many_records()
      CALL test_value()
      CALL test_move_to()
      CALL test_overshoot()
      CALL test_rounded_run_end()
      CALL test_list_directed()
      CALL test_missing_value_not_needed()
      CALL test_dated()
      CALL test_dated_long_line()
      CALL test_dated_no_final_newline()
      CALL test_other_layout()
      CALL finish_tests()

      ! the following cases must stop with a fatal error
   CASE ('too_short')
      CALL read_all(['1.0', '2.0'], 3.0_R8P)
   CASE ('missing_value')
      CALL read_all(['1.0,2.0', '1.0,,  '], 2.0_R8P, 2)
   CASE ('unreadable')
      CALL read_all(['1.0', 'abc'], 2.0_R8P)
   CASE ('dated_late')
      CALL read_all(['1980-01-01T03:00:00 1.0'], 1.0_R8P, is_dated=.TRUE.)
   CASE ('dated_before_run')
      CALL read_all(['1979-12-01T00:00:00 1.0'], 1.0_R8P, is_dated=.TRUE.)
   CASE ('dated_few_values')
      CALL read_all(['1980-01-01T00:00:00 1.0'], 1.0_R8P, 2, is_dated=.TRUE.)
   CASE ('dated_blank_line')
      CALL read_all(['1980-01-01T00:00:00 1.0', '                       '], 2.0_R8P, is_dated=.TRUE.)
   CASE DEFAULT
      ERROR STOP 'unknown case'
   END SELECT

CONTAINS

   !> Opens a series on a scratch file with the given lines and an interval of 1 h.
   SUBROUTINE open_series(series, lines, run_length, series_kind, n_values, is_dated)
      TYPE(time_series), INTENT(INOUT) :: series
      CHARACTER(LEN=*), INTENT(IN) :: lines(:) !! Lines of the file.
      REAL(KIND=R8P), INTENT(IN) :: run_length !! Length of the run (h).
      INTEGER, INTENT(IN) :: series_kind !! Kind of the series.
      INTEGER, INTENT(IN), OPTIONAL :: n_values !! Values per record; default 1.
      LOGICAL, INTENT(IN), OPTIONAL :: is_dated !! Records with time stamps; default no.

      INTEGER :: fid, i, n
      LOGICAL :: dated

      OPEN (NEWUNIT=fid, STATUS='SCRATCH', FORM='FORMATTED')
      DO i = 1, SIZE(lines)
         WRITE (fid, '(A)') TRIM(lines(i))
      END DO
      REWIND (fid)

      n = 1
      IF (PRESENT(n_values)) n = n_values
      dated = .FALSE.
      IF (PRESENT(is_dated)) dated = is_dated
      CALL series%open(fid, 'test', series_kind, n, 1.0_R8P, run_start, run_start + run_length, dated)
   END SUBROUTINE open_series

   !> Reads a rain series up to the end of the run; for the cases that stop.
   SUBROUTINE read_all(lines, run_length, n_values, is_dated)
      CHARACTER(LEN=*), INTENT(IN) :: lines(:)
      REAL(KIND=R8P), INTENT(IN) :: run_length
      INTEGER, INTENT(IN), OPTIONAL :: n_values
      LOGICAL, INTENT(IN), OPTIONAL :: is_dated

      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(2)
      INTEGER :: n

      n = 1
      IF (PRESENT(n_values)) n = n_values
      CALL open_series(series, lines, run_length, SERIES_DEPTH, n_values, is_dated)
      CALL series%get_sum(0.0_R8P, run_length, total(1:n))
      PRINT '(A)', 'the case did not stop'
   END SUBROUTINE read_all

   SUBROUTINE test_sum()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, ['1.0', '4.0', '2.0'], 3.0_R8P, SERIES_DEPTH)
      CALL series%get_sum(0.0_R8P, 0.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 0.5, 1.0E-6, 'sum: within a record')
      CALL series%get_sum(0.0_R8P, 1.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 1.0, 1.0E-6, 'sum: up to the end of a record')
      CALL series%move_to(1.0_R8P)
      CALL series%get_sum(1.0_R8P, 2.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 4.0, 1.0E-6, 'sum: from the end of a record')
      CALL series%move_to(1.5_R8P)
      CALL series%get_sum(1.5_R8P, 2.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 3.0, 1.0E-6, 'sum: two records')
   END SUBROUTINE test_sum

   !> A repeated step asks for a shorter interval from the same start.
   SUBROUTINE test_repeated_interval()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, ['1.0', '4.0', '2.0'], 3.0_R8P, SERIES_DEPTH)
      CALL series%move_to(0.5_R8P)
      CALL series%get_sum(0.5_R8P, 3.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 6.5, 1.0E-6, 'repeat: long interval')
      CALL series%get_sum(0.5_R8P, 1.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 2.5, 1.0E-6, 'repeat: half of it')
      CALL series%get_sum(0.5_R8P, 0.75_R8P, total)
      CALL assert_close_real(REAL(total(1)), 0.25, 1.0E-6, 'repeat: within the first record')
   END SUBROUTINE test_repeated_interval

   !> More records in one interval than the buffer holds at first; moving on
   !> releases them.
   SUBROUTINE test_many_records()
      TYPE(time_series) :: series
      CHARACTER(LEN=4) :: lines(100)
      REAL(KIND=R8P) :: total(1), record_start, record_end
      INTEGER :: i

      DO i = 1, 100
         WRITE (lines(i), '(I0)') i
      END DO
      CALL open_series(series, lines, 100.0_R8P, SERIES_DEPTH)
      CALL series%get_sum(0.0_R8P, 40.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 820.0, 1.0E-3, 'many: 40 records')
      DO i = 1, 60
         CALL series%move_to(REAL(i, R8P))
      END DO
      CALL series%get_sum(60.0_R8P, 100.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 3220.0, 1.0E-3, 'many: 40 records after a move')
      CALL series%get_record(2, record_start, record_end, total)
      CALL assert_close_real(REAL(record_start), 60.0, 1.0E-6, 'many: start of a record')
      CALL assert_close_real(REAL(record_end), 61.0, 1.0E-6, 'many: end of a record')
      CALL assert_close_real(REAL(total(1)), 61.0, 1.0E-6, 'many: value of a record')
   END SUBROUTINE test_many_records

   SUBROUTINE test_value()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: values(1)

      CALL open_series(series, ['5.0', '7.0', '9.0'], 3.0_R8P, SERIES_STATE)
      CALL series%get_value(2.5_R8P, values)
      CALL assert_close_real(REAL(values(1)), 9.0, 1.0E-6, 'value: third record')
      CALL series%get_value(1.0_R8P, values)
      CALL assert_close_real(REAL(values(1)), 5.0, 1.0E-6, 'value: the earlier record counts at a boundary')
      CALL series%get_value(1.1_R8P, values)
      CALL assert_close_real(REAL(values(1)), 7.0, 1.0E-6, 'value: second record')
   END SUBROUTINE test_value

   !> A hotstart starts in the middle of the file.
   SUBROUTINE test_move_to()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1), record_start, record_end

      CALL open_series(series, ['1.0', '4.0', '2.0', '8.0'], 4.0_R8P, SERIES_DEPTH)
      CALL series%move_to(2.25_R8P)
      CALL series%get_record(1, record_start, record_end, total)
      CALL assert_close_real(REAL(record_start), 2.0, 1.0E-6, 'move: start of the current record')
      CALL series%get_sum(2.25_R8P, 3.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 5.5, 1.0E-6, 'move: sum from the new time')
   END SUBROUTINE test_move_to

   !> The last step ends after the end of the run.
   SUBROUTINE test_overshoot()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: values(1)

      CALL open_series(series, ['1.0', '4.0'], 2.0_R8P, SERIES_DEPTH)
      CALL series%get_sum(0.0_R8P, 3.5_R8P, values)
      CALL assert_close_real(REAL(values(1)), 5.0, 1.0E-6, 'overshoot: rain is 0')

      CALL open_series(series, ['1.0', '4.0'], 2.0_R8P, SERIES_RATE)
      CALL series%get_sum(0.0_R8P, 3.5_R8P, values)
      CALL assert_close_real(REAL(values(1)), 11.0, 1.0E-6, 'overshoot: a rate holds')

      CALL open_series(series, ['1.0', '4.0'], 2.0_R8P, SERIES_STATE)
      CALL series%get_value(2.5_R8P, values)
      CALL assert_close_real(REAL(values(1)), 4.0, 1.0E-6, 'overshoot: a state holds')
   END SUBROUTINE test_overshoot

   !> Rounding makes some runs 3E-11 h longer than their files.
   SUBROUTINE test_rounded_run_end()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, ['1.0', '4.0'], 2.0_R8P + 3.0E-11_R8P, SERIES_DEPTH)
      CALL series%get_sum(0.0_R8P, 2.0_R8P + 3.0E-11_R8P, total)
      CALL assert_close_real(REAL(total(1)), 5.0, 1.0E-6, 'rounded end: rain is complete')
   END SUBROUTINE test_rounded_run_end

   !> Records over several lines, blank lines, separators after the last value.
   SUBROUTINE test_list_directed()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(2)

      CALL open_series(series, ['1.0        ', '2.0        ', '           ', '3.0,4.0,,,,', '5.0 6.0 x  ', '           '], &
                       3.0_R8P, SERIES_DEPTH, 2)
      CALL series%get_sum(0.0_R8P, 3.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 9.0, 1.0E-6, 'list-directed: first station')
      CALL assert_close_real(REAL(total(2)), 12.0, 1.0E-6, 'list-directed: second station')
   END SUBROUTINE test_list_directed

   !> A missing value is no error if the run ends before it or starts after it.
   SUBROUTINE test_missing_value_not_needed()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, [',  ', '4.0', '2.0', ',  '], 3.0_R8P, SERIES_DEPTH)
      CALL series%move_to(1.5_R8P)
      CALL series%get_sum(1.5_R8P, 3.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 4.0, 1.0E-6, 'missing value that is not needed')
   END SUBROUTINE test_missing_value_not_needed

   !> The file starts before the run. An unreadable value there does not matter.
   SUBROUTINE test_dated()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, ['1979-12-31T22:00:00 abc ', '1979-12-31T23:00:00 50.0', &
                                '1980-01-01T00:00:00 1.0 ', '1980-01-01T01:00:00 4.0 '], &
                       2.0_R8P, SERIES_DEPTH, is_dated=.TRUE.)
      CALL series%get_sum(0.0_R8P, 2.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 5.0, 1.0E-6, 'dated: records before the run are skipped')
   END SUBROUTINE test_dated

   !> A line that is longer than the buffer for its number of values.
   SUBROUTINE test_dated_long_line()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, ['1980-01-01T00:00:00'//REPEAT(' ', 300)//'1.5', &
                                '1980-01-01T01:00:00 2.5'//REPEAT(' ', 299)], 2.0_R8P, SERIES_DEPTH, is_dated=.TRUE.)
      CALL series%get_sum(0.0_R8P, 2.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 4.0, 1.0E-6, 'dated: long line')
   END SUBROUTINE test_dated_long_line

   !> The last line of the file does not end with a line break.
   SUBROUTINE test_dated_no_final_newline()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)
      INTEGER :: fid

      OPEN (NEWUNIT=fid, FILE='time_series_no_newline.txt', ACCESS='STREAM', FORM='UNFORMATTED', STATUS='REPLACE')
      WRITE (fid) '1980-01-01T00:00:00 1.0'//NEW_LINE('A')//'1980-01-01T01:00:00 4.0'
      CLOSE (fid)
      OPEN (NEWUNIT=fid, FILE='time_series_no_newline.txt', STATUS='OLD', ACTION='READ')
      CALL series%open(fid, 'test', SERIES_DEPTH, 1, 1.0_R8P, run_start, run_start + 2.0_R8P, .TRUE.)
      CALL series%get_sum(0.0_R8P, 2.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 5.0, 1.0E-6, 'dated: no line break at the end of the file')
      CLOSE (fid, STATUS='DELETE')
   END SUBROUTINE test_dated_no_final_newline

   !> A record with its own layout: rain first, then a state.
   SUBROUTINE test_other_layout()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: values(2)
      INTEGER :: fid

      OPEN (NEWUNIT=fid, STATUS='SCRATCH', FORM='FORMATTED')
      WRITE (fid, '(A)') '     1    2.0', '     2    3.0'
      REWIND (fid)
      CALL series%open(fid, 'test', SERIES_RATE, 2, 1.0_R8P, run_start, run_start + 2.0_R8P, .FALSE., &
                       read_fixed, [.TRUE., .FALSE.])
      CALL series%get_value(1.5_R8P, values)
      CALL assert_close_real(REAL(values(1)), 2.0, 1.0E-6, 'other layout: first value')
      CALL assert_close_real(REAL(values(2)), 3.0, 1.0E-6, 'other layout: second value')
      CALL series%get_value(2.5_R8P, values)
      CALL assert_close_real(REAL(values(1)), 0.0, 1.0E-6, 'other layout: rain is 0 in the overshoot')
      CALL assert_close_real(REAL(values(2)), 3.0, 1.0E-6, 'other layout: the state holds')
   END SUBROUTINE test_other_layout

   SUBROUTINE read_fixed(fid, values, ios, emsg)
      INTEGER, INTENT(IN) :: fid
      REAL(KIND=R8P), INTENT(INOUT) :: values(:)
      INTEGER, INTENT(OUT) :: ios
      CHARACTER(LEN=*), INTENT(INOUT) :: emsg

      READ (fid, '(F6.0, F7.0)', IOSTAT=ios, IOMSG=emsg) values
   END SUBROUTINE read_fixed

END PROGRAM test_time_series
