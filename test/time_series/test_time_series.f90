!> Tests the reader for input series, [[mod_time_series]]. The argument names the
!> case; `all` runs all cases that do not stop the program. See `test/README.md`.
PROGRAM test_time_series

   USE MOD_PARAMETERS, ONLY: R8P
   USE mod_error, ONLY: FID_logfile
   USE SGLOBAL, ONLY: rootdir
   USE UTILSMOD, ONLY: HOUR_FROM_DATE, DATE_FROM_HOUR, TIME_TOLERANCE
   USE mod_time_series, ONLY: time_series, SERIES_DEPTH, SERIES_STATE, SERIES_RATE, SERIES_FLUX, SERIES_HEAD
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
      CALL test_dated_single_record()
      CALL test_other_layout()
      CALL test_blank_lines_at_end()
      CALL test_gap_rain()
      CALL test_gap_pe()
      CALL test_gap_state()
      CALL test_early_stamp()
      CALL test_start_inside_record()
      CALL test_start_in_gap()
      CALL test_regular_stamps(24.0_R8P, 24.0_R8P, 1979, 732, 'regular: daily')
      CALL test_regular_stamps(5.0_R8P/60.0_R8P, 0.0833_R8P, 2015, 20000, 'regular: 5 minutes')
      CALL test_regular_stamps(1.0_R8P/3.0_R8P, 0.33_R8P, 2015, 20000, 'regular: 20 minutes')
      CALL test_regular_stamps(1.0_R8P/60.0_R8P, 0.0167_R8P, 2015, 20000, 'regular: 1 minute')
      CALL test_flux_average()
      CALL test_flux_overshoot()
      CALL test_flux_rounded_run_end()
      CALL test_flux_early_record()
      CALL test_flux_restart()
      CALL test_head_interpolation()
      CALL test_head_overshoot()
      CALL test_head_early_record()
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
   CASE ('dated_not_increasing')
      CALL read_all(['1980-01-01T00:00:00 1.0', '1980-01-01T01:00:00 1.0', '1980-01-01T01:00:00 1.0'], 3.0_R8P, is_dated=.TRUE.)
   CASE ('dated_end_of_interval')
      CALL read_all(['1980-01-01T01:00:00 1.0', '1980-01-01T02:00:00 1.0'], 2.0_R8P, is_dated=.TRUE.)
   CASE ('dated_blank_line')
      CALL read_all(['1980-01-01T00:00:00 1.0', '                       ', '1980-01-01T01:00:00 1.0'], 2.0_R8P, is_dated=.TRUE.)
   CASE ('dated_long_name')
      CALL read_long_name()
   CASE ('flux_missing_value')
      CALL read_flux_without_value()
   CASE ('flux_too_short')
      CALL read_boundary(SERIES_FLUX)
   CASE ('head_too_short')
      CALL read_boundary(SERIES_HEAD)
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

   !> The longest messages with a long file name; for the cases that stop.
   SUBROUTINE read_long_name()
      TYPE(time_series) :: series
      INTEGER :: fid

      OPEN (NEWUNIT=fid, FILE=REPEAT('long_name_', 12)//'.txt', STATUS='REPLACE')
      WRITE (fid, '(A)') '1980-01-01T01:00:00 1.0'
      REWIND (fid)
      CALL series%open(fid, 'potential evaporation', SERIES_RATE, 1, 1.0_R8P, run_start, run_start + 1.0_R8P, .TRUE.)
      PRINT '(A)', 'the case did not stop'
   END SUBROUTINE read_long_name

   !> The first record of a flux boundary has no value.
   SUBROUTINE read_flux_without_value()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: val(1)
      INTEGER :: fid

      OPEN (NEWUNIT=fid, STATUS='SCRATCH', FORM='FORMATTED')
      WRITE (fid, '(A)') '1980,1,1,1,0,,'
      REWIND (fid)
      CALL series%open_boundary(fid, 'test boundary', SERIES_FLUX, 1, run_start, run_start + 1.0_R8P, 1045)
      CALL series%get_mean(0.0_R8P, 0.5_R8P, val)
      PRINT '(A)', 'the case did not stop'
   END SUBROUTINE read_flux_without_value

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
      CALL series%get_value(1.0_R8P + 3.0E-11_R8P, values)
      CALL assert_close_real(REAL(values(1)), 5.0, 1.0E-6, 'value: a rounding error does not matter at a boundary')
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

   !> The only record starts at the start of the run, so the end of the file is found with it.
   SUBROUTINE test_dated_single_record()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)
      INTEGER :: fid

      CALL open_series(series, ['1980-01-01T00:00:00 3.0'], 1.0_R8P, SERIES_DEPTH, is_dated=.TRUE.)
      CALL series%get_sum(0.0_R8P, 1.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 3.0, 1.0E-6, 'dated: only one record')

      ! also without a line break at the end
      OPEN (NEWUNIT=fid, FILE='time_series_single.txt', ACCESS='STREAM', FORM='UNFORMATTED', STATUS='REPLACE')
      WRITE (fid) '1980-01-01T00:00:00 3.0'
      CLOSE (fid)
      OPEN (NEWUNIT=fid, FILE='time_series_single.txt', STATUS='OLD', ACTION='READ')
      CALL series%open(fid, 'test', SERIES_DEPTH, 1, 1.0_R8P, run_start, run_start + 1.0_R8P, .TRUE.)
      CALL series%get_sum(0.0_R8P, 1.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 3.0, 1.0E-6, 'dated: only one record, no line break')
      CLOSE (fid, STATUS='DELETE')
   END SUBROUTINE test_dated_single_record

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

   !> Blank lines at the end mean the end of the data.
   SUBROUTINE test_blank_lines_at_end()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, ['1980-01-01T00:00:00 1.0', '1980-01-01T01:00:00 4.0', '                       ', &
                                '                       '], 2.0_R8P, SERIES_DEPTH, is_dated=.TRUE.)
      CALL series%get_sum(0.0_R8P, 2.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 5.0, 1.0E-6, 'dated: blank lines at the end')
   END SUBROUTINE test_blank_lines_at_end

   !> Rain is zero in a gap after one interval; the depth of the record is kept.
   SUBROUTINE test_gap_rain()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, ['1980-01-01T00:00:00 1.0', '1980-01-01T01:00:00 4.0', '1980-01-01T05:00:00 2.0'], &
                       6.0_R8P, SERIES_DEPTH, is_dated=.TRUE.)
      CALL series%get_sum(0.0_R8P, 1.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 3.0, 1.0E-6, 'gap, rain: before the gap')
      CALL series%get_sum(0.0_R8P, 5.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 5.0, 1.0E-6, 'gap, rain: up to the end of the gap')
      CALL series%get_sum(0.0_R8P, 5.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 6.0, 1.0E-6, 'gap, rain: the record after the gap keeps its time')
      CALL assert_equal_integer(series%count_irregular(), 1, 'gap, rain: number of cases')
   END SUBROUTINE test_gap_rain

   !> PE is interpolated in a gap, with one constant rate per interval.
   SUBROUTINE test_gap_pe()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1), record_start, record_end
      INTEGER :: fid

      OPEN (NEWUNIT=fid, STATUS='SCRATCH', FORM='FORMATTED')
      WRITE (fid, '(A)') '1980-01-01T00:00:00 1.0', '1980-01-01T03:30:00 8.0'
      REWIND (fid)
      CALL series%open(fid, 'test', SERIES_DEPTH, 1, 1.0_R8P, run_start, run_start + 4.5_R8P, .TRUE., &
                       is_zero_after_end=[.FALSE.])
      ! rates 1 + 7*t/3.5 at the start of the intervals from 1, 2 and 3 h
      CALL series%get_sum(0.0_R8P, 2.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 4.0, 1.0E-5, 'gap, PE: first interval of the gap')
      CALL series%get_sum(0.0_R8P, 3.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 12.5, 1.0E-5, 'gap, PE: whole gap')
      CALL series%get_sum(0.0_R8P, 4.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 16.5, 1.0E-5, 'gap, PE: the record after the gap keeps its time')
      CALL series%get_record(5, record_start, record_end, total) ! after the empty record at the start
      CALL assert_close_real(REAL(record_start), 3.0, 1.0E-6, 'gap, PE: start of the last filled record')
      CALL assert_close_real(REAL(record_end), 3.5, 1.0E-6, 'gap, PE: the last filled record ends at the stamp')
   END SUBROUTINE test_gap_pe

   SUBROUTINE test_gap_state()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: values(1)

      CALL open_series(series, ['1980-01-01T00:00:00 5.0', '1980-01-01T04:00:00 7.0'], 5.0_R8P, SERIES_STATE, is_dated=.TRUE.)
      CALL series%get_value(3.9_R8P, values)
      CALL assert_close_real(REAL(values(1)), 5.0, 1.0E-6, 'gap, state: the last value holds')
      CALL series%get_value(4.1_R8P, values)
      CALL assert_close_real(REAL(values(1)), 7.0, 1.0E-6, 'gap, state: the next value starts at its stamp')
   END SUBROUTINE test_gap_state

   !> The next stamp comes before the interval has ended.
   SUBROUTINE test_early_stamp()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, ['1980-01-01T00:00:00 1.0', '1980-01-01T00:30:00 4.0'], 1.5_R8P, SERIES_DEPTH, is_dated=.TRUE.)
      CALL series%get_sum(0.0_R8P, 0.25_R8P, total)
      CALL assert_close_real(REAL(total(1)), 0.5, 1.0E-6, 'early stamp: higher rate')
      CALL series%get_sum(0.0_R8P, 1.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 5.0, 1.0E-6, 'early stamp: the depth is kept')
      CALL assert_equal_integer(series%count_irregular(), 1, 'early stamp: number of cases')
   END SUBROUTINE test_early_stamp

   !> Only the part of the first record after the start of the run counts.
   SUBROUTINE test_start_inside_record()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, ['1979-12-31T22:45:00 9.0', '1979-12-31T23:45:00 1.0', '1980-01-01T00:45:00 4.0'], &
                       1.0_R8P, SERIES_DEPTH, is_dated=.TRUE.)
      CALL series%get_sum(0.0_R8P, 1.0_R8P, total)
      CALL assert_close_real(REAL(total(1)), 1.75, 1.0E-6, 'start inside a record')
      CALL assert_equal_integer(series%count_irregular(), 0, 'start inside a record: number of cases')
   END SUBROUTINE test_start_inside_record

   SUBROUTINE test_start_in_gap()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: total(1)

      CALL open_series(series, ['1979-12-31T20:00:00 9.0', '1980-01-01T02:00:00 4.0'], 3.0_R8P, SERIES_DEPTH, is_dated=.TRUE.)
      CALL series%get_sum(0.0_R8P, 2.5_R8P, total)
      CALL assert_close_real(REAL(total(1)), 2.0, 1.0E-6, 'start in a gap')
   END SUBROUTINE test_start_in_gap

   !> Rounded stamps and intervals are neither gaps nor overlaps, and nothing adds up.
   SUBROUTINE test_regular_stamps(step, interval, year, n, name)
      REAL(KIND=R8P), INTENT(IN) :: step !! Distance of the stamps (h).
      REAL(KIND=R8P), INTENT(IN) :: interval !! Interval as in ET3 (h).
      INTEGER, INTENT(IN) :: year !! The series starts on 1 January.
      INTEGER, INTENT(IN) :: n !! Number of records.
      CHARACTER(LEN=*), INTENT(IN) :: name

      TYPE(time_series) :: series
      REAL(KIND=R8P) :: start, total(1), depth, now, next
      INTEGER :: fid, i, date(6)

      start = HOUR_FROM_DATE(year, 1, 1, 0, 0)
      OPEN (NEWUNIT=fid, STATUS='SCRATCH', FORM='FORMATTED')
      DO i = 0, n - 1
         date = DATE_FROM_HOUR(start + i*step + 1.0E-3_R8P)
         WRITE (fid, '(I4.4, 2("-", I2.2), "T", I2.2, 2(":", I2.2), F6.2)') date(1:5), 0, 1.0
      END DO
      REWIND (fid)
      CALL series%open(fid, 'test', SERIES_DEPTH, 1, interval, start, start + n*step, .TRUE.)

      depth = 0.0_R8P
      now = 0.0_R8P
      DO i = 1, n/10
         next = i*10*step
         CALL series%move_to(now)
         CALL series%get_sum(now, next, total)
         depth = depth + total(1)
         now = next
      END DO
      ! the last record has no next stamp, so it ends after the rounded interval
      CALL assert_true(ABS(depth - 10*(n/10)) < MAX(1.0E-6_R8P, 1.0_R8P - step/interval + 1.0E-6_R8P), name//': total depth')
      CALL assert_equal_integer(series%count_irregular(), 0, name//': number of cases')
      CLOSE (fid)
   END SUBROUTINE test_regular_stamps

   SUBROUTINE read_fixed(fid, values, ios, emsg)
      INTEGER, INTENT(IN) :: fid
      REAL(KIND=R8P), INTENT(INOUT) :: values(:)
      INTEGER, INTENT(OUT) :: ios
      CHARACTER(LEN=*), INTENT(INOUT) :: emsg

      READ (fid, '(F6.0, F7.0)', IOSTAT=ios, IOMSG=emsg) values
   END SUBROUTINE read_fixed

   !> Opens a boundary series on a scratch file with hourly records; record *i* is at
   !> hour *i* of the run and has the value *i*.
   SUBROUTINE open_hourly(series, series_kind, first, last, run_length)
      TYPE(time_series), INTENT(INOUT) :: series
      INTEGER, INTENT(IN) :: series_kind !! Kind of the series.
      INTEGER, INTENT(IN) :: first !! First hour with a record.
      INTEGER, INTENT(IN) :: last !! Last hour with a record.
      REAL(KIND=R8P), INTENT(IN) :: run_length !! Length of the run (h).

      INTEGER :: fid, i
      INTEGER :: date(6) !! Year, month, day, hour, minute and second.

      OPEN (NEWUNIT=fid, STATUS='SCRATCH', FORM='FORMATTED')
      DO i = first, last
         date = DATE_FROM_HOUR(run_start + REAL(i, R8P))
         WRITE (fid, '(5(I0,1X),F0.1)') date(1:5), REAL(i)
      END DO
      REWIND (fid)
      CALL series%open_boundary(fid, 'test boundary', series_kind, 1, run_start, run_start + run_length, 1045)
   END SUBROUTINE open_hourly

   !> Reads a boundary series of 3 h in a run of 4 h; for the cases that stop.
   SUBROUTINE read_boundary(series_kind)
      INTEGER, INTENT(IN) :: series_kind

      TYPE(time_series) :: series
      REAL(KIND=R8P) :: val(1)

      CALL open_hourly(series, series_kind, 1, 3, 4.0_R8P)
      IF (series_kind == SERIES_FLUX) CALL series%get_mean(0.0_R8P, 3.5_R8P, val)
      IF (series_kind == SERIES_HEAD) CALL series%get_mid_value(0.0_R8P, 3.5_R8P, val)
      PRINT '(A)', 'the case did not stop'
   END SUBROUTINE read_boundary

   !> The flux is the average of the piecewise constant series over the step.
   SUBROUTINE test_flux_average()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: flux(1)

      CALL open_hourly(series, SERIES_FLUX, 1, 5, 5.0_R8P)
      CALL series%move_to(0.0_R8P)
      CALL series%get_mean(0.0_R8P, 0.5_R8P, flux)
      CALL assert_close_real(REAL(flux(1)), 1.0, 1.0E-5, 'flux: within the first record')
      CALL series%move_to(0.5_R8P)
      CALL series%get_mean(0.5_R8P, 1.0_R8P, flux)
      CALL assert_close_real(REAL(flux(1)), 1.5, 1.0E-5, 'flux: half of two records')
      CALL series%move_to(1.5_R8P)
      CALL series%get_mean(1.5_R8P, 2.5_R8P, flux)
      CALL assert_close_real(REAL(flux(1)), 3.2, 1.0E-5, 'flux: over three records')
   END SUBROUTINE test_flux_average

   !> The series reaches the end of the run; the last step ends after it.
   SUBROUTINE test_flux_overshoot()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: flux(1)

      CALL open_hourly(series, SERIES_FLUX, 1, 3, 3.0_R8P)
      CALL series%move_to(2.5_R8P)
      CALL series%get_mean(2.5_R8P, 2.0_R8P, flux)
      CALL assert_close_real(REAL(flux(1)), 3.0, 1.0E-5, 'flux: last record holds in the overshoot')
      CALL series%move_to(4.5_R8P)
      CALL series%get_mean(4.5_R8P, 1.0_R8P, flux)
      CALL assert_close_real(REAL(flux(1)), 3.0, 1.0E-5, 'flux: last record holds after the overshoot')
   END SUBROUTINE test_flux_overshoot

   !> A run that is longer than the series by less than the tolerance.
   SUBROUTINE test_flux_rounded_run_end()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: flux(1)

      CALL open_hourly(series, SERIES_FLUX, 1, 3, 3.0_R8P + 0.5_R8P*TIME_TOLERANCE)
      CALL series%move_to(2.0_R8P)
      CALL series%get_mean(2.0_R8P, 1.5_R8P, flux)
      CALL assert_close_real(REAL(flux(1)), 3.0, 1.0E-5, 'flux: a rounded run end is no missing data')
   END SUBROUTINE test_flux_rounded_run_end

   !> Records before the start of the run do not count.
   SUBROUTINE test_flux_early_record()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: flux(1)

      CALL open_hourly(series, SERIES_FLUX, -4, 5, 5.0_R8P)
      CALL series%move_to(0.0_R8P)
      CALL series%get_mean(0.0_R8P, 0.5_R8P, flux)
      CALL assert_close_real(REAL(flux(1)), 1.0, 1.0E-5, 'flux: records before the run, first record')
      CALL series%get_mean(0.0_R8P, 2.0_R8P, flux)
      CALL assert_close_real(REAL(flux(1)), 1.5, 1.0E-5, 'flux: records before the run, two records')
   END SUBROUTINE test_flux_early_record

   !> A restarted run begins inside the series.
   SUBROUTINE test_flux_restart()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: flux(1)

      CALL open_hourly(series, SERIES_FLUX, 1, 9, 9.0_R8P)
      CALL series%move_to(6.5_R8P)
      CALL series%get_mean(6.5_R8P, 1.0_R8P, flux)
      CALL assert_close_real(REAL(flux(1)), 7.5, 1.0E-5, 'flux: start inside the series')
   END SUBROUTINE test_flux_restart

   !> The head is interpolated to the middle of the step.
   SUBROUTINE test_head_interpolation()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: head(1)

      CALL open_hourly(series, SERIES_HEAD, 1, 5, 5.0_R8P)
      CALL series%move_to(0.0_R8P)
      CALL series%get_mid_value(0.0_R8P, 1.0_R8P, head)
      CALL assert_close_real(REAL(head(1)), 0.5, 1.0E-5, 'head: middle of the first interval')
      CALL series%move_to(1.0_R8P)
      CALL series%get_mid_value(1.0_R8P, 3.0_R8P, head)
      CALL assert_close_real(REAL(head(1)), 2.5, 1.0E-5, 'head: step over several records')
   END SUBROUTINE test_head_interpolation

   !> The series reaches the end of the run; the middle of the last step is after it.
   SUBROUTINE test_head_overshoot()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: head(1)

      CALL open_hourly(series, SERIES_HEAD, 1, 3, 3.0_R8P)
      CALL series%move_to(2.5_R8P)
      CALL series%get_mid_value(2.5_R8P, 2.0_R8P, head)
      CALL assert_close_real(REAL(head(1)), 3.0, 1.0E-5, 'head: last value holds in the overshoot')
      CALL series%move_to(4.5_R8P)
      CALL series%get_mid_value(4.5_R8P, 1.0_R8P, head)
      CALL assert_close_real(REAL(head(1)), 3.0, 1.0E-5, 'head: last value holds after the overshoot')
   END SUBROUTINE test_head_overshoot

   !> The head is interpolated between the records before and after the start of the run.
   SUBROUTINE test_head_early_record()
      TYPE(time_series) :: series
      REAL(KIND=R8P) :: head(1)

      CALL open_hourly(series, SERIES_HEAD, -4, 5, 5.0_R8P)
      CALL series%move_to(0.0_R8P)
      CALL series%get_mid_value(0.0_R8P, 1.0_R8P, head)
      CALL assert_close_real(REAL(head(1)), 0.5, 1.0E-5, 'head: records before the run')
   END SUBROUTINE test_head_early_record

END PROGRAM test_time_series
