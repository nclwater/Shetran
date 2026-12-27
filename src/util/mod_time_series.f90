!> summary: Reads input series and gives their values for any interval of the simulation.
!> author: Sven Berendsen, Southampton University
!>
!> A [[mod_time_series(module):time_series(type)]] keeps the records it has read
!> in a buffer. A record has a start, an end and one value per station. Records are
!> read when a time beyond the last one is asked for. They are released only by
!> `move_to`, once the simulation time has passed them. A shorter interval from the
!> same start can therefore be asked for again.
!>
!> | Operation | Result |
!> |:----------|:-------|
!> | `open` | Connects the series to an open file; positions a dated file at the start of the run |
!> | `move_to` | Reads up to the simulation time and releases the records before it |
!> | `get_record` | Start, end and values of a record in the buffer; reads it if necessary |
!> | `get_sum` | Integral of the values over an interval |
!> | `get_value` | Values of the record that contains a time |
!> | `get_mean` | Mean of a flux over a step |
!> | `get_mid_value` | Head at the middle of a step |
!>
!> The buffer starts with an empty record that ends at the start of the run.
!>
!> | Input | Rule |
!> |:------|:-----|
!> | File without dates | List-directed: a record may span several lines, blank lines are skipped, and text after the last value is ignored |
!> | Boundary series (`open_boundary`) | List-directed: year, month, day, hour and minute, then the values. The time is the **end** of the record |
!> | File with dates | One line per record: time stamp, then the values. The stamps determine the times of the records, see below. Blank lines at the end are ignored |
!> | Missing value (`,,`) | Fatal error 1075 if the run needs the record |
!> | End of the file | Fatal error 1075 if the missing record would start before the end of the run by more than `TIME_TOLERANCE`. Otherwise a last record follows for the overshoot of the last step: rain is 0, other values hold |
!>
!> In a file with dates, a record starts at its stamp. It ends at the next stamp, if
!> that follows after one interval, within `TIME_TOLERANCE`. Rounded stamps or
!> intervals therefore do not add up. Other cases:
!>
!> | Next stamp | Rain | PE (`is_zero_after_end` = false) | State |
!> |:-----------|:-----|:---|:------|
!> | Later (gap), warning 1079 | 0 after one interval | After one interval, linear between the rates of the two records, constant in each interval | Holds |
!> | Earlier, warning 1079 | The whole depth falls before it | Same | Value up to the stamp |
!> | Not after the last one | Error 1079 | Same | Same |
!>
!> A file whose first stamp is after the start of the run stops it with error 1079.
!>
!> Boundary series have no fixed interval. A flux (`SERIES_FLUX`) is constant from the
!> last time to the time of the record. A head (`SERIES_HEAD`) is interpolated linearly
!> between the times, from 0 at the start of the run if the first record is later. After
!> the end of the file, the last value holds in the overshoot of the last step.
!>
!> Times are in hours since the start of the run.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-23 | SvB | - | Initial version. The rules for the end of a file and the dated records are from [[rest(module)]]. |
!> | 2026-12-23 | SvB | - | The time stamps determine the times of dated records; before, they were only used to find the first record. |
!> | 2026-12-23 | SvB | - | Blank lines at the end of a dated file are ignored. |
!> | 2026-12-23 | SvB | - | Added the boundary series, from `FINPUT` and `HINPUT` in [[utilsmod(module)]]. Records before the start of the run no longer count in the first step. |
!> | 2026-12-27 | SvB | - | A message with a long file name, or about a missing value in the first record of a flux, no longer ends in a run-time error. |
!> @endhistory
MODULE mod_time_series

   USE MOD_PARAMETERS, ONLY: I_P, R8P, LENGTH_LINE, LENGTH_LINELONG, LENGTH_FILEPATH, LENGTH_TEXT_R8P
   USE mod_error, ONLY: RAISE_ERROR, ERRLVL_fatal, ERRLVL_warn, FID_logfile, errstat_alloc
   USE mod_time_control, ONLY: UZNOW
   USE UTILSMOD, ONLY: HOUR_FROM_DATE, DATE_FROM_HOUR, TIME_TOLERANCE
   USE stdlib_system, ONLY: base_name

   IMPLICIT NONE
   PRIVATE

   PUBLIC :: time_series, read_values_interface, stamp_text
   PUBLIC :: SERIES_DEPTH, SERIES_STATE, SERIES_RATE, SERIES_FLUX, SERIES_HEAD

   ! kinds of series
   INTEGER(KIND=I_P), PARAMETER :: SERIES_DEPTH = 1 !! A value is a depth over the interval; the buffer keeps the rate.
   INTEGER(KIND=I_P), PARAMETER :: SERIES_STATE = 2 !! A value holds during the interval, e.g. a temperature.
   INTEGER(KIND=I_P), PARAMETER :: SERIES_RATE = 3 !! A value is a rate that holds during the interval.
   INTEGER(KIND=I_P), PARAMETER :: SERIES_FLUX = 4 !! Boundary series: a value holds from the last time to its own time.
   INTEGER(KIND=I_P), PARAMETER :: SERIES_HEAD = 5 !! Boundary series: linear between the times.

   REAL(KIND=R8P), PARAMETER :: MISSING_VALUE = -HUGE(1.0_R8P) !! Marks a value that the file does not give.
   REAL(KIND=R8P), PARAMETER :: ROUNDING = 1.0E-9_R8P !! A time this short after a boundary of two records is at the boundary [h].
   INTEGER(KIND=I_P), PARAMETER :: CAPACITY_START = 8 !! Records the buffer can hold at first.
   INTEGER(KIND=I_P), PARAMETER :: LENGTH_STAMP = 20 !! Length of `1980-01-01T00:00:00` and the character behind it.

   ABSTRACT INTERFACE
      !> Reads one record that is neither list-directed nor dated.
      SUBROUTINE read_values_interface(fid, values, ios, emsg)
         IMPORT :: R8P
         INTEGER, INTENT(IN) :: fid !! Unit of the file.
         REAL(KIND=R8P), INTENT(INOUT) :: values(:) !! Values of the record.
         INTEGER, INTENT(OUT) :: ios !! `IOSTAT=` of the read.
         CHARACTER(LEN=*), INTENT(INOUT) :: emsg !! `IOMSG=` of the read.
      END SUBROUTINE read_values_interface
   END INTERFACE

   !> An input series with a buffer of records.
   TYPE :: time_series
      PRIVATE
      INTEGER :: fid = -1 !! Unit of the file.
      CHARACTER(LEN=:), ALLOCATABLE :: description !! Content of the file for messages.
      CHARACTER(LEN=:), ALLOCATABLE :: label !! Content and name of the file for messages.
      INTEGER(KIND=I_P) :: series_kind = SERIES_STATE !! `SERIES_DEPTH`, `SERIES_STATE` or `SERIES_RATE`.
      INTEGER(KIND=I_P) :: n_values = 0 !! Number of values in a record.
      REAL(KIND=R8P) :: interval = 0.0_R8P !! Length of a record [h].
      REAL(KIND=R8P) :: run_end = 0.0_R8P !! End of the run [h].
      REAL(KIND=R8P) :: hour_start = 0.0_R8P !! Start of the run, absolute hour count [h].
      LOGICAL :: is_dated = .FALSE. !! Records start with a time stamp.
      LOGICAL :: is_boundary = .FALSE. !! Boundary series: the time of a record is its end.
      INTEGER(KIND=I_P) :: end_error = 1075 !! Error number if the file ends before the run.
      LOGICAL :: has_ended = .FALSE. !! End of the file reached; it must not be read again.
      LOGICAL :: is_line_pending = .FALSE. !! `line` holds a record that is not in the buffer yet.
      REAL(KIND=R8P) :: pending_start = 0.0_R8P !! Start of the record in `line` [h].
      LOGICAL :: is_gap_open = .FALSE. !! The gap before the record in `line` is not filled yet.
      REAL(KIND=R8P) :: gap_first_stamp = 0.0_R8P !! Start of the record before the gap [h].
      INTEGER(KIND=I_P) :: n_gaps = 0 !! Number of stamps that are later than expected.
      INTEGER(KIND=I_P) :: n_early = 0 !! Number of stamps that are earlier than expected.
      INTEGER(KIND=I_P) :: n_read = 0 !! Number of records read, for messages.
      CHARACTER(LEN=:), ALLOCATABLE :: line !! Last dated record as text.
      PROCEDURE(read_values_interface), POINTER, NOPASS :: read_values => NULL() !! Read routine for other layouts.
      LOGICAL, ALLOCATABLE :: is_zero_after_end(:) !! Values that are 0 in the overshoot; the others hold.
      ! buffer
      INTEGER(KIND=I_P) :: first = 1 !! Position of the first record in the buffer.
      INTEGER(KIND=I_P) :: last = 0 !! Position of the last record in the buffer.
      REAL(KIND=R8P), ALLOCATABLE :: starts(:) !! Start of each record [h].
      REAL(KIND=R8P), ALLOCATABLE :: ends(:) !! End of each record [h].
      REAL(KIND=R8P), ALLOCATABLE :: values(:, :) !! Values by station and record.
      INTEGER(KIND=I_P), ALLOCATABLE :: numbers(:) !! Number of each record in the file, for messages.
   CONTAINS
      PROCEDURE, PUBLIC :: open => series_open
      PROCEDURE, PUBLIC :: open_boundary => series_open_boundary
      PROCEDURE, PUBLIC :: move_to => series_move_to
      PROCEDURE, PUBLIC :: get_record => series_get_record
      PROCEDURE, PUBLIC :: get_sum => series_get_sum
      PROCEDURE, PUBLIC :: get_value => series_get_value
      PROCEDURE, PUBLIC :: get_mean => series_get_mean
      PROCEDURE, PUBLIC :: get_mid_value => series_get_mid_value
      PROCEDURE, PUBLIC :: report => series_report
      PROCEDURE, PUBLIC :: count_irregular => series_count_irregular
      PROCEDURE :: read_next
      PROCEDURE :: read_next_dated
      PROCEDURE :: read_next_boundary
      PROCEDURE :: fill_gap
      PROCEDURE :: warn_stamp
      PROCEDURE :: read_line
      PROCEDURE :: find_first_record
      PROCEDURE :: append_record
      PROCEDURE :: check_values
      PROCEDURE :: accept_end
      PROCEDURE :: stop_on_read_error
   END TYPE time_series

CONTAINS

   !> summary: Connects the series to a file that is already open.
   !>
   !> In a dated file, records that end before the start of the run are skipped.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE series_open(self, fid, description, series_kind, n_values, interval, hour_start, hour_end, &
                          is_dated, read_values, is_zero_after_end)
      CLASS(time_series), INTENT(INOUT) :: self
      INTEGER, INTENT(IN) :: fid !! Unit of the file, positioned at the first record.
      CHARACTER(LEN=*), INTENT(IN) :: description !! Content of the file for messages.
      INTEGER(KIND=I_P), INTENT(IN) :: series_kind !! `SERIES_DEPTH`, `SERIES_STATE` or `SERIES_RATE`.
      INTEGER(KIND=I_P), INTENT(IN) :: n_values !! Number of values in a record.
      REAL(KIND=R8P), INTENT(IN) :: interval !! Length of a record [h].
      REAL(KIND=R8P), INTENT(IN) :: hour_start !! Start of the run, absolute hour count [h].
      REAL(KIND=R8P), INTENT(IN) :: hour_end !! End of the run, absolute hour count [h].
      LOGICAL, INTENT(IN) :: is_dated !! Records start with a time stamp.
      PROCEDURE(read_values_interface), OPTIONAL :: read_values !! Read routine for any other layout.
      LOGICAL, INTENT(IN), OPTIONAL :: is_zero_after_end(:) !! 0 in the overshoot of the last step (default: depths only).

      INTEGER :: status
      CHARACTER(LEN=LENGTH_FILEPATH) :: filename
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      self%fid = fid
      self%description = description
      filename = ''
      INQUIRE (UNIT=fid, NAME=filename)
      self%label = description//' file "'//base_name(TRIM(filename))//'"'
      self%series_kind = series_kind
      self%n_values = n_values
      self%interval = interval
      self%hour_start = hour_start
      self%run_end = hour_end - hour_start
      self%is_dated = is_dated
      self%has_ended = .FALSE.
      self%is_line_pending = .FALSE.
      self%is_gap_open = .FALSE.
      self%n_gaps = 0
      self%n_early = 0
      self%n_read = 0
      self%read_values => NULL()
      IF (PRESENT(read_values)) self%read_values => read_values

      IF (ALLOCATED(self%starts)) DEALLOCATE (self%starts, self%ends, self%values, self%numbers, self%is_zero_after_end)
      ALLOCATE (self%starts(CAPACITY_START), self%ends(CAPACITY_START), self%numbers(CAPACITY_START), &
                self%values(n_values, CAPACITY_START), self%is_zero_after_end(n_values), STAT=status, ERRMSG=emsg)
      CALL errstat_alloc(status, 'buffer of the '//description//' file', 'mod_time_series:open', emsg)

      self%is_zero_after_end = series_kind == SERIES_DEPTH
      IF (PRESENT(is_zero_after_end)) self%is_zero_after_end = is_zero_after_end

      ! empty record up to the start of the run
      self%first = 1
      self%last = 1
      self%starts(1) = 0.0_R8P
      self%ends(1) = 0.0_R8P
      self%values(:, 1) = 0.0_R8P
      self%numbers(1) = 0

      IF (is_dated) THEN
         CALL self%find_first_record()
         ! the first record may start before the run
         self%starts(1) = self%pending_start
         self%ends(1) = self%pending_start
         CALL self%move_to(0.0_R8P)
      END IF

   END SUBROUTINE series_open

   !> summary: Connects a boundary series to a file that is already open.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE series_open_boundary(self, fid, description, series_kind, n_values, hour_start, hour_end, end_error)
      CLASS(time_series), INTENT(INOUT) :: self
      INTEGER, INTENT(IN) :: fid !! Unit of the file, positioned at the first record.
      CHARACTER(LEN=*), INTENT(IN) :: description !! Content of the file for messages.
      INTEGER(KIND=I_P), INTENT(IN) :: series_kind !! `SERIES_FLUX` or `SERIES_HEAD`.
      INTEGER(KIND=I_P), INTENT(IN) :: n_values !! Number of values in a record.
      REAL(KIND=R8P), INTENT(IN) :: hour_start !! Start of the run, absolute hour count [h].
      REAL(KIND=R8P), INTENT(IN) :: hour_end !! End of the run, absolute hour count [h].
      INTEGER(KIND=I_P), INTENT(IN) :: end_error !! Error number if the file ends before the run.

      CALL self%open(fid, description, series_kind, n_values, 0.0_R8P, hour_start, hour_end, .FALSE.)
      self%is_boundary = .TRUE.
      self%end_error = end_error

      ! a flux holds up to the time of its record, so the first record has no start
      IF (series_kind == SERIES_FLUX) THEN
         self%starts(1) = -HUGE(1.0_R8P)
         self%ends(1) = -HUGE(1.0_R8P)
      END IF

   END SUBROUTINE series_open_boundary

   !> summary: Reads up to `time` and releases the records that end before it.
   !>
   !> Call it with the simulation time only, because released records are lost. A head
   !> series also keeps the last record before `time`, because it is interpolated.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE series_move_to(self, time)
      CLASS(time_series), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(IN) :: time !! Simulation time [h].

      IF (self%series_kind == SERIES_HEAD) THEN
         DO
            IF (self%first == self%last) THEN
               IF (self%ends(self%last) >= time) EXIT
               CALL self%read_next()
            END IF
            IF (self%ends(self%first + 1) >= time) EXIT
            self%first = self%first + 1
         END DO
         RETURN
      END IF

      DO WHILE (self%ends(self%first) < time)
         IF (self%first == self%last) CALL self%read_next()
         self%first = self%first + 1
      END DO

   END SUBROUTINE series_move_to

   !> summary: Gives a record of the buffer, counted from the first one.
   !>
   !> Records are read until the buffer contains it.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE series_get_record(self, position, record_start, record_end, values)
      CLASS(time_series), INTENT(INOUT) :: self
      INTEGER(KIND=I_P), INTENT(IN) :: position !! 1 is the first record in the buffer.
      REAL(KIND=R8P), INTENT(OUT) :: record_start !! Start of the record [h].
      REAL(KIND=R8P), INTENT(OUT) :: record_end !! End of the record [h].
      REAL(KIND=R8P), INTENT(OUT) :: values(:) !! Values; rates per hour for a depth.

      INTEGER(KIND=I_P) :: i

      DO WHILE (self%last - self%first + 1 < position)
         CALL self%read_next()
      END DO

      i = self%first + position - 1
      CALL self%check_values(i)
      record_start = self%starts(i)
      record_end = self%ends(i)
      values = self%values(:, i)

   END SUBROUTINE series_get_record

   !> summary: Integrates the values over an interval.
   !>
   !> For a depth, the result is the depth in the interval. The interval must start
   !> in the first record of the buffer, i.e. at the simulation time.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from `METIN` in [[rest(module)]]. |
   !> @endhistory
   SUBROUTINE series_get_sum(self, time_start, time_end, total)
      CLASS(time_series), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(IN) :: time_start !! Start of the interval [h].
      REAL(KIND=R8P), INTENT(IN) :: time_end !! End of the interval [h].
      REAL(KIND=R8P), INTENT(OUT) :: total(:) !! Integral per station.

      INTEGER(KIND=I_P) :: position
      REAL(KIND=R8P) :: record_start, record_end
      REAL(KIND=R8P) :: rate(SIZE(total))

      CALL self%get_record(1, record_start, record_end, rate)
      total = (MIN(time_end, record_end) - time_start)*rate

      position = 1
      DO WHILE (record_end < time_end)
         position = position + 1
         CALL self%get_record(position, record_start, record_end, rate)
         total = total + (MIN(time_end, record_end) - record_start)*rate
      END DO

   END SUBROUTINE series_get_sum

   !> summary: Gives the values at a time.
   !>
   !> At the boundary of two records, the earlier one counts. The end of a dated record has a
   !> rounding error, so the comparison has a tolerance.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> | 2026-12-27 | SvB | Tolerance at the boundary of two records. |
   !> @endhistory
   SUBROUTINE series_get_value(self, time, values)
      CLASS(time_series), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(IN) :: time !! Time, not before the simulation time [h].
      REAL(KIND=R8P), INTENT(OUT) :: values(:) !! Value per station.

      INTEGER(KIND=I_P) :: i

      DO WHILE (self%ends(self%last) < time - ROUNDING)
         CALL self%read_next()
      END DO

      i = self%first
      DO WHILE (self%ends(i) < time - ROUNDING)
         i = i + 1
      END DO

      CALL self%check_values(i)
      values = self%values(:, i)

   END SUBROUTINE series_get_value

   !> summary: Averages a flux over a step.
   !>
   !> If one record covers the step, its value is returned unchanged.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from `FINPUT` in [[utilsmod(module)]]. |
   !> @endhistory
   SUBROUTINE series_get_mean(self, time_start, step, mean)
      CLASS(time_series), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(IN) :: time_start !! Start of the step, i.e. the simulation time [h].
      REAL(KIND=R8P), INTENT(IN) :: step !! Length of the step [h].
      REAL(KIND=R8P), INTENT(OUT) :: mean(:) !! Mean per category.

      REAL(KIND=R8P) :: record_start, record_end

      CALL self%get_record(1, record_start, record_end, mean)
      IF (record_end >= time_start + step) RETURN

      CALL self%get_sum(time_start, time_start + step, mean)
      mean = mean/step

   END SUBROUTINE series_get_mean

   !> summary: Interpolates a head to the middle of a step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from `HINPUT` in [[utilsmod(module)]]. |
   !> @endhistory
   SUBROUTINE series_get_mid_value(self, time_start, step, values)
      CLASS(time_series), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(IN) :: time_start !! Start of the step, i.e. the simulation time [h].
      REAL(KIND=R8P), INTENT(IN) :: step !! Length of the step [h].
      REAL(KIND=R8P), INTENT(OUT) :: values(:) !! Head per category.

      INTEGER(KIND=I_P) :: i
      REAL(KIND=R8P) :: time !! Middle of the step [h].

      DO WHILE (self%ends(self%last) < time_start + step)
         CALL self%read_next()
      END DO

      time = time_start + 0.5_R8P*step
      i = self%first
      DO WHILE (self%ends(i) < time)
         i = i + 1
      END DO

      CALL self%check_values(i)
      IF (i == self%first) THEN
         values = self%values(:, i)
      ELSE
         CALL self%check_values(i - 1)
         values = self%values(:, i - 1) + (self%values(:, i) - self%values(:, i - 1))* &
                  ((time - self%ends(i - 1))/(self%ends(i) - self%ends(i - 1)))
      END IF

   END SUBROUTINE series_get_mid_value

   !> summary: Reads the next record into the buffer.
   !>
   !> The record starts at the end of the last one, except in a dated file, see
   !> [[read_next_dated]].
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from `METIN` in [[rest(module)]]. |
   !> @endhistory
   SUBROUTINE read_next(self)
      CLASS(time_series), INTENT(INOUT) :: self

      REAL(KIND=R8P) :: record(self%n_values)
      REAL(KIND=R8P) :: record_start
      INTEGER :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      IF (self%is_line_pending) THEN
         CALL self%read_next_dated()
         RETURN
      ELSE IF (self%is_boundary) THEN
         CALL self%read_next_boundary()
         RETURN
      END IF

      record_start = self%ends(self%last)
      ios = 0
      emsg = ''
      record = MISSING_VALUE

      IF (.NOT. self%has_ended) THEN
         IF (ASSOCIATED(self%read_values)) THEN
            CALL self%read_values(self%fid, record, ios, emsg)
         ELSE IF (self%is_dated) THEN
            ios = -1 ! no line is left, see read_next_dated
         ELSE
            READ (self%fid, *, IOSTAT=ios, IOMSG=emsg) record
         END IF

         IF (ios > 0) CALL self%stop_on_read_error(emsg)
         IF (ios < 0) CALL self%accept_end(record_start)
      END IF

      IF (self%has_ended) THEN
         ! overshoot of the last step
         record = MERGE(0.0_R8P, self%values(:, self%last), self%is_zero_after_end)
      ELSE
         self%n_read = self%n_read + 1
         IF (self%series_kind == SERIES_DEPTH) THEN
            WHERE (record > MISSING_VALUE) record = record/self%interval
         END IF
      END IF

      CALL self%append_record(record_start, record_start + self%interval, record)

   END SUBROUTINE read_next

   !> summary: Moves the dated record in `line` to the buffer and reads the next line.
   !>
   !> The next stamp gives the end of the record. See the table in the description of
   !> the module for stamps that are later or earlier than expected.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE read_next_dated(self)
      CLASS(time_series), INTENT(INOUT) :: self

      REAL(KIND=R8P) :: record(self%n_values)
      REAL(KIND=R8P) :: record_start, record_end, next_start
      REAL(KIND=R8P) :: stamp !! Time stamp, absolute hour count [h].
      LOGICAL :: is_gap
      INTEGER :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      CHARACTER(LEN=LENGTH_LINELONG) :: message

      emsg = ''
      record_start = self%pending_start

      record = MISSING_VALUE
      READ (self%line(LENGTH_STAMP + 1:), *, IOSTAT=ios, IOMSG=emsg) record
      IF (ios < 0) emsg = 'The line has too few values.'
      IF (ios /= 0) CALL self%stop_on_read_error(emsg)
      self%n_read = self%n_read + 1

      ! the next stamp
      is_gap = .FALSE.
      record_end = record_start + self%interval
      next_start = record_end
      CALL self%read_line(stamp, ios, emsg)
      IF (ios > 0) CALL self%stop_on_read_error(emsg)
      self%is_line_pending = ios == 0

      IF (self%is_line_pending) THEN
         next_start = stamp - self%hour_start
         IF (next_start <= record_start) THEN
            WRITE (message, '(3A,I0,3A)') 'The ', self%label, ': the time stamp of record ', self%n_read + 1, ' (', &
               stamp_text(stamp), ') is not later than the one before.'
            CALL RAISE_ERROR(ERRLVL_fatal, 1079, FID_logfile, 0, 0, TRIM(message), UZNOW)
         ELSE IF (next_start > record_end + TIME_TOLERANCE) THEN
            is_gap = .TRUE.
            CALL self%warn_stamp(stamp, next_start - record_end)
            IF (self%series_kind == SERIES_STATE) record_end = next_start
         ELSE
            IF (next_start < record_end - TIME_TOLERANCE) CALL self%warn_stamp(stamp, next_start - record_end)
            record_end = next_start
         END IF
      END IF

      IF (self%series_kind == SERIES_DEPTH) THEN
         WHERE (record > MISSING_VALUE) record = record/(record_end - record_start)
      END IF

      ! the gap before this record, then the record
      IF (self%is_gap_open) CALL self%fill_gap(record_start, record)
      CALL self%append_record(record_start, record_end, record)

      self%is_gap_open = is_gap .AND. self%series_kind /= SERIES_STATE
      self%gap_first_stamp = record_start
      self%pending_start = next_start

      ! rain is 0 in a gap, whatever the next record contains
      IF (self%is_gap_open .AND. ALL(self%is_zero_after_end)) THEN
         CALL self%append_record(record_end, next_start, SPREAD(0.0_R8P, 1, self%n_values))
         self%is_gap_open = .FALSE.
      END IF

   END SUBROUTINE read_next_dated

   !> summary: Reads the next record of a boundary series.
   !>
   !> The record starts at the time of the last one and ends at its own time. The
   !> record after the end of the file has no end.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE read_next_boundary(self)
      CLASS(time_series), INTENT(INOUT) :: self

      REAL(KIND=R8P) :: record(self%n_values)
      REAL(KIND=R8P) :: last_time
      INTEGER :: date(5) !! Year, month, day, hour and minute.
      INTEGER :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      last_time = self%ends(self%last)
      emsg = ''
      record = MISSING_VALUE
      READ (self%fid, *, IOSTAT=ios, IOMSG=emsg) date, record
      IF (ios > 0) CALL self%stop_on_read_error(emsg)

      IF (ios < 0) THEN
         CALL self%accept_end(last_time)
         record = self%values(:, self%last)
         CALL self%append_record(last_time, HUGE(1.0_R8P), record)
      ELSE
         self%n_read = self%n_read + 1
         CALL self%append_record(last_time, HOUR_FROM_DATE(date(1), date(2), date(3), date(4), date(5)) - self%hour_start, record)
      END IF

   END SUBROUTINE read_next_boundary

   !> summary: Fills the gap between the last record in the buffer and the next one.
   !>
   !> Adds one record for each interval. Its rate is interpolated between the rates
   !> of the two records at their stamps, for the start of the interval. The last one
   !> ends at the next stamp.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE fill_gap(self, next_start, next_rate)
      CLASS(time_series), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(IN) :: next_start !! Start of the record after the gap [h].
      REAL(KIND=R8P), INTENT(IN) :: next_rate(:) !! Rates of the record after the gap.

      REAL(KIND=R8P) :: last_rate(self%n_values), rate(self%n_values)
      REAL(KIND=R8P) :: time_start, time_end, weight

      last_rate = self%values(:, self%last)
      time_start = self%ends(self%last)

      DO WHILE (time_start < next_start)
         time_end = time_start + self%interval
         IF (time_end > next_start - TIME_TOLERANCE) time_end = next_start
         weight = (time_start - self%gap_first_stamp)/(next_start - self%gap_first_stamp)

         ! a missing value on one side is also missing in the gap
         rate = MISSING_VALUE
         WHERE (last_rate > MISSING_VALUE .AND. next_rate > MISSING_VALUE) rate = last_rate + (next_rate - last_rate)*weight

         CALL self%append_record(time_start, time_end, rate)
         time_start = time_end
      END DO

   END SUBROUTINE fill_gap

   !> summary: Counts a stamp that is later or earlier than expected; warns about the first one.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE warn_stamp(self, stamp, difference)
      CLASS(time_series), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(IN) :: stamp !! Time stamp, absolute hour count [h].
      REAL(KIND=R8P), INTENT(IN) :: difference !! Difference from the expected time; positive for a gap [h].

      CHARACTER(LEN=:), ALLOCATABLE :: reaction
      CHARACTER(LEN=LENGTH_LINELONG) :: message

      IF (self%n_gaps + self%n_early == 0) THEN
         IF (difference < 0.0_R8P) THEN
            reaction = 'The record before it ends there.'
         ELSE IF (self%series_kind == SERIES_STATE) THEN
            reaction = 'The last value holds in the gap.'
         ELSE IF (ALL(self%is_zero_after_end)) THEN
            reaction = 'The value in the gap is 0.'
         ELSE
            reaction = 'The values in the gap are interpolated between the records on both sides.'
         END IF
         WRITE (message, '(5A,F0.3,3A)') 'The ', self%label, ': the record at ', stamp_text(stamp), ' is ', &
            ABS(difference), ' h '//TRIM(MERGE('later  ', 'earlier', difference > 0.0_R8P)), ' than expected. ', &
            reaction//' Further cases are only counted.'
         CALL RAISE_ERROR(ERRLVL_warn, 1079, FID_logfile, 0, 0, TRIM(message), UZNOW)
      END IF

      IF (difference > 0.0_R8P) THEN
         self%n_gaps = self%n_gaps + 1
      ELSE
         self%n_early = self%n_early + 1
      END IF

   END SUBROUTINE warn_stamp

   !> summary: Writes the number of irregular time stamps to the PRI file, if there are any.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE series_report(self)
      CLASS(time_series), INTENT(IN) :: self

      IF (self%n_gaps + self%n_early == 0) RETURN
      WRITE (FID_logfile, '(1X, 3A, I0, A, I0, A)') 'Time stamps in the ', self%label, ': ', self%n_gaps, &
         ' gaps, ', self%n_early, ' records that are shorter than the interval.'

   END SUBROUTINE series_report

   !> summary: Number of time stamps that are later or earlier than expected.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   PURE FUNCTION series_count_irregular(self) RESULT(n)
      CLASS(time_series), INTENT(IN) :: self
      INTEGER(KIND=I_P) :: n

      n = self%n_gaps + self%n_early

   END FUNCTION series_count_irregular

   !> summary: Date and time of an absolute hour count, for messages.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   FUNCTION stamp_text(stamp) RESULT(text)
      REAL(KIND=R8P), INTENT(IN) :: stamp !! Absolute hour count [h].
      CHARACTER(LEN=16) :: text

      INTEGER :: date(6)

      date = DATE_FROM_HOUR(stamp + 1.0E-3_R8P) ! rounding must not give the minute before
      WRITE (text, '(I4.4, 2(A, I2.2), A, I2.2, A, I2.2)') date(1), '-', date(2), '-', date(3), 'T', date(4), ':', date(5)

   END FUNCTION stamp_text

   !> summary: Adds a record to the buffer, and makes room for it if necessary.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE append_record(self, record_start, record_end, record)
      CLASS(time_series), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(IN) :: record_start !! Start of the record [h].
      REAL(KIND=R8P), INTENT(IN) :: record_end !! End of the record [h].
      REAL(KIND=R8P), INTENT(IN) :: record(:) !! Values of the record.

      INTEGER(KIND=I_P) :: n, capacity
      INTEGER :: status
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I_P), ALLOCATABLE :: new_numbers(:)
      REAL(KIND=R8P), ALLOCATABLE :: new_starts(:), new_ends(:), new_values(:, :)

      IF (self%last == SIZE(self%starts)) THEN
         n = self%last - self%first + 1
         capacity = SIZE(self%starts)
         IF (2*n > capacity) capacity = 2*capacity

         ALLOCATE (new_starts(capacity), new_ends(capacity), new_numbers(capacity), &
                   new_values(self%n_values, capacity), STAT=status, ERRMSG=emsg)
         CALL errstat_alloc(status, 'buffer of the '//self%description//' file', 'mod_time_series:append_record', emsg)
         new_starts(1:n) = self%starts(self%first:self%last)
         new_ends(1:n) = self%ends(self%first:self%last)
         new_numbers(1:n) = self%numbers(self%first:self%last)
         new_values(:, 1:n) = self%values(:, self%first:self%last)
         CALL MOVE_ALLOC(new_starts, self%starts)
         CALL MOVE_ALLOC(new_ends, self%ends)
         CALL MOVE_ALLOC(new_numbers, self%numbers)
         CALL MOVE_ALLOC(new_values, self%values)
         self%first = 1
         self%last = n
      END IF

      self%last = self%last + 1
      self%starts(self%last) = record_start
      self%ends(self%last) = record_end
      self%values(:, self%last) = record
      self%numbers(self%last) = self%n_read

   END SUBROUTINE append_record

   !> summary: Reads the time stamp and the text of the next dated record.
   !>
   !> Blank lines at the end of the file are skipped. A blank line before a record is
   !> an error.
   !>
   !> The values stay in `line` as text, behind `LENGTH_STAMP` characters. `line` grows
   !> with the longest record. The seconds of the stamp are not used.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from `READ_DATED_RECORD` in [[rest(module)]]. A line of any length is read completely. |
   !> @endhistory
   SUBROUTINE read_line(self, stamp, ios, emsg)
      CLASS(time_series), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(OUT) :: stamp !! Time stamp, absolute hour count [h].
      INTEGER, INTENT(OUT) :: ios !! `IOSTAT=` of the read.
      CHARACTER(LEN=*), INTENT(INOUT) :: emsg !! `IOMSG=` of the read.

      INTEGER :: year, month, day, hour, minute, second
      INTEGER :: length !! Characters of the line read so far.
      INTEGER :: n_new !! Characters read by the last read.
      INTEGER :: n_blank !! Number of blank lines before the record.
      CHARACTER(LEN=:), ALLOCATABLE :: longer_line

      stamp = 0.0_R8P
      n_blank = 0
      IF (.NOT. ALLOCATED(self%line)) &
         ALLOCATE (CHARACTER(LEN=LENGTH_STAMP + self%n_values*LENGTH_TEXT_R8P) :: self%line)

      ! read the line in pieces up to its end
      length = 0
      DO
         READ (self%fid, '(A)', ADVANCE='NO', SIZE=n_new, IOSTAT=ios, IOMSG=emsg) self%line(length + 1:)
         IF (IS_IOSTAT_EOR(ios)) THEN
            IF (LEN_TRIM(self%line) > 0) EXIT
            n_blank = n_blank + 1
            length = 0
            CYCLE
         END IF
         IF (ios /= 0) RETURN
         length = LEN(self%line)
         ALLOCATE (CHARACTER(LEN=2*length) :: longer_line)
         longer_line(1:length) = self%line
         CALL MOVE_ALLOC(longer_line, self%line)
      END DO

      IF (n_blank > 0) THEN
         ios = 1
         WRITE (emsg, '(A,I0,A)') 'There are ', n_blank, ' blank lines before it. They are only allowed at the end of the file.'
         RETURN
      END IF

      READ (self%line, '(I4, 5(1X, I2))', IOSTAT=ios, IOMSG=emsg) year, month, day, hour, minute, second
      IF (ios == 0) stamp = HOUR_FROM_DATE(year, month, day, hour, minute)

   END SUBROUTINE read_line

   !> summary: Moves a dated file to the first record of the run.
   !>
   !> This is the last record that starts at the start of the run or earlier, within
   !> `TIME_TOLERANCE`. If the file has none, the run stops with error 1079.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from [[rest:TMSTEP]]. |
   !> @endhistory
   SUBROUTINE find_first_record(self)
      CLASS(time_series), INTENT(INOUT) :: self

      REAL(KIND=R8P) :: stamp !! Time stamp, absolute hour count [h].
      CHARACTER(LEN=:), ALLOCATABLE :: line_before !! The line before the current one.
      INTEGER :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      CHARACTER(LEN=LENGTH_LINELONG) :: message

      emsg = ''
      self%n_read = -1
      DO
         CALL self%read_line(stamp, ios, emsg)
         IF (ios > 0) CALL self%stop_on_read_error(emsg)
         IF (ios < 0) EXIT

         IF (stamp > self%hour_start + TIME_TOLERANCE) THEN
            IF (ALLOCATED(line_before)) EXIT
            WRITE (message, '(9A)') 'The ', self%label, ' starts at ', stamp_text(stamp), ', but the run starts at ', &
               stamp_text(self%hour_start), '. A time stamp is the start of the interval. ', &
               'If the stamps are the end of the interval, move them by one interval.'
            CALL RAISE_ERROR(ERRLVL_fatal, 1079, FID_logfile, 0, 0, TRIM(message), UZNOW)
         END IF

         self%n_read = self%n_read + 1
         self%pending_start = stamp - self%hour_start
         ! a stamp just after the start of the run counts as the start
         IF (ABS(self%pending_start) <= TIME_TOLERANCE) self%pending_start = MIN(self%pending_start, 0.0_R8P)
         line_before = self%line
      END DO

      IF (.NOT. ALLOCATED(line_before)) CALL RAISE_ERROR(ERRLVL_fatal, 1075, FID_logfile, 0, 0, &
                                                         'The '//self%label//' has no records.', UZNOW)

      ! back to the record before; the next line is read again
      BACKSPACE (self%fid)
      self%line = line_before
      self%is_line_pending = .TRUE.

   END SUBROUTINE find_first_record

   !> summary: Stops the run if a record has a missing value.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE check_values(self, i)
      CLASS(time_series), INTENT(IN) :: self
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Position in the buffer.

      INTEGER(KIND=I_P) :: station
      CHARACTER(LEN=LENGTH_LINELONG) :: message

      DO station = 1, self%n_values
         IF (self%values(station, i) > MISSING_VALUE) CYCLE
         ! a boundary record stands for its own time, and the first one of a flux has no start
         WRITE (message, '(3A,I0,A,F0.3,A,I0,A)') 'The ', self%label, ', record ', self%numbers(i), ' (', &
            MERGE(self%ends(i), self%starts(i), self%is_boundary), ' h), has no value for station ', station, '.'
         CALL RAISE_ERROR(ERRLVL_fatal, 1075, FID_logfile, 0, 0, TRIM(message), UZNOW)
      END DO

   END SUBROUTINE check_values

   !> summary: Accepts the end of the file in the overshoot of the last step, or stops the run.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version, from `check_met_file_end` in [[rest(module)]]. |
   !> @endhistory
   SUBROUTINE accept_end(self, record_start)
      CLASS(time_series), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(IN) :: record_start !! Start of the missing record [h].

      CHARACTER(LEN=LENGTH_LINELONG) :: message

      self%has_ended = .TRUE.
      IF (record_start >= self%run_end - TIME_TOLERANCE) RETURN

      IF (self%is_boundary) THEN
         IF (self%n_read == 0) CALL RAISE_ERROR(ERRLVL_fatal, self%end_error, FID_logfile, 0, 0, &
                                                'The '//self%label//' has no records.', UZNOW)
         WRITE (message, '(3A,F0.3,A,F0.3,A)') 'The ', self%label, ' ends at ', record_start, &
            ' h, but the run ends at ', self%run_end, ' h. Extend the file.'
         CALL RAISE_ERROR(ERRLVL_fatal, self%end_error, FID_logfile, 0, 0, TRIM(message), UZNOW)
      END IF

      WRITE (message, '(3A,F0.3,A,I0,A,F0.6,A,F0.3,2A)') 'The ', self%label, ' ends at ', record_start, ' h (', &
         self%n_read, ' records of ', self%interval, ' h), but the run ends at ', self%run_end, ' h. ', &
         'Extend the file. A rounded interval in ET3 adds up, e.g. 0.0833 h for 5 minutes: give more digits.'
      CALL RAISE_ERROR(ERRLVL_fatal, 1075, FID_logfile, 0, 0, TRIM(message), UZNOW)

   END SUBROUTINE accept_end

   !> summary: Stops the run if a record cannot be read.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE stop_on_read_error(self, emsg)
      CLASS(time_series), INTENT(IN) :: self
      CHARACTER(LEN=*), INTENT(IN) :: emsg !! `IOMSG=` of the read.

      CHARACTER(LEN=LENGTH_LINELONG) :: message
      CHARACTER(LEN=:), ALLOCATABLE :: layout

      layout = ''
      IF (self%is_dated) layout = 'a time stamp in ISO 8601 format, e.g. 1980-01-01T00:00:00, and '
      IF (self%is_boundary) layout = 'year, month, day, hour and minute, and '
      WRITE (message, '(A,I0,3A,I0,2A)') 'Record ', self%n_read + 1, ' of the ', self%label, &
         ' cannot be read. It needs '//layout, self%n_values, ' values. ', TRIM(emsg)
      CALL RAISE_ERROR(ERRLVL_fatal, 24, FID_logfile, 0, 0, TRIM(message), UZNOW)

   END SUBROUTINE stop_on_read_error

END MODULE mod_time_series
