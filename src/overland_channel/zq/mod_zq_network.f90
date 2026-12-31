!> summary: All ZQ connections of the model: input, checks against the model, control, and discharge.
!> author: Sven Berendsen, Southampton University
!>
!> This is the only module of the ZQ connections that others use. Order of the calls:
!>
!> | Call | From | Effect |
!> |:-----|:-----|:-------|
!> | [[zq_open]] | [[frmod:FRINIT]] | Reads the connection file, and stops the run if it has errors |
!> | [[zq_choose_goals]] | [[rest:TMSTEP]] | New goals, if the step starts at the time of a check |
!> | [[zq_step_limit]] | [[rest:TMSTEP]] | Longest step while an outlet moves |
!> | [[zq_move_gates]] | [[ocqdqmod:OCQDQ]] | Moves the openings, once per attempt of a step |
!> | [[zq_on_face]], [[zq_discharge]] | [[ocqdqmod:OCQDQ]] | Discharge and slopes for a face |
!> | [[zq_limit_turned_flows]] | [[ocmod:OCSIM]] | Limits a discharge that turns within the step |
!> | [[zq_finish_step]] | [[ocmod:print_oc_step]] | Checked discharges, warnings and test output of an accepted step |
!> | [[zq_open_output]], [[zq_add_output]], [[zq_write_output]] | [[frmod:FROUTPUT]] | Text output at regular times |
!> | [[zq_output_state]] | [[frmod:output_state]] | Sums of the text output for the hotstart file |
!> | [[zq_print_totals]] | [[rest:extra_output]] | Movements of all gates, at the end of the run |
!> | [[zq_state]] | [[ocmod:oc_state]] | State for the hotstart file and for repeated steps |
!>
!> **Checked discharge of an element:** the sum of the outflows through its four faces in the last completed step,
!> including connections and boundaries. Inflows do not count. It is 0 at the start of a run.
!>
!> The goals are chosen before the state is saved for a repeat, and the openings move after that. So a repeated step
!> undoes the movement, but does not choose again.
!>
!> | Error | Reason |
!> |:------|:-------|
!> | 1080 | The hotstart file belongs to other connections |
!> | 1081 | Warning: the opening in the hotstart file does not fit the states |
!> | 1083 | The connection file does not fit the format or the model |
!> | 1084 | A table file has errors |
!> | 1085 | The time of a check is not the end of a step for every length of the steps. As a warning: `TMAX` was reduced |
!> | 1086 | Warning: a gate goes back and forth at nearly every check, see [[mod_zq_watch]] |
!> | 1087 | Warning: a table was continued above its end, or its discharge can fall there |
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-30 | SvB | - | Initial version. |
!> | 2026-12-31 | SvB | - | No flow backwards through a closed outlet of `asymmetric`. |
!> @endhistory
MODULE mod_zq_network

   USE, INTRINSIC :: iso_fortran_env, ONLY: OUTPUT_UNIT
   USE mod_parameters, ONLY: I_P, R8P, LENGTH_LINE
   USE sglobal, ONLY: total_no_links, total_no_elements, ZGRUND
   USE mod_error, ONLY: RAISE_ERROR, ERRLVL_fatal, ERRLVL_error, ERRLVL_warn, FID_logfile, errstat_alloc, errstat_fileopen, &
                        errstat_write
   USE mod_state_store, ONLY: state_store
   USE mod_time_control, ONLY: TIH, TMAX, UZNOW, OCNEXT, time_is_multiple, time_limit_longest_step
   USE utilsmod, ONLY: date_from_hour
   USE AL_C, ONLY: ICMRF2
   USE AL_D, ONLY: BEXOC, DQ0ST, DQIST
   USE AL_G, ONLY: ICMREF
   USE OCmod2, ONLY: GETHRF, GETQSA, SETQSA
   USE mod_zq_gate, ONLY: CHECK_DISCHARGE
   USE mod_zq_connection, ONLY: zq_connection, MODE_SYMMETRIC, MODE_ASYMMETRIC, MODE_ONE_WAY
   USE mod_zq_input, ONLY: read_zq_input, zq_table_file
   USE mod_zq_watch, ONLY: zq_watch, CHECKS_BETWEEN

   IMPLICIT NONE
   PRIVATE
   PUBLIC :: zq_open, zq_choose_goals, zq_step_limit, zq_move_gates, zq_on_face, zq_discharge
   PUBLIC :: zq_limit_turned_flows
   PUBLIC :: zq_finish_step, zq_state, zq_open_output, zq_add_output, zq_write_output, zq_output_state, zq_print_totals

   LOGICAL, PUBLIC, PROTECTED :: zq_is_active = .FALSE. !! The model has a connection file.

   REAL(KIND=R8P), PARAMETER :: SECONDS_PER_HOUR = 3600.0_R8P
   REAL(KIND=R8P), PARAMETER :: BED_TOLERANCE = 0.001_R8P !! A table may start this much below a bed, for rounded levels [m].
   REAL(KIND=R8P), PARAMETER :: PARTS_TOLERANCE = 1.0E-6_R8P !! Rounding error of `TMAX`/interval, relative.
   REAL(KIND=R8P), PARAMETER :: TIME_TOLERANCE = 1.0E-6_R8P !! Difference between the end of a step and a check [h].
   CHARACTER(LEN=*), PARAMETER :: MODE_NAMES(3) = [CHARACTER(LEN=10) :: 'symmetric', 'asymmetric', 'one_way'] !! By `MODE_...`.
   CHARACTER(LEN=*), PARAMETER :: SIDE_NAMES(2) = [CHARACTER(LEN=9) :: ', forward', ', reverse'] !! Gates of `asymmetric`.
   CHARACTER(LEN=*), PARAMETER :: LOCATION = 'mod_zq_network'

   TYPE(zq_connection), ALLOCATABLE :: connections(:) !! All connections, in the order of the file.
   TYPE(zq_table_file), ALLOCATABLE :: tables(:) !! All table files.
   LOGICAL, ALLOCATABLE :: is_reported(:) !! The warning about the end of the table has been given.
   INTEGER(KIND=I_P), ALLOCATABLE :: connection_at(:, :) !! Connection that replaces the flow, or 0: `(face, link)`.
   INTEGER(KIND=I_P), ALLOCATABLE :: source_face(:) !! Face of the source for each connection.
   REAL(KIND=R8P), ALLOCATABLE :: first_check(:, :) !! Time of the first check [h]: `(gate, connection)`.
   REAL(KIND=R8P), ALLOCATABLE :: outflow(:, :) !! Discharge for the next check [m3/s], 0 for a level: `(gate, connection)`.
   INTEGER(KIND=I_P), ALLOCATABLE :: gate_used(:) !! Gate that gave the discharge in the present step, or 0.
   LOGICAL, ALLOCATABLE :: is_limited(:) !! The discharge has turned in the present step and is limited.
   INTEGER(KIND=I_P), ALLOCATABLE :: states_above(:, :) !! States whose tables were continued in this step: `(1:2, connection)`.

   TYPE(zq_watch), ALLOCATABLE :: watches(:, :) !! Counts of the movements: `(gate, connection)`.
   REAL(KIND=R8P), ALLOCATABLE :: opening_before(:, :) !! Opening at the start of the present step: `(gate, connection)`.
   REAL(KIND=R8P), ALLOCATABLE :: discharge_sum(:) !! Sum for the mean discharge of the output [m3/s] by connection.
   REAL(KIND=R8P) :: time_watched = 0.0_R8P !! Time of all steps of this run [h].

   INTEGER(KIND=I_P) :: fid_output = 0 !! Unit of the text output.
   LOGICAL :: is_testing = .FALSE. !! Test output is switched on.
   INTEGER(KIND=I_P) :: fid_test = 0 !! Unit of the test output.

CONTAINS

   !> summary: Whether the ending of a file name is that of a connection file.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION is_connection_file(filename)
      CHARACTER(LEN=*), INTENT(IN) :: filename !! Name of the file.

      CHARACTER(LEN=:), ALLOCATABLE :: ending

      ending = TRIM(filename(INDEX(filename, '.', BACK=.TRUE.) + 1:))
      is_connection_file = ANY(ending == [CHARACTER(LEN=4) :: 'yaml', 'yml', 'YAML', 'YML'])

   END FUNCTION is_connection_file

   !> summary: Reads the connection file and checks it against the model. All errors are printed before the run stops.
   !>
   !> It needs the element network, the beds and `TMAX`.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_open(filename)
      CHARACTER(LEN=*), INTENT(IN) :: filename !! Name of the connection file.

      CHARACTER(LEN=:), ALLOCATABLE :: errors !! One line per error.
      CHARACTER(LEN=:), ALLOCATABLE :: time_errors !! The same for the times of the checks.
      CHARACTER(LEN=:), ALLOCATABLE :: warning !! Text about a shorter `TMAX`, or empty.
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I_P) :: i, ios, n_bad_tables

      IF (.NOT. is_connection_file(filename)) CALL RAISE_ERROR(ERRLVL_fatal, 1083, FID_logfile, 0, 0, &
         'ZQ connections, '//filename//': a file with the ending yaml or yml is needed. The old format of the ZQ tables is '// &
         'no longer read. See the user manual, section "ZQ connections".', UZNOW)
      CALL read_zq_input(filename, connections, tables, errors)
      zq_is_active = .TRUE.

      n_bad_tables = 0
      DO i = 1, SIZE(tables)
         IF (LEN(tables(i)%errors) == 0) CYCLE
         n_bad_tables = n_bad_tables + 1
         CALL report_lines(1084, 'ZQ table '//tables(i)%filename//':', tables(i)%errors)
      END DO

      ! the values are complete only without errors
      time_errors = ''
      warning = ''
      IF (LEN(errors) == 0 .AND. n_bad_tables == 0) THEN
         ALLOCATE (is_reported(SIZE(tables)), connection_at(4, total_no_links), source_face(SIZE(connections)), &
                   first_check(2, SIZE(connections)), outflow(2, SIZE(connections)), gate_used(SIZE(connections)), &
                   states_above(2, SIZE(connections)), watches(2, SIZE(connections)), opening_before(2, SIZE(connections)), &
                   discharge_sum(SIZE(connections)), is_limited(SIZE(connections)), &
                   STAT=ios, ERRMSG=emsg)
         CALL errstat_alloc(ios, 'connection_at', LOCATION//':zq_open', emsg)
         is_reported = .FALSE.
         connection_at = 0
         source_face = 0
         first_check = 0.0_R8P
         outflow = 0.0_R8P
         opening_before = 0.0_R8P
         discharge_sum = 0.0_R8P
         gate_used = 0
         is_limited = .FALSE.
         states_above = 0
         DO i = 1, SIZE(connections)
            CALL check_position(i, errors)
            CALL check_elements(i, errors)
         END DO
         CALL reduce_longest_step(time_errors, warning) ! before the other times, because it can make them possible
         DO i = 1, SIZE(connections)
            CALL check_times(i, time_errors)
         END DO
      END IF

      IF (LEN(errors) > 0) CALL report_lines(1083, 'ZQ connections, '//filename//':', errors)
      IF (LEN(time_errors) > 0) CALL report_lines(1085, 'Checks of ZQ connections, '//filename//':', time_errors)
      IF (LEN(errors) > 0 .OR. n_bad_tables > 0) CALL RAISE_ERROR(ERRLVL_fatal, 1083, FID_logfile, 0, 0, &
         'The ZQ connections or their tables have errors, see above.', UZNOW)
      IF (LEN(time_errors) > 0) CALL RAISE_ERROR(ERRLVL_fatal, 1085, FID_logfile, 0, 0, &
         'The ZQ connections are checked at times that do not fit the longest step, see above.', UZNOW)

      IF (LEN(warning) > 0) CALL warn_user(1085, warning)
      CALL print_summary(filename)
      DO i = 1, SIZE(tables)
         IF (tables(i)%table%falls_outside()) CALL RAISE_ERROR(ERRLVL_warn, 1087, FID_logfile, 0, 0, &
            'ZQ table '//tables(i)%filename//': above its end, the discharge can fall with a rising level. '// &
            'Continue the table to higher levels.', UZNOW)
      END DO
      CALL open_test_output()

   END SUBROUTINE zq_open

   !> summary: Prints an error with several lines.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE report_lines(code, title, lines)
      INTEGER(KIND=I_P), INTENT(IN) :: code !! Number of the error.
      CHARACTER(LEN=*), INTENT(IN) :: title !! First line.
      CHARACTER(LEN=*), INTENT(IN) :: lines !! Further lines, each with its end.

      INTEGER(KIND=I_P) :: first, length

      CALL RAISE_ERROR(ERRLVL_error, code, FID_logfile, 0, 0, title, UZNOW)
      first = 1
      DO WHILE (first <= LEN(lines))
         length = INDEX(lines(first:), NEW_LINE('A')) - 1
         CALL RAISE_ERROR(0, code, FID_logfile, 0, 0, lines(first:first + length - 1), UZNOW)
         first = first + length + 1
      END DO

   END SUBROUTINE report_lines

   !> summary: Prints a warning to the log file and to the command line.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE warn_user(code, text)
      INTEGER(KIND=I_P), INTENT(IN) :: code !! Number of the warning.
      CHARACTER(LEN=*), INTENT(IN) :: text !! The warning.

      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      CALL RAISE_ERROR(ERRLVL_warn, code, FID_logfile, 0, 0, text, UZNOW)
      WRITE (OUTPUT_UNIT, '(/,2A,/)', IOSTAT=ios, IOMSG=emsg) ' WARNING: ', text
      CALL errstat_write(ios, LOCATION//':warn_user', emsg)

   END SUBROUTINE warn_user

   !> summary: Adds a line to a text.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE add_line(text, line)
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(INOUT) :: text !! The text.
      CHARACTER(LEN=*), INTENT(IN) :: line !! New line.

      text = text//line//NEW_LINE('A')

   END SUBROUTINE add_line

   !> summary: Name of a connection, with the direction if it has two gates.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE FUNCTION place_text(i, gate) RESULT(text)
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Connection.
      INTEGER(KIND=I_P), INTENT(IN) :: gate !! Gate.
      CHARACTER(LEN=:), ALLOCATABLE :: text

      text = TRIM(connections(i)%name)
      IF (SIZE(connections(i)%gates) > 1) text = text//TRIM(SIDE_NAMES(gate))

   END FUNCTION place_text

   !> summary: Checks the elements of a connection and the start of its tables, and enters it into the list of the faces.
   !>
   !> No water may leave an empty element. So the first header must not be below the bed of an element that water can come
   !> from, and the first row title not below that of the other side. With `symmetric`, each element can be on both sides.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE check_position(i, errors)
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Connection.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(INOUT) :: errors !! One line per error.

      INTEGER(KIND=I_P) :: face, link, k, m, junction
      REAL(KIND=R8P) :: beds(2) !! Lowest permitted start of the columns and of the rows [m].
      CHARACTER(LEN=:), ALLOCATABLE :: name
      CHARACTER(LEN=LENGTH_LINE) :: text

      ASSOCIATE (source => connections(i)%source, target => connections(i)%target)
         name = TRIM(connections(i)%name)//': '
         IF (connections(i)%mode == MODE_ONE_WAY) CALL add_line(errors, name//'mode one_way is not supported yet')
         IF (.NOT. connections(i)%replace_existing) CALL add_line(errors, name//'replace_existing: false is not supported yet')
         IF (.NOT. BEXOC) CALL add_line(errors, name//'the overland and channel flow is not active')

         IF (MAX(source, target) > total_no_elements) THEN
            WRITE (text, '(A,I0,A,I0)') 'element ', MAX(source, target), ' does not exist; the model has ', total_no_elements
            CALL add_line(errors, name//TRIM(text))
            RETURN
         END IF
         IF (source == target) THEN
            CALL add_line(errors, name//'source and target are the same element')
            RETURN
         END IF
         IF (MAX(source, target) > total_no_links) THEN
            WRITE (text, '(A,I0,A)') 'grid cells as source or target are not supported yet; the links have the numbers 1 to ', &
               total_no_links
            CALL add_line(errors, name//TRIM(text))
            RETURN
         END IF

         junction = 0
         DO face = 1, 4
            link = ICMREF(source, face + 4)
            IF (link == target) source_face(i) = face
            IF (link >= 0) CYCLE
            IF (ANY(ICMRF2(-link, 1:3) == target)) junction = -link
         END DO
         IF (junction > 0) THEN
            CALL add_line(errors, name//'source and target meet at a junction of several links, which is solved as a whole')
         ELSE IF (source_face(i) == 0) THEN
            CALL add_line(errors, name//'source and target have no common face, so there is no flow to replace')
         ELSE IF (connection_at(source_face(i), source) > 0) THEN
            CALL add_line(errors, name//'the flow is already replaced by '// &
                          TRIM(connections(connection_at(source_face(i), source))%name))
         ELSE
            connection_at(source_face(i), source) = i
            connection_at(ICMREF(source, source_face(i) + 8), target) = i
         END IF

         DO k = 1, SIZE(connections(i)%gates)
            beds = [ZGRUND(source), ZGRUND(target)]
            IF (connections(i)%mode == MODE_SYMMETRIC) beds = MAXVAL(beds)
            IF (k == 2) beds = beds(2:1:-1) ! the water comes from the target
            ASSOCIATE (states => connections(i)%gates(k)%states)
               DO m = 1, SIZE(states)
                  IF (states(m)%table%first_column() < beds(1) - BED_TOLERANCE) THEN
                     WRITE (text, '(2(A,F0.3),A)') ': the first column is at ', states(m)%table%first_column(), &
                        ' m, below the bed at ', beds(1), ' m, so water would leave an empty element'
                     CALL add_line(errors, place_text(i, k)//', table '//states(m)%filename//TRIM(text))
                  END IF
                  IF (states(m)%table%first_row() < beds(2) - BED_TOLERANCE) THEN
                     WRITE (text, '(2(A,F0.3),A)') ': the first row is at ', states(m)%table%first_row(), &
                        ' m, below the bed at ', beds(2), ' m'
                     CALL add_line(errors, place_text(i, k)//', table '//states(m)%filename//TRIM(text))
                  END IF
               END DO
            END ASSOCIATE
         END DO
      END ASSOCIATE

   END SUBROUTINE check_position

   !> summary: Checks that the elements of the checks exist.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE check_elements(i, errors)
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Connection.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(INOUT) :: errors !! One line per error.

      INTEGER(KIND=I_P) :: k
      CHARACTER(LEN=LENGTH_LINE) :: text

      DO k = 1, SIZE(connections(i)%gates)
         IF (SIZE(connections(i)%gates(k)%states) == 1) CYCLE
         IF (connections(i)%gates(k)%check%element <= total_no_elements) CYCLE
         WRITE (text, '(A,I0,A,I0)') ', check: element ', connections(i)%gates(k)%check%element, &
            ' does not exist; the model has ', total_no_elements
         CALL add_line(errors, place_text(i, k)//TRIM(text))
      END DO

   END SUBROUTINE check_elements

   !> summary: Reduces `TMAX`, if a gate is checked more often: to the largest common divisor of all shorter intervals.
   !>
   !> `TMAX` must be a multiple of each of these intervals. So all previous ends of the blocks of steps remain, and with
   !> them the times of the output.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE reduce_longest_step(time_errors, warning)
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(INOUT) :: time_errors !! One line per error.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(INOUT) :: warning !! Text for the user, if `TMAX` was reduced.

      INTEGER(KIND=I_P) :: i, k
      INTEGER(KIND=I_P) :: divisor !! Largest common divisor of the short intervals [s], or 0.
      REAL(KIND=R8P) :: before !! `TMAX` in the input file [h].
      REAL(KIND=R8P) :: parts !! Number of checks within `before`.
      CHARACTER(LEN=:), ALLOCATABLE :: names !! Connections with short intervals.
      CHARACTER(LEN=LENGTH_LINE) :: text

      before = TMAX
      divisor = 0
      names = ''
      DO i = 1, SIZE(connections)
         DO k = 1, SIZE(connections(i)%gates)
            IF (SIZE(connections(i)%gates(k)%states) == 1) CYCLE
            ASSOCIATE (check => connections(i)%gates(k)%check)
               IF (check%time_of_day_s >= 0) CYCLE
               parts = before*SECONDS_PER_HOUR/check%interval_s
               IF (parts < 1.0_R8P + PARTS_TOLERANCE) CYCLE
               IF (ABS(parts - ANINT(parts)) > PARTS_TOLERANCE*parts) THEN
                  WRITE (text, '(A,I0,A,F6.4,A)') ', interval_s: ', check%interval_s, ' s is below TMAX, but TMAX = ', before, &
                     ' h (FR20) is not a multiple of it'
                  CALL add_line(time_errors, place_text(i, k)//TRIM(text))
                  CYCLE
               END IF
               divisor = common_divisor(divisor, check%interval_s)
               IF (LEN(names) > 0) names = names//'; '
               names = names//place_text(i, k)
            END ASSOCIATE
         END DO
      END DO
      IF (divisor == 0) RETURN

      CALL time_limit_longest_step(divisor/SECONDS_PER_HOUR)
      WRITE (text, '(2(A,F6.4),A,I0,A)') 'The longest step TMAX (FR20) is reduced from ', before, ' to ', TMAX, &
         ' h for the whole simulation, because ZQ connections are checked more often. The run needs up to ', &
         NINT(before/TMAX), ' times as many steps. Connections: '
      warning = TRIM(text)//' '//names//'.'

   END SUBROUTINE reduce_longest_step

   !> summary: Largest common divisor of two numbers. That of 0 and a number is this number.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE INTEGER(KIND=I_P) FUNCTION common_divisor(first, second) RESULT(divisor)
      INTEGER(KIND=I_P), INTENT(IN) :: first !! At least 0.
      INTEGER(KIND=I_P), INTENT(IN) :: second !! At least 1.

      INTEGER(KIND=I_P) :: rest, next

      divisor = first
      rest = second
      DO WHILE (rest > 0)
         next = MODULO(divisor, rest)
         divisor = rest
         rest = next
      END DO

   END FUNCTION common_divisor

   !> summary: Checks that every check is at the end of a step.
   !>
   !> Steps end at all multiples of `TMAX`, see [[mod_time_control]]. For a daily check, the first one **and** the 24 h
   !> between two of them must be multiples.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE check_times(i, time_errors)
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Connection.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(INOUT) :: time_errors !! One line per error.

      INTEGER(KIND=I_P), PARAMETER :: DAY_S = 86400 !! A day [s].
      INTEGER(KIND=I_P) :: k, start(6) !! Gate; date and time of the start of the simulation.
      REAL(KIND=R8P) :: interval !! Time between two checks [h].
      CHARACTER(LEN=LENGTH_LINE) :: text

      start = date_from_hour(TIH)
      DO k = 1, SIZE(connections(i)%gates)
         IF (SIZE(connections(i)%gates(k)%states) == 1) CYCLE
         ASSOCIATE (check => connections(i)%gates(k)%check)
            interval = check%interval_s/SECONDS_PER_HOUR
            IF (check%time_of_day_s >= 0) THEN
               first_check(k, i) = MODULO(check%time_of_day_s - 3600*start(4) - 60*start(5) - start(6), DAY_S)/SECONDS_PER_HOUR
               IF (time_is_multiple(interval) .AND. time_is_multiple(first_check(k, i))) CYCLE
               WRITE (text, '(A,F0.4,A,F6.4,A)') ', daily_at: the first check is ', first_check(k, i), &
                  ' h after the start. This time and 24 h must be multiples of TMAX = ', TMAX, ' h'
            ELSE
               first_check(k, i) = interval
               IF (interval < TMAX .OR. time_is_multiple(interval)) CYCLE ! shorter ones are already reported
               WRITE (text, '(A,F0.4,A,F6.4,A)') ', interval_s: ', interval, ' h is not a multiple of TMAX = ', TMAX, ' h'
            END IF
            CALL add_line(time_errors, place_text(i, k)//TRIM(text))
         END ASSOCIATE
      END DO

   END SUBROUTINE check_times

   !> summary: Prints all connections to the log file.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE print_summary(filename)
      CHARACTER(LEN=*), INTENT(IN) :: filename !! Name of the connection file.

      INTEGER(KIND=I_P) :: i, k, m
      CHARACTER(LEN=LENGTH_LINE) :: text

      CALL print_line('')
      CALL print_line('')
      CALL print_line(' ZQ CONNECTIONS')
      CALL print_line(' --------------')
      CALL print_line('')
      CALL print_line('   File: '//filename)
      DO i = 1, SIZE(connections)
         ASSOCIATE (c => connections(i))
            WRITE (text, '(2(A,I0),2A)') ': link ', c%source, ' to link ', c%target, ', ', TRIM(MODE_NAMES(c%mode))
            CALL print_line('')
            CALL print_line('   '//TRIM(c%name)//TRIM(text))
            DO k = 1, SIZE(c%gates)
               IF (SIZE(c%gates) > 1) CALL print_line('      '//TRIM(SIDE_NAMES(k) (3:)))
               IF (SIZE(c%gates(k)%states) == 1) THEN
                  CALL print_line('      Uncontrolled, table '//c%gates(k)%states(1)%filename)
                  CYCLE
               END IF
               WRITE (text, '(3A,I0,2(A,F0.3),A,F0.1,A)') 'Controlled by the ', &
                  TRIM(MERGE('discharge  ', 'water level', c%gates(k)%check%quantity == CHECK_DISCHARGE)), ' of element ', &
                  c%gates(k)%check%element, ', first check after ', first_check(k, i), ' h, then every ', &
                  c%gates(k)%check%interval_s/SECONDS_PER_HOUR, ' h; travel time ', c%gates(k)%full_travel_s, ' s'
               CALL print_line('      '//TRIM(text))
               CALL print_line('            Opening        Value       Return  Table')
               DO m = 1, SIZE(c%gates(k)%states)
                  ASSOCIATE (s => c%gates(k)%states(m))
                     WRITE (text, '(F19.3,2F13.6)') s%opening, s%value, s%value_return
                     IF (m == 1) text(33:) = '' ! its thresholds are not used
                     CALL print_line(text(:47)//s%filename)
                  END ASSOCIATE
               END DO
            END DO
         END ASSOCIATE
      END DO

   END SUBROUTINE print_summary

   !> summary: Prints a line to the log file.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-31 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE print_line(line)
      CHARACTER(LEN=*), INTENT(IN) :: line !! The line.

      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      WRITE (FID_logfile, '(A)', IOSTAT=ios, IOMSG=emsg) line
      CALL errstat_write(ios, LOCATION//':print_line', emsg, sim_time=UZNOW)

   END SUBROUTINE print_line

   !> summary: Chooses new goals, if the present time is that of a check.
   !>
   !> A gate that has no state yet gets one at once, from the present level. This is the start of a run, also of one that
   !> takes only the water from a hotstart file.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_choose_goals()

      INTEGER(KIND=I_P) :: i, k
      LOGICAL :: must_report !! The gate goes back and forth.
      REAL(KIND=R8P) :: goal_before
      CHARACTER(LEN=LENGTH_LINE) :: text

      IF (.NOT. zq_is_active) RETURN
      DO i = 1, SIZE(connections)
         DO k = 1, SIZE(connections(i)%gates)
            ASSOCIATE (gate => connections(i)%gates(k))
               IF (SIZE(gate%states) == 1) CYCLE
               IF (.NOT. gate%is_started()) THEN
                  CALL gate%start(checked_value(i, k))
               ELSE IF (is_check_time(first_check(k, i), gate%check%interval_s/SECONDS_PER_HOUR)) THEN
                  goal_before = gate%get_goal()
                  CALL gate%choose_goal(checked_value(i, k))
                  CALL watches(k, i)%note_check(goal_before, gate%get_goal(), must_report)
                  IF (must_report) THEN
                     WRITE (text, '(2(A,I0),A)') ': the gate goes back and forth. It has reversed its movement ', &
                        watches(k, i)%longest_series, ' times in a row, each time at most ', CHECKS_BETWEEN, &
                        ' checks after the last. Change the values of its states, value_return, or the time between two '// &
                        'checks. This is reported only once.'
                     CALL warn_user(1086, 'ZQ connection '//place_text(i, k)//TRIM(text))
                  END IF
               END IF
               opening_before(k, i) = gate%get_opening()
            END ASSOCIATE
         END DO
      END DO

   END SUBROUTINE zq_choose_goals

   !> summary: Present value of the quantity that a gate checks.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   REAL(KIND=R8P) FUNCTION checked_value(i, k) RESULT(value)
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Connection.
      INTEGER(KIND=I_P), INTENT(IN) :: k !! Gate.

      ASSOCIATE (check => connections(i)%gates(k)%check)
         IF (check%quantity == CHECK_DISCHARGE) THEN
            value = outflow(k, i)
         ELSE
            value = GETHRF(check%element)
         END IF
      END ASSOCIATE

   END FUNCTION checked_value

   !> summary: Whether the present time is that of a check.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION is_check_time(first, interval) RESULT(is_due)
      REAL(KIND=R8P), INTENT(IN) :: first !! Time of the first check [h].
      REAL(KIND=R8P), INTENT(IN) :: interval !! Time between two checks [h].

      REAL(KIND=R8P) :: n !! Number of the nearest check, from 0.

      n = ANINT((UZNOW - first)/interval)
      is_due = n >= 0.0_R8P .AND. ABS(first + n*interval - UZNOW) < TIME_TOLERANCE

   END FUNCTION is_check_time

   !> summary: Longest step while a gate moves [h], otherwise `HUGE`.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE REAL(KIND=R8P) FUNCTION zq_step_limit() RESULT(limit)

      INTEGER(KIND=I_P) :: i, k

      limit = HUGE(1.0_R8P)
      IF (.NOT. zq_is_active) RETURN
      DO i = 1, SIZE(connections)
         DO k = 1, SIZE(connections(i)%gates)
            limit = MIN(limit, connections(i)%gates(k)%step_limit()/SECONDS_PER_HOUR)
         END DO
      END DO

   END FUNCTION zq_step_limit

   !> summary: Moves all gates during the present step. To be called once per attempt of a step, before the discharges.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_move_gates()

      INTEGER(KIND=I_P) :: i, k

      IF (.NOT. zq_is_active) RETURN
      gate_used = 0
      is_limited = .FALSE.
      states_above = 0
      DO i = 1, SIZE(connections)
         DO k = 1, SIZE(connections(i)%gates)
            CALL connections(i)%gates(k)%move(OCNEXT*SECONDS_PER_HOUR)
         END DO
      END DO

   END SUBROUTINE zq_move_gates

   !> summary: Connection that replaces the flow through a face, or 0.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE INTEGER(KIND=I_P) FUNCTION zq_on_face(element, face) RESULT(connection)
      INTEGER(KIND=I_P), INTENT(IN) :: element !! Element; only links have connections.
      INTEGER(KIND=I_P), INTENT(IN) :: face !! Face, 1 to 4.

      connection = 0
      IF (.NOT. zq_is_active) RETURN
      IF (element <= total_no_links) connection = connection_at(face, element)

   END FUNCTION zq_on_face

   !> summary: Flows into the two elements of a connection, and their derivatives, as [[OCQDQ]] needs them.
   !>
   !> It also notes which tables were continued above their end, for [[zq_finish_step]].
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_discharge(i, element, levels, flows, slopes)
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Connection.
      INTEGER(KIND=I_P), INTENT(IN) :: element !! Element with the index 0 in the following arrays.
      REAL(KIND=R8P), INTENT(IN) :: levels(0:1) !! Water levels [m].
      REAL(KIND=R8P), INTENT(OUT) :: flows(0:1) !! Flow into each element [m3/s].
      REAL(KIND=R8P), INTENT(OUT) :: slopes(0:1, 0:1) !! Change of `flows(j)` with `levels(k)` [m2/s].

      INTEGER(KIND=I_P) :: s, t !! Index of the source and of the target.

      s = MERGE(0, 1, element == connections(i)%source)
      t = 1 - s
      CALL connections(i)%evaluate(levels(s), levels(t), flows(t), slopes(t, s), slopes(t, t), gate_used(i), states_above(:, i))
      flows(s) = -flows(t)
      slopes(s, :) = -slopes(t, :)

   END SUBROUTINE zq_discharge

   !> summary: Limits discharges that turn within the step to the table for their new direction.
   !>
   !> The discharge at the end of the step is linearised with the table for the direction at its start. If the levels cross
   !> within the step, water flows in the other direction, also if the outlet is closed for it. With `asymmetric` (and
   !> `one_way`), such a flow is reduced to that of the other table at the new levels; for a closed outlet this is 0. It is
   !> then constant in this step, and the matrix has to be solved again, which changes the levels once more. With
   !> `symmetric`, the table is that of both directions, so nothing is changed.
   !>
   !> Moving the volume back at the end, with the two levels only, is simpler. But the level of a small link beside a lake
   !> then falls by centimetres, because its flow from the lake does not follow, and the next steps go back and forth.
   !>
   !> Each connection is limited at most once per step. So the repeats end.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-31 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_limit_turned_flows(level_changes, is_changed)
      REAL(KIND=R8P), INTENT(IN) :: level_changes(:) !! Change of the level of each link in this step [m].
      LOGICAL, INTENT(OUT) :: is_changed !! A discharge was limited, so the matrix has to be solved again.

      INTEGER(KIND=I_P) :: i, gate, above(2)
      INTEGER(KIND=I_P) :: face, target_face !! Faces of the connection at the source and at the target.
      REAL(KIND=R8P) :: discharge !! Discharge at the end of the step [m3/s].
      REAL(KIND=R8P) :: permitted !! Discharge of the table at the new levels [m3/s].
      REAL(KIND=R8P) :: slopes(2)

      is_changed = .FALSE.
      DO i = 1, SIZE(connections)
         IF (connections(i)%mode == MODE_SYMMETRIC .OR. gate_used(i) == 0 .OR. is_limited(i)) CYCLE
         ASSOCIATE (source => connections(i)%source, target => connections(i)%target)
            face = source_face(i)
            discharge = -(GETQSA(source, face) + DQ0ST(source, face)*level_changes(source) &
                          + DQIST(source, face)*level_changes(target))
            IF (gate_used(i) == 1 .AND. discharge >= 0.0_R8P) CYCLE
            IF (gate_used(i) == 2 .AND. discharge <= 0.0_R8P) CYCLE

            CALL connections(i)%evaluate(GETHRF(source) + level_changes(source), GETHRF(target) + level_changes(target), &
                                         permitted, slopes(1), slopes(2), gate, above)
            IF (discharge*permitted < 0.0_R8P) permitted = 0.0_R8P ! the levels have not crossed
            IF (ABS(discharge) <= ABS(permitted)) CYCLE

            is_limited(i) = .TRUE.
            is_changed = .TRUE.
            target_face = ICMREF(source, face + 8)
            CALL SETQSA(source, face, -permitted)
            CALL SETQSA(target, target_face, permitted)
            DQ0ST(source, face) = 0.0_R8P
            DQIST(source, face) = 0.0_R8P
            DQ0ST(target, target_face) = 0.0_R8P
            DQIST(target, target_face) = 0.0_R8P
         END ASSOCIATE
      END DO

   END SUBROUTINE zq_limit_turned_flows

   !> summary: Checked discharges, warnings and test output of an accepted step.
   !>
   !> The outflows are kept for the next check, because the flows are not in the hotstart file.
   !>
   !> A table that is continued above its end is reported once. This is not in the hotstart file, so a restart warns again.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_finish_step()

      INTEGER(KIND=I_P) :: i, k, m
      CHARACTER(LEN=LENGTH_LINE) :: text

      IF (.NOT. zq_is_active) RETURN
      DO i = 1, SIZE(connections)
         DO k = 1, SIZE(connections(i)%gates)
            ASSOCIATE (check => connections(i)%gates(k)%check)
               IF (check%quantity == CHECK_DISCHARGE) outflow(k, i) = SUM([(MAX(0.0_R8P, -GETQSA(check%element, m)), m=1, 4)])
            END ASSOCIATE
            ASSOCIATE (gate => connections(i)%gates(k))
               IF (SIZE(gate%states) > 1) &
                  CALL watches(k, i)%note_step(opening_before(k, i), gate%get_opening(), gate%full_travel_s)
            END ASSOCIATE
         END DO
         DO k = 1, 2
            IF (states_above(k, i) == 0) CYCLE
            ASSOCIATE (c => connections(i), state => connections(i)%gates(gate_used(i))%states(states_above(k, i)))
               DO m = 1, SIZE(tables)
                  IF (tables(m)%filename == state%filename) EXIT
               END DO
               IF (is_reported(m)) CYCLE
               is_reported(m) = .TRUE.
               WRITE (text, '(2(A,F0.3),A)') ': source at ', GETHRF(c%source), ' m, target at ', GETHRF(c%target), &
                  ' m. Its last two values are continued as a straight line; this is reported only once.'
               CALL RAISE_ERROR(ERRLVL_warn, 1087, FID_logfile, c%source, 0, &
                  'Water level above the end of ZQ table '//state%filename//', '//place_text(i, gate_used(i))//TRIM(text), UZNOW)
            END ASSOCIATE
         END DO
      END DO
      time_watched = time_watched + OCNEXT
      IF (is_testing) CALL write_test_output()

   END SUBROUTINE zq_finish_step

   !> summary: Lists the state of all gates, for the hotstart file and for repeated steps.
   !>
   !> The elements and the number of gates of each connection are there only for a check: the state belongs to a gate by
   !> its number. A file from a run with the old tables does not have these items. Then the first step chooses the states
   !> from the present levels. To be called only if there are connections.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_state(store)
      TYPE(state_store), INTENT(INOUT) :: store !! Hotstart file or copy in memory.

      INTEGER(KIND=I_P) :: i, k
      INTEGER(KIND=I_P) :: layout(3, SIZE(connections)) !! Source, target and number of gates of each connection.
      INTEGER(KIND=I_P) :: found(3, SIZE(connections)) !! The same in the file.
      CHARACTER(LEN=32) :: name !! Start of the names of the items of a gate.
      CHARACTER(LEN=LENGTH_LINE) :: text

      DO i = 1, SIZE(connections)
         layout(:, i) = [connections(i)%source, connections(i)%target, SIZE(connections(i)%gates, KIND=I_P)]
      END DO
      found = layout
      CALL store%item('zq/source_target_gates', found)
      DO i = 1, SIZE(connections)
         IF (ALL(found(:, i) == layout(:, i))) CYCLE
         WRITE (text, '(A,2(3(A,I0)),A)') TRIM(connections(i)%name), ' has source ', layout(1, i), ', target ', layout(2, i), &
            ' and gates: ', layout(3, i), '; in the file: source ', found(1, i), ', target ', found(2, i), &
            ' and gates: ', found(3, i), '.'
         CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, &
            'The hotstart file does not fit the ZQ connections, which must also have the same order. '//TRIM(text), UZNOW)
      END DO

      CALL store%item('zq/checked_discharge', outflow)
      DO i = 1, SIZE(connections)
         DO k = 1, SIZE(connections(i)%gates)
            WRITE (name, '(A,I0,A,I0)') 'zq/', i, '/gate_', k
            ASSOCIATE (gate => connections(i)%gates(k))
               CALL gate%state(store, TRIM(name))
               IF (gate%fits_states()) CYCLE
               CALL gate%forget_choice()
               CALL RAISE_ERROR(ERRLVL_warn, 1081, FID_logfile, 0, 0, 'The run is not an exact continuation. '// &
                  place_text(i, k)//': the opening in the hotstart file does not fit the states of the connection file. '// &
                  'The state is chosen from the present level.', UZNOW)
            END ASSOCIATE
         END DO
      END DO

   END SUBROUTINE zq_state

   !> summary: Lists the sums of the text output, which has the mean discharge since the last output time.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_output_state(store)
      TYPE(state_store), INTENT(INOUT) :: store !! Hotstart file.

      CALL store%item('output/zq_discharge_sum', discharge_sum)

   END SUBROUTINE zq_output_state

   !> summary: Opens the text output, and writes its headings.
   !>
   !> Every connection has the levels of both elements, the opening of each gate and the discharge. Commas in the name of
   !> a connection are replaced.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_open_output(filename)
      CHARACTER(LEN=*), INTENT(IN) :: filename !! Name of the file.

      CHARACTER(LEN=:), ALLOCATABLE :: heading, name
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I_P) :: i, k, ios

      OPEN (NEWUNIT=fid_output, FILE=filename, STATUS='REPLACE', IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileopen(ios, filename, emsg)

      heading = 'Date_yyyy-mm-dd_HH:MM:SS,Time(hours)'
      DO i = 1, SIZE(connections)
         name = TRIM(connections(i)%name)
         DO k = 1, LEN(name)
            IF (name(k:k) == ',') name(k:k) = ';'
         END DO
         heading = heading//','//name//':Level_Source(m),'//name//':Level_Target(m)'
         IF (SIZE(connections(i)%gates) == 1) THEN
            heading = heading//','//name//':Opening(-)'
         ELSE
            heading = heading//','//name//':Opening_Forward(-),'//name//':Opening_Reverse(-)'
         END IF
         heading = heading//','//name//':Discharge(m3/s)'
      END DO
      WRITE (fid_output, '(A)', IOSTAT=ios, IOMSG=emsg) 'ZQ connections - regular timestep. Levels and openings are those '// &
         'at the date. The discharge is the mean value since the previous date, positive from the source to the target.', heading
      CALL errstat_write(ios, LOCATION//':zq_open_output', emsg, filename)

   END SUBROUTINE zq_open_output

   !> summary: Adds the discharges of the present step to the mean of the output interval.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_add_output(part, is_new_interval)
      REAL(KIND=R8P), INTENT(IN) :: part !! Part of the interval that the step covers, 0 to 1.
      LOGICAL, INTENT(IN) :: is_new_interval !! It is the first part of an interval.

      INTEGER(KIND=I_P) :: i

      DO i = 1, SIZE(connections)
         IF (is_new_interval) discharge_sum(i) = 0.0_R8P
         discharge_sum(i) = discharge_sum(i) + part*applied_discharge(i)
      END DO

   END SUBROUTINE zq_add_output

   !> summary: Writes a row of the text output.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_write_output(date, time, is_within_step)
      CHARACTER(LEN=*), INTENT(IN) :: date !! Date of the row.
      REAL(KIND=R8P), INTENT(IN) :: time !! Time of the row [h].
      LOGICAL, INTENT(IN) :: is_within_step !! The present step covers the whole interval, so there is no sum.

      INTEGER(KIND=I_P) :: i, k, ios
      CHARACTER(LEN=:), ALLOCATABLE :: row
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      row = ''
      DO i = 1, SIZE(connections)
         ASSOCIATE (c => connections(i))
            row = row//','//number_text(GETHRF(c%source))//','//number_text(GETHRF(c%target))
            DO k = 1, SIZE(c%gates)
               row = row//','//number_text(c%gates(k)%get_opening())
            END DO
            row = row//','//number_text(MERGE(applied_discharge(i), discharge_sum(i), is_within_step))
         END ASSOCIATE
      END DO
      WRITE (fid_output, '(2A,F0.3,A)', IOSTAT=ios, IOMSG=emsg) date, ',', time, row
      CALL errstat_write(ios, LOCATION//':zq_write_output', emsg, sim_time=UZNOW)

   END SUBROUTINE zq_write_output

   !> summary: Discharge of a connection in the last step, positive from the source to the target.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   REAL(KIND=R8P) FUNCTION applied_discharge(i) RESULT(discharge)
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Connection.

      discharge = -GETQSA(connections(i)%source, source_face(i))

   END FUNCTION applied_discharge

   !> summary: Number with 5 decimals, without blanks, and without the sign of a zero.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE FUNCTION number_text(value) RESULT(text)
      REAL(KIND=R8P), INTENT(IN) :: value !! The number.
      CHARACTER(LEN=:), ALLOCATABLE :: text

      REAL(KIND=R8P), PARAMETER :: SMALLEST = 5.0E-6_R8P !! Smaller ones are printed as 0.
      CHARACTER(LEN=20) :: digits

      WRITE (digits, '(F20.5)') MERGE(0.0_R8P, value, ABS(value) < SMALLEST)
      text = TRIM(ADJUSTL(digits))

   END FUNCTION number_text

   !> summary: Prints the movements of all gates to the log file, at the end of the run.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE zq_print_totals()

      INTEGER(KIND=I_P) :: i, k
      REAL(KIND=R8P) :: share !! Part of the time with a movement [%].
      CHARACTER(LEN=LENGTH_LINE) :: text
      LOGICAL :: is_first !! The heading is still missing.

      IF (.NOT. zq_is_active) RETURN
      is_first = .TRUE.
      DO i = 1, SIZE(connections)
         DO k = 1, SIZE(connections(i)%gates)
            IF (SIZE(connections(i)%gates(k)%states) == 1) CYCLE
            IF (is_first) THEN
               CALL print_line('')
               CALL print_line('Movements of the gates of the ZQ connections in this run:')
               is_first = .FALSE.
            END IF
            share = 100.0_R8P*watches(k, i)%moving_s/(SECONDS_PER_HOUR*MAX(time_watched, TIME_TOLERANCE))
            WRITE (text, '(2(A,I0),A,F7.3,A)') ': ', watches(k, i)%n_changes, ' movements, at most ', &
               watches(k, i)%longest_series, ' reversals in a row, moving in ', share, ' % of the time'
            CALL print_line('   '//place_text(i, k)//TRIM(text))
         END DO
      END DO

   END SUBROUTINE zq_print_totals

   !> summary: Opens `zq_test.csv` for `examples/check_zq_connections.py`, if the environment variable `SHETRAN_TEST_ZQ` is 1.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE open_test_output()

      CHARACTER(LEN=8) :: setting !! Value of the environment variable.
      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      CALL GET_ENVIRONMENT_VARIABLE('SHETRAN_TEST_ZQ', setting)
      is_testing = setting == '1'
      IF (.NOT. is_testing) RETURN
      OPEN (NEWUNIT=fid_test, FILE='zq_test.csv', STATUS='REPLACE', IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileopen(ios, 'zq_test.csv', emsg)
      WRITE (fid_test, '(A)', IOSTAT=ios, IOMSG=emsg) &
         'connection,time_h,step_h,level_source,level_target,discharge,table_discharge,state'
      CALL errstat_write(ios, LOCATION//':open_test_output', emsg, 'zq_test.csv')

   END SUBROUTINE open_test_output

   !> summary: Writes one line per connection with the applied discharge, and that of the table at the final levels.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE write_test_output()

      INTEGER(KIND=I_P) :: i, gate, above(2), ios
      REAL(KIND=R8P) :: levels(2), discharge, slopes(2)
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      DO i = 1, SIZE(connections)
         ASSOCIATE (c => connections(i))
            levels = [GETHRF(c%source), GETHRF(c%target)]
            CALL c%evaluate(levels(1), levels(2), discharge, slopes(1), slopes(2), gate, above)
            WRITE (fid_test, '(I0,2('','',F0.6),2('','',F0.8),2('','',ES15.8),'','',F0.6)', IOSTAT=ios, IOMSG=emsg) &
               i, UZNOW, OCNEXT, levels, applied_discharge(i), discharge, c%gates(1)%get_goal()
            CALL errstat_write(ios, LOCATION//':write_test_output', emsg, 'zq_test.csv')
         END ASSOCIATE
      END DO

   END SUBROUTINE write_test_output

END MODULE mod_zq_network
