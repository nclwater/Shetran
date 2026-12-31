!> Tests the ZQ connections in a model, [[mod_zq_network]]. The module and [[mod_time_control]] keep their state, so each case
!> runs in its own process: the case is the command-line argument. See `test/README.md`.
!>
!> The model has 7 links and 2 grid cells. All files are written by the test.
!>
!> ```
!> link:       1 --- 2 --- 3 --+-- 4       5 --- 6 --- 7
!>                             +-- 5
!> bed [m]:   101   100   99      98      98    97    96
!> ```
PROGRAM test_zq_network

   USE mod_parameters, ONLY: I_P, R8P
   USE sglobal, ONLY: total_no_links, total_no_elements, ZGRUND
   USE mod_error, ONLY: FID_logfile
   USE mod_state_store, ONLY: state_store
   USE mod_time_control, ONLY: time_set_window, time_configure, time_start_step, time_commit_step, time_advance_et, &
                               time_advance, time_finish_oc, TMAX, UZNOW, OCNEXT
   USE utilsmod, ONLY: date_from_hour
   USE AL_C, ONLY: ICMRF2
   USE AL_D, ONLY: BEXOC, DQ0ST, DQIST
   USE AL_G, ONLY: ICMREF
   USE OCmod2, ONLY: SETHRF, GETHRF, SETQSA, GETQSA
   USE mod_zq_network, ONLY: zq_open, zq_is_active, zq_on_face, zq_discharge, zq_limit_turned_flows, zq_choose_goals, &
                             zq_step_limit, zq_move_gates, zq_finish_step, zq_state
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CHARACTER(LEN=*), PARAMETER :: LF = NEW_LINE('A')
   REAL(KIND=R8P), PARAMETER :: BEDS(9) = [101.0_R8P, 100.0_R8P, 99.0_R8P, 98.0_R8P, 98.0_R8P, 97.0_R8P, 96.0_R8P, &
                                           110.0_R8P, 110.0_R8P] !! [m]
   REAL(KIND=R8P), PARAMETER :: STEP_LONGEST = 0.5_R8P !! `TMAX` [h].
   REAL(KIND=R8P), PARAMETER :: ROUNDING = 1.0E-9_R8P

   CHARACTER(LEN=32) :: case_name
   CHARACTER(LEN=:), ALLOCATABLE :: prefix !! Start of the names of all files of this case.
   CHARACTER(LEN=:), ALLOCATABLE :: yaml !! Content of the connection file.

   CALL GET_COMMAND_ARGUMENT(1, case_name)
   prefix = 'zq_network_'//TRIM(case_name)//'_'
   yaml = ''
   IF (case_name == 'messages') THEN
      CALL test_messages()
      CALL finish_tests()
      STOP
   END IF

   OPEN (UNIT=FID_logfile, FILE=log_name(TRIM(case_name)), STATUS='REPLACE')
   CALL set_model()
   SELECT CASE (case_name)
   CASE ('flows')
      CALL test_flows()
   CASE ('checks')
      CALL test_checks()
   CASE ('tmax')
      CALL test_tmax()
   CASE ('errors_model')
      CALL stop_errors_model()
   CASE ('errors_times')
      CALL stop_errors_times()
   CASE ('other_hotstart')
      CALL stop_other_hotstart()
   CASE DEFAULT
      ERROR STOP 'unknown test case'
   END SELECT
   CLOSE (FID_logfile)
   CALL finish_tests()

CONTAINS

   !> Name of the log file of a case.
   PURE FUNCTION log_name(name) RESULT(filename)
      CHARACTER(LEN=*), INTENT(IN) :: name
      CHARACTER(LEN=:), ALLOCATABLE :: filename

      filename = 'zq_network_'//name//'.log'

   END FUNCTION log_name

   !> Links, beds and time. The run starts at 05:30, `TMAX` is 0.5 h.
   SUBROUTINE set_model()
      INTEGER(KIND=I_P) :: i, start(6)

      total_no_links = 7
      total_no_elements = 9
      BEXOC = .TRUE.
      ICMREF = 0
      ICMRF2 = 0
      DO i = 1, 6
         IF (i == 3 .OR. i == 4) CYCLE
         ICMREF(i, [5, 9]) = [i + 1, 3] ! face 1 to face 3 of the next link
         ICMREF(i + 1, [7, 11]) = [i, 1]
      END DO
      ICMREF(3, 5) = -1 ! junction
      ICMRF2(1, 1:3) = [4, 5, 0]
      ZGRUND(1:9) = BEDS
      DO i = 1, 9
         CALL SETHRF(i, BEDS(i))
         CALL set_flows(i, [0.0_R8P, 0.0_R8P, 0.0_R8P, 0.0_R8P])
      END DO

      i = 500000 ! an hour in 2007
      start = date_from_hour(REAL(i, KIND=R8P))
      i = i + MODULO(5 - start(4), 24)
      start = date_from_hour(i + 0.5_R8P)
      CALL assert_true(ALL(start(4:6) == [5, 30, 0]), 'the run starts at 05:30')
      CALL time_set_window(i + 0.5_R8P, i + 1000.0_R8P)
      CALL time_configure(STEP_LONGEST, 0.15_R8P, 5.0_R8P, .FALSE.)

   END SUBROUTINE set_model

   !> Flows into an element through its four faces.
   SUBROUTINE set_flows(element, flows)
      INTEGER(KIND=I_P), INTENT(IN) :: element
      REAL(KIND=R8P), INTENT(IN) :: flows(4)
      INTEGER(KIND=I_P) :: face

      DO face = 1, 4
         CALL SETQSA(element, face, flows(face))
      END DO

   END SUBROUTINE set_flows

   !> Writes a table for Q = factor*(level - first column); the other side has no influence. Returns its name.
   !> From 5 m above the first column on, the slope can be another one.
   FUNCTION new_table(name, first_column, first_row, factor, factor_above) RESULT(filename)
      CHARACTER(LEN=*), INTENT(IN) :: name
      REAL(KIND=R8P), INTENT(IN) :: first_column, first_row, factor
      REAL(KIND=R8P), INTENT(IN), OPTIONAL :: factor_above
      CHARACTER(LEN=:), ALLOCATABLE :: filename

      INTEGER(KIND=I_P) :: unit
      REAL(KIND=R8P) :: discharges(3)

      discharges = [0.0_R8P, 5.0_R8P*factor, 10.0_R8P*factor]
      IF (PRESENT(factor_above)) discharges(3) = 5.0_R8P*(factor + factor_above)

      filename = prefix//name//'.txt'
      OPEN (NEWUNIT=unit, FILE=filename, STATUS='REPLACE')
      WRITE (unit, '(A)') '2 3'
      WRITE (unit, '(3F12.4)') first_column, first_column + 5.0_R8P, first_column + 10.0_R8P
      WRITE (unit, '(4F12.4)') first_row, discharges
      WRITE (unit, '(4F12.4)') first_row + 10.0_R8P, discharges
      CLOSE (unit)

   END FUNCTION new_table

   !> Adds an entry to the connection file, up to `replace_existing`.
   SUBROUTINE add_entry(name, source, target, mode, replaces)
      CHARACTER(LEN=*), INTENT(IN) :: name, mode
      INTEGER(KIND=I_P), INTENT(IN) :: source, target
      LOGICAL, INTENT(IN), OPTIONAL :: replaces

      CHARACTER(LEN=200) :: text
      LOGICAL :: is_replacing

      is_replacing = .TRUE.
      IF (PRESENT(replaces)) is_replacing = replaces
      WRITE (text, '(2(A,I0))') '  source: ', source, LF//'  target: ', target
      yaml = yaml//'- name: '//name//LF//TRIM(text)//LF//'  mode: '//mode//LF// &
             '  replace_existing: '//TRIM(MERGE('true ', 'false', is_replacing))//LF

   END SUBROUTINE add_entry

   !> Adds the tables of an uncontrolled connection: one, or `forward` and `reverse`.
   SUBROUTINE add_tables(first, second)
      CHARACTER(LEN=*), INTENT(IN) :: first
      CHARACTER(LEN=*), INTENT(IN), OPTIONAL :: second

      IF (PRESENT(second)) THEN
         yaml = yaml//'  forward:'//LF//'    table: '//first//LF//'  reverse:'//LF//'    table: '//second//LF
      ELSE
         yaml = yaml//'  table: '//first//LF
      END IF

   END SUBROUTINE add_tables

   !> Adds a gate with the openings 0, 1, ... from the given values on.
   SUBROUTINE add_gate(element, quantity, time, travel_s, values, tables)
      INTEGER(KIND=I_P), INTENT(IN) :: element, travel_s
      CHARACTER(LEN=*), INTENT(IN) :: quantity, time
      REAL(KIND=R8P), INTENT(IN) :: values(:)
      CHARACTER(LEN=*), INTENT(IN) :: tables(:)

      INTEGER(KIND=I_P) :: i
      CHARACTER(LEN=200) :: text

      WRITE (text, '(A,I0)') '    element: ', element
      yaml = yaml//'  type: controlled'//LF//'  check:'//LF//TRIM(text)//LF//'    quantity: '//quantity//LF//'    '//time//LF
      WRITE (text, '(A,I0)') '  full_travel_s: ', travel_s
      yaml = yaml//TRIM(text)//LF//'  opening_order: increasing'//LF//'  states:'//LF
      DO i = 1, SIZE(values)
         WRITE (text, '(A,I0,A,F0.3)') '    - opening: ', i - 1, LF//'      value: ', values(i)
         yaml = yaml//TRIM(text)//LF//'      table: '//TRIM(tables(i))//LF
      END DO

   END SUBROUTINE add_gate

   !> Writes the connection file and reads it with the module.
   SUBROUTINE open_connections()
      INTEGER(KIND=I_P) :: unit

      OPEN (NEWUNIT=unit, FILE=prefix//'connections.yaml', STATUS='REPLACE', ACCESS='STREAM', FORM='UNFORMATTED')
      WRITE (unit) yaml
      CLOSE (unit)
      CALL zq_open(prefix//'connections.yaml')

   END SUBROUTINE open_connections

   !> Whether two numbers are equal except for rounding.
   PURE ELEMENTAL LOGICAL FUNCTION is_near(a, b)
      REAL(KIND=R8P), INTENT(IN) :: a, b

      is_near = ABS(a - b) < ROUNDING*MAX(1.0_R8P, ABS(b))

   END FUNCTION is_near

   !> Discharges, their limits when the flow turns, and the list of the faces.
   SUBROUTINE test_flows()
      REAL(KIND=R8P) :: flows(0:1), slopes(0:1, 0:1), changes(7)
      LOGICAL :: is_changed
      INTEGER(KIND=I_P) :: found(4, 9), expected(4, 9), i, k

      CALL assert_true(.NOT. zq_is_active, 'not active before the file is read')
      CALL assert_equal_integer(zq_on_face(1, 1), 0, 'no connection before the file is read')

      ! 1: flap from 1 to 2. 2: from 3 to 2, and 1/100 of it back. 3: only from 5 to 6, but defined from 6. 4: symmetric.
      CALL add_entry('Flap', 1, 2, 'asymmetric')
      CALL add_tables(new_table('flap', 101.0_R8P, 100.0_R8P, 2.0_R8P, 20.0_R8P), &
                      new_table('shut_2', 100.0_R8P, 101.0_R8P, 0.0_R8P))
      CALL add_entry('Leak', 3, 2, 'asymmetric')
      CALL add_tables(new_table('out', 99.0_R8P, 100.0_R8P, 1.0_R8P), new_table('leak', 100.0_R8P, 99.0_R8P, 0.01_R8P))
      CALL add_entry('Only back', 6, 5, 'asymmetric')
      CALL add_tables(new_table('shut_6', 97.0_R8P, 98.0_R8P, 0.0_R8P), new_table('back', 98.0_R8P, 97.0_R8P, 1.0_R8P))
      CALL add_entry('Both', 6, 7, 'symmetric')
      CALL add_tables(new_table('both', 97.0_R8P, 97.0_R8P, 1.0_R8P))
      CALL open_connections()
      CALL assert_true(zq_is_active, 'active')

      expected = 0
      expected([1], 1) = 1
      expected([3, 1], 2) = [1, 2]
      expected([3], 3) = 2
      expected([1], 5) = 3
      expected([3, 1], 6) = [3, 4]
      expected([3], 7) = 4
      found = RESHAPE([((zq_on_face(i, k), k=1, 4), i=1, 9)], [4, 9])
      CALL assert_true(ALL(found == expected), 'connections at the faces')

      ! the element with the index 0 can be the source or the target
      CALL zq_move_gates()
      CALL zq_discharge(1, 1, [105.0_R8P, 103.0_R8P], flows, slopes)
      CALL assert_true(ALL(is_near(flows, [-8.0_R8P, 8.0_R8P])), 'flap, from the source: flows')
      CALL assert_true(ALL(is_near(slopes(1, :), [2.0_R8P, 0.0_R8P])), 'flap, from the source: slopes at the target')
      CALL assert_true(ALL(is_near(slopes(0, :), [-2.0_R8P, 0.0_R8P])), 'flap, from the source: slopes at the source')
      CALL zq_discharge(1, 2, [103.0_R8P, 105.0_R8P], flows, slopes)
      CALL assert_true(ALL(is_near(flows, [8.0_R8P, -8.0_R8P])), 'flap, from the target: flows')
      CALL assert_true(ALL(is_near(slopes(0, :), [0.0_R8P, 2.0_R8P])), 'flap, from the target: slopes at the target')
      CALL assert_true(ALL(is_near(slopes(1, :), [0.0_R8P, -2.0_R8P])), 'flap, from the target: slopes at the source')
      CALL zq_discharge(1, 2, [105.0_R8P, 103.0_R8P], flows, slopes)
      CALL assert_true(ALL(ABS(flows) <= 0.0_R8P) .AND. ALL(ABS(slopes) <= 0.0_R8P), 'flap: closed for the way back')

      ! no direction changes
      CALL start_step([105.0_R8P, 103.0_R8P, 104.0_R8P, 98.0_R8P, 105.0_R8P, 104.0_R8P, 103.0_R8P])
      changes = [-0.5_R8P, 0.1_R8P, -0.5_R8P, 0.0_R8P, -0.1_R8P, 0.1_R8P, 0.1_R8P]
      CALL zq_limit_turned_flows(changes, is_changed)
      CALL assert_true(.NOT. is_changed, 'same directions: nothing is limited')
      CALL assert_true(is_near(GETQSA(2, 3), 8.0_R8P) .AND. is_near(DQIST(2, 3), 2.0_R8P), 'same directions: flow is kept')

      ! the levels are 1 mm apart and cross by 9 mm in all four
      CALL start_step([104.001_R8P, 104.0_R8P, 104.001_R8P, 98.0_R8P, 104.001_R8P, 104.0_R8P, 103.999_R8P])
      changes = 0.0_R8P
      changes([1, 3, 5, 7]) = [-0.01_R8P, -0.01_R8P, -0.01_R8P, 0.01_R8P]
      CALL zq_limit_turned_flows(changes, is_changed)
      CALL assert_true(is_changed, 'turned: limited')
      CALL check_connection('turned, flap', 1, 1, 2, 3, 0.0_R8P)
      CALL check_connection('turned, leak', 3, 3, 2, 1, -0.04_R8P) ! that of the table for the way back
      CALL check_connection('turned, only back', 6, 3, 5, 1, 0.0_R8P)
      CALL assert_true(GETQSA(7, 3) > 1.0_R8P .AND. DQIST(7, 3) > 1000.0_R8P, 'turned, symmetric: not changed')

      ! the second solution: the levels cross by 1 mm, where the table permits less than the first limit
      CALL zq_limit_turned_flows(0.2_R8P*changes, is_changed)
      CALL assert_true(.NOT. is_changed, 'limited only once per step')
      CALL zq_move_gates()
      CALL start_step([104.001_R8P, 103.0_R8P, 104.0_R8P, 98.0_R8P, 98.0_R8P, 97.0_R8P, 96.0_R8P])
      changes = 0.0_R8P
      changes(1:2) = [-0.5_R8P, 0.6_R8P]
      CALL zq_limit_turned_flows(changes, is_changed)
      CALL assert_true(.NOT. is_changed, 'levels cross, but the linear flow does not turn: left to OCFIX')

      ! the flow turns, but the source stays higher: from 30 m3/s on the steep part of the table, 2 m down
      CALL start_step([107.0_R8P, 103.0_R8P, 103.0_R8P, 98.0_R8P, 98.0_R8P, 97.0_R8P, 96.0_R8P])
      changes = 0.0_R8P
      changes(1) = -2.0_R8P
      CALL zq_limit_turned_flows(changes, is_changed)
      CALL assert_true(is_changed, 'turned without crossing: limited')
      CALL check_connection('turned without crossing', 1, 1, 2, 3, 0.0_R8P)

      ! the way back turns to the way out, whose table permits more
      CALL start_step([101.0_R8P, 104.001_R8P, 104.0_R8P, 98.0_R8P, 98.0_R8P, 97.0_R8P, 96.0_R8P])
      changes = 0.0_R8P
      changes(3) = 0.01_R8P
      CALL zq_limit_turned_flows(changes, is_changed)
      CALL assert_true(.NOT. is_changed, 'leak, turned to the way out: the table permits this flow')

      ! equal levels at the start: there is no flow
      CALL start_step([104.0_R8P, 104.0_R8P, 104.0_R8P, 98.0_R8P, 98.0_R8P, 97.0_R8P, 96.0_R8P])
      changes = 0.0_R8P
      changes(2) = 0.5_R8P
      CALL zq_limit_turned_flows(changes, is_changed)
      CALL assert_true(.NOT. is_changed, 'equal levels at the start')

   END SUBROUTINE test_flows

   !> Sets levels, flows and derivatives as [[OCQDQ]] does at the start of a step.
   SUBROUTINE start_step(levels)
      REAL(KIND=R8P), INTENT(IN) :: levels(7)

      INTEGER(KIND=I_P) :: i, element, face, other, connection
      REAL(KIND=R8P) :: flows(0:1), slopes(0:1, 0:1)

      CALL zq_move_gates()
      DO i = 1, 7
         CALL SETHRF(i, levels(i))
      END DO
      DO element = 1, 7
         DO face = 1, 4
            connection = zq_on_face(element, face)
            IF (connection == 0) CYCLE
            other = ICMREF(element, face + 4)
            CALL zq_discharge(connection, element, [levels(element), levels(other)], flows, slopes)
            CALL SETQSA(element, face, flows(0))
            DQ0ST(element, face) = slopes(0, 0)
            DQIST(element, face) = slopes(0, 1)
         END DO
      END DO

   END SUBROUTINE start_step

   !> Discharge of a limited connection at both of its elements, without derivatives.
   SUBROUTINE check_connection(name, source, source_face, target, target_face, discharge)
      CHARACTER(LEN=*), INTENT(IN) :: name
      INTEGER(KIND=I_P), INTENT(IN) :: source, source_face, target, target_face
      REAL(KIND=R8P), INTENT(IN) :: discharge

      CHARACTER(LEN=80) :: detail

      WRITE (detail, '(A,3ES16.8)') 'source, target, expected: ', GETQSA(source, source_face), GETQSA(target, target_face), &
         discharge
      CALL assert_true(is_near(GETQSA(source, source_face), -discharge), name//': source', detail)
      CALL assert_true(is_near(GETQSA(target, target_face), discharge), name//': target', detail)
      CALL assert_true(ABS(DQ0ST(source, source_face)) + ABS(DQIST(source, source_face)) + ABS(DQ0ST(target, target_face)) &
                       + ABS(DQIST(target, target_face)) <= 0.0_R8P, name//': derivatives')

   END SUBROUTINE check_connection

   !> A step without a solver: the levels and flows are those that the test has set.
   SUBROUTINE do_step()
      REAL(KIND=R8P) :: step_soft_start

      CALL zq_choose_goals()
      CALL time_start_step(.FALSE., step_soft_start, zq_step_limit())
      CALL time_commit_step()
      CALL zq_move_gates()
      CALL time_advance_et()
      CALL time_advance()
      CALL time_finish_oc()
      CALL zq_finish_step()

   END SUBROUTINE do_step

   !> Steps up to a time [h].
   SUBROUTINE run_until(time)
      REAL(KIND=R8P), INTENT(IN) :: time

      DO WHILE (UZNOW < time - ROUNDING)
         CALL do_step()
      END DO
      CALL assert_true(is_near(UZNOW, time), 'a step ends at the wanted time')

   END SUBROUTINE run_until

   !> Mean opening of a gate in the last step. The tables give 1 m3/s per opening and per metre.
   REAL(KIND=R8P) FUNCTION opening(connection)
      INTEGER(KIND=I_P), INTENT(IN) :: connection

      REAL(KIND=R8P) :: flows(0:1), slopes(0:1, 0:1)

      IF (connection == 1) CALL zq_discharge(1, 1, [105.0_R8P, 101.0_R8P], flows, slopes)
      IF (connection == 2) CALL zq_discharge(2, 3, [104.0_R8P, 101.0_R8P], flows, slopes)
      opening = flows(1)/4.0_R8P

   END FUNCTION opening

   !> Times of the checks, the checked discharge, the limit of the step, and the state for a repeat.
   SUBROUTINE test_checks()
      TYPE(state_store) :: store
      CHARACTER(LEN=40) :: tables(3)
      REAL(KIND=R8P) :: limit

      tables(1) = new_table('closed', 101.0_R8P, 101.0_R8P, 0.0_R8P)
      tables(2) = new_table('open', 101.0_R8P, 101.0_R8P, 1.0_R8P)
      CALL add_entry('Daily', 1, 2, 'symmetric')
      CALL add_gate(1, 'water_level', 'daily_at: 12:00', 3600, [101.0_R8P, 104.0_R8P], tables(1:2))
      tables(1) = new_table('closed_3', 100.0_R8P, 100.0_R8P, 0.0_R8P)
      tables(2) = new_table('half', 100.0_R8P, 100.0_R8P, 1.0_R8P)
      tables(3) = new_table('full', 100.0_R8P, 100.0_R8P, 2.0_R8P)
      CALL add_entry('By discharge', 3, 2, 'symmetric')
      CALL add_gate(5, 'discharge', 'interval_s: 7200', 60, [0.0_R8P, 2.5_R8P, 4.0_R8P], tables)
      CALL open_connections()

      ! the first state follows from the level at the start, without a check
      CALL SETHRF(1, 103.0_R8P)
      CALL do_step()
      CALL SETHRF(1, 105.0_R8P)
      CALL set_flows(5, [-2.0_R8P, 5.0_R8P, -1.0_R8P, 0.0_R8P]) ! outflow 3, balance 2, sum of the amounts 8
      CALL run_until(2.0_R8P)
      CALL assert_true(is_near(opening(2), 0.0_R8P), 'interval: closed up to the first check at 2 h')
      CALL assert_true(zq_step_limit() > 1.0E6_R8P, 'no limit of the step without a movement')

      CALL zq_choose_goals()
      limit = zq_step_limit()
      CALL assert_true(limit > 0.9_R8P*60.0_R8P/3600.0_R8P .AND. limit < 60.0_R8P/3600.0_R8P, &
                       'limit of the step during a movement of 60 s')
      CALL run_until(4.0_R8P)
      CALL assert_true(is_near(opening(2), 1.0_R8P), 'the checked discharge is the sum of the outflows')

      ! a repeat: the discharge of the saved step counts, not that of the failed one
      CALL store%start_save(UZNOW)
      CALL zq_state(store)
      CALL store%finish_save()
      CALL set_flows(5, [-3.0_R8P, 5.0_R8P, -2.0_R8P, 0.0_R8P])
      CALL zq_finish_step()
      CALL store%start_restore()
      CALL zq_state(store)
      CALL store%finish_restore()
      CALL run_until(6.0_R8P)
      CALL assert_true(is_near(opening(2), 1.0_R8P), 'repeat: discharge before the check at 4 h')
      CALL assert_true(is_near(opening(1), 0.0_R8P), 'daily: closed before 12:00')
      CALL run_until(6.5_R8P)
      CALL assert_true(is_near(opening(2), 2.0_R8P), 'interval: next check at 6 h')
      CALL assert_true(is_near(opening(1), 0.0_R8P), 'daily: closed up to 12:00, 6.5 h after the start')
      CALL do_step()
      CALL assert_true(opening(1) > 0.0_R8P .AND. opening(1) < 1.0_R8P, 'daily: opens at 12:00')
      CALL run_until(8.0_R8P)
      CALL assert_true(is_near(opening(1), 1.0_R8P), 'daily: open after its travel time')
      CALL SETHRF(1, 103.0_R8P)
      CALL run_until(30.5_R8P)
      CALL assert_true(is_near(opening(1), 1.0_R8P), 'daily: open up to the next day')
      CALL run_until(32.0_R8P)
      CALL assert_true(is_near(opening(1), 0.0_R8P), 'daily: closed on the next day')

   END SUBROUTINE test_checks

   !> `TMAX` becomes the largest common divisor of the intervals below it.
   SUBROUTINE test_tmax()
      CHARACTER(LEN=40) :: tables(2)

      tables(1) = new_table('closed', 101.0_R8P, 101.0_R8P, 0.0_R8P)
      tables(2) = new_table('open', 101.0_R8P, 101.0_R8P, 1.0_R8P)
      CALL add_entry('Every 15 minutes', 1, 2, 'symmetric')
      CALL add_gate(1, 'water_level', 'interval_s: 900', 60, [101.0_R8P, 104.0_R8P], tables)
      CALL add_entry('Every 10 minutes', 3, 2, 'symmetric')
      CALL add_gate(3, 'water_level', 'interval_s: 600', 60, [101.0_R8P, 104.0_R8P], tables)
      CALL add_entry('Every hour', 5, 6, 'symmetric')
      CALL add_gate(5, 'water_level', 'interval_s: 3600', 60, [101.0_R8P, 104.0_R8P], tables)
      CALL open_connections()
      CALL assert_true(is_near(TMAX, 300.0_R8P/3600.0_R8P), 'TMAX is 5 minutes for checks after 10 and 15 minutes')
      CALL do_step()
      CALL assert_true(is_near(OCNEXT, TMAX), 'length of the first step')

   END SUBROUTINE test_tmax

   !> Connections that do not fit the model. All errors are listed; [[test_messages]] looks for them.
   SUBROUTINE stop_errors_model()
      CHARACTER(LEN=:), ALLOCATABLE :: good, low
      CHARACTER(LEN=40) :: tables(2)

      good = new_table('good', 101.0_R8P, 101.0_R8P, 1.0_R8P)
      low = new_table('low', 97.0_R8P, 97.0_R8P, 1.0_R8P)
      tables = good
      ! water can come from both sides, so the bed of link 1 counts, although it is the target
      CALL add_entry('Low table', 2, 1, 'symmetric')
      CALL add_tables(new_table('from_100', 100.0_R8P, 101.0_R8P, 1.0_R8P))
      CALL add_entry('Low way back', 5, 6, 'asymmetric')
      CALL add_tables(good, low)
      CALL add_entry('Junction', 3, 4, 'symmetric')
      CALL add_tables(good)
      CALL add_entry('One way', 2, 3, 'one_way')
      CALL add_tables(good)
      CALL add_entry('Additional', 6, 7, 'symmetric', replaces=.FALSE.)
      CALL add_tables(good)
      CALL add_entry('Twice', 1, 2, 'symmetric')
      CALL add_tables(good)
      CALL add_entry('Far away', 1, 7, 'symmetric')
      CALL add_tables(good)
      CALL add_entry('Unknown', 1, 99, 'symmetric')
      CALL add_tables(good)
      CALL add_entry('Cell', 7, 8, 'symmetric')
      CALL add_tables(good)
      CALL add_entry('Unknown check', 5, 4, 'symmetric')
      CALL add_gate(77, 'water_level', 'daily_at: 12:00', 60, [101.0_R8P, 104.0_R8P], tables)
      CALL open_connections()

   END SUBROUTINE stop_errors_model

   !> Checks at times that no step ends at.
   SUBROUTINE stop_errors_times()
      CHARACTER(LEN=40) :: tables(2)
      REAL(KIND=R8P), PARAMETER :: VALUES(2) = [101.0_R8P, 104.0_R8P]

      tables = new_table('good', 101.0_R8P, 101.0_R8P, 1.0_R8P)
      CALL add_entry('Short', 1, 2, 'symmetric')
      CALL add_gate(1, 'water_level', 'interval_s: 700', 60, VALUES, tables)
      CALL add_entry('Long', 2, 3, 'symmetric')
      CALL add_gate(1, 'water_level', 'interval_s: 2700', 60, VALUES, tables)
      CALL add_entry('Daily', 5, 6, 'symmetric')
      CALL add_gate(1, 'water_level', 'daily_at: 12:10', 60, VALUES, tables)
      CALL add_entry('Fits', 6, 7, 'symmetric')
      CALL add_gate(1, 'water_level', 'interval_s: 5400', 60, VALUES, tables)
      CALL open_connections()

   END SUBROUTINE stop_errors_times

   !> A hotstart file of a model with another target.
   SUBROUTINE stop_other_hotstart()
      TYPE(state_store) :: store
      INTEGER(KIND=I_P) :: layout(3, 1)

      CALL add_entry('Outlet', 1, 2, 'symmetric')
      CALL add_tables(new_table('good', 101.0_R8P, 101.0_R8P, 1.0_R8P))
      CALL open_connections()
      layout(:, 1) = [1, 3, 1]
      CALL store%start_save(0.0_R8P)
      CALL store%item('zq/source_target_gates', layout)
      CALL store%finish_save()
      CALL store%start_restore()
      CALL zq_state(store)

   END SUBROUTINE stop_other_hotstart

   !> The messages in the log files of the cases that stop. Each of them must be there once, and no other.
   SUBROUTINE test_messages()

      CALL check_log('errors_model', 1083, [CHARACTER(LEN=90) :: &
                  'Low table, table zq_network_errors_model_from_100.txt: the first column is at 100.000 m', &
                  'Low way back, reverse, table zq_network_errors_model_low.txt: the first row is at 97.000 m', &
                  'Junction: source and target meet at a junction', &
                  'One way: mode one_way is not supported yet', &
                  'Additional: replace_existing: false is not supported yet', &
                  'Twice: the flow is already replaced by Low table', &
                  'Far away: source and target have no common face', &
                  'Unknown: element 99 does not exist; the model has 9', &
                  'Cell: grid cells as source or target are not supported yet', &
                  'Unknown check: source and target have no common face', &
                  'Unknown check, check: element 77 does not exist; the model has 9'])
      CALL check_log('errors_times', 1085, [CHARACTER(LEN=90) :: &
                  'Short, interval_s: 700 s is below TMAX, but TMAX = 0.5000 h (FR20) is not a multiple', &
                  'Long, interval_s: .7500 h is not a multiple of TMAX = 0.5000 h', &
                  'Daily, daily_at: the first check is 6.6667 h after the start'])

   END SUBROUTINE test_messages

   !> Compares the lines after the title of an error with the expected ones, in this order.
   SUBROUTINE check_log(name, code, expected)
      CHARACTER(LEN=*), INTENT(IN) :: name
      INTEGER(KIND=I_P), INTENT(IN) :: code
      CHARACTER(LEN=*), INTENT(IN) :: expected(:)

      INTEGER(KIND=I_P) :: unit, ios, n
      CHARACTER(LEN=400) :: line
      CHARACTER(LEN=20) :: title

      OPEN (NEWUNIT=unit, FILE=log_name(name), STATUS='OLD', ACTION='READ', IOSTAT=ios)
      CALL assert_equal_integer(ios, 0, name//': log file')
      IF (ios /= 0) RETURN
      WRITE (title, '(A,I0)') ' ERROR ', code
      DO
         READ (unit, '(A)', IOSTAT=ios) line
         IF (ios /= 0 .OR. INDEX(line, TRIM(title)) > 0) EXIT
      END DO
      CALL assert_equal_integer(ios, 0, name//': error '//TRIM(ADJUSTL(title)))
      READ (unit, '(A)', IOSTAT=ios) line ! name of the file
      n = 0
      DO
         READ (unit, '(A)', IOSTAT=ios) line
         IF (ios /= 0 .OR. LEN_TRIM(line) == 0) EXIT
         n = n + 1
         IF (n > SIZE(expected)) CYCLE
         CALL assert_true(INDEX(ADJUSTL(line), TRIM(expected(n))) == 1, name//': '//TRIM(expected(n)), line)
      END DO
      CLOSE (unit)
      CALL assert_equal_integer(n, SIZE(expected), name//': number of messages')

   END SUBROUTINE check_log

END PROGRAM test_zq_network
