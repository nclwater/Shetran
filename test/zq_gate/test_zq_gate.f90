!> Tests the gate of a ZQ connection, [[mod_zq_gate]]. See `test/README.md`.
PROGRAM test_zq_gate

   USE mod_parameters, ONLY: I_P, R8P
   USE mod_state_store, ONLY: state_store
   USE mod_zq_gate, ONLY: zq_gate, zq_gate_state
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   REAL(KIND=R8P), PARAMETER :: TRAVEL = 1800.0_R8P !! Travel time for an opening of 1 (s).

   CALL test_duration()
   CALL test_mean_opening()
   CALL test_new_goal()
   CALL test_choice()
   CALL test_return_value()
   CALL test_one_state()
   CALL test_evaluate()
   CALL test_state()
   CALL test_other_states()
   CALL finish_tests()

CONTAINS

   !> A gate whose table for the opening w has the discharge w*(level - 10), up to 10 m3/s per opening. The other level has
   !> no influence.
   FUNCTION new_gate(openings, values, values_return) RESULT(gate)
      REAL(KIND=R8P), INTENT(IN) :: openings(:), values(:)
      REAL(KIND=R8P), INTENT(IN), OPTIONAL :: values_return(:)
      TYPE(zq_gate) :: gate

      TYPE(zq_gate_state) :: states(SIZE(openings))
      CHARACTER(LEN=:), ALLOCATABLE :: errors
      INTEGER(KIND=I_P) :: i, unit

      DO i = 1, SIZE(states)
         states(i)%opening = openings(i)
         states(i)%value = values(i)
         states(i)%value_return = values(i)
         IF (PRESENT(values_return)) states(i)%value_return = values_return(i)
         states(i)%filename = 'zq_gate_test.txt'
         OPEN (NEWUNIT=unit, FILE=states(i)%filename, STATUS='REPLACE')
         WRITE (unit, '(A)') '2 2', '10 20'
         WRITE (unit, '(A,F8.3)') '0 0 ', 10.0_R8P*openings(i), '5 0 ', 10.0_R8P*openings(i)
         CLOSE (unit)
         CALL states(i)%table%read(states(i)%filename, errors)
         CALL assert_true(errors == '', 'table', errors)
      END DO
      CALL gate%set_states(states, TRAVEL)

   END FUNCTION new_gate

   SUBROUTINE check_close(actual, expected, name)
      REAL(KIND=R8P), INTENT(IN) :: actual, expected
      CHARACTER(LEN=*), INTENT(IN) :: name

      CHARACTER(LEN=80) :: detail

      WRITE (detail, '(2(A,G0))') 'expected ', expected, ', actual ', actual
      CALL assert_true(ABS(actual - expected) < 1.0E-9_R8P, name, detail)

   END SUBROUTINE check_close

   !> Mean opening of the last step, from the discharge at a level of 11 m.
   REAL(KIND=R8P) FUNCTION mean_opening(gate)
      TYPE(zq_gate), INTENT(IN) :: gate

      REAL(KIND=R8P) :: slope(2)
      INTEGER(KIND=I_P) :: above(2)

      CALL gate%evaluate(11.0_R8P, 0.0_R8P, mean_opening, slope(1), slope(2), above)

   END FUNCTION mean_opening

   !> Time from the first state to the second one, in steps of 1 s.
   SUBROUTINE check_duration(first, next, expected)
      REAL(KIND=R8P), INTENT(IN) :: first, next
      INTEGER(KIND=I_P), INTENT(IN) :: expected

      TYPE(zq_gate) :: gate
      INTEGER(KIND=I_P) :: n

      gate = new_gate([first, next], [0.0_R8P, 5.0_R8P])
      CALL gate%start(1.0_R8P)
      CALL check_close(gate%get_opening(), first, 'opening at the start')
      CALL assert_true(.NOT. gate%is_moving() .AND. gate%step_limit() > 1.0E300_R8P, 'no movement at the start')
      CALL gate%choose_goal(6.0_R8P)
      CALL assert_true(gate%is_moving() .AND. gate%step_limit() < TRAVEL .AND. gate%step_limit() > 0.99_R8P*TRAVEL, &
                       'the step is shorter than the travel time')
      n = 0
      DO WHILE (gate%is_moving() .AND. n < 10000)
         CALL gate%move(1.0_R8P)
         n = n + 1
      END DO
      CALL assert_equal_integer(n, expected, 'duration of the movement')
      CALL assert_true(ABS(gate%get_opening() - next) <= 0.0_R8P, 'the goal is reached exactly')
      CALL assert_true(gate%step_limit() > 1.0E300_R8P, 'no limit after the movement')

   END SUBROUTINE check_duration

   SUBROUTINE test_duration()
      CALL check_duration(0.0_R8P, 1.0_R8P, 1800)
      CALL check_duration(1.0_R8P, 0.333_R8P, 1201)
      CALL check_duration(0.0_R8P, 3.0_R8P, 5400)
   END SUBROUTINE test_duration

   !> 1 to 0.333 in steps of 900 s: the second step ends 599.4 s after the movement.
   SUBROUTINE test_mean_opening()
      TYPE(zq_gate) :: gate

      gate = new_gate([1.0_R8P, 0.333_R8P], [0.0_R8P, 5.0_R8P])
      CALL gate%start(1.0_R8P)
      CALL gate%move(900.0_R8P)
      CALL check_close(mean_opening(gate), 1.0_R8P, 'mean opening without a movement')
      CALL gate%choose_goal(6.0_R8P)
      CALL gate%move(900.0_R8P)
      CALL check_close(mean_opening(gate), 0.75_R8P, 'mean opening of the first step')
      CALL check_close(gate%get_opening(), 0.5_R8P, 'opening after the first step')
      CALL gate%move(900.0_R8P)
      CALL check_close(mean_opening(gate), 0.333_R8P + 0.5_R8P*0.167_R8P*300.6_R8P/900.0_R8P, 'mean opening of the second step')
      CALL check_close(gate%get_opening(), 0.333_R8P, 'opening after the second step')
      CALL gate%move(900.0_R8P)
      CALL check_close(mean_opening(gate), 0.333_R8P, 'mean opening after the movement')

      ! the volume does not depend on the steps
      gate = new_gate([0.0_R8P, 1.0_R8P], [0.0_R8P, 5.0_R8P])
      CALL gate%start(1.0_R8P)
      CALL gate%choose_goal(6.0_R8P)
      CALL gate%move(3600.0_R8P)
      CALL check_close(mean_opening(gate), 0.75_R8P, 'movement in one long step')

   END SUBROUTINE test_mean_opening

   !> A new goal during a movement: the gate turns round where it is, and also passes several states.
   SUBROUTINE test_new_goal()
      TYPE(zq_gate) :: gate

      gate = new_gate([0.0_R8P, 1.0_R8P, 3.0_R8P], [0.0_R8P, 5.0_R8P, 6.0_R8P])
      CALL gate%start(1.0_R8P)
      CALL gate%choose_goal(7.0_R8P)
      CALL check_close(gate%get_goal(), 3.0_R8P, 'goal two states higher')
      CALL gate%move(2700.0_R8P)
      CALL check_close(gate%get_opening(), 1.5_R8P, 'opening between the second and the third state')
      CALL check_close(mean_opening(gate), 0.75_R8P, 'mean opening over the first interval')
      CALL gate%choose_goal(1.0_R8P)
      CALL gate%move(900.0_R8P)
      CALL check_close(gate%get_opening(), 1.0_R8P, 'back during the movement')
      CALL check_close(mean_opening(gate), 1.25_R8P, 'mean opening in the second interval')
      CALL gate%move(1800.0_R8P)
      CALL check_close(gate%get_opening(), 0.0_R8P, 'back at the first state')

   END SUBROUTINE test_new_goal

   SUBROUTINE test_choice()
      TYPE(zq_gate) :: gate

      gate = new_gate([1.0_R8P, 0.5_R8P, 0.0_R8P], [2.0_R8P, 5.0_R8P, 6.0_R8P]) ! decreasing order
      CALL assert_true(.NOT. gate%is_started(), 'not started')
      CALL gate%start(0.0_R8P)
      CALL assert_true(gate%is_started(), 'started')
      CALL check_close(gate%get_opening(), 1.0_R8P, 'first state below all values')
      CALL gate%start(5.0_R8P)
      CALL check_close(gate%get_opening(), 1.0_R8P, 'exactly at a value: not above it')
      CALL gate%start(5.0000001_R8P)
      CALL check_close(gate%get_opening(), 0.5_R8P, 'just above a value')
      CALL gate%start(9.0_R8P)
      CALL check_close(gate%get_opening(), 0.0_R8P, 'last state')
      CALL gate%choose_goal(1.0_R8P)
      CALL check_close(gate%get_goal(), 1.0_R8P, 'back by two states')

   END SUBROUTINE test_choice

   SUBROUTINE test_return_value()
      TYPE(zq_gate) :: gate

      ! equal to `value`
      gate = new_gate([0.0_R8P, 1.0_R8P], [0.0_R8P, 5.0_R8P])
      CALL gate%start(6.0_R8P)
      CALL gate%choose_goal(5.0_R8P)
      CALL check_close(gate%get_goal(), 0.0_R8P, 'one threshold: back at the value')

      ! 0.05 lower
      gate = new_gate([0.0_R8P, 1.0_R8P], [0.0_R8P, 5.0_R8P], [0.0_R8P, 4.95_R8P])
      CALL gate%start(4.97_R8P)
      CALL check_close(gate%get_goal(), 0.0_R8P, 'the first choice does not use the return value')
      CALL gate%choose_goal(4.97_R8P)
      CALL check_close(gate%get_goal(), 0.0_R8P, 'between both thresholds, from below')
      CALL gate%choose_goal(5.01_R8P)
      CALL check_close(gate%get_goal(), 1.0_R8P, 'above the value')
      CALL gate%choose_goal(4.97_R8P) ! the gate has not moved: the last choice counts, not the opening
      CALL check_close(gate%get_goal(), 1.0_R8P, 'between both thresholds, from above')
      CALL gate%choose_goal(4.95_R8P)
      CALL check_close(gate%get_goal(), 0.0_R8P, 'exactly at the return value: not above it')

      ! the return value of the third state is below the value of the second one
      gate = new_gate([0.0_R8P, 0.5_R8P, 1.0_R8P], [0.0_R8P, 5.0_R8P, 6.0_R8P], [0.0_R8P, 3.0_R8P, 4.0_R8P])
      CALL gate%start(7.0_R8P)
      CALL gate%choose_goal(4.5_R8P)
      CALL check_close(gate%get_goal(), 1.0_R8P, 'third state is kept below the value of the second one')
      CALL gate%choose_goal(3.5_R8P)
      CALL check_close(gate%get_goal(), 0.5_R8P, 'second state is kept')
      CALL gate%choose_goal(5.5_R8P)
      CALL check_close(gate%get_goal(), 0.5_R8P, 'upwards, the value counts')
      CALL gate%choose_goal(7.0_R8P)
      CALL gate%choose_goal(2.0_R8P)
      CALL check_close(gate%get_goal(), 0.0_R8P, 'back by two states at once')
      CALL gate%choose_goal(4.5_R8P)
      CALL check_close(gate%get_goal(), 0.0_R8P, 'the first state does not use the return values')

   END SUBROUTINE test_return_value

   SUBROUTINE test_one_state()
      TYPE(zq_gate) :: gate

      gate = new_gate([1.0_R8P], [0.0_R8P])
      CALL assert_true(gate%is_started() .AND. .NOT. gate%is_moving(), 'one state: ready')
      CALL gate%choose_goal(100.0_R8P)
      CALL gate%move(3600.0_R8P)
      CALL check_close(gate%get_opening(), 1.0_R8P, 'one state: opening')
      CALL check_close(mean_opening(gate), 1.0_R8P, 'one state: discharge')

   END SUBROUTINE test_one_state

   !> Discharge, slopes, and the tables that were exceeded.
   SUBROUTINE test_evaluate()
      TYPE(zq_gate) :: gate
      REAL(KIND=R8P) :: discharge, slope(2)
      INTEGER(KIND=I_P) :: above(2)

      gate = new_gate([0.0_R8P, 1.0_R8P, 2.0_R8P], [0.0_R8P, 5.0_R8P, 6.0_R8P])
      CALL gate%start(5.5_R8P)
      CALL gate%choose_goal(7.0_R8P)
      CALL gate%move(900.0_R8P) ! opening 1 to 1.5, mean 1.25
      CALL gate%evaluate(14.0_R8P, 1.0_R8P, discharge, slope(1), slope(2), above)
      CALL check_close(discharge, 5.0_R8P, 'discharge between two tables')
      CALL check_close(slope(1), 1.25_R8P, 'slope between two tables')
      CALL check_close(slope(2), 0.0_R8P, 'no influence of the other side')
      CALL assert_true(ALL(above == 0), 'within the tables')
      CALL gate%evaluate(21.0_R8P, 1.0_R8P, discharge, slope(1), slope(2), above)
      CALL assert_true(ALL(above == [2, 3]), 'both tables are exceeded')
      CALL gate%evaluate(9.0_R8P, 1.0_R8P, discharge, slope(1), slope(2), above)
      CALL assert_true(ALL(above == 0) .AND. ABS(discharge) <= 0.0_R8P, 'below the tables')

      CALL gate%start(5.5_R8P)
      CALL gate%evaluate(21.0_R8P, 1.0_R8P, discharge, slope(1), slope(2), above)
      CALL assert_equal_integer(COUNT(above > 0), 1, 'without a movement, one table is used')
      CALL assert_equal_integer(MAXVAL(above), 2, 'that of the state')

   END SUBROUTINE test_evaluate

   !> A repeated step gives the same result, and the choice comes back too.
   SUBROUTINE test_state()
      TYPE(zq_gate) :: gate, other
      TYPE(state_store) :: store
      REAL(KIND=R8P) :: opening, mean

      gate = new_gate([0.0_R8P, 1.0_R8P], [0.0_R8P, 5.0_R8P], [0.0_R8P, 4.0_R8P])
      CALL gate%start(1.0_R8P)
      CALL gate%choose_goal(6.0_R8P)
      CALL gate%move(300.0_R8P)
      CALL store%start_save(0.0_R8P)
      CALL gate%state(store, 'zq/1')
      CALL store%finish_save()
      CALL gate%move(700.0_R8P)
      opening = gate%get_opening()
      mean = mean_opening(gate)
      CALL gate%move(700.0_R8P)

      CALL store%start_restore()
      CALL gate%state(store, 'zq/1')
      CALL store%finish_restore()
      CALL check_close(gate%get_opening(), 300.0_R8P/TRAVEL, 'opening after the undo')
      CALL gate%move(700.0_R8P)
      CALL assert_true(ABS(gate%get_opening() - opening) + ABS(mean_opening(gate) - mean) <= 0.0_R8P, 'the same step again')

      ! into another gate, as in a restart
      other = new_gate([0.0_R8P, 1.0_R8P], [0.0_R8P, 5.0_R8P], [0.0_R8P, 4.0_R8P])
      CALL store%start_restore()
      CALL other%state(store, 'zq/1')
      CALL store%finish_restore()
      CALL assert_true(other%is_started() .AND. other%is_moving(), 'restart during a movement')
      CALL other%choose_goal(4.5_R8P)
      CALL check_close(other%get_goal(), 1.0_R8P, 'the last choice is known after a restart')

   END SUBROUTINE test_state

   !> The states can have been edited between the run that wrote a hotstart file and the present one.
   SUBROUTINE test_other_states()

      CALL check_restart([0.0_R8P, 1.0_R8P], .TRUE., 'same states')
      CALL check_restart([0.0_R8P, 0.5_R8P, 1.0_R8P], .TRUE., 'one more state')
      CALL check_restart([1.0_R8P, 0.0_R8P], .TRUE., 'other direction')
      CALL check_restart([0.0_R8P, 0.9_R8P], .FALSE., 'the goal is no opening any more')
      CALL check_restart([0.5_R8P, 1.0_R8P], .FALSE., 'the opening is outside')

   END SUBROUTINE test_other_states

   !> Restart of a gate at the opening 1/3 with the goal 1. If it does not fit, the choice starts again.
   SUBROUTINE check_restart(openings, fits, name)
      REAL(KIND=R8P), INTENT(IN) :: openings(:)
      LOGICAL, INTENT(IN) :: fits
      CHARACTER(LEN=*), INTENT(IN) :: name

      TYPE(zq_gate) :: gate, other
      TYPE(state_store) :: store
      REAL(KIND=R8P) :: values(SIZE(openings))
      INTEGER(KIND=I_P) :: i

      gate = new_gate([0.0_R8P, 1.0_R8P], [0.0_R8P, 5.0_R8P])
      CALL gate%start(1.0_R8P)
      CALL gate%choose_goal(6.0_R8P)
      CALL gate%move(TRAVEL/3.0_R8P)
      CALL store%start_save(0.0_R8P)
      CALL gate%state(store, 'zq/1')
      CALL store%finish_save()

      values = [(REAL(i, R8P), i=1, SIZE(values))]
      other = new_gate(openings, values)
      CALL store%start_restore()
      CALL other%state(store, 'zq/1')
      CALL store%finish_restore()
      CALL assert_true(other%fits_states() .EQV. fits, 'fits_states: '//name)
      CALL other%forget_choice()
      CALL assert_true(other%fits_states() .AND. .NOT. other%is_started(), 'forget_choice: '//name)
      CALL other%start(values(SIZE(values)) + 1.0_R8P)
      CALL check_close(other%get_opening(), openings(SIZE(openings)), 'new choice: '//name)

   END SUBROUTINE check_restart

END PROGRAM test_zq_gate
