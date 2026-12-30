!> summary: A gate of a ZQ connection: its states with their tables, the choice of a state, and the movement.
!> author: Sven Berendsen, Southampton University
!>
!> A gate has one table for each of its states. The states are ordered by the checked quantity, and each has an
!> opening. The tables are layers of one table with three axes: level on the side the water comes from, level on the
!> other side, and opening. The discharge is linear in all three, so it changes gradually while the gate moves.
!>
!> An uncontrolled connection is a gate with one state. It never moves.
!>
!> **Order of the calls**
!>
!> | Call | When |
!> |:-----|:-----|
!> | `set_states` | Once, after the input was read |
!> | `start` | At the first step of a run without a hotstart file |
!> | `choose_goal` | At the time of a check, before the length of the step is chosen |
!> | `step_limit` | After it: limit for the length of the step |
!> | `move` | Once in each attempt of a step, before the lookup |
!> | `evaluate` | Any number of times; it changes nothing |
!>
!> **Choice of the state.** The last state whose threshold is below the checked quantity, or the first state if there
!> is none. The threshold is `value` for the states above the one that was chosen last, and `value_return` for this one
!> and those below it. So a gate needs a clearly lower value to go back.
!>
!> **Movement.** A change of the opening by 1 takes `full_travel_s`, whatever the openings of the states are. The lookup
!> uses the mean opening of the step, so a movement that ends within the step counts correctly.
!>
!> The module does not know the simulation time.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-30 | SvB | - | Initial version. |
!> @endhistory
MODULE mod_zq_gate

   USE mod_parameters, ONLY: I_P, R8P
   USE mod_state_store, ONLY: state_store
   USE mod_table2d, ONLY: table2d, TABLE_ABOVE

   IMPLICIT NONE
   PRIVATE

   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: CHECK_LEVEL = 1     !! The checked quantity is a water level [m].
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: CHECK_DISCHARGE = 2 !! The checked quantity is a discharge [m3/s].

   REAL(KIND=R8P), PARAMETER :: BELOW_TRAVEL = 0.999_R8P !! A step is shorter than the travel time by this factor.
   REAL(KIND=R8P), PARAMETER :: TIME_REST = 1.0E-6_R8P !! A movement that ends this much after the step is a rounding error [s].

   !> When and where the quantity is checked. Not used by the gate itself.
   TYPE, PUBLIC :: zq_check
      INTEGER(KIND=I_P) :: element = 0 !! Checked element.
      INTEGER(KIND=I_P) :: quantity = CHECK_LEVEL !! `CHECK_LEVEL` or `CHECK_DISCHARGE`.
      INTEGER(KIND=I_P) :: interval_s = 0 !! Time between two checks [s].
      INTEGER(KIND=I_P) :: time_of_day_s = -1 !! Time of a daily check [s], or -1 if the checks begin with the run.
   END TYPE zq_check

   !> One state of a gate.
   TYPE, PUBLIC :: zq_gate_state
      REAL(KIND=R8P) :: opening = 1.0_R8P !! Position on the axis between the tables.
      REAL(KIND=R8P) :: value = 0.0_R8P !! Above this value, the state is chosen.
      REAL(KIND=R8P) :: value_return = 0.0_R8P !! Down to this value, the state is kept.
      CHARACTER(LEN=:), ALLOCATABLE :: filename !! Table file, for messages.
      TYPE(table2d) :: table !! Discharge.
   END TYPE zq_gate_state

   !> A gate. Its present opening, its goal and `has_choice` are its state for the hotstart file.
   TYPE, PUBLIC :: zq_gate
      TYPE(zq_check) :: check !! Check of the controlled quantity.
      TYPE(zq_gate_state), ALLOCATABLE :: states(:) !! States, ordered by `value`; the openings are strictly ordered.
      REAL(KIND=R8P) :: full_travel_s = 0.0_R8P !! Time for a change of the opening by 1 [s].
      REAL(KIND=R8P), PRIVATE :: opening = 0.0_R8P !! Opening at the end of the last step.
      REAL(KIND=R8P), PRIVATE :: goal = 0.0_R8P !! Opening to which the gate moves.
      REAL(KIND=R8P), PRIVATE :: opening_mean = 0.0_R8P !! Mean opening of the present step, for the lookup.
      LOGICAL, PRIVATE :: has_choice = .FALSE. !! A state has been chosen.
   CONTAINS
      PROCEDURE, PUBLIC :: set_states => gate_set_states !! Defines the gate.
      PROCEDURE, PUBLIC :: start => gate_start !! First choice of a state, without a movement.
      PROCEDURE, PUBLIC :: choose_goal => gate_choose_goal !! Choice of a state at a check.
      PROCEDURE, PUBLIC :: move => gate_move !! Moves the opening during a step.
      PROCEDURE, PUBLIC :: evaluate => gate_evaluate !! Discharge and both slopes.
      PROCEDURE, PUBLIC :: step_limit => gate_step_limit !! Longest step while the gate moves.
      PROCEDURE, PUBLIC :: is_started => gate_is_started !! A state has been chosen.
      PROCEDURE, PUBLIC :: is_moving => gate_is_moving !! The opening has not reached its goal.
      PROCEDURE, PUBLIC :: get_opening => gate_get_opening !! Opening at the end of the last step.
      PROCEDURE, PUBLIC :: get_goal => gate_get_goal !! Opening to which the gate moves.
      PROCEDURE, PUBLIC :: state => gate_state !! State for the hotstart file and for repeated steps.
      PROCEDURE, PUBLIC :: fits_states => gate_fits_states !! The opening and the goal are possible with the states.
      PROCEDURE, PUBLIC :: forget_choice => gate_forget_choice !! Back to the condition before `start`.
   END TYPE zq_gate

CONTAINS

   !> summary: Defines the states. A gate with one state is ready, any other one needs `start` or a hotstart file.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE gate_set_states(self, states, full_travel_s)
      CLASS(zq_gate), INTENT(INOUT) :: self !! The gate.
      TYPE(zq_gate_state), INTENT(IN) :: states(:) !! At least one state, ordered by `value`.
      REAL(KIND=R8P), INTENT(IN) :: full_travel_s !! Time for a change of the opening by 1 [s]; not used for one state.

      self%states = states
      self%full_travel_s = full_travel_s
      CALL self%forget_choice()

   END SUBROUTINE gate_set_states

   !> summary: Back to the condition before `start`: the next call of `start` chooses the state. A single state stays.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE gate_forget_choice(self)
      CLASS(zq_gate), INTENT(INOUT) :: self !! The gate.

      CALL set_position(self, 1)
      self%has_choice = SIZE(self%states) == 1

   END SUBROUTINE gate_forget_choice

   !> summary: Puts the gate into a state, without a movement.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE set_position(self, i)
      CLASS(zq_gate), INTENT(INOUT) :: self !! The gate.
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Index of the state.

      self%goal = self%states(i)%opening
      self%opening = self%goal
      self%opening_mean = self%goal

   END SUBROUTINE set_position

   !> summary: First choice of a run: only `value` counts, and the gate is there at once.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE gate_start(self, value)
      CLASS(zq_gate), INTENT(INOUT) :: self !! The gate.
      REAL(KIND=R8P), INTENT(IN) :: value !! Checked quantity at the start.

      CALL set_position(self, find_state(self%states, value, 0))
      self%has_choice = .TRUE.

   END SUBROUTINE gate_start

   !> summary: Chooses the state at a check. The gate then moves there in the following steps.
   !>
   !> "Chosen last" refers to the last check, not to the last step. It follows from the goal, because the openings of
   !> all states are different.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE gate_choose_goal(self, value)
      CLASS(zq_gate), INTENT(INOUT) :: self !! The gate.
      REAL(KIND=R8P), INTENT(IN) :: value !! Checked quantity.

      INTEGER(KIND=I_P) :: last !! State that was chosen last.

      last = MINLOC(ABS(self%states%opening - self%goal), DIM=1)
      self%goal = self%states(find_state(self%states, value, last))%opening

   END SUBROUTINE gate_choose_goal

   !> summary: Index of the last state whose threshold is below a value; 1 if there is none.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE INTEGER(KIND=I_P) FUNCTION find_state(states, value, last) RESULT(found)
      TYPE(zq_gate_state), INTENT(IN) :: states(:) !! States of the gate.
      REAL(KIND=R8P), INTENT(IN) :: value !! Checked quantity.
      INTEGER(KIND=I_P), INTENT(IN) :: last !! State chosen last, or 0: up to this one, `value_return` is the threshold.

      INTEGER(KIND=I_P) :: i

      found = 1
      DO i = 2, SIZE(states)
         IF (value > MERGE(states(i)%value_return, states(i)%value, i <= last)) found = i
      END DO

   END FUNCTION find_state

   !> summary: Moves the opening during a step, and sets the mean opening for the lookup.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE gate_move(self, step_s)
      CLASS(zq_gate), INTENT(INOUT) :: self !! The gate.
      REAL(KIND=R8P), INTENT(IN) :: step_s !! Length of the step [s].

      REAL(KIND=R8P) :: before !! Opening at the start of the step.
      REAL(KIND=R8P) :: duration !! Time to the goal [s].

      before = self%opening
      self%opening_mean = before
      IF (.NOT. self%is_moving()) RETURN

      duration = ABS(self%goal - before)*self%full_travel_s
      IF (duration <= step_s + TIME_REST) THEN
         self%opening = self%goal
         self%opening_mean = self%goal + 0.5_R8P*(before - self%goal)*duration/step_s
      ELSE
         self%opening = before + SIGN(step_s/self%full_travel_s, self%goal - before)
         self%opening_mean = 0.5_R8P*(before + self%opening)
      END IF

   END SUBROUTINE gate_move

   !> summary: Discharge for the mean opening of the step, from the two tables next to it.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE gate_evaluate(self, level_from, level_to, discharge, slope_from, slope_to, above)
      CLASS(zq_gate), INTENT(IN) :: self !! The gate.
      REAL(KIND=R8P), INTENT(IN) :: level_from !! Water level on the side the water comes from [m].
      REAL(KIND=R8P), INTENT(IN) :: level_to !! Water level on the other side [m].
      REAL(KIND=R8P), INTENT(OUT) :: discharge !! Discharge [m3/s], at least 0 within the tables.
      REAL(KIND=R8P), INTENT(OUT) :: slope_from !! Change of the discharge with `level_from` [m2/s].
      REAL(KIND=R8P), INTENT(OUT) :: slope_to !! Change of the discharge with `level_to` [m2/s].
      INTEGER(KIND=I_P), INTENT(OUT) :: above(2) !! States whose tables were continued above their end, otherwise 0.

      INTEGER(KIND=I_P) :: i, status
      REAL(KIND=R8P) :: weight !! Weight of the second table.
      REAL(KIND=R8P) :: values(3), values_next(3) !! Discharge and both slopes of the two tables.

      ! the first interval between two openings that contains the mean opening
      weight = 0.0_R8P
      DO i = 1, SIZE(self%states) - 1
         ASSOCIATE (first => self%states(i)%opening, next => self%states(i + 1)%opening)
            IF ((self%opening_mean - first)*(self%opening_mean - next) > 0.0_R8P) CYCLE
            weight = (self%opening_mean - first)/(next - first)
         END ASSOCIATE
         EXIT
      END DO
      i = MIN(i, SIZE(self%states, KIND=I_P))

      above = 0
      values = 0.0_R8P
      IF (weight < 1.0_R8P) THEN
         CALL self%states(i)%table%evaluate(level_from, level_to, values(1), values(2), values(3), status)
         IF (status == TABLE_ABOVE) above(1) = i
      END IF
      IF (weight > 0.0_R8P) THEN
         CALL self%states(i + 1)%table%evaluate(level_from, level_to, values_next(1), values_next(2), values_next(3), status)
         IF (status == TABLE_ABOVE) above(2) = i + 1
         values = (1.0_R8P - weight)*values + weight*values_next
      END IF
      discharge = values(1)
      slope_from = values(2)
      slope_to = values(3)

   END SUBROUTINE gate_evaluate

   !> summary: Longest step [s] while the gate moves: shorter than the travel time. No limit (`HUGE`) if it stands still.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE REAL(KIND=R8P) FUNCTION gate_step_limit(self) RESULT(limit)
      CLASS(zq_gate), INTENT(IN) :: self !! The gate.

      limit = HUGE(1.0_R8P)
      IF (self%is_moving()) limit = BELOW_TRAVEL*self%full_travel_s

   END FUNCTION gate_step_limit

   !> summary: Whether a state has been chosen, by `start` or in the run that wrote the hotstart file.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION gate_is_started(self) RESULT(is_started)
      CLASS(zq_gate), INTENT(IN) :: self !! The gate.

      is_started = self%has_choice

   END FUNCTION gate_is_started

   !> summary: Whether the opening has not reached its goal.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION gate_is_moving(self) RESULT(is_moving)
      CLASS(zq_gate), INTENT(IN) :: self !! The gate.

      is_moving = ABS(self%goal - self%opening) > 0.0_R8P

   END FUNCTION gate_is_moving

   !> summary: Opening at the end of the last step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE REAL(KIND=R8P) FUNCTION gate_get_opening(self) RESULT(opening)
      CLASS(zq_gate), INTENT(IN) :: self !! The gate.

      opening = self%opening

   END FUNCTION gate_get_opening

   !> summary: Opening to which the gate moves.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE REAL(KIND=R8P) FUNCTION gate_get_goal(self) RESULT(goal)
      CLASS(zq_gate), INTENT(IN) :: self !! The gate.

      goal = self%goal

   END FUNCTION gate_get_goal

   !> summary: Lists the state of the gate for the hotstart file and for repeated steps.
   !>
   !> The mean opening is not part of it, because `move` sets it in every attempt of a step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE gate_state(self, store, name)
      CLASS(zq_gate), INTENT(INOUT) :: self !! The gate.
      CLASS(state_store), INTENT(INOUT) :: store !! Hotstart file or copy in memory.
      CHARACTER(LEN=*), INTENT(IN) :: name !! Start of the names of the items.

      CALL store%item(name//'/opening', self%opening)
      CALL store%item(name//'/goal', self%goal)
      CALL store%item(name//'/has_choice', self%has_choice)

   END SUBROUTINE gate_state

   !> summary: Whether the opening and the goal are possible with the states. They may come from a run with other states.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION gate_fits_states(self) RESULT(fits)
      CLASS(zq_gate), INTENT(IN) :: self !! The gate.

      ASSOCIATE (openings => self%states%opening)
         fits = .NOT. MINVAL(ABS(openings - self%goal)) > 0.0_R8P
         fits = fits .AND. self%opening >= MINVAL(openings) .AND. self%opening <= MAXVAL(openings)
      END ASSOCIATE

   END FUNCTION gate_fits_states

END MODULE mod_zq_gate
