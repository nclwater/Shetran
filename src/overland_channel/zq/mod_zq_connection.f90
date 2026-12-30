!> summary: A ZQ connection: discharge between two elements from tables, for all modes.
!> author: Sven Berendsen, Southampton University
!>
!> Water always flows from the higher to the lower level. The mode decides which table applies:
!>
!> | Mode | Source higher | Target higher |
!> |:-----|:--------------|:--------------|
!> | `MODE_SYMMETRIC` | Gate 1 | Gate 1, with the levels swapped |
!> | `MODE_ASYMMETRIC` | Gate 1 (`forward`) | Gate 2 (`reverse`) |
!> | `MODE_ONE_WAY` | Gate 1 | No flow |
!>
!> **Transition at equal levels.** A table gives its full discharge as long as the other side is lower by any amount. The
!> solver would then overshoot the equal level in every step. So the discharge goes linearly to 0 over the last
!> `WIDTH_TRANSITION` of the level difference \(\Delta\):
!>
!> \[
!> Q = \min\left(1, \frac{\Delta}{\delta}\right) Q_{table}
!> \]
!>
!> **Slope for the other side.** It is never positive. If a table rises down its columns, more water flows the higher the
!> water stands behind the outlet. With this slope, the solver would find the wrong direction for the level of a small
!> element. Without it, the influence of the other side acts one step later.
!>
!> The lookup changes nothing and gives no messages, because it also runs in steps that are repeated.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-30 | SvB | - | Initial version. |
!> @endhistory
MODULE mod_zq_connection

   USE mod_parameters, ONLY: I_P, R8P
   USE mod_zq_gate, ONLY: zq_gate

   IMPLICIT NONE
   PRIVATE

   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: MODE_SYMMETRIC = 1  !! The same table for both directions.
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: MODE_ASYMMETRIC = 2 !! One gate for each direction.
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: MODE_ONE_WAY = 3    !! Only from source to target.

   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: LENGTH_ZQ_NAME = 60 !! Longest name of a connection.

   !> Level difference below which the discharge goes to 0 [m].
   !>
   !> **It must be larger than `DZMIN` (0.001 m) in [[OCmod2]]:** after a change of the direction, `OCFIX` leaves the two
   !> sides that far apart, and the next step has to start inside of the transition.
   REAL(KIND=R8P), PARAMETER :: WIDTH_TRANSITION = 0.005_R8P

   !> A connection between two elements.
   TYPE, PUBLIC :: zq_connection
      CHARACTER(LEN=LENGTH_ZQ_NAME) :: name = '' !! Name, for messages and output.
      INTEGER(KIND=I_P) :: source = 0 !! Source element.
      INTEGER(KIND=I_P) :: target = 0 !! Target element.
      INTEGER(KIND=I_P) :: mode = MODE_SYMMETRIC !! `MODE_...`
      LOGICAL :: replace_existing = .TRUE. !! The table replaces the normal flow between the elements.
      TYPE(zq_gate), ALLOCATABLE :: gates(:) !! Two for `MODE_ASYMMETRIC` (forward, reverse), otherwise one.
   CONTAINS
      PROCEDURE, PUBLIC :: evaluate => connection_evaluate !! Discharge and both slopes.
   END TYPE zq_connection

CONTAINS

   !> summary: Discharge from source to target; negative if the water flows to the source.
   !>
   !> At exactly equal levels, the discharge and both slopes are 0.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE connection_evaluate(self, level_source, level_target, discharge, slope_source, slope_target, gate, above)
      CLASS(zq_connection), INTENT(IN) :: self !! The connection.
      REAL(KIND=R8P), INTENT(IN) :: level_source !! Water level of the source [m].
      REAL(KIND=R8P), INTENT(IN) :: level_target !! Water level of the target [m].
      REAL(KIND=R8P), INTENT(OUT) :: discharge !! Discharge from source to target [m3/s].
      REAL(KIND=R8P), INTENT(OUT) :: slope_source !! Change of the discharge with the level of the source [m2/s].
      REAL(KIND=R8P), INTENT(OUT) :: slope_target !! Change of the discharge with the level of the target [m2/s].
      INTEGER(KIND=I_P), INTENT(OUT) :: gate !! Gate that was used, or 0.
      INTEGER(KIND=I_P), INTENT(OUT) :: above(2) !! States of this gate whose tables were continued above their end, or 0.

      REAL(KIND=R8P) :: slope_from, slope_to !! Slopes for the higher and for the lower side.

      discharge = 0.0_R8P
      slope_source = 0.0_R8P
      slope_target = 0.0_R8P
      gate = 0
      above = 0

      IF (level_source > level_target) THEN
         gate = 1
         CALL downhill_flow(self%gates(gate), level_source, level_target, discharge, slope_source, slope_target, above)
      ELSE IF (level_target > level_source .AND. self%mode /= MODE_ONE_WAY) THEN
         gate = MERGE(2, 1, self%mode == MODE_ASYMMETRIC)
         CALL downhill_flow(self%gates(gate), level_target, level_source, discharge, slope_from, slope_to, above)
         discharge = -discharge
         slope_source = -slope_to
         slope_target = -slope_from
      END IF

   END SUBROUTINE connection_evaluate

   !> summary: Discharge from the higher to the lower side, with the transition at equal levels.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE downhill_flow(gate, level_from, level_to, discharge, slope_from, slope_to, above)
      TYPE(zq_gate), INTENT(IN) :: gate !! Gate for this direction.
      REAL(KIND=R8P), INTENT(IN) :: level_from !! Higher level [m].
      REAL(KIND=R8P), INTENT(IN) :: level_to !! Lower level [m].
      REAL(KIND=R8P), INTENT(OUT) :: discharge !! Discharge [m3/s].
      REAL(KIND=R8P), INTENT(OUT) :: slope_from !! Change of the discharge with the higher level [m2/s].
      REAL(KIND=R8P), INTENT(OUT) :: slope_to !! Change of the discharge with the lower level [m2/s], at most 0.
      INTEGER(KIND=I_P), INTENT(OUT) :: above(2) !! States whose tables were continued above their end, or 0.

      REAL(KIND=R8P) :: factor !! Part of the discharge of the table, 0 to 1.

      CALL gate%evaluate(level_from, level_to, discharge, slope_from, slope_to, above)
      slope_to = MIN(slope_to, 0.0_R8P)

      factor = (level_from - level_to)/WIDTH_TRANSITION
      IF (factor >= 1.0_R8P) RETURN
      slope_from = factor*slope_from + discharge/WIDTH_TRANSITION
      slope_to = factor*slope_to - discharge/WIDTH_TRANSITION
      discharge = factor*discharge

   END SUBROUTINE downhill_flow

END MODULE mod_zq_connection
