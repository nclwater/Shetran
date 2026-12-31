!> summary: Counts the movements of a gate, and finds a gate that goes back and forth all the time.
!> author: Sven Berendsen, Southampton University
!>
!> A **reversal** is a change of the goal against the direction of the previous change, at most `CHECKS_BETWEEN` checks
!> after it. `SERIES_TO_REPORT` reversals in a row are reported once. Any other change ends the series.
!>
!> The distance is counted in checks and not in hours, so the rule does not depend on the time between two checks.
!> Tested with a water level at the threshold of a gate, over 7.75 years: with a distance of 1 check, a movement that
!> waits for one check is missed; with 3, a difference of 1 mm between the two thresholds already gives a false alarm.
!>
!> Nothing here changes the computation, so it is not in the hotstart file: the counts begin again after a restart.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-30 | SvB | - | Initial version. |
!> @endhistory
MODULE mod_zq_watch

   USE mod_parameters, ONLY: I_P, R8P

   IMPLICIT NONE
   PRIVATE

   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: SERIES_TO_REPORT = 10 !! Reversals in a row that are reported.
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: CHECKS_BETWEEN = 2 !! Most checks from one change to its reversal.

   !> Counts for one gate.
   TYPE, PUBLIC :: zq_watch
      INTEGER(KIND=I_P) :: n_changes = 0 !! Changes of the goal.
      INTEGER(KIND=I_P) :: longest_series = 0 !! Most reversals in a row.
      REAL(KIND=R8P) :: moving_s = 0.0_R8P !! Time in which the gate moved [s].
      INTEGER(KIND=I_P), PRIVATE :: series = 0 !! Reversals in a row, up to the last change.
      INTEGER(KIND=I_P), PRIVATE :: since_change = 0 !! Checks since the last change.
      REAL(KIND=R8P), PRIVATE :: last_change = 0.0_R8P !! Last change of the goal; 0 before the first one.
      LOGICAL, PRIVATE :: is_reported = .FALSE. !! `note_check` has returned `.TRUE.`.
   CONTAINS
      PROCEDURE, PUBLIC :: note_check => watch_note_check !! Counts a check.
      PROCEDURE, PUBLIC :: note_step => watch_note_step !! Counts the movement in a step.
   END TYPE zq_watch

CONTAINS

   !> summary: Counts a check. `must_report` is true once: when the series gets too long for the first time.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE watch_note_check(self, goal_before, goal, must_report)
      CLASS(zq_watch), INTENT(INOUT) :: self !! The counts.
      REAL(KIND=R8P), INTENT(IN) :: goal_before !! Goal before the check.
      REAL(KIND=R8P), INTENT(IN) :: goal !! Goal after the check.
      LOGICAL, INTENT(OUT) :: must_report !! The user should be warned now.

      REAL(KIND=R8P) :: change

      must_report = .FALSE.
      self%since_change = self%since_change + 1
      change = goal - goal_before
      IF (.NOT. ABS(change) > 0.0_R8P) RETURN

      self%n_changes = self%n_changes + 1
      IF (change*self%last_change < 0.0_R8P .AND. self%since_change <= CHECKS_BETWEEN) THEN
         self%series = self%series + 1
      ELSE
         self%series = 0
      END IF
      self%longest_series = MAX(self%longest_series, self%series)
      self%last_change = change
      self%since_change = 0

      must_report = self%series >= SERIES_TO_REPORT .AND. .NOT. self%is_reported
      IF (must_report) self%is_reported = .TRUE.

   END SUBROUTINE watch_note_check

   !> summary: Adds the time in which a gate moved during a step. It is exact, also if the movement ended within the step.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE watch_note_step(self, opening_before, opening, full_travel_s)
      CLASS(zq_watch), INTENT(INOUT) :: self !! The counts.
      REAL(KIND=R8P), INTENT(IN) :: opening_before !! Opening at the start of the step.
      REAL(KIND=R8P), INTENT(IN) :: opening !! Opening at the end of the step.
      REAL(KIND=R8P), INTENT(IN) :: full_travel_s !! Time for a change of the opening by 1 [s].

      self%moving_s = self%moving_s + ABS(opening - opening_before)*full_travel_s

   END SUBROUTINE watch_note_step

END MODULE mod_zq_watch
