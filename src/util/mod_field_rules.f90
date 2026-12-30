!> summary: Completeness check: which fields are required, optional or alternatives, and which of them were found.
!> author: Sven Berendsen, Southampton University
!>
!> The module compares lists of names. It does not depend on the format of a file, and it only reports: the caller
!> writes the messages, because only the caller knows the place in the file.
!>
!> ```fortran
!> TYPE(field_rules)  :: rules
!> TYPE(field_report) :: report
!> CALL rules%add_required([CHARACTER(LEN=8) :: 'name', 'source'])
!> CALL rules%add_optional(['comment'])
!> CALL rules%add_one_of([CHARACTER(LEN=8) :: 'daily', 'interval']) ! exactly one of them
!> report = rules%compare(names_in_the_file)
!> IF (report%n_differences() > 0) ...
!> ```
!>
!> A field that occurs twice in the rules is a mistake in the program, not in the file. `n_repeated` counts them, for
!> the unit tests of the modules that define rules.
!>
!> @note
!> The version of a file can be found with one set of rules per version: it is the one that `matches`. This needs
!> one version for the complete file, and new names for fields whose unit or meaning changes.
!> @endnote
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-30 | SvB | - | Initial version. |
!> @endhistory
MODULE mod_field_rules

   USE mod_parameters, ONLY: I_P

   IMPLICIT NONE
   PRIVATE

   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: LENGTH_FIELD = 64 !! Longest name in the rules.

   ! values of `need`; a number above 0 is a group of alternatives
   INTEGER(KIND=I_P), PARAMETER :: FIELD_OPTIONAL = 0  !! The field may be there.
   INTEGER(KIND=I_P), PARAMETER :: FIELD_REQUIRED = -1 !! The field must be there.

   !> A name or a text of its own length, as an element of a list.
   TYPE, PUBLIC :: field_name
      CHARACTER(LEN=:), ALLOCATABLE :: text !! The name.
   END TYPE field_name

   !> Rules for the fields of one block.
   TYPE, PUBLIC :: field_rules
      PRIVATE
      CHARACTER(LEN=LENGTH_FIELD), ALLOCATABLE :: name(:) !! All permitted fields.
      INTEGER(KIND=I_P), ALLOCATABLE :: need(:) !! `FIELD_OPTIONAL`, `FIELD_REQUIRED`, or number of a group.
      INTEGER(KIND=I_P) :: n_groups = 0 !! Groups of which exactly one field is needed.
   CONTAINS
      PROCEDURE, PUBLIC :: add_required => rules_add_required !! Fields that must be there.
      PROCEDURE, PUBLIC :: add_optional => rules_add_optional !! Fields that may be there.
      PROCEDURE, PUBLIC :: add_one_of => rules_add_one_of !! Exactly one of these fields must be there.
      PROCEDURE, PUBLIC :: add_rules => rules_add_rules !! All rules of another set.
      PROCEDURE, PUBLIC :: compare => rules_compare !! Compares with the names that were found.
      PROCEDURE, PUBLIC :: matches => rules_matches !! There is no difference.
      PROCEDURE, PUBLIC :: n_repeated => rules_n_repeated !! Fields that were added more than once.
      PROCEDURE, PRIVATE :: append => rules_append !! Adds names with the same need.
   END TYPE field_rules

   !> Differences between the rules and the fields that were found.
   TYPE, PUBLIC :: field_report
      TYPE(field_name), ALLOCATABLE :: missing(:) !! Required, but not found.
      TYPE(field_name), ALLOCATABLE :: unknown(:) !! Found, but not permitted.
      TYPE(field_name), ALLOCATABLE :: one_of(:) !! Groups with none or several fields; names separated by commas.
   CONTAINS
      PROCEDURE, PUBLIC :: n_differences => report_n_differences !! 0 if all rules are kept.
   END TYPE field_report

CONTAINS

   !> summary: Adds names with the same need.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE rules_append(self, names, need)
      CLASS(field_rules), INTENT(INOUT) :: self !! The rules.
      CHARACTER(LEN=*), INTENT(IN) :: names(:) !! New fields.
      INTEGER(KIND=I_P), INTENT(IN) :: need !! `FIELD_OPTIONAL`, `FIELD_REQUIRED`, or number of a group.

      INTEGER(KIND=I_P) :: i

      IF (.NOT. ALLOCATED(self%name)) ALLOCATE (self%name(0), self%need(0))
      self%name = [CHARACTER(LEN=LENGTH_FIELD) :: self%name, names]
      self%need = [self%need, [(need, i=1, SIZE(names))]]

   END SUBROUTINE rules_append

   !> summary: Adds fields that must be there.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE rules_add_required(self, names)
      CLASS(field_rules), INTENT(INOUT) :: self !! The rules.
      CHARACTER(LEN=*), INTENT(IN) :: names(:) !! New fields.

      CALL self%append(names, FIELD_REQUIRED)

   END SUBROUTINE rules_add_required

   !> summary: Adds fields that may be there.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE rules_add_optional(self, names)
      CLASS(field_rules), INTENT(INOUT) :: self !! The rules.
      CHARACTER(LEN=*), INTENT(IN) :: names(:) !! New fields.

      CALL self%append(names, FIELD_OPTIONAL)

   END SUBROUTINE rules_add_optional

   !> summary: Adds a group of fields of which exactly one must be there.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE rules_add_one_of(self, names)
      CLASS(field_rules), INTENT(INOUT) :: self !! The rules.
      CHARACTER(LEN=*), INTENT(IN) :: names(:) !! Alternatives.

      self%n_groups = self%n_groups + 1
      CALL self%append(names, self%n_groups)

   END SUBROUTINE rules_add_one_of

   !> summary: Adds all rules of another set. Its groups stay groups of their own.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE rules_add_rules(self, other)
      CLASS(field_rules), INTENT(INOUT) :: self !! The rules.
      CLASS(field_rules), INTENT(IN) :: other !! Rules to add; they do not change.

      INTEGER(KIND=I_P) :: i

      IF (.NOT. ALLOCATED(other%name)) RETURN
      DO i = 1, SIZE(other%name)
         CALL self%append(other%name(i:i), other%need(i) + MERGE(self%n_groups, 0_I_P, other%need(i) > 0))
      END DO
      self%n_groups = self%n_groups + other%n_groups

   END SUBROUTINE rules_add_rules

   !> summary: Compares the rules with the names that were found.
   !>
   !> Names of any length can be compared. The names of a report have the order of the rules or of the file.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   FUNCTION rules_compare(self, found) RESULT(report)
      CLASS(field_rules), INTENT(IN) :: self !! The rules.
      CHARACTER(LEN=*), INTENT(IN) :: found(:) !! Names in the file.
      TYPE(field_report) :: report

      INTEGER(KIND=I_P) :: i, group, n_found
      CHARACTER(LEN=:), ALLOCATABLE :: text

      ALLOCATE (report%missing(0), report%unknown(0), report%one_of(0))

      IF (.NOT. ALLOCATED(self%name)) THEN ! no rules: nothing is permitted
         DO i = 1, SIZE(found)
            CALL add_name(report%unknown, TRIM(found(i)))
         END DO
         RETURN
      END IF

      DO i = 1, SIZE(self%name)
         IF (self%need(i) == FIELD_REQUIRED .AND. .NOT. ANY(found == self%name(i))) &
            CALL add_name(report%missing, TRIM(self%name(i)))
      END DO

      DO i = 1, SIZE(found)
         IF (.NOT. ANY(self%name == found(i))) CALL add_name(report%unknown, TRIM(found(i)))
      END DO

      DO group = 1, self%n_groups
         n_found = 0
         text = ''
         DO i = 1, SIZE(self%name)
            IF (self%need(i) /= group) CYCLE
            IF (ANY(found == self%name(i))) n_found = n_found + 1
            IF (LEN(text) > 0) text = text//', '
            text = text//TRIM(self%name(i))
         END DO
         IF (n_found /= 1) CALL add_name(report%one_of, text)
      END DO

   END FUNCTION rules_compare

   !> summary: Whether the names that were found keep all rules.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   LOGICAL FUNCTION rules_matches(self, found) RESULT(is_match)
      CLASS(field_rules), INTENT(IN) :: self !! The rules.
      CHARACTER(LEN=*), INTENT(IN) :: found(:) !! Names in the file.

      TYPE(field_report) :: report

      report = self%compare(found)
      is_match = report%n_differences() == 0

   END FUNCTION rules_matches

   !> summary: Number of fields that were added more than once, also through `add_rules`. It must be 0.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE INTEGER(KIND=I_P) FUNCTION rules_n_repeated(self) RESULT(n)
      CLASS(field_rules), INTENT(IN) :: self !! The rules.

      INTEGER(KIND=I_P) :: i

      n = 0
      IF (.NOT. ALLOCATED(self%name)) RETURN
      DO i = 2, SIZE(self%name)
         IF (ANY(self%name(:i - 1) == self%name(i))) n = n + 1
      END DO

   END FUNCTION rules_n_repeated

   !> summary: Number of differences; 0 if all rules are kept.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE INTEGER(KIND=I_P) FUNCTION report_n_differences(self) RESULT(n)
      CLASS(field_report), INTENT(IN) :: self !! The report.

      n = SIZE(self%missing) + SIZE(self%unknown) + SIZE(self%one_of)

   END FUNCTION report_n_differences

   !> summary: Adds a name to a list.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE add_name(list, text)
      TYPE(field_name), ALLOCATABLE, INTENT(INOUT) :: list(:) !! The list.
      CHARACTER(LEN=*), INTENT(IN) :: text !! New name.

      TYPE(field_name), ALLOCATABLE :: longer(:) !! List with one more place.

      ALLOCATE (longer(SIZE(list) + 1))
      longer(:SIZE(list)) = list
      longer(SIZE(longer))%text = text
      CALL MOVE_ALLOC(longer, list)

   END SUBROUTINE add_name

END MODULE mod_field_rules
