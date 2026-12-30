!> summary: Converts text to a number, and refuses everything that is not exactly one number.
!> author: Sven Berendsen, Southampton University
!>
!> Reading with format `*` accepts much more: `96,5` gives 96, `3*2` gives 2, `1-2` gives 0.01, and `/` leaves the
!> value unchanged without an error. For input files that are written by hand, these are mistakes.
!>
!> | Text | Result |
!> |:-----|:-------|
!> | `37`, `-2`, `+5` | Integer or real |
!> | `96.5`, `.5`, `5.`, `1e-3`, `1.5E+02` | Real only |
!> | empty, `96,5`, `3x8`, `37 39`, `1e`, `1d3`, `NaN` | Not valid |
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-30 | SvB | - | Initial version. |
!> @endhistory
MODULE mod_strict_number

   USE mod_parameters, ONLY: I_P, R8P

   IMPLICIT NONE
   PRIVATE
   PUBLIC :: strict_real, strict_integer

   CHARACTER(LEN=*), PARAMETER :: DIGITS_ONLY = '0123456789'

CONTAINS

   !> summary: Converts a text to a real number. A number that is too large is not valid.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE strict_real(text, value, is_valid)
      CHARACTER(LEN=*), INTENT(IN) :: text !! Blanks at the start and the end do not matter.
      REAL(KIND=R8P), INTENT(OUT) :: value !! 0 if the text is not valid.
      LOGICAL, INTENT(OUT) :: is_valid !! The text is one number.

      INTEGER(KIND=I_P) :: first, last, pos, n_digits, ios

      value = 0.0_R8P
      first = VERIFY(text, ' ')
      last = LEN_TRIM(text)
      is_valid = first > 0
      IF (.NOT. is_valid) RETURN

      pos = first
      CALL skip_sign(text(:last), pos)
      n_digits = pos
      CALL skip_digits(text(:last), pos)
      n_digits = pos - n_digits
      IF (pos <= last) THEN
         IF (text(pos:pos) == '.') THEN
            pos = pos + 1
            n_digits = n_digits - pos
            CALL skip_digits(text(:last), pos)
            n_digits = n_digits + pos
         END IF
      END IF
      is_valid = n_digits > 0
      IF (is_valid .AND. pos <= last) THEN
         is_valid = SCAN(text(pos:pos), 'eE') == 1
         pos = pos + 1
         CALL skip_sign(text(:last), pos)
         n_digits = pos
         CALL skip_digits(text(:last), pos)
         is_valid = is_valid .AND. pos > n_digits .AND. pos > last
      END IF
      IF (.NOT. is_valid) RETURN

      READ (text(first:last), *, IOSTAT=ios) value
      is_valid = ios == 0 .AND. ABS(value) <= HUGE(value)
      IF (.NOT. is_valid) value = 0.0_R8P

   END SUBROUTINE strict_real

   !> summary: Converts a text to a whole number. A number that is too large is not valid.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE strict_integer(text, value, is_valid)
      CHARACTER(LEN=*), INTENT(IN) :: text !! Blanks at the start and the end do not matter.
      INTEGER(KIND=I_P), INTENT(OUT) :: value !! 0 if the text is not valid.
      LOGICAL, INTENT(OUT) :: is_valid !! The text is one whole number.

      INTEGER(KIND=I_P) :: first, last, pos, first_digit, ios

      value = 0_I_P
      first = VERIFY(text, ' ')
      last = LEN_TRIM(text)
      is_valid = first > 0
      IF (.NOT. is_valid) RETURN

      pos = first
      CALL skip_sign(text(:last), pos)
      first_digit = pos
      CALL skip_digits(text(:last), pos)
      is_valid = pos > first_digit .AND. pos > last
      IF (.NOT. is_valid) RETURN

      READ (text(first:last), *, IOSTAT=ios) value
      is_valid = ios == 0
      IF (.NOT. is_valid) value = 0_I_P

   END SUBROUTINE strict_integer

   !> summary: Moves the position behind a sign, if there is one.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE skip_sign(text, pos)
      CHARACTER(LEN=*), INTENT(IN) :: text !! Text without blanks at its end.
      INTEGER(KIND=I_P), INTENT(INOUT) :: pos !! Position in the text.

      IF (pos > LEN(text)) RETURN
      IF (SCAN(text(pos:pos), '+-') == 1) pos = pos + 1

   END SUBROUTINE skip_sign

   !> summary: Moves the position behind all digits.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE skip_digits(text, pos)
      CHARACTER(LEN=*), INTENT(IN) :: text !! Text without blanks at its end.
      INTEGER(KIND=I_P), INTENT(INOUT) :: pos !! Position in the text.

      INTEGER(KIND=I_P) :: n !! Number of digits.

      IF (pos > LEN(text)) RETURN
      n = VERIFY(text(pos:), DIGITS_ONLY) - 1
      IF (n < 0) n = LEN(text) - pos + 1
      pos = pos + n

   END SUBROUTINE skip_digits

END MODULE mod_strict_number
