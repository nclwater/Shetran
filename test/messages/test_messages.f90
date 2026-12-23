!> Tests that messages can be held, and then printed or dropped, in [[mod_error]]. The argument names
!> the case; `all` runs all cases that do not stop the program. See `test/README.md`.
PROGRAM test_messages

   USE MOD_PARAMETERS, ONLY: I_P, R8P
   USE SGLOBAL, ONLY: rootdir
   USE mod_error, ONLY: RAISE_ERROR, ERRLVL_fatal, ERRLVL_error, ERRLVL_warn, FID_logfile, &
                        err_hold_messages, err_print_held_messages, err_drop_held_messages
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CHARACTER(LEN=32) :: case_name

   rootdir = '.'
   CALL GET_COMMAND_ARGUMENT(1, case_name)
   OPEN (UNIT=FID_logfile, FILE='messages_'//TRIM(case_name)//'.log', STATUS='REPLACE')
   SELECT CASE (TRIM(case_name))
   CASE ('all')
      CALL test_print()
      CALL test_drop()
      CALL finish_tests()
   CASE ('counters')
      CALL stop_with_counters()
   CASE ('fatal')
      CALL stop_while_holding()
   CASE DEFAULT
      ERROR STOP 'unknown test case'
   END SELECT

CONTAINS

   !> Held messages are printed later, in their order and with their own time.
   SUBROUTINE test_print()
      INTEGER(KIND=I_P) :: i

      CALL err_hold_messages()
      DO i = 1, 40 ! more than fit at first
         CALL RAISE_ERROR(ERRLVL_warn, 1060, FID_logfile, i, 0, 'held', REAL(i, KIND=R8P))
      END DO
      CALL assert_equal_integer(count_lines('held'), 0, 'nothing is printed while messages are held')

      CALL err_print_held_messages()
      CALL assert_equal_integer(count_lines('held'), 40, 'all are printed')
      CALL assert_equal_integer(count_lines('WARNING 1060 at time =       40.00 hours, iel =   40'), 1, 'time and element')
      CALL assert_true(line_of('iel =    1') < line_of('iel =   40'), 'in their order')

      CALL err_print_held_messages()
      CALL assert_equal_integer(count_lines('held'), 40, 'printed only once')
      CALL RAISE_ERROR(ERRLVL_error, 1039, FID_logfile, 0, 0, 'direct', 1.0_R8P)
      CALL assert_equal_integer(count_lines('direct'), 1, 'later messages are printed at once')
   END SUBROUTINE test_print

   !> Dropped messages do not appear later.
   SUBROUTINE test_drop()
      CALL err_hold_messages()
      CALL RAISE_ERROR(ERRLVL_warn, 1024, FID_logfile, 1, 0, 'dropped', 1.0_R8P)
      CALL err_drop_held_messages()
      CALL err_hold_messages()
      CALL RAISE_ERROR(ERRLVL_warn, 1024, FID_logfile, 1, 0, 'kept', 1.0_R8P)
      CALL err_print_held_messages()
      CALL assert_equal_integer(count_lines('dropped'), 0, 'dropped')
      CALL assert_equal_integer(count_lines('kept'), 1, 'held after a drop')
   END SUBROUTINE test_drop

   !> The summary counts two messages 1024, not the three dropped ones.
   SUBROUTINE stop_with_counters()
      INTEGER :: i

      CALL err_hold_messages()
      DO i = 1, 3
         CALL RAISE_ERROR(ERRLVL_warn, 1024, FID_logfile, 1, 0, 'dropped', 1.0_R8P)
      END DO
      CALL err_drop_held_messages()
      CALL err_hold_messages()
      DO i = 1, 2
         CALL RAISE_ERROR(ERRLVL_warn, 1024, FID_logfile, 1, 0, 'printed', 1.0_R8P)
      END DO
      CALL err_print_held_messages()
      CALL RAISE_ERROR(ERRLVL_fatal, 1073, FID_logfile, 0, 0, 'end', 1.0_R8P)
   END SUBROUTINE stop_with_counters

   !> A fatal error prints the held message, so the summary counts it.
   SUBROUTINE stop_while_holding()
      CALL err_hold_messages()
      CALL RAISE_ERROR(ERRLVL_warn, 1030, FID_logfile, 1, 0, 'held', 1.0_R8P)
      CALL RAISE_ERROR(ERRLVL_fatal, 1073, FID_logfile, 0, 0, 'end', 1.0_R8P)
   END SUBROUTINE stop_while_holding

   !> Number of lines in the log that contain a text.
   INTEGER(KIND=I_P) FUNCTION count_lines(text) RESULT(n)
      CHARACTER(LEN=*), INTENT(IN) :: text
      INTEGER(KIND=I_P) :: first

      CALL search_log(text, n, first)
   END FUNCTION count_lines

   !> Number of the first line in the log that contains a text.
   INTEGER(KIND=I_P) FUNCTION line_of(text) RESULT(first)
      CHARACTER(LEN=*), INTENT(IN) :: text
      INTEGER(KIND=I_P) :: n

      CALL search_log(text, n, first)
   END FUNCTION line_of

   SUBROUTINE search_log(text, n, first)
      CHARACTER(LEN=*), INTENT(IN) :: text
      INTEGER(KIND=I_P), INTENT(OUT) :: n, first
      CHARACTER(LEN=200) :: line
      INTEGER :: ios, number

      n = 0
      first = 0
      number = 0
      REWIND (FID_logfile)
      DO
         READ (FID_logfile, '(A)', IOSTAT=ios) line
         IF (ios /= 0) EXIT
         number = number + 1
         IF (INDEX(line, text) == 0) CYCLE
         n = n + 1
         IF (n == 1) first = number
      END DO
      BACKSPACE (FID_logfile)
   END SUBROUTINE search_log

END PROGRAM test_messages
