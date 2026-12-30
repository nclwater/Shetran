!> Tests the strict conversion of numbers, [[mod_strict_number]]. See `test/README.md`.
PROGRAM test_strict_number

   USE mod_parameters, ONLY: I_P, R8P
   USE mod_strict_number, ONLY: strict_real, strict_integer
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CALL check_real('37', 37.0_R8P)
   CALL check_real('  -96.5  ', -96.5_R8P)
   CALL check_real('+.5', 0.5_R8P)
   CALL check_real('5.', 5.0_R8P)
   CALL check_real('1e-3', 0.001_R8P)
   CALL check_real('1.5E+02', 150.0_R8P)
   CALL check_real('0', 0.0_R8P)

   CALL refuse_real('')
   CALL refuse_real('   ')
   CALL refuse_real('96,5')
   CALL refuse_real('3x8')
   CALL refuse_real('3*8')
   CALL refuse_real('37 39')
   CALL refuse_real('1-2') ! 0.01 with format *
   CALL refuse_real('1e')
   CALL refuse_real('1e+')
   CALL refuse_real('1e5.0')
   CALL refuse_real('1d3')
   CALL refuse_real('e5')
   CALL refuse_real('.')
   CALL refuse_real('-')
   CALL refuse_real('--1')
   CALL refuse_real('1.2.3')
   CALL refuse_real('/')
   CALL refuse_real('NaN')
   CALL refuse_real('Infinity')
   CALL refuse_real('1e999')
   CALL refuse_real('12:00')

   CALL check_integer('38', 38)
   CALL check_integer(' -7 ', -7)
   CALL check_integer('+1', 1)
   CALL refuse_integer('')
   CALL refuse_integer('38.0')
   CALL refuse_integer('1e3')
   CALL refuse_integer('3x8')
   CALL refuse_integer('37 39')
   CALL refuse_integer('+')
   CALL refuse_integer('99999999999')

   CALL finish_tests()

CONTAINS

   !> The text is the number `expected`.
   SUBROUTINE check_real(text, expected)
      CHARACTER(LEN=*), INTENT(IN) :: text
      REAL(KIND=R8P), INTENT(IN) :: expected

      REAL(KIND=R8P) :: value
      LOGICAL :: is_valid

      CALL strict_real(text, value, is_valid)
      CALL assert_true(is_valid .AND. ABS(value - expected) <= 0.0_R8P, 'real: "'//text//'"')

   END SUBROUTINE check_real

   !> The text is no number.
   SUBROUTINE refuse_real(text)
      CHARACTER(LEN=*), INTENT(IN) :: text

      REAL(KIND=R8P) :: value
      LOGICAL :: is_valid

      CALL strict_real(text, value, is_valid)
      CALL assert_true(.NOT. is_valid .AND. ABS(value) <= 0.0_R8P, 'not a real: "'//text//'"')

   END SUBROUTINE refuse_real

   !> The text is the whole number `expected`.
   SUBROUTINE check_integer(text, expected)
      CHARACTER(LEN=*), INTENT(IN) :: text
      INTEGER(KIND=I_P), INTENT(IN) :: expected

      INTEGER(KIND=I_P) :: value
      LOGICAL :: is_valid

      CALL strict_integer(text, value, is_valid)
      CALL assert_true(is_valid, 'valid integer: "'//text//'"')
      CALL assert_equal_integer(value, expected, 'integer: "'//text//'"')

   END SUBROUTINE check_integer

   !> The text is no whole number.
   SUBROUTINE refuse_integer(text)
      CHARACTER(LEN=*), INTENT(IN) :: text

      INTEGER(KIND=I_P) :: value
      LOGICAL :: is_valid

      CALL strict_integer(text, value, is_valid)
      CALL assert_true(.NOT. is_valid, 'not an integer: "'//text//'"')

   END SUBROUTINE refuse_integer

END PROGRAM test_strict_number
