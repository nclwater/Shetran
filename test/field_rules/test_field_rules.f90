!> Tests the completeness check, [[mod_field_rules]]. See `test/README.md`.
PROGRAM test_field_rules

   USE mod_parameters, ONLY: I_P
   USE mod_field_rules, ONLY: field_rules, field_report, field_name, LENGTH_FIELD
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CALL test_required_and_optional()
   CALL test_groups()
   CALL test_added_rules()
   CALL test_empty()
   CALL test_long_names()
   CALL test_repeated()
   CALL test_versions()
   CALL finish_tests()

CONTAINS

   !> The names of a list, separated by `|`.
   FUNCTION joined(list) RESULT(text)
      TYPE(field_name), INTENT(IN) :: list(:)
      CHARACTER(LEN=:), ALLOCATABLE :: text

      INTEGER(KIND=I_P) :: i

      text = ''
      DO i = 1, SIZE(list)
         text = text//list(i)%text//'|'
      END DO

   END FUNCTION joined

   !> Compares all three parts of a report.
   SUBROUTINE check_report(rules, found, missing, unknown, one_of, name)
      TYPE(field_rules), INTENT(IN) :: rules
      CHARACTER(LEN=*), INTENT(IN) :: found(:), missing, unknown, one_of, name

      TYPE(field_report) :: report

      report = rules%compare(found)
      CALL assert_true(joined(report%missing) == missing, name//': missing', joined(report%missing))
      CALL assert_true(joined(report%unknown) == unknown, name//': unknown', joined(report%unknown))
      CALL assert_true(joined(report%one_of) == one_of, name//': one of', joined(report%one_of))
      CALL assert_true(rules%matches(found) .EQV. (missing == '' .AND. unknown == '' .AND. one_of == ''), name//': matches')

   END SUBROUTINE check_report

   SUBROUTINE test_required_and_optional()
      TYPE(field_rules) :: rules

      CALL rules%add_required([CHARACTER(LEN=8) :: 'name', 'source'])
      CALL rules%add_optional(['type'])
      CALL check_report(rules, [CHARACTER(LEN=8) :: 'source', 'name'], '', '', '', 'all required')
      CALL check_report(rules, [CHARACTER(LEN=8) :: 'source', 'name', 'type'], '', '', '', 'with optional')
      CALL check_report(rules, ['type'], 'name|source|', '', '', 'both missing')
      CALL check_report(rules, [CHARACTER(LEN=8) :: 'name', 'surce', 'Name'], 'source|', 'surce|Name|', '', 'misspelt')

   END SUBROUTINE test_required_and_optional

   SUBROUTINE test_groups()
      TYPE(field_rules) :: rules

      CALL rules%add_one_of([CHARACTER(LEN=10) :: 'daily_at', 'interval_s'])
      CALL check_report(rules, ['daily_at'], '', '', '', 'first of a group')
      CALL check_report(rules, ['interval_s'], '', '', '', 'second of a group')
      CALL check_report(rules, ['x'], '', 'x|', 'daily_at, interval_s|', 'none of a group')
      CALL check_report(rules, [CHARACTER(LEN=10) :: 'interval_s', 'daily_at'], '', '', 'daily_at, interval_s|', 'two of a group')

   END SUBROUTINE test_groups

   !> The groups of two sets stay separate, and the added set does not change.
   SUBROUTINE test_added_rules()
      TYPE(field_rules) :: first, second

      CALL first%add_required(['r1'])
      CALL first%add_one_of(['a1', 'a2'])
      CALL second%add_one_of(['b1', 'b2'])
      CALL second%add_optional(['o2'])
      CALL first%add_rules(second)
      CALL check_report(first, ['r1', 'a1', 'b2'], '', '', '', 'one of each group')
      CALL check_report(first, ['r1', 'a1', 'a2', 'o2'], '', '', 'a1, a2|b1, b2|', 'two of one group, none of the other')
      CALL check_report(second, ['b1'], '', '', '', 'added set alone')
      CALL check_report(second, ['b1', 'r1'], '', 'r1|', '', 'added set did not change')

   END SUBROUTINE test_added_rules

   SUBROUTINE test_empty()
      TYPE(field_rules) :: rules, no_rules
      CHARACTER(LEN=4) :: none(0)

      CALL check_report(no_rules, none, '', '', '', 'no rules, no fields')
      CALL check_report(no_rules, ['name'], '', 'name|', '', 'no rules')
      CALL rules%add_required(['name'])
      CALL rules%add_rules(no_rules)
      CALL check_report(rules, none, 'name|', '', '', 'no fields')

   END SUBROUTINE test_empty

   !> Longest names of the rules, and longer ones in the file.
   SUBROUTINE test_long_names()
      TYPE(field_rules) :: rules
      CHARACTER(LEN=LENGTH_FIELD) :: longest

      longest = REPEAT('a', LENGTH_FIELD)
      CALL rules%add_required([longest])
      CALL check_report(rules, [longest], '', '', '', 'longest name')
      CALL check_report(rules, [longest//'b'], longest//'|', longest//'b|', '', 'too long in the file')

   END SUBROUTINE test_long_names

   SUBROUTINE test_repeated()
      TYPE(field_rules) :: first, second

      CALL first%add_required(['a', 'b'])
      CALL assert_equal_integer(first%n_repeated(), 0, 'nothing is repeated')
      CALL first%add_optional(['a'])
      CALL assert_equal_integer(first%n_repeated(), 1, 'repeated in the same set')
      CALL second%add_one_of(['b', 'c'])
      CALL second%add_rules(first)
      CALL assert_equal_integer(second%n_repeated(), 2, 'repeated through another set')

   END SUBROUTINE test_repeated

   !> The version of a file is the newest one whose rules match.
   SUBROUTINE test_versions()
      TYPE(field_rules) :: version(3)

      CALL version(1)%add_required(['name', 'link', 'face'])
      CALL version(2)%add_required([CHARACTER(LEN=6) :: 'name', 'source', 'target'])
      CALL version(3)%add_rules(version(2))
      CALL version(3)%add_required(['mode'])
      CALL assert_equal_integer(find_version(version, ['link', 'name', 'face']), 1, 'version 1')
      CALL assert_equal_integer(find_version(version, [CHARACTER(LEN=6) :: 'name', 'source', 'target']), 2, 'version 2')
      CALL assert_equal_integer(find_version(version, [CHARACTER(LEN=6) :: 'mode', 'name', 'source', 'target']), 3, 'version 3')
      CALL assert_equal_integer(find_version(version, ['name', 'mode']), 0, 'no version')

   END SUBROUTINE test_versions

   INTEGER(KIND=I_P) FUNCTION find_version(version, found) RESULT(number)
      TYPE(field_rules), INTENT(IN) :: version(:)
      CHARACTER(LEN=*), INTENT(IN) :: found(:)

      DO number = SIZE(version), 1, -1
         IF (version(number)%matches(found)) RETURN
      END DO

   END FUNCTION find_version

END PROGRAM test_field_rules
