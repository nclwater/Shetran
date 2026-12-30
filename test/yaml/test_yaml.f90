!> Tests the reader of YAML files, [[mod_yaml]]. See `test/README.md`.
!>
!> Arguments: the folder with the fixtures and the sample file, or `dump` and a file, which prints its tree.
PROGRAM test_yaml

   USE mod_parameters, ONLY: I_P, R8P
   USE mod_yaml, ONLY: parse, type_node, string_length, NODE_NULL, NODE_SCALAR, NODE_DICTIONARY, NODE_LIST
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CHARACTER(LEN=*), PARAMETER :: LF = NEW_LINE('A')
   CHARACTER(LEN=*), PARAMETER :: FN = 'yaml_test.yaml'
   CHARACTER(LEN=512) :: argument(2)
   CHARACTER(LEN=:), ALLOCATABLE :: text, errors
   TYPE(type_node) :: root

   CALL GET_COMMAND_ARGUMENT(1, argument(1))
   CALL GET_COMMAND_ARGUMENT(2, argument(2))

   IF (argument(1) == 'dump') THEN
      CALL read_yaml(TRIM(argument(2)), root, errors)
      text = ''
      CALL add_tree(root, 0, text)
      WRITE (*, '(A)', ADVANCE='NO') errors//text
   ELSE
      CALL test_trees()
      CALL test_valid()
      CALL test_invalid()
      CALL test_repeated()
      CALL test_values()
      CALL finish_tests()
   END IF

CONTAINS

   SUBROUTINE read_yaml(filename, node, error)
      CHARACTER(LEN=*), INTENT(IN) :: filename
      TYPE(type_node), INTENT(OUT) :: node
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(OUT) :: error

      INTEGER(KIND=I_P) :: unit, ios

      OPEN (NEWUNIT=unit, FILE=filename, STATUS='OLD', ACTION='READ', IOSTAT=ios)
      IF (ios /= 0) THEN
         error = filename//' cannot be opened'//LF
         RETURN
      END IF
      node = parse(filename, unit, error)
      CLOSE (unit)

   END SUBROUTINE read_yaml

   !> Reads a text as if it were a file. The end of the last line is not added.
   SUBROUTINE read_text(content, node, error)
      CHARACTER(LEN=*), INTENT(IN) :: content
      TYPE(type_node), INTENT(OUT) :: node
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(OUT) :: error

      INTEGER(KIND=I_P) :: unit

      OPEN (NEWUNIT=unit, FILE=FN, STATUS='REPLACE', ACCESS='STREAM', FORM='UNFORMATTED')
      WRITE (unit) content
      CLOSE (unit)
      CALL read_yaml(FN, node, error)

   END SUBROUTINE read_text

   !> Adds a node and everything below it, in the format of `make_fixtures.py`.
   RECURSIVE SUBROUTINE add_tree(node, level, tree)
      TYPE(type_node), INTENT(IN) :: node
      INTEGER(KIND=I_P), INTENT(IN) :: level
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(INOUT) :: tree

      CHARACTER(LEN=1), PARAMETER :: KINDS(0:3) = ['N', 'S', 'D', 'L']
      INTEGER(KIND=I_P) :: i

      tree = tree//REPEAT('  ', level)//KINDS(node%kind)
      IF (ALLOCATED(node%key)) tree = tree//' '//node%key
      IF (node%kind == NODE_SCALAR) tree = tree//' = '//node%string
      tree = tree//LF
      IF (.NOT. ALLOCATED(node%children)) RETURN
      DO i = 1, SIZE(node%children)
         CALL add_tree(node%children(i), level + 1, tree)
      END DO

   END SUBROUTINE add_tree

   !> The whole content of a file.
   FUNCTION file_content(filename) RESULT(content)
      CHARACTER(LEN=*), INTENT(IN) :: filename
      CHARACTER(LEN=:), ALLOCATABLE :: content

      INTEGER(KIND=I_P) :: unit, length, ios

      content = 'missing: '//filename
      OPEN (NEWUNIT=unit, FILE=filename, STATUS='OLD', ACTION='READ', ACCESS='STREAM', FORM='UNFORMATTED', IOSTAT=ios)
      IF (ios /= 0) RETURN
      INQUIRE (UNIT=unit, SIZE=length)
      DEALLOCATE (content)
      ALLOCATE (CHARACTER(LEN=length) :: content)
      READ (unit) content
      CLOSE (unit)

   END FUNCTION file_content

   !> The trees are those of PyYAML.
   SUBROUTINE test_trees()
      CHARACTER(LEN=*), PARAMETER :: NAMES(8) = [CHARACTER(LEN=10) :: 'crlf', 'flatlist', 'big_asy', 'big_sym', 'oneway', &
                                                 'doc1', 'edge_cases', 'no_end']
      INTEGER(KIND=I_P) :: i

      DO i = 1, SIZE(NAMES)
         CALL check_tree(TRIM(argument(1))//'/'//TRIM(NAMES(i))//'.yaml', TRIM(NAMES(i)))
      END DO
      CALL check_tree(TRIM(argument(2)), 'zq_sample')

   END SUBROUTINE test_trees

   SUBROUTINE check_tree(filename, name)
      CHARACTER(LEN=*), INTENT(IN) :: filename, name

      TYPE(type_node) :: node
      CHARACTER(LEN=:), ALLOCATABLE :: error, tree

      CALL read_yaml(filename, node, error)
      CALL assert_true(error == '', name//' has no errors', error)
      tree = ''
      CALL add_tree(node, 0, tree)
      CALL assert_true(tree == file_content(TRIM(argument(1))//'/'//name//'.tree'), name//' has the tree of PyYAML', tree)

   END SUBROUTINE check_tree

   SUBROUTINE accept(content, tree_expected, name)
      CHARACTER(LEN=*), INTENT(IN) :: content, tree_expected, name

      TYPE(type_node) :: node
      CHARACTER(LEN=:), ALLOCATABLE :: error, tree

      CALL read_text(content, node, error)
      CALL assert_true(error == '', name//': no errors', error)
      tree = ''
      CALL add_tree(node, 0, tree)
      CALL assert_true(tree == tree_expected, name//': tree', tree)

   END SUBROUTINE accept

   SUBROUTINE test_valid()
      CALL accept('only text'//LF, 'S = only text'//LF, 'a text alone')
      CALL accept('- a', 'L'//LF//'  S = a'//LF, 'list without end of the line')
      CALL accept('a:'//LF//'b: 1'//LF, 'D'//LF//'  N a'//LF//'  S b = 1'//LF, 'field without a value')
      CALL accept('  a: 1'//LF//'  b: 2'//LF, 'D'//LF//'  S a = 1'//LF//'  S b = 2'//LF, 'everything is indented')
      CALL accept('a: '//REPEAT('x', string_length - 3)//LF, 'D'//LF//'  S a = '//REPEAT('x', string_length - 3)//LF, &
                  'longest line')
      CALL accept('a: 1 #'//REPEAT('x', 2000)//LF, 'D'//LF//'  S a = 1'//LF, 'long comment')

   END SUBROUTINE test_valid

   SUBROUTINE refuse(content, message, name)
      CHARACTER(LEN=*), INTENT(IN) :: content, message, name

      TYPE(type_node) :: node
      CHARACTER(LEN=:), ALLOCATABLE :: error

      CALL read_text(content, node, error)
      CALL assert_true(INDEX(error, message) > 0, name, 'errors: '//error)

   END SUBROUTINE refuse

   SUBROUTINE test_invalid()
      TYPE(type_node) :: node
      CHARACTER(LEN=:), ALLOCATABLE :: error

      CALL refuse('', 'is empty', 'empty file')
      CALL refuse(LF//'  '//LF, 'is empty', 'only empty lines')
      CALL refuse('# a: 1'//LF//'  # b'//LF, 'is empty', 'only comments')
      CALL refuse('-'//LF, 'line 1: the entry of the list is empty', '- alone')
      CALL refuse('a:'//LF//'  -'//LF//'    b: 1'//LF, 'line 2: the entry of the list is empty', '- alone, content below')
      CALL refuse('a: '//REPEAT('x', 2000)//LF, 'line 1: the line has more than 1024 characters', 'long line')
      CALL refuse('a:'//ACHAR(9)//'1'//LF, 'line 1: a tab', 'tab after the colon')
      CALL refuse('a:'//LF//ACHAR(9)//'b: 1'//LF, 'line 2: a tab', 'tab as indentation')
      CALL refuse('a: "b"'//LF, 'line 1: quotes', 'double quotes')
      CALL refuse('a: ''b'''//LF, 'line 1: quotes', 'single quotes')
      CALL refuse('a: [1, 2]'//LF, 'line 1: the brackets', 'list in brackets')
      CALL refuse('a: {b: 1}'//LF, 'line 1: the brackets', 'block in brackets')
      CALL refuse('a: b: c'//LF, 'line 1: a second ": "', 'two colons')
      CALL refuse('a: &b 1'//LF, 'must not start with "&"', 'anchor')
      CALL refuse('a: |'//LF//'  text'//LF, 'must not start with "|"', 'text over several lines')
      CALL refuse('---'//LF//'a: 1'//LF, 'line 1', 'start of a document')
      CALL refuse('a: 1'//LF//'  b: 2'//LF, 'line 2: the line is too far to the right', 'indentation to the right')
      CALL refuse('a:'//LF//'    b: 1'//LF//'  c: 2'//LF, 'line 3: the line is too far to the left', 'indentation to the left')
      CALL refuse('  a: 1'//LF//'b: 2'//LF, 'line 2: the line is too far to the left', 'left of the first line')
      CALL refuse('a: 1'//LF//'b'//LF, 'line 2: a field ("name: value") is expected', 'no colon')
      CALL refuse('a: 1'//LF//'- b'//LF, 'line 2: an entry of a list', 'list in a block')
      CALL refuse('- a'//LF//'b: 1'//LF, 'line 2: ', 'block after a list')

      ! errors that do not affect the structure are collected
      CALL read_text('a: "1"'//LF//'b: [2]'//LF//'c: 1'//LF//'c: 2'//LF, node, error)
      CALL assert_true(INDEX(error, 'line 1') > 0 .AND. INDEX(error, 'line 2') > 0 .AND. INDEX(error, 'line 4') > 0, &
                       'three errors in one run', error)

   END SUBROUTINE test_invalid

   SUBROUTINE test_repeated()
      CALL refuse('a: 1'//LF//'b: 2'//LF//'a: 3'//LF, 'line 3: the field "a" is repeated, first in line 1', 'at the top')
      CALL refuse('b:'//LF//'  a: 1'//LF//'  a: 1'//LF, 'line 3: the field "a" is repeated, first in line 2', 'in a block')
      CALL refuse('- a: 1'//LF//'  a: 1'//LF, 'line 2: the field "a" is repeated, first in line 1', 'in an entry of a list')
      CALL refuse('- b:'//LF//'  - c: 1'//LF//'    d: 1'//LF//'    c: 1'//LF, &
                  'line 4: the field "c" is repeated, first in line 2', 'in a list in a list')
      CALL refuse('a:'//LF//'  b: 1'//LF//'a:'//LF//'  b: 1'//LF, 'line 3: the field "a" is repeated, first in line 1', 'a block')
      CALL accept('- a: 1'//LF//'- a: 1'//LF, 'L'//LF//'  D'//LF//'    S a = 1'//LF//'  D'//LF//'    S a = 1'//LF, &
                  'neighbouring entries')
      CALL accept('a:'//LF//'  a: 1'//LF//'b:'//LF//'  a: 1'//LF, 'D'//LF//'  D a'//LF//'    S a = 1'//LF//'  D b'//LF// &
                  '    S a = 1'//LF, 'different blocks')

   END SUBROUTINE test_repeated

   SUBROUTINE test_values()
      TYPE(type_node) :: node, child
      CHARACTER(LEN=:), ALLOCATABLE :: error, string
      CHARACTER(LEN=string_length), ALLOCATABLE :: names(:)
      REAL(KIND=R8P) :: value
      INTEGER(KIND=I_P) :: number
      LOGICAL :: is_valid

      CALL read_text('a: 1e-3'//LF//'b: 96,5'//LF//'c: 3x8'//LF//'d: 37 39'//LF//'e:'//LF//'f: 38'//LF//'g:'//LF//'  h: 1'//LF, &
                     node, error)
      CALL assert_true(error == '', 'values: no errors', error)
      value = node%get_real('a', is_valid)
      CALL assert_true(is_valid .AND. ABS(value - 0.001_R8P) < 1.0E-15_R8P, '1e-3')
      CALL check_not_real(node, 'b')
      CALL check_not_real(node, 'c')
      CALL check_not_real(node, 'd')
      CALL check_not_real(node, 'e')
      CALL check_not_real(node, 'g')
      CALL check_not_real(node, 'missing')
      number = node%get_integer('f', is_valid)
      CALL assert_true(is_valid .AND. number == 38, 'whole number')
      number = node%get_integer('a', is_valid)
      CALL assert_true(.NOT. is_valid .AND. number == 0, 'not a whole number')
      string = node%get_string('d', is_valid)
      CALL assert_true(is_valid .AND. string == '37 39', 'text')
      string = node%get_string('e', is_valid)
      CALL assert_true(.NOT. is_valid .AND. string == '', 'no value')

      names = node%field_names()
      CALL assert_equal_integer(SIZE(names), 7, 'number of fields')
      CALL assert_true(names(1) == 'a' .AND. names(7) == 'g', 'names')
      child = node%get('g')
      CALL assert_true(child%kind == NODE_DICTIONARY .AND. child%line == 7, 'block as a value, line of its name')
      names = child%field_names()
      CALL assert_equal_integer(SIZE(names), 1, 'number of fields of the block')
      child = node%get('a')
      names = child%field_names()
      CALL assert_equal_integer(SIZE(names), 0, 'a text has no fields')
      child = node%get('missing')
      CALL assert_equal_integer(child%kind, NODE_NULL, 'missing field')
      CALL read_text('- a: 1'//LF, node, error)
      CALL assert_equal_integer(node%kind, NODE_LIST, 'list')
      child = node%get('a')
      CALL assert_equal_integer(child%kind, NODE_NULL, 'a list has no fields')

   END SUBROUTINE test_values

   SUBROUTINE check_not_real(node, key)
      TYPE(type_node), INTENT(IN) :: node
      CHARACTER(LEN=*), INTENT(IN) :: key

      REAL(KIND=R8P) :: value
      LOGICAL :: is_valid

      value = node%get_real(key, is_valid)
      CALL assert_true(.NOT. is_valid .AND. ABS(value) <= 0.0_R8P, 'not a number: '//key)

   END SUBROUTINE check_not_real

END PROGRAM test_yaml
