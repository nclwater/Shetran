!> summary: Reads the part of YAML that is needed for input files: blocks, lists, texts and numbers without quotes.
!> author: Sven Berendsen, Southampton University
!>
!> The names and arguments of `parse` and of the `get_...` functions are those of the library
!> [fortran-yaml](https://github.com/BoldingBruggeman/fortran-yaml), so that a library can replace this module.
!>
!> | Permitted | Error |
!> |:----------|:------|
!> | `name: value`, `name:` with indented lines below | `a: b: c`; a line without a colon in a block |
!> | Lists with `- `, also at the indentation of their field | `[1, 2]`, `{a: 1}` |
!> | Texts and numbers without quotes | `"` and `'` |
!> | Indentation with blanks | Tabs |
!> | Comments: `#` at the start of a line or after a blank | A value that starts with one of the characters below |
!>
!> A value must not start with `&`, `*`, `!` (anchors and tags), `|`, `>` (texts over several lines), `%`, `@` or a
!> backtick. A file has only one document, without `---`.
!>
!> A field that occurs twice in the same block is an error; YAML does not permit it either, but many readers silently
!> use the last one. Numbers are strict, see [[mod_strict_number]].
!>
!> The tree has allocatable components only, so nothing has to be freed.
!>
!> `error` has one line per error. Errors that do not affect the structure are collected, so that one run shows
!> all of them. An error of the indentation ends the reading, because the meaning of the following lines is not known.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-30 | SvB | - | Initial version. |
!> @endhistory
MODULE mod_yaml

   USE mod_parameters, ONLY: I_P, R8P
   USE mod_strict_number, ONLY: strict_real, strict_integer

   IMPLICIT NONE
   PRIVATE
   PUBLIC :: parse

   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: string_length = 1024 !! Longest line, name or text.

   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: NODE_NULL = 0       !! The field is missing or has no value.
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: NODE_SCALAR = 1     !! A text or number.
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: NODE_DICTIONARY = 2 !! A block of fields.
   INTEGER(KIND=I_P), PARAMETER, PUBLIC :: NODE_LIST = 3       !! A list.

   !> A text, a block of fields, or a list, with everything below it.
   TYPE, PUBLIC :: type_node
      INTEGER(KIND=I_P) :: kind = NODE_NULL !! `NODE_...`
      INTEGER(KIND=I_P) :: line = 0 !! Line in the file, for messages.
      CHARACTER(LEN=:), ALLOCATABLE :: key !! Name, if it is a field of a block.
      CHARACTER(LEN=:), ALLOCATABLE :: string !! Text, if it is a scalar.
      TYPE(type_node), ALLOCATABLE :: children(:) !! Fields of a block, or entries of a list.
   CONTAINS
      PROCEDURE, PUBLIC :: get => node_get !! A field of any kind.
      PROCEDURE, PUBLIC :: get_string => node_get_string !! Text of a field.
      PROCEDURE, PUBLIC :: get_real => node_get_real !! Number of a field.
      PROCEDURE, PUBLIC :: get_integer => node_get_integer !! Whole number of a field.
      PROCEDURE, PUBLIC :: field_names => node_field_names !! Names of all fields of a block.
   END TYPE type_node

   !> Message for a line that is too far to the left.
   CHARACTER(LEN=*), PARAMETER :: TEXT_NO_FIT = 'the line is too far to the left, its indentation does not fit any line above'

   !> A line with content.
   TYPE :: text_line
      INTEGER(KIND=I_P) :: indent = 0 !! Number of blanks before the text.
      INTEGER(KIND=I_P) :: number = 0 !! Number in the file.
      CHARACTER(LEN=string_length) :: text = '' !! Text without indentation and comment.
   END TYPE text_line

   !> A file while it is read.
   TYPE :: parser
      TYPE(text_line), ALLOCATABLE :: lines(:) !! Lines with content.
      INTEGER(KIND=I_P) :: n_lines = 0 !! Number of lines with content.
      INTEGER(KIND=I_P) :: i = 1 !! Present line.
      CHARACTER(LEN=:), ALLOCATABLE :: error !! One line per error.
      LOGICAL :: is_broken = .FALSE. !! The structure is not known, so the rest cannot be read.
   CONTAINS
      PROCEDURE :: complain => parser_complain !! Adds an error.
      PROCEDURE :: add_line => parser_add_line !! Adds a line with content.
      PROCEDURE :: read_lines => parser_read_lines !! Reads the file.
      PROCEDURE :: read_node => parser_read_node !! Reads a node of any kind.
      PROCEDURE :: read_entries => parser_read_entries !! Reads a list or a block.
   END TYPE parser

CONTAINS

   !> summary: Reads an open file into a tree.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   FUNCTION parse(path, unit, error) RESULT(root)
      CHARACTER(LEN=*), INTENT(IN) :: path !! Name of the file, for messages.
      INTEGER(KIND=I_P), INTENT(IN) :: unit !! Unit of the file; it stays open.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(OUT) :: error !! One line per error; empty if there is none.
      TYPE(type_node) :: root

      TYPE(parser) :: file

      file%error = ''
      CALL file%read_lines(unit)
      IF (file%n_lines == 0) THEN
         IF (LEN(file%error) == 0) file%error = path//' is empty'//NEW_LINE('A')
      ELSE
         CALL file%read_node(root)
         ! the reading ends early only at a line that is further to the left than the first one, or has another kind
         IF (.NOT. file%is_broken .AND. file%i <= file%n_lines) &
            CALL file%complain(file%i, TEXT_NO_FIT)
      END IF
      error = file%error

   END FUNCTION parse

   !> summary: Adds an error of a line.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE parser_complain(self, i, text, can_continue)
      CLASS(parser), INTENT(INOUT) :: self !! The file.
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Index in `lines`.
      CHARACTER(LEN=*), INTENT(IN) :: text !! What is wrong.
      LOGICAL, INTENT(IN), OPTIONAL :: can_continue !! The structure is still known. Default: `.FALSE.`

      self%error = self%error//'line '//number_text(self%lines(i)%number)//': '//text//NEW_LINE('A')
      IF (PRESENT(can_continue)) THEN
         IF (can_continue) RETURN
      END IF
      self%is_broken = .TRUE.

   END SUBROUTINE parser_complain

   !> summary: Adds a line with content.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE parser_add_line(self, line)
      CLASS(parser), INTENT(INOUT) :: self !! The file.
      TYPE(text_line), INTENT(IN) :: line !! New line.

      INTEGER(KIND=I_P), PARAMETER :: CAPACITY_START = 128 !! First size of the list.
      TYPE(text_line), ALLOCATABLE :: larger(:) !! List with twice the size.

      IF (.NOT. ALLOCATED(self%lines)) ALLOCATE (self%lines(CAPACITY_START))
      IF (self%n_lines == SIZE(self%lines)) THEN
         ALLOCATE (larger(2*self%n_lines))
         larger(:self%n_lines) = self%lines
         CALL MOVE_ALLOC(larger, self%lines)
      END IF
      self%n_lines = self%n_lines + 1
      self%lines(self%n_lines) = line

   END SUBROUTINE parser_add_line

   !> summary: Reads all lines without comments and empty lines, and finds everything that is not supported.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE parser_read_lines(self, unit)
      CLASS(parser), INTENT(INOUT) :: self !! The file.
      INTEGER(KIND=I_P), INTENT(IN) :: unit !! Unit of the file.

      CHARACTER(LEN=string_length + 2) :: text !! With space for one character too many and the end of a line from Windows.
      INTEGER(KIND=I_P) :: ios, number, i, n
      LOGICAL :: is_long

      number = 0
      DO
         text = ''
         READ (unit, '(A)', IOSTAT=ios) text
         IF (IS_IOSTAT_END(ios) .AND. LEN_TRIM(text) == 0) EXIT ! otherwise the last line has no end
         IF (ios > 0) EXIT
         number = number + 1

         n = LEN_TRIM(text)
         IF (n > 0) THEN
            IF (text(n:n) == ACHAR(13)) text(n:n) = ' '
         END IF
         is_long = LEN_TRIM(text) > string_length ! a comment may also be cut, which does not matter
         i = INDEX(' '//text, ' #')
         IF (i > 0) THEN
            text(i:) = ''
            is_long = .FALSE.
         END IF
         IF (LEN_TRIM(text) > 0) THEN
            i = VERIFY(text, ' ')
            CALL self%add_line(text_line(i - 1, number, text(i:)))
            n = self%n_lines
            IF (is_long) CALL self%complain(n, 'the line has more than '//number_text(string_length)//' characters', &
                                            can_continue=.TRUE.)
            IF (INDEX(text, ACHAR(9)) > 0) CALL self%complain(n, 'a tab is not permitted, only blanks', can_continue=.TRUE.)
            IF (SCAN(text, '"''') > 0) CALL self%complain(n, 'quotes are not permitted', can_continue=.TRUE.)
            IF (SCAN(text, '[]{}') > 0) CALL self%complain(n, 'the brackets [ ] { } are not permitted', can_continue=.TRUE.)
         END IF
         IF (ios /= 0) EXIT
      END DO

   END SUBROUTINE parser_read_lines

   !> summary: Reads the node that starts in the present line.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   RECURSIVE SUBROUTINE parser_read_node(self, node)
      CLASS(parser), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(INOUT) :: node !! Result; its `key` does not change.

      ASSOCIATE (text => self%lines(self%i)%text)
         IF (is_item(text)) THEN
            node%kind = NODE_LIST
         ELSE IF (find_colon(text) > 0) THEN
            node%kind = NODE_DICTIONARY
         ELSE
            node%kind = NODE_SCALAR
         END IF
      END ASSOCIATE

      node%line = self%lines(self%i)%number
      IF (node%kind == NODE_SCALAR) THEN
         node%string = TRIM(self%lines(self%i)%text)
         CALL check_scalar(self, self%i, node%string)
         self%i = self%i + 1
      ELSE
         CALL self%read_entries(node)
      END IF

   END SUBROUTINE parser_read_node

   !> summary: Reads the entries of a list or the fields of a block: all lines with the same indentation.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   RECURSIVE SUBROUTINE parser_read_entries(self, node)
      CLASS(parser), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(INOUT) :: node !! The list or block.

      TYPE(type_node), ALLOCATABLE :: longer(:) !! List with one more place.
      INTEGER(KIND=I_P) :: indent !! Indentation of the entries.
      INTEGER(KIND=I_P) :: n !! Number of entries.

      ALLOCATE (node%children(0))
      indent = self%lines(self%i)%indent
      DO
         n = SIZE(node%children)
         ALLOCATE (longer(n + 1))
         longer(:n) = node%children
         CALL MOVE_ALLOC(longer, node%children)

         IF (node%kind == NODE_LIST) THEN
            CALL read_item(self, node%children(n + 1), indent)
         ELSE
            CALL read_field(self, node%children, indent)
         END IF

         IF (self%is_broken .OR. self%i > self%n_lines) RETURN
         ASSOCIATE (line => self%lines(self%i))
            IF (line%indent > indent) THEN
               ! after a value over several lines, the line is to the left of that value
               IF (ALLOCATED(node%children(n + 1)%children)) THEN
                  CALL self%complain(self%i, TEXT_NO_FIT)
               ELSE
                  CALL self%complain(self%i, 'the line is too far to the right')
               END IF
            END IF
            IF (line%indent /= indent) RETURN
            IF (node%kind == NODE_LIST .AND. .NOT. is_item(line%text)) RETURN ! next field after a list without indentation
            IF (node%kind == NODE_DICTIONARY .AND. is_item(line%text)) THEN
               CALL self%complain(self%i, 'an entry of a list ("- ") between the fields of a block')
               RETURN
            END IF
         END ASSOCIATE
      END DO

   END SUBROUTINE parser_read_entries

   !> summary: Reads one entry of a list. What follows `- ` is a node of its own, further to the right.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   RECURSIVE SUBROUTINE read_item(self, entry, indent)
      CLASS(parser), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(INOUT) :: entry !! Result.
      INTEGER(KIND=I_P), INTENT(IN) :: indent !! Indentation of the list.

      INTEGER(KIND=I_P) :: k

      entry%line = self%lines(self%i)%number
      ASSOCIATE (line => self%lines(self%i))
         k = VERIFY(line%text(2:), ' ')
         IF (k == 0) THEN
            CALL self%complain(self%i, 'the entry of the list is empty; its first field must follow "- " in the same line')
            RETURN
         END IF
         line%text = line%text(k + 1:)
         line%indent = indent + k
      END ASSOCIATE
      CALL self%read_node(entry)

   END SUBROUTINE read_item

   !> summary: Reads one field of a block into the last place of a list.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   RECURSIVE SUBROUTINE read_field(self, fields, indent)
      CLASS(parser), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(INOUT) :: fields(:) !! Fields of the block; the last one is the result.
      INTEGER(KIND=I_P), INTENT(IN) :: indent !! Indentation of the block.

      INTEGER(KIND=I_P) :: k, n
      INTEGER(KIND=I_P) :: line_field !! Line of the name; the value may begin in the next one.

      n = SIZE(fields)
      line_field = self%lines(self%i)%number
      ASSOCIATE (field => fields(n), text => self%lines(self%i)%text)
         field%line = line_field
         k = find_colon(text)
         IF (k < 2) THEN
            CALL self%complain(self%i, 'a field ("name: value") is expected')
            RETURN
         END IF
         field%key = TRIM(text(:k - 1))
         field%string = TRIM(ADJUSTL(text(k + 1:)))
      END ASSOCIATE

      IF (LEN(fields(n)%string) > 0) THEN
         fields(n)%kind = NODE_SCALAR
         IF (find_colon(fields(n)%string) > 0) THEN
            CALL self%complain(self%i, 'a second ": " in the value of "'//fields(n)%key//'"', can_continue=.TRUE.)
         ELSE
            CALL check_scalar(self, self%i, fields(n)%string)
         END IF
      END IF
      DO k = 1, n - 1
         IF (fields(k)%key == fields(n)%key) THEN
            CALL self%complain(self%i, 'the field "'//fields(n)%key//'" is repeated, first in line '// &
                               number_text(fields(k)%line), can_continue=.TRUE.)
            EXIT
         END IF
      END DO

      self%i = self%i + 1
      IF (fields(n)%kind /= NODE_NULL .OR. self%i > self%n_lines) RETURN

      ! the value begins in the next line; a list may have the indentation of its field
      k = self%lines(self%i)%indent
      IF (k > indent .OR. (k == indent .AND. is_item(self%lines(self%i)%text))) THEN
         CALL self%read_node(fields(n))
         fields(n)%line = line_field
      END IF

   END SUBROUTINE read_field

   !> summary: Finds YAML at the start of a text that this module does not support.
   !>
   !> Without this check, the text would be used as it is.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE check_scalar(self, i, text)
      CLASS(parser), INTENT(INOUT) :: self !! The file.
      INTEGER(KIND=I_P), INTENT(IN) :: i !! Index in `lines`.
      CHARACTER(LEN=*), INTENT(IN) :: text !! A text that is not empty.

      IF (SCAN(text(1:1), '&*!|>%@`') == 1) &
         CALL self%complain(i, 'a text must not start with "'//text(1:1)//'"', can_continue=.TRUE.)
      IF (text == '---' .OR. text == '...') &
         CALL self%complain(i, 'only one document without "---" is permitted', can_continue=.TRUE.)

   END SUBROUTINE check_scalar

   !> summary: Whether a line is an entry of a list.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE LOGICAL FUNCTION is_item(text)
      CHARACTER(LEN=*), INTENT(IN) :: text !! Text without indentation, at least two characters.

      is_item = text(1:2) == '- '

   END FUNCTION is_item

   !> summary: Position of the colon after the name of a field, or 0. The text `12:00` has none.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE INTEGER(KIND=I_P) FUNCTION find_colon(text) RESULT(position)
      CHARACTER(LEN=*), INTENT(IN) :: text !! Text without indentation.

      position = INDEX(text//' ', ': ')

   END FUNCTION find_colon

   !> summary: Text for a whole number.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE FUNCTION number_text(number) RESULT(text)
      INTEGER(KIND=I_P), INTENT(IN) :: number !! The number.
      CHARACTER(LEN=:), ALLOCATABLE :: text

      CHARACTER(LEN=16) :: buffer

      WRITE (buffer, '(I0)') number
      text = TRIM(buffer)

   END FUNCTION number_text

   !> summary: A field of any kind. If it is missing, the result has the kind `NODE_NULL`.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   RECURSIVE FUNCTION node_get(self, key) RESULT(node)
      CLASS(type_node), INTENT(IN) :: self !! A block of fields.
      CHARACTER(LEN=*), INTENT(IN) :: key !! Name of the field.
      TYPE(type_node) :: node

      INTEGER(KIND=I_P) :: i

      IF (self%kind /= NODE_DICTIONARY) RETURN
      DO i = 1, SIZE(self%children)
         IF (self%children(i)%key == key) THEN
            node = self%children(i)
            RETURN
         END IF
      END DO

   END FUNCTION node_get

   !> summary: Text of a field.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   FUNCTION node_get_string(self, key, is_valid) RESULT(value)
      CLASS(type_node), INTENT(IN) :: self !! A block of fields.
      CHARACTER(LEN=*), INTENT(IN) :: key !! Name of the field.
      LOGICAL, INTENT(OUT) :: is_valid !! The field has a text.
      CHARACTER(LEN=:), ALLOCATABLE :: value

      TYPE(type_node) :: node

      node = self%get(key)
      is_valid = node%kind == NODE_SCALAR
      value = ''
      IF (is_valid) value = node%string

   END FUNCTION node_get_string

   !> summary: Number of a field.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   REAL(KIND=R8P) FUNCTION node_get_real(self, key, is_valid) RESULT(value)
      CLASS(type_node), INTENT(IN) :: self !! A block of fields.
      CHARACTER(LEN=*), INTENT(IN) :: key !! Name of the field.
      LOGICAL, INTENT(OUT) :: is_valid !! The field has a number; otherwise the result is 0.

      CALL strict_real(self%get_string(key, is_valid), value, is_valid)

   END FUNCTION node_get_real

   !> summary: Whole number of a field.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   INTEGER(KIND=I_P) FUNCTION node_get_integer(self, key, is_valid) RESULT(value)
      CLASS(type_node), INTENT(IN) :: self !! A block of fields.
      CHARACTER(LEN=*), INTENT(IN) :: key !! Name of the field.
      LOGICAL, INTENT(OUT) :: is_valid !! The field has a whole number; otherwise the result is 0.

      CALL strict_integer(self%get_string(key, is_valid), value, is_valid)

   END FUNCTION node_get_integer

   !> summary: Names of all fields of a block, padded with blanks.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   FUNCTION node_field_names(self) RESULT(names)
      CLASS(type_node), INTENT(IN) :: self !! A block of fields; otherwise the result is empty.
      CHARACTER(LEN=string_length), ALLOCATABLE :: names(:)

      INTEGER(KIND=I_P) :: i

      IF (self%kind /= NODE_DICTIONARY) THEN
         ALLOCATE (names(0))
         RETURN
      END IF
      ALLOCATE (names(SIZE(self%children)))
      DO i = 1, SIZE(names)
         names(i) = self%children(i)%key
      END DO

   END FUNCTION node_field_names

END MODULE mod_yaml
