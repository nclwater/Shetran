!> summary: Reads the connection file and all its tables, and collects every error.
!> author: Sven Berendsen, Southampton University
!>
!> The format is described in the user manual. The reading has four parts:
!>
!> 1. [[mod_yaml]] reads the file into a tree. After an error of the syntax, nothing else can be checked.
!> 2. `mode` and `type` decide which fields a connection needs. [[mod_field_rules]] compares them with those in the file.
!> 3. The values are read. A block with missing or unknown fields is left out here, all others are checked.
!> 4. Each table file is read and checked once, also if several states use it.
!>
!> The module knows nothing about the model. Element numbers, the beds and the time of the checks are left to
!> [[mod_zq_network]].
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-30 | SvB | - | Initial version. |
!> @endhistory
MODULE mod_zq_input

   USE mod_parameters, ONLY: I_P, R8P, LENGTH_LINE
   USE mod_field_rules, ONLY: field_rules, field_report
   USE mod_table2d, ONLY: table2d, ORDER_RISING
   USE mod_yaml, ONLY: parse, type_node, NODE_NULL, NODE_LIST, NODE_DICTIONARY
   USE mod_zq_gate, ONLY: zq_gate, zq_gate_state, zq_check, CHECK_LEVEL, CHECK_DISCHARGE
   USE mod_zq_connection, ONLY: zq_connection, MODE_SYMMETRIC, MODE_ASYMMETRIC, MODE_ONE_WAY, LENGTH_ZQ_NAME

   IMPLICIT NONE
   PRIVATE
   PUBLIC :: read_zq_input, zq_field_rules

   REAL(KIND=R8P), PARAMETER :: TRAVEL_MIN = 60.0_R8P !! Shortest permitted `full_travel_s` [s].
   REAL(KIND=R8P), PARAMETER :: RETURN_LEVEL = 0.001_R8P !! Default of `value` - `value_return` for a water level [m].
   REAL(KIND=R8P), PARAMETER :: RETURN_DISCHARGE = 1.0E-6_R8P !! The same for a discharge [m3/s].
   CHARACTER(LEN=*), PARAMETER :: BACKSLASH = ACHAR(92) !! Separator in paths, only on Windows.
   CHARACTER(LEN=*), PARAMETER :: DIRECTIONS(2) = ['forward', 'reverse'] !! Blocks of an asymmetric connection.

   !> A table file with its errors.
   TYPE, PUBLIC :: zq_table_file
      CHARACTER(LEN=:), ALLOCATABLE :: filename !! With the folder of the connection file.
      CHARACTER(LEN=:), ALLOCATABLE :: errors !! One line per error; empty if there is none.
      TYPE(table2d) :: table !! The table; not usable if there are errors.
   END TYPE zq_table_file

   !> A connection file while it is read.
   TYPE :: input_reader
      CHARACTER(LEN=:), ALLOCATABLE :: folder !! Folder of the file, with the separator at its end, or empty.
      CHARACTER(LEN=:), ALLOCATABLE :: errors !! One line per error.
      TYPE(zq_table_file), ALLOCATABLE :: tables(:) !! All table files so far.
   CONTAINS
      PROCEDURE :: complain => reader_complain !! Adds an error.
      PROCEDURE :: is_complete => reader_is_complete !! Compares the fields of a block with the rules.
      PROCEDURE :: get_text => reader_get_text !! Text of a field.
      PROCEDURE :: get_number => reader_get_number !! Number of a field.
      PROCEDURE :: get_whole => reader_get_whole !! Whole number of a field.
      PROCEDURE :: get_table => reader_get_table !! Table of a field.
      PROCEDURE :: read_connection => reader_read_connection !! An entry of the file.
      PROCEDURE :: read_gate => reader_read_gate !! An outlet with one or several states.
      PROCEDURE :: read_check => reader_read_check !! The block `check`.
      PROCEDURE :: read_states => reader_read_states !! The list `states`.
   END TYPE input_reader

CONTAINS

   !> summary: Reads a connection file. The connections are usable only if there are no errors at all.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE read_zq_input(filename, connections, tables, errors)
      CHARACTER(LEN=*), INTENT(IN) :: filename !! Name of the connection file.
      TYPE(zq_connection), ALLOCATABLE, INTENT(OUT) :: connections(:) !! One for each entry of the file.
      TYPE(zq_table_file), ALLOCATABLE, INTENT(OUT) :: tables(:) !! Each table file once, with its errors.
      CHARACTER(LEN=:), ALLOCATABLE, INTENT(OUT) :: errors !! Errors of the connection file, one line for each.

      TYPE(input_reader) :: reader
      TYPE(type_node) :: root
      INTEGER(KIND=I_P) :: i, j, unit, ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      ALLOCATE (connections(0), tables(0))
      emsg = ''
      OPEN (NEWUNIT=unit, FILE=filename, STATUS='OLD', ACTION='READ', IOSTAT=ios, IOMSG=emsg)
      IF (ios /= 0) THEN
         errors = 'the file cannot be opened: '//TRIM(emsg)//NEW_LINE('A')
         RETURN
      END IF
      root = parse(filename, unit, errors)
      CLOSE (unit)
      IF (LEN(errors) > 0) RETURN

      reader%folder = filename(:SCAN(filename, '/'//BACKSLASH, BACK=.TRUE.))
      reader%errors = ''
      ALLOCATE (reader%tables(0))
      IF (root%kind /= NODE_LIST) THEN
         CALL reader%complain(root%line, '', 'a list of connections is needed ("- name: ...")')
      ELSE
         DEALLOCATE (connections)
         ALLOCATE (connections(SIZE(root%children)))
         DO i = 1, SIZE(connections)
            CALL reader%read_connection(root%children(i), i, connections(i))
         END DO
         DO i = 2, SIZE(connections)
            IF (connections(i)%name == '') CYCLE
            DO j = 1, i - 1
               IF (connections(j)%name /= connections(i)%name) CYCLE
               CALL reader%complain(root%children(i)%line, TRIM(connections(i)%name), 'another connection has the same name')
               EXIT
            END DO
         END DO
      END IF
      errors = reader%errors
      CALL MOVE_ALLOC(reader%tables, tables)

   END SUBROUTINE read_zq_input

   !> summary: Rules for the fields of an entry of the file, or of the block of one direction.
   !>
   !> With `MODE_ASYMMETRIC`, the fields of an outlet are in the blocks `forward` and `reverse`.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   FUNCTION zq_field_rules(is_controlled, mode) RESULT(rules)
      LOGICAL, INTENT(IN) :: is_controlled !! `type: controlled`
      INTEGER(KIND=I_P), INTENT(IN), OPTIONAL :: mode !! `MODE_...` of an entry; missing for the block of one direction.
      TYPE(field_rules) :: rules

      IF (PRESENT(mode)) THEN
         CALL rules%add_required([CHARACTER(LEN=16) :: 'name', 'source', 'target', 'mode', 'replace_existing'])
         CALL rules%add_optional(['type'])
         IF (mode == MODE_ASYMMETRIC) THEN
            CALL rules%add_required(DIRECTIONS)
            RETURN
         END IF
      END IF
      IF (is_controlled) THEN
         CALL rules%add_required([CHARACTER(LEN=13) :: 'check', 'full_travel_s', 'opening_order', 'states'])
      ELSE
         CALL rules%add_required(['table'])
      END IF

   END FUNCTION zq_field_rules

   !> summary: Adds an error.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE reader_complain(self, line, place, text)
      CLASS(input_reader), INTENT(INOUT) :: self !! The file.
      INTEGER(KIND=I_P), INTENT(IN) :: line !! Line in the file.
      CHARACTER(LEN=*), INTENT(IN) :: place !! Connection and block, or empty.
      CHARACTER(LEN=*), INTENT(IN) :: text !! What is wrong.

      self%errors = self%errors//'line '//integer_text(line)//': '
      IF (LEN(place) > 0) self%errors = self%errors//place//': '
      self%errors = self%errors//text//NEW_LINE('A')

   END SUBROUTINE reader_complain

   !> summary: Whether a node is a block with the right fields. Otherwise, the errors are added.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   LOGICAL FUNCTION reader_is_complete(self, block, rules, place) RESULT(is_complete)
      CLASS(input_reader), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(IN) :: block !! The node.
      TYPE(field_rules), INTENT(IN) :: rules !! Rules for its fields.
      CHARACTER(LEN=*), INTENT(IN) :: place !! Connection and block.

      TYPE(field_report) :: report
      TYPE(type_node) :: field
      INTEGER(KIND=I_P) :: i

      is_complete = .FALSE.
      IF (block%kind /= NODE_DICTIONARY) THEN
         CALL self%complain(block%line, place, 'a block with fields is needed')
         RETURN
      END IF
      report = rules%compare(block%field_names())
      DO i = 1, SIZE(report%missing)
         CALL self%complain(block%line, place, 'the field '//report%missing(i)%text//' is missing')
      END DO
      DO i = 1, SIZE(report%unknown)
         field = block%get(report%unknown(i)%text)
         CALL self%complain(field%line, place, 'the field '//report%unknown(i)%text//' is unknown, or not permitted here')
      END DO
      DO i = 1, SIZE(report%one_of)
         CALL self%complain(block%line, place, 'exactly one of these fields is needed: '//report%one_of(i)%text)
      END DO
      is_complete = report%n_differences() == 0

   END FUNCTION reader_is_complete

   !> summary: Text of a field, or an empty text and an error.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   FUNCTION reader_get_text(self, block, field, place) RESULT(text)
      CLASS(input_reader), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(IN) :: block !! The block.
      CHARACTER(LEN=*), INTENT(IN) :: field !! Name of the field.
      CHARACTER(LEN=*), INTENT(IN) :: place !! Connection and block.
      CHARACTER(LEN=:), ALLOCATABLE :: text

      LOGICAL :: is_valid

      text = block%get_string(field, is_valid)
      IF (is_valid) RETURN
      IF (kind_of(block, field) == NODE_NULL) THEN
         CALL self%complain(line_of(block, field), place, field//' has no value')
      ELSE
         CALL self%complain(line_of(block, field), place, field//' must be a single value')
      END IF

   END FUNCTION reader_get_text

   !> summary: Number of a field, or 0 and an error.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE reader_get_number(self, block, field, place, value, is_valid)
      CLASS(input_reader), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(IN) :: block !! The block.
      CHARACTER(LEN=*), INTENT(IN) :: field !! Name of the field.
      CHARACTER(LEN=*), INTENT(IN) :: place !! Connection and block.
      REAL(KIND=R8P), INTENT(OUT) :: value !! The number.
      LOGICAL, INTENT(OUT) :: is_valid !! The field has a number.

      CHARACTER(LEN=:), ALLOCATABLE :: text

      value = block%get_real(field, is_valid)
      IF (is_valid) RETURN
      text = self%get_text(block, field, place)
      IF (LEN(text) > 0) CALL self%complain(line_of(block, field), place, field//' is not a number: '//text)

   END SUBROUTINE reader_get_number

   !> summary: Whole number above 0 of a field, or 0 and an error.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE reader_get_whole(self, block, field, place, value)
      CLASS(input_reader), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(IN) :: block !! The block.
      CHARACTER(LEN=*), INTENT(IN) :: field !! Name of the field.
      CHARACTER(LEN=*), INTENT(IN) :: place !! Connection and block.
      INTEGER(KIND=I_P), INTENT(OUT) :: value !! The number.

      CHARACTER(LEN=:), ALLOCATABLE :: text
      LOGICAL :: is_valid

      value = block%get_integer(field, is_valid)
      IF (is_valid .AND. value > 0) RETURN
      value = 0
      text = self%get_text(block, field, place)
      IF (LEN(text) > 0) CALL self%complain(line_of(block, field), place, field//' is not a whole number above 0: '//text)

   END SUBROUTINE reader_get_whole

   !> summary: Table of the field `table`. Its errors are kept with the file.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE reader_get_table(self, block, place, state)
      CLASS(input_reader), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(IN) :: block !! The block.
      CHARACTER(LEN=*), INTENT(IN) :: place !! Connection and block.
      TYPE(zq_gate_state), INTENT(INOUT) :: state !! State that gets the table and its file name.

      TYPE(zq_table_file) :: file
      TYPE(zq_table_file), ALLOCATABLE :: longer(:) !! List with one more place.
      CHARACTER(LEN=:), ALLOCATABLE :: text
      INTEGER(KIND=I_P) :: i

      text = self%get_text(block, 'table', place)
      IF (LEN(text) == 0) RETURN
      state%filename = full_name(self%folder, text)

      DO i = 1, SIZE(self%tables)
         IF (self%tables(i)%filename == state%filename) THEN
            state%table = self%tables(i)%table
            RETURN
         END IF
      END DO

      file%filename = state%filename
      CALL file%table%read(file%filename, file%errors)
      IF (LEN(file%errors) == 0) CALL file%table%check(ORDER_RISING, ORDER_RISING, file%errors)
      IF (LEN(file%errors) == 0) THEN
         IF (.NOT. file%table%starts_at_zero()) &
            file%errors = 'the first column must be 0, otherwise the discharge jumps at the first level'//NEW_LINE('A')
      END IF
      state%table = file%table

      ALLOCATE (longer(SIZE(self%tables) + 1))
      longer(:SIZE(self%tables)) = self%tables
      longer(SIZE(longer)) = file
      CALL MOVE_ALLOC(longer, self%tables)

   END SUBROUTINE reader_get_table

   !> summary: Reads an entry of the file.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE reader_read_connection(self, entry, number, connection)
      CLASS(input_reader), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(IN) :: entry !! The entry.
      INTEGER(KIND=I_P), INTENT(IN) :: number !! Number of the entry, for messages about one without a name.
      TYPE(zq_connection), INTENT(INOUT) :: connection !! Result; incomplete if there are errors.

      TYPE(type_node) :: side !! Block of one direction.
      CHARACTER(LEN=:), ALLOCATABLE :: place, text
      LOGICAL :: is_controlled, is_valid
      INTEGER(KIND=I_P) :: i

      place = 'connection '//integer_text(number)
      text = entry%get_string('name', is_valid)
      IF (LEN(text) > 0) THEN
         place = text
         connection%name = text
         IF (LEN(text) > LENGTH_ZQ_NAME) &
            CALL self%complain(line_of(entry, 'name'), place, 'name is longer than '//integer_text(LENGTH_ZQ_NAME)//' characters')
      END IF

      ! both decide which fields are needed; if one is missing, the comparison below reports it
      is_controlled = .FALSE.
      connection%mode = MODE_SYMMETRIC
      IF (has_field(entry, 'type')) THEN
         text = self%get_text(entry, 'type', place)
         SELECT CASE (text)
         CASE ('controlled')
            is_controlled = .TRUE.
         CASE ('uncontrolled')
         CASE DEFAULT
            IF (LEN(text) > 0) CALL self%complain(line_of(entry, 'type'), place, 'type must be uncontrolled or controlled')
            RETURN
         END SELECT
      END IF
      IF (has_field(entry, 'mode')) THEN
         text = self%get_text(entry, 'mode', place)
         SELECT CASE (text)
         CASE ('symmetric')
         CASE ('asymmetric')
            connection%mode = MODE_ASYMMETRIC
         CASE ('one_way')
            connection%mode = MODE_ONE_WAY
         CASE DEFAULT
            IF (LEN(text) > 0) CALL self%complain(line_of(entry, 'mode'), place, 'mode must be symmetric, asymmetric or one_way')
            RETURN
         END SELECT
      END IF
      IF (.NOT. self%is_complete(entry, zq_field_rules(is_controlled, connection%mode), place)) RETURN

      text = self%get_text(entry, 'name', place)
      CALL self%get_whole(entry, 'source', place, connection%source)
      CALL self%get_whole(entry, 'target', place, connection%target)
      text = self%get_text(entry, 'replace_existing', place)
      connection%replace_existing = text == 'true'
      IF (LEN(text) > 0 .AND. text /= 'true' .AND. text /= 'false') &
         CALL self%complain(line_of(entry, 'replace_existing'), place, 'replace_existing must be true or false')

      IF (connection%mode == MODE_ASYMMETRIC) THEN
         ALLOCATE (connection%gates(2))
         DO i = 1, 2
            side = entry%get(DIRECTIONS(i))
            IF (self%is_complete(side, zq_field_rules(is_controlled), place//', '//DIRECTIONS(i))) &
               CALL self%read_gate(side, place//', '//DIRECTIONS(i), is_controlled, connection%gates(i))
         END DO
      ELSE
         ALLOCATE (connection%gates(1))
         CALL self%read_gate(entry, place, is_controlled, connection%gates(1))
      END IF

   END SUBROUTINE reader_read_connection

   !> summary: Reads an outlet: one table, or a check and several states.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE reader_read_gate(self, block, place, is_controlled, gate)
      CLASS(input_reader), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(IN) :: block !! Complete block.
      CHARACTER(LEN=*), INTENT(IN) :: place !! Connection and block.
      LOGICAL, INTENT(IN) :: is_controlled !! With a check and several states.
      TYPE(zq_gate), INTENT(INOUT) :: gate !! Result.

      TYPE(zq_gate_state), ALLOCATABLE :: states(:)
      CHARACTER(LEN=:), ALLOCATABLE :: order
      REAL(KIND=R8P) :: travel
      LOGICAL :: is_valid

      IF (.NOT. is_controlled) THEN
         ALLOCATE (states(1))
         CALL self%get_table(block, place, states(1))
         CALL gate%set_states(states, 0.0_R8P)
         RETURN
      END IF

      CALL self%read_check(block%get('check'), place//', check', gate%check)
      CALL self%get_number(block, 'full_travel_s', place, travel, is_valid)
      IF (is_valid .AND. travel < TRAVEL_MIN) &
         CALL self%complain(line_of(block, 'full_travel_s'), place, 'full_travel_s must be at least 60')
      order = self%get_text(block, 'opening_order', place)
      IF (LEN(order) > 0 .AND. order /= 'increasing' .AND. order /= 'decreasing') &
         CALL self%complain(line_of(block, 'opening_order'), place, 'opening_order must be increasing or decreasing')
      CALL self%read_states(block%get('states'), place, order, gate%check%quantity, states)
      IF (SIZE(states) > 0) CALL gate%set_states(states, travel)

   END SUBROUTINE reader_read_gate

   !> summary: Reads the block `check`.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE reader_read_check(self, block, place, check)
      CLASS(input_reader), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(IN) :: block !! The block.
      CHARACTER(LEN=*), INTENT(IN) :: place !! Connection and block.
      TYPE(zq_check), INTENT(INOUT) :: check !! Result.

      INTEGER(KIND=I_P), PARAMETER :: DAY_S = 86400 !! A day [s].
      TYPE(field_rules) :: rules
      CHARACTER(LEN=:), ALLOCATABLE :: text

      CALL rules%add_required([CHARACTER(LEN=8) :: 'element', 'quantity'])
      CALL rules%add_one_of([CHARACTER(LEN=10) :: 'daily_at', 'interval_s'])
      IF (.NOT. self%is_complete(block, rules, place)) RETURN

      CALL self%get_whole(block, 'element', place, check%element)
      text = self%get_text(block, 'quantity', place)
      SELECT CASE (text)
      CASE ('water_level')
         check%quantity = CHECK_LEVEL
      CASE ('discharge')
         check%quantity = CHECK_DISCHARGE
      CASE DEFAULT
         IF (LEN(text) > 0) CALL self%complain(line_of(block, 'quantity'), place, 'quantity must be water_level or discharge')
      END SELECT

      IF (has_field(block, 'interval_s')) THEN
         CALL self%get_whole(block, 'interval_s', place, check%interval_s)
      ELSE
         check%interval_s = DAY_S
         text = self%get_text(block, 'daily_at', place)
         check%time_of_day_s = clock_seconds(text)
         IF (LEN(text) > 0 .AND. check%time_of_day_s < 0) CALL self%complain(line_of(block, 'daily_at'), place, &
                                                                       'daily_at must be a time from 00:00 to 23:59: '//text)
      END IF

   END SUBROUTINE reader_read_check

   !> summary: Reads the list `states` and checks the order of its values.
   !>
   !> The order is checked only if all states are valid, because a missing value would cause further messages.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE reader_read_states(self, list, place, order, quantity, states)
      CLASS(input_reader), INTENT(INOUT) :: self !! The file.
      TYPE(type_node), INTENT(IN) :: list !! The list.
      CHARACTER(LEN=*), INTENT(IN) :: place !! Connection and block.
      CHARACTER(LEN=*), INTENT(IN) :: order !! `opening_order`
      INTEGER(KIND=I_P), INTENT(IN) :: quantity !! `CHECK_...`, for the default of `value_return`.
      TYPE(zq_gate_state), ALLOCATABLE, INTENT(OUT) :: states(:) !! Result; empty if there is no list.

      TYPE(field_rules) :: rules
      REAL(KIND=R8P) :: direction !! 1 if the opening increases, otherwise -1.
      LOGICAL :: is_valid(3), are_valid
      CHARACTER(LEN=:), ALLOCATABLE :: here
      INTEGER(KIND=I_P) :: i

      ALLOCATE (states(0))
      IF (list%kind /= NODE_LIST) THEN
         CALL self%complain(list%line, place, 'states must be a list ("- opening: ...")')
         RETURN
      END IF
      IF (SIZE(list%children) < 2) CALL self%complain(list%line, place, 'at least two states are needed')
      DEALLOCATE (states)
      ALLOCATE (states(SIZE(list%children)))

      CALL rules%add_required([CHARACTER(LEN=7) :: 'opening', 'value', 'table'])
      are_valid = .TRUE.
      DO i = 1, SIZE(states)
         here = place//', state '//integer_text(i)
         IF (i == 2) CALL rules%add_optional(['value_return'])
         ASSOCIATE (block => list%children(i), state => states(i))
            IF (.NOT. self%is_complete(block, rules, here)) THEN
               are_valid = .FALSE.
               CYCLE
            END IF
            CALL self%get_number(block, 'opening', here, state%opening, is_valid(1))
            IF (state%opening < 0.0_R8P) CALL self%complain(line_of(block, 'opening'), here, 'opening must be at least 0')
            CALL self%get_number(block, 'value', here, state%value, is_valid(2))
            is_valid(3) = .TRUE.
            IF (has_field(block, 'value_return')) THEN
               CALL self%get_number(block, 'value_return', here, state%value_return, is_valid(3))
               IF (ALL(is_valid) .AND. state%value_return > state%value) &
                  CALL self%complain(line_of(block, 'value_return'), here, 'value_return is above value')
            ELSE
               state%value_return = state%value - MERGE(RETURN_DISCHARGE, RETURN_LEVEL, quantity == CHECK_DISCHARGE)
            END IF
            are_valid = are_valid .AND. ALL(is_valid)
            CALL self%get_table(block, here, state)
         END ASSOCIATE
      END DO
      IF (.NOT. are_valid) RETURN

      direction = MERGE(-1.0_R8P, 1.0_R8P, order == 'decreasing')
      DO i = 2, SIZE(states)
         here = place//', state '//integer_text(i)
         ASSOCIATE (block => list%children(i), state => states(i), before => states(i - 1))
            IF ((order == 'increasing' .OR. order == 'decreasing') .AND. direction*(state%opening - before%opening) <= 0.0_R8P) &
               CALL self%complain(line_of(block, 'opening'), here, 'opening is not strictly '//order//', see opening_order')
            IF (state%value <= before%value) THEN
               CALL self%complain(line_of(block, 'value'), here, 'value is not strictly increasing')
            ELSE IF (i > 2 .AND. state%value_return <= before%value_return) THEN
               CALL self%complain(line_of(block, 'value_return'), here, 'value_return is not strictly increasing')
            END IF
         END ASSOCIATE
      END DO

   END SUBROUTINE reader_read_states

   !> summary: Whether a block has a field, also one without a value.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   LOGICAL FUNCTION has_field(block, field)
      TYPE(type_node), INTENT(IN) :: block !! The block.
      CHARACTER(LEN=*), INTENT(IN) :: field !! Name of the field.

      has_field = ANY(block%field_names() == field)

   END FUNCTION has_field

   !> summary: Line of a field, or of its block if it is missing.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   INTEGER(KIND=I_P) FUNCTION line_of(block, field) RESULT(line)
      TYPE(type_node), INTENT(IN) :: block !! The block.
      CHARACTER(LEN=*), INTENT(IN) :: field !! Name of the field.

      TYPE(type_node) :: node

      node = block%get(field)
      line = MERGE(node%line, block%line, node%line > 0)

   END FUNCTION line_of

   !> summary: Kind of a field, `NODE_...`.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   INTEGER(KIND=I_P) FUNCTION kind_of(block, field) RESULT(kind_node)
      TYPE(type_node), INTENT(IN) :: block !! The block.
      CHARACTER(LEN=*), INTENT(IN) :: field !! Name of the field.

      TYPE(type_node) :: node

      node = block%get(field)
      kind_node = node%kind

   END FUNCTION kind_of

   !> summary: Name of a table file with the folder of the connection file. Absolute names do not change.
   !>
   !> `/` works on all systems, a backslash only on Windows.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE FUNCTION full_name(folder, filename) RESULT(name)
      CHARACTER(LEN=*), INTENT(IN) :: folder !! Folder with the separator at its end, or empty.
      CHARACTER(LEN=*), INTENT(IN) :: filename !! Name in the connection file.
      CHARACTER(LEN=:), ALLOCATABLE :: name

      INTEGER(KIND=I_P) :: i

      name = filename
      DO i = 1, LEN(name)
         IF (name(i:i) == BACKSLASH) name(i:i) = '/'
      END DO
      IF (INDEX(name, '/') /= 1 .AND. INDEX(name, ':') /= 2) name = folder//name

   END FUNCTION full_name

   !> summary: Seconds since midnight of a time `HH:MM`, or -1 if it is not valid.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE INTEGER(KIND=I_P) FUNCTION clock_seconds(text) RESULT(seconds)
      CHARACTER(LEN=*), INTENT(IN) :: text !! The time.

      INTEGER(KIND=I_P) :: hour, minute

      seconds = -1
      IF (LEN(text) /= 5) RETURN
      IF (text(3:3) /= ':' .OR. VERIFY(text(1:2)//text(4:5), '0123456789') /= 0) RETURN
      READ (text, '(I2,1X,I2)') hour, minute
      IF (hour < 24 .AND. minute < 60) seconds = 3600*hour + 60*minute

   END FUNCTION clock_seconds

   !> summary: Text for a whole number.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-30 | SvB | Initial version. |
   !> @endhistory
   PURE FUNCTION integer_text(number) RESULT(text)
      INTEGER(KIND=I_P), INTENT(IN) :: number !! The number.
      CHARACTER(LEN=:), ALLOCATABLE :: text

      CHARACTER(LEN=16) :: buffer

      WRITE (buffer, '(I0)') number
      text = TRIM(buffer)

   END FUNCTION integer_text

END MODULE mod_zq_input
