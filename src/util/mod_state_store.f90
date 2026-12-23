!> summary: Writes the state of the model to a hotstart file or to memory, and reads it again.
!> author: Sven Berendsen, Southampton University
!>
!> A [[mod_state_store(module):state_store(type)]] is either writing one dump or reading one.
!> Each module of the model lists its state once, in calls of `item`, and the store does
!> what its current action asks for. Writing and reading can therefore not differ:
!>
!> ```fortran
!> SUBROUTINE vss_state(store)
!>    CLASS(state_store), INTENT(INOUT) :: store
!>    CALL store%item('vss/psi', VSPSI(:, 1:total_no_elements))
!> END SUBROUTINE vss_state
!> ```
!>
!> | Operation | Result |
!> |:----------|:-------|
!> | `start_write`, `finish_write` | Begin and end of a dump |
!> | `scan` | Lists the dumps of a file in `dumps` |
!> | `start_read`, `finish_read` | Selects a dump of that list; end of reading |
!> | `item` | Writes (saves) or reads (restores) a variable: integer, logical or real, scalar to rank 3 |
!> | `start_save`, `finish_save` | Begin and end of a copy in memory, which replaces the last one |
!> | `start_restore`, `finish_restore` | Reading of the copy in memory |
!> | `has_item` | The selected dump contains an item |
!> | `is_reading` | For statements that belong to one direction only |
!>
!> **Format.** Text, with these lines in a dump:
!>
!> ```text
!>  time=  5.0475000000000000E+002  1.0000000000000000E+000  45 version= 4
!> item vss/psi real 45 1250
!>  1.2816000000000001E-001 3*2.5000000000000000E-001 1200*0.0
!> end_dump
!> ```
!>
!> * The first line has the time, the length of the last step and the number of cells in a
!>   column. The first four fields are those of the format before version 2, which has
!>   `cstore=` as the fifth one. Both formats can be in one file.
!> * An item has a name, a type and its shape, followed by the values in array element
!>   order. Repeated values are written as `n*value`.
!> * Reals have 17 significant digits, so that they are read back without a change.
!> * `end_dump` marks a complete dump. A dump without it is not complete, for example
!>   after a crash.
!>
!> **Reading.** Items are found by name; their order does not matter. An item that the dump
!> does not contain keeps its value, and `missing` lists its name. An item with another type
!> or shape stops the run with error 1080.
!>
!> **Memory.** The copy in memory is used to undo a time step. It holds only the values, in the
!> order of the calls of `item`, so the same list has to be used for saving and restoring. A
!> different number of values stops the run with error 1071.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-12-23 | SvB | - | Initial version. |
!> | 2026-12-23 | SvB | - | Copy of the state in memory, to undo a time step. |
!> @endhistory
MODULE mod_state_store

   USE MOD_PARAMETERS, ONLY: I_P, I8P, R8P, LENGTH_LINE
   USE mod_error, ONLY: RAISE_ERROR, ERRLVL_fatal, FID_logfile, errstat_alloc, errstat_read, errstat_rewind, errstat_write

   IMPLICIT NONE
   PRIVATE

   PUBLIC :: state_store, dump_info
   PUBLIC :: STORE_VERSION, STORE_VERSION_OLD

   INTEGER(KIND=I_P), PARAMETER :: STORE_VERSION = 4 !! Version of the dumps that this module writes.
   INTEGER(KIND=I_P), PARAMETER :: STORE_VERSION_OLD = 1 !! Dumps without named items, written before version 2.

   INTEGER(KIND=I8P), PARAMETER :: MINUS_ZERO = IBSET(0_I8P, 63) !! Bits of −0.0, which ifx writes without the sign.

   ! what `item` does
   INTEGER(KIND=I_P), PARAMETER :: ACTION_NONE = 0
   INTEGER(KIND=I_P), PARAMETER :: ACTION_WRITE = 1
   INTEGER(KIND=I_P), PARAMETER :: ACTION_READ = 2
   INTEGER(KIND=I_P), PARAMETER :: ACTION_SAVE = 3
   INTEGER(KIND=I_P), PARAMETER :: ACTION_RESTORE = 4

   INTEGER(KIND=I_P), PARAMETER :: LENGTH_NAME = 64 !! Longest name of an item.
   INTEGER(KIND=I_P), PARAMETER :: LENGTH_OUTPUT = 120 !! Longest line with values.
   INTEGER(KIND=I_P), PARAMETER :: CAPACITY_START = 1024 !! First size of the memory, in values of each type.
   CHARACTER(LEN=*), PARAMETER :: LOCATION = 'mod_state_store' !! For messages.

   !> A dump in a hotstart file.
   TYPE :: dump_info
      REAL(KIND=R8P) :: time = 0.0_R8P !! Simulation time [h].
      REAL(KIND=R8P) :: step = 0.0_R8P !! Length of the last step [h].
      INTEGER(KIND=I_P) :: n_cells = 0 !! Number of cells in a column.
      INTEGER(KIND=I_P) :: version = 0 !! Format of the dump; `STORE_VERSION_OLD` for the one without items.
      LOGICAL :: is_complete = .FALSE. !! `end_dump` was found. Not known in the old format, where it is `.TRUE.`.
      INTEGER(KIND=I8P) :: position = 0 !! Position of its first line in the file.
      INTEGER(KIND=I_P) :: last_line = 0 !! Number of its last line in the file.
   END TYPE dump_info

   !> An item in the selected dump.
   TYPE :: item_info
      CHARACTER(LEN=LENGTH_NAME) :: name = ''
      CHARACTER(LEN=8) :: type_name = '' !! `integer`, `logical` or `real`.
      INTEGER(KIND=I_P) :: rank = 0
      INTEGER(KIND=I_P) :: extent(3) = 1
      INTEGER(KIND=I8P) :: position = 0 !! Position of the line with the first value.
   END TYPE item_info

   TYPE :: state_store
      TYPE(dump_info), ALLOCATABLE :: dumps(:) !! Dumps in the file, from `scan`.
      CHARACTER(LEN=:), ALLOCATABLE :: missing !! Names of the items that were not found, separated by commas.
      INTEGER(KIND=I_P), PRIVATE :: action = ACTION_NONE
      INTEGER(KIND=I_P), PRIVATE :: unit = 0
      REAL(KIND=R8P), PRIVATE :: time = 0.0_R8P !! Simulation time of the dump [h], for messages.
      TYPE(item_info), ALLOCATABLE, PRIVATE :: items(:) !! Items in the selected dump.
      INTEGER(KIND=I_P), PRIVATE :: i_last = 0 !! Item found last; the next one usually follows it.
      ! copy in memory: values of each type, number used so far, and number at the end of `save`
      INTEGER(KIND=I_P), ALLOCATABLE, PRIVATE :: memory_integer(:)
      LOGICAL, ALLOCATABLE, PRIVATE :: memory_logical(:)
      REAL(KIND=R8P), ALLOCATABLE, PRIVATE :: memory_real(:)
      INTEGER(KIND=I_P), PRIVATE :: n_integer = 0, n_logical = 0, n_real = 0
      INTEGER(KIND=I_P), PRIVATE :: n_saved_integer = 0, n_saved_logical = 0, n_saved_real = 0
   CONTAINS
      PROCEDURE :: start_write
      PROCEDURE :: finish_write
      PROCEDURE :: scan
      PROCEDURE :: start_read
      PROCEDURE :: finish_read
      PROCEDURE :: start_save
      PROCEDURE :: finish_save
      PROCEDURE :: start_restore
      PROCEDURE :: finish_restore
      PROCEDURE :: is_reading
      PROCEDURE :: has_item
      GENERIC :: item => item_integer_0, item_integer_1, item_integer_2, item_integer_3, &
         item_logical_0, item_logical_1, item_logical_2, item_logical_3, &
         item_real_0, item_real_1, item_real_2, item_real_3
      PROCEDURE, PRIVATE :: item_integer_0, item_integer_1, item_integer_2, item_integer_3
      PROCEDURE, PRIVATE :: item_logical_0, item_logical_1, item_logical_2, item_logical_3
      PROCEDURE, PRIVATE :: item_real_0, item_real_1, item_real_2, item_real_3
      PROCEDURE, PRIVATE :: transfer_integer
      PROCEDURE, PRIVATE :: transfer_logical
      PROCEDURE, PRIVATE :: transfer_real
      PROCEDURE, PRIVATE :: write_item_header
      PROCEDURE, PRIVATE :: find_item
   END TYPE state_store

   !> Collects values in lines and writes them; equal ones that follow each other become `n*value`.
   TYPE :: value_writer
      INTEGER(KIND=I_P) :: unit = 0
      CHARACTER(LEN=LENGTH_OUTPUT) :: line = ''
      INTEGER(KIND=I_P) :: length = 0 !! Used characters of `line`.
      INTEGER(KIND=I_P) :: ios = 0 !! First status that is not 0.
      CHARACTER(LEN=LENGTH_LINE) :: emsg = ''
   CONTAINS
      PROCEDURE :: add => writer_add
      PROCEDURE :: flush => writer_flush
   END TYPE value_writer

CONTAINS

   ! ==================================================================
   ! Dumps
   ! ==================================================================

   !> Begins a dump at the current position of the file.
   SUBROUTINE start_write(self, unit, time, step, n_cells)
      CLASS(state_store), INTENT(INOUT) :: self
      INTEGER(KIND=I_P), INTENT(IN) :: unit !! Unit of the file, open for formatted sequential output.
      REAL(KIND=R8P), INTENT(IN) :: time !! Simulation time [h].
      REAL(KIND=R8P), INTENT(IN) :: step !! Length of the last step [h].
      INTEGER(KIND=I_P), INTENT(IN) :: n_cells !! Number of cells in a column.

      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      self%action = ACTION_WRITE
      self%unit = unit
      self%time = time
      WRITE (unit, '(A,2(1X,ES24.16E3),1X,I0,A,I0)', IOSTAT=ios, IOMSG=emsg) &
         ' time=', time, step, n_cells, ' version= ', STORE_VERSION
      CALL errstat_write(ios, LOCATION//':start_write (hotstart file)', emsg, sim_time=self%time)

   END SUBROUTINE start_write

   !> Ends the dump.
   SUBROUTINE finish_write(self)
      CLASS(state_store), INTENT(INOUT) :: self

      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      WRITE (self%unit, '(A)', IOSTAT=ios, IOMSG=emsg) 'end_dump'
      CALL errstat_write(ios, LOCATION//':finish_write (hotstart file)', emsg, sim_time=self%time)
      FLUSH (self%unit, IOSTAT=ios, IOMSG=emsg)
      CALL errstat_write(ios, LOCATION//':finish_write (hotstart file)', emsg, sim_time=self%time)
      self%action = ACTION_NONE

   END SUBROUTINE finish_write

   !> Lists the dumps of a file, in the order of the file.
   SUBROUTINE scan(self, unit)
      CLASS(state_store), INTENT(INOUT) :: self
      INTEGER(KIND=I_P), INTENT(IN) :: unit !! Unit of the file, open for formatted stream input.

      TYPE(dump_info), ALLOCATABLE :: found(:) !! Buffer that grows.
      TYPE(dump_info), ALLOCATABLE :: larger(:)
      CHARACTER(LEN=LENGTH_LINE) :: line
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I8P) :: position
      INTEGER(KIND=I_P) :: ios
      INTEGER(KIND=I_P) :: n
      INTEGER(KIND=I_P) :: n_lines

      self%unit = unit
      ALLOCATE (found(16), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, 'found', LOCATION//':scan', emsg, sim_time=self%time)
      n = 0
      n_lines = 0
      REWIND (unit, IOSTAT=ios, IOMSG=emsg)
      CALL errstat_rewind(ios, fid=unit, iomsg=emsg, sim_time=self%time)

      DO
         INQUIRE (UNIT=unit, POS=position)
         READ (unit, '(A)', IOSTAT=ios, IOMSG=emsg) line
         IF (IS_IOSTAT_END(ios)) EXIT
         CALL errstat_read(ios, LOCATION//':scan (hotstart file)', emsg, linenumber=n_lines + 1, sim_time=self%time)
         n_lines = n_lines + 1

         line = ADJUSTL(line)
         IF (line(1:5) == 'time=') THEN
            IF (n == SIZE(found)) THEN
               ALLOCATE (larger(2*n), STAT=ios, ERRMSG=emsg)
               CALL errstat_alloc(ios, 'larger', LOCATION//':scan', emsg, sim_time=self%time)
               larger(1:n) = found
               CALL MOVE_ALLOC(larger, found)
            END IF
            n = n + 1
            found(n) = read_dump_header(line)
            found(n)%position = position
         ELSE IF (n > 0) THEN
            IF (line == 'end_dump') found(n)%is_complete = .TRUE.
         END IF
         IF (n > 0) found(n)%last_line = n_lines
      END DO

      self%dumps = found(1:n)

   END SUBROUTINE scan

   !> Header of a dump. A line that cannot be read gives version 0.
   FUNCTION read_dump_header(line) RESULT(dump)
      CHARACTER(LEN=*), INTENT(IN) :: line
      TYPE(dump_info) :: dump

      CHARACTER(LEN=16) :: word(2)
      INTEGER(KIND=I_P) :: ios
      TYPE(dump_info) :: header

      READ (line, *, IOSTAT=ios) word(1), header%time, header%step, header%n_cells, word(2)
      IF (ios /= 0) RETURN
      IF (word(2) == 'cstore=') THEN
         dump = header
         dump%version = STORE_VERSION_OLD
         dump%is_complete = .TRUE.
      ELSE IF (word(2) == 'version=') THEN
         READ (line, *, IOSTAT=ios) word(1), header%time, header%step, header%n_cells, word(2), header%version
         IF (ios == 0) dump = header
      END IF

   END FUNCTION read_dump_header

   !> Selects a dump of the list `dumps` and finds its items.
   SUBROUTINE start_read(self, i_dump)
      CLASS(state_store), INTENT(INOUT) :: self
      INTEGER(KIND=I_P), INTENT(IN) :: i_dump !! Number of the dump.

      TYPE(item_info), ALLOCATABLE :: found(:) !! Buffer that grows.
      TYPE(item_info), ALLOCATABLE :: larger(:)
      CHARACTER(LEN=LENGTH_LINE) :: line
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I_P) :: ios
      INTEGER(KIND=I_P) :: n

      self%time = self%dumps(i_dump)%time
      ALLOCATE (found(128), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, 'found', LOCATION//':start_read', emsg, sim_time=self%time)
      n = 0

      READ (self%unit, '(A)', POS=self%dumps(i_dump)%position, IOSTAT=ios, IOMSG=emsg) line
      DO WHILE (ios == 0)
         READ (self%unit, '(A)', IOSTAT=ios, IOMSG=emsg) line
         IF (line == 'end_dump') EXIT
         IF (line(1:5) /= 'item ' .OR. ios /= 0) CYCLE
         IF (n == SIZE(found)) THEN
            ALLOCATE (larger(2*n), STAT=ios, ERRMSG=emsg)
            CALL errstat_alloc(ios, 'larger', LOCATION//':start_read', emsg, sim_time=self%time)
            larger(1:n) = found
            CALL MOVE_ALLOC(larger, found)
         END IF
         n = n + 1
         found(n) = read_item_header(line)
         INQUIRE (UNIT=self%unit, POS=found(n)%position)
      END DO
      CALL errstat_read(ios, LOCATION//':start_read (hotstart file)', emsg, sim_time=self%time)

      self%items = found(1:n)
      self%i_last = 0
      self%missing = ''
      self%action = ACTION_READ

   END SUBROUTINE start_read

   !> Header of an item. A line that cannot be read gives an empty name.
   FUNCTION read_item_header(line) RESULT(item)
      CHARACTER(LEN=*), INTENT(IN) :: line
      TYPE(item_info) :: item

      INTEGER(KIND=I_P) :: ios
      INTEGER(KIND=I_P) :: length
      INTEGER(KIND=I_P) :: r
      CHARACTER(LEN=LENGTH_LINE) :: rest
      TYPE(item_info) :: header

      ! list-directed input would end at the `/` in the name
      rest = ADJUSTL(line(LEN('item ') + 1:))
      length = INDEX(rest, ' ') - 1
      header%name = rest(1:length)
      rest = rest(length + 1:)

      ! the number of extents is the rank
      DO r = 3, 0, -1
         READ (rest, *, IOSTAT=ios) header%type_name, header%extent(1:r)
         IF (ios == 0) THEN
            header%rank = r
            item = header
            RETURN
         END IF
         header%extent = 1
      END DO

   END FUNCTION read_item_header

   !> Ends the reading of the selected dump.
   SUBROUTINE finish_read(self)
      CLASS(state_store), INTENT(INOUT) :: self

      self%action = ACTION_NONE

   END SUBROUTINE finish_read

   !> Begins a copy in memory; the last one is lost.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE start_save(self, time)
      CLASS(state_store), INTENT(INOUT) :: self
      REAL(KIND=R8P), INTENT(IN) :: time !! Simulation time [h], for messages.

      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      IF (.NOT. ALLOCATED(self%memory_real)) THEN
         ALLOCATE (self%memory_integer(CAPACITY_START), self%memory_logical(CAPACITY_START), &
                   self%memory_real(CAPACITY_START), STAT=ios, ERRMSG=emsg)
         CALL errstat_alloc(ios, 'memory', LOCATION//':start_save', emsg, sim_time=time)
      END IF
      self%action = ACTION_SAVE
      self%time = time
      self%n_integer = 0
      self%n_logical = 0
      self%n_real = 0

   END SUBROUTINE start_save

   !> Ends the copy in memory.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE finish_save(self)
      CLASS(state_store), INTENT(INOUT) :: self

      self%n_saved_integer = self%n_integer
      self%n_saved_logical = self%n_logical
      self%n_saved_real = self%n_real
      self%action = ACTION_NONE

   END SUBROUTINE finish_save

   !> Begins to read the copy in memory. It can be read more than once.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   PURE SUBROUTINE start_restore(self)
      CLASS(state_store), INTENT(INOUT) :: self

      self%action = ACTION_RESTORE
      self%n_integer = 0
      self%n_logical = 0
      self%n_real = 0

   END SUBROUTINE start_restore

   !> Ends the reading of the copy in memory, which must have been read completely.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE finish_restore(self)
      CLASS(state_store), INTENT(INOUT) :: self

      IF (self%n_integer /= self%n_saved_integer .OR. self%n_logical /= self%n_saved_logical .OR. &
          self%n_real /= self%n_saved_real) CALL raise_other_list('(end of the list)', self%time)
      self%action = ACTION_NONE

   END SUBROUTINE finish_restore

   !> `item` reads, from a dump or from memory.
   PURE LOGICAL FUNCTION is_reading(self)
      CLASS(state_store), INTENT(IN) :: self

      is_reading = self%action == ACTION_READ .OR. self%action == ACTION_RESTORE

   END FUNCTION is_reading

   !> The selected dump contains an item.
   PURE LOGICAL FUNCTION has_item(self, name)
      CLASS(state_store), INTENT(IN) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name

      has_item = .FALSE.
      IF (ALLOCATED(self%items)) has_item = ANY(self%items%name == name)

   END FUNCTION has_item

   ! ==================================================================
   ! Items: one routine per type for the values, and one per rank that passes them on
   ! ==================================================================

   !> Writes or reads the values of an integer item.
   SUBROUTINE transfer_integer(self, name, rank, extent, n, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      INTEGER(KIND=I_P), INTENT(IN) :: rank
      INTEGER(KIND=I_P), INTENT(IN) :: extent(3) !! Shape, filled with 1.
      INTEGER(KIND=I_P), INTENT(IN) :: n !! Number of values.
      INTEGER(KIND=I_P), INTENT(INOUT) :: values(n)

      CHARACTER(LEN=16) :: text
      INTEGER(KIND=I_P) :: i, i_end
      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I8P) :: position
      TYPE(value_writer) :: writer

      SELECT CASE (self%action)
      CASE (ACTION_WRITE)
         CALL self%write_item_header(name, 'integer', extent(1:rank))
         writer%unit = self%unit
         i = 1
         DO WHILE (i <= n)
            i_end = i
            DO WHILE (i_end < n)
               IF (values(i_end + 1) /= values(i)) EXIT
               i_end = i_end + 1
            END DO
            WRITE (text, '(I0)') values(i)
            CALL writer%add(TRIM(text), i_end - i + 1)
            i = i_end + 1
         END DO
         CALL writer%flush()
         CALL errstat_write(writer%ios, LOCATION//' (hotstart file, item '//name//')', writer%emsg, sim_time=self%time)
      CASE (ACTION_READ)
         CALL self%find_item(name, 'integer', extent(1:rank), position)
         IF (position == 0 .OR. n == 0) RETURN
         READ (self%unit, *, POS=position, IOSTAT=ios, IOMSG=emsg) values
         IF (ios /= 0) CALL raise_damaged_item(name, emsg, self%time)
      CASE (ACTION_SAVE)
         IF (self%n_integer + n > SIZE(self%memory_integer)) CALL grow_integer(self%memory_integer, self%n_integer + n, self%time)
         self%memory_integer(self%n_integer + 1:self%n_integer + n) = values
         self%n_integer = self%n_integer + n
      CASE (ACTION_RESTORE)
         IF (self%n_integer + n > self%n_saved_integer) CALL raise_other_list(name, self%time)
         values = self%memory_integer(self%n_integer + 1:self%n_integer + n)
         self%n_integer = self%n_integer + n
      END SELECT

   END SUBROUTINE transfer_integer

   !> Writes or reads the values of a logical item.
   SUBROUTINE transfer_logical(self, name, rank, extent, n, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      INTEGER(KIND=I_P), INTENT(IN) :: rank
      INTEGER(KIND=I_P), INTENT(IN) :: extent(3) !! Shape, filled with 1.
      INTEGER(KIND=I_P), INTENT(IN) :: n !! Number of values.
      LOGICAL, INTENT(INOUT) :: values(n)

      INTEGER(KIND=I_P) :: i, i_end
      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I8P) :: position
      TYPE(value_writer) :: writer

      SELECT CASE (self%action)
      CASE (ACTION_WRITE)
         CALL self%write_item_header(name, 'logical', extent(1:rank))
         writer%unit = self%unit
         i = 1
         DO WHILE (i <= n)
            i_end = i
            DO WHILE (i_end < n)
               IF (values(i_end + 1) .NEQV. values(i)) EXIT
               i_end = i_end + 1
            END DO
            CALL writer%add(MERGE('T', 'F', values(i)), i_end - i + 1)
            i = i_end + 1
         END DO
         CALL writer%flush()
         CALL errstat_write(writer%ios, LOCATION//' (hotstart file, item '//name//')', writer%emsg, sim_time=self%time)
      CASE (ACTION_READ)
         CALL self%find_item(name, 'logical', extent(1:rank), position)
         IF (position == 0 .OR. n == 0) RETURN
         READ (self%unit, *, POS=position, IOSTAT=ios, IOMSG=emsg) values
         IF (ios /= 0) CALL raise_damaged_item(name, emsg, self%time)
      CASE (ACTION_SAVE)
         IF (self%n_logical + n > SIZE(self%memory_logical)) CALL grow_logical(self%memory_logical, self%n_logical + n, self%time)
         self%memory_logical(self%n_logical + 1:self%n_logical + n) = values
         self%n_logical = self%n_logical + n
      CASE (ACTION_RESTORE)
         IF (self%n_logical + n > self%n_saved_logical) CALL raise_other_list(name, self%time)
         values = self%memory_logical(self%n_logical + 1:self%n_logical + n)
         self%n_logical = self%n_logical + n
      END SELECT

   END SUBROUTINE transfer_logical

   !> Writes or reads the values of a real item.
   !>
   !> Values are compared bit by bit, so that −0 stays −0.
   SUBROUTINE transfer_real(self, name, rank, extent, n, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      INTEGER(KIND=I_P), INTENT(IN) :: rank
      INTEGER(KIND=I_P), INTENT(IN) :: extent(3) !! Shape, filled with 1.
      INTEGER(KIND=I_P), INTENT(IN) :: n !! Number of values.
      REAL(KIND=R8P), INTENT(INOUT) :: values(n)

      CHARACTER(LEN=24) :: text
      INTEGER(KIND=I_P) :: i, i_end
      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg
      INTEGER(KIND=I8P) :: bits !! Bit pattern of a value; 0 for +0.
      INTEGER(KIND=I8P) :: position
      TYPE(value_writer) :: writer

      SELECT CASE (self%action)
      CASE (ACTION_WRITE)
         CALL self%write_item_header(name, 'real', extent(1:rank))
         writer%unit = self%unit
         i = 1
         DO WHILE (i <= n)
            bits = TRANSFER(values(i), bits)
            i_end = i
            DO WHILE (i_end < n)
               IF (TRANSFER(values(i_end + 1), bits) /= bits) EXIT
               i_end = i_end + 1
            END DO
            IF (bits == 0_I8P) THEN
               text = '0.0'
            ELSE IF (bits == MINUS_ZERO) THEN
               text = '-0.0'
            ELSE
               WRITE (text, '(ES24.16E3)') values(i)
            END IF
            CALL writer%add(TRIM(ADJUSTL(text)), i_end - i + 1)
            i = i_end + 1
         END DO
         CALL writer%flush()
         CALL errstat_write(writer%ios, LOCATION//' (hotstart file, item '//name//')', writer%emsg, sim_time=self%time)
      CASE (ACTION_READ)
         CALL self%find_item(name, 'real', extent(1:rank), position)
         IF (position == 0 .OR. n == 0) RETURN
         READ (self%unit, *, POS=position, IOSTAT=ios, IOMSG=emsg) values
         IF (ios /= 0) CALL raise_damaged_item(name, emsg, self%time)
      CASE (ACTION_SAVE)
         IF (self%n_real + n > SIZE(self%memory_real)) CALL grow_real(self%memory_real, self%n_real + n, self%time)
         self%memory_real(self%n_real + 1:self%n_real + n) = values
         self%n_real = self%n_real + n
      CASE (ACTION_RESTORE)
         IF (self%n_real + n > self%n_saved_real) CALL raise_other_list(name, self%time)
         values = self%memory_real(self%n_real + 1:self%n_real + n)
         self%n_real = self%n_real + n
      END SELECT

   END SUBROUTINE transfer_real

   !> Writes the line with name, type and shape of an item.
   SUBROUTINE write_item_header(self, name, type_name, extent)
      CLASS(state_store), INTENT(IN) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name
      CHARACTER(LEN=*), INTENT(IN) :: type_name
      INTEGER(KIND=I_P), INTENT(IN) :: extent(:)

      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      WRITE (self%unit, '(4A,*(1X,I0))', IOSTAT=ios, IOMSG=emsg) 'item ', name, ' ', type_name, extent
      CALL errstat_write(ios, LOCATION//' (hotstart file, item '//name//')', emsg, sim_time=self%time)

   END SUBROUTINE write_item_header

   !> Position of the values of an item; 0 and an entry in `missing` if the dump does not contain it.
   SUBROUTINE find_item(self, name, type_name, extent, position)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name
      CHARACTER(LEN=*), INTENT(IN) :: type_name
      INTEGER(KIND=I_P), INTENT(IN) :: extent(:)
      INTEGER(KIND=I8P), INTENT(OUT) :: position

      INTEGER(KIND=I_P) :: i, k
      CHARACTER(LEN=2*LENGTH_LINE) :: message
      LOGICAL :: is_same

      position = 0
      i = 0
      DO k = 1, SIZE(self%items)
         i = MODULO(self%i_last + k - 1, SIZE(self%items)) + 1
         IF (self%items(i)%name == name) EXIT
         i = 0
      END DO

      IF (i == 0) THEN
         IF (LEN(self%missing) > 0) self%missing = self%missing//', '
         self%missing = self%missing//name
         RETURN
      END IF
      self%i_last = i

      ASSOCIATE (found => self%items(i))
         is_same = found%type_name == type_name .AND. found%rank == SIZE(extent)
         IF (is_same) is_same = ALL(found%extent(1:found%rank) == extent)
         IF (.NOT. is_same) THEN
            WRITE (message, '(4A,*(1X,I0))') 'The hotstart file does not fit this model. Item ', name, ' has type and shape ', &
               TRIM(found%type_name), found%extent(1:found%rank)
            WRITE (message(LEN_TRIM(message) + 1:), '(2A,*(1X,I0))') ', but the model needs ', type_name, extent
            CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, TRIM(message)//'.', self%time)
         END IF
         position = found%position
      END ASSOCIATE

   END SUBROUTINE find_item

   !> Reports an item whose values cannot be read, and stops.
   SUBROUTINE raise_damaged_item(name, reason, time)
      CHARACTER(LEN=*), INTENT(IN) :: name
      CHARACTER(LEN=*), INTENT(IN) :: reason !! Message of the `READ` statement.
      REAL(KIND=R8P), INTENT(IN) :: time !! Simulation time of the dump [h].

      CALL RAISE_ERROR(ERRLVL_fatal, 1080, FID_logfile, 0, 0, &
                       'The hotstart file is damaged. The values of item '//name//' cannot be read: '//TRIM(reason), time)

   END SUBROUTINE raise_damaged_item

   !> Makes the memory for integer values larger, and keeps its content.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE grow_integer(memory, n_needed, time)
      INTEGER(KIND=I_P), ALLOCATABLE, INTENT(INOUT) :: memory(:)
      INTEGER(KIND=I_P), INTENT(IN) :: n_needed !! Number of values that must fit.
      REAL(KIND=R8P), INTENT(IN) :: time !! Simulation time [h], for messages.

      INTEGER(KIND=I_P), ALLOCATABLE :: larger(:)
      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      ALLOCATE (larger(2*n_needed), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, 'larger', LOCATION//':grow_integer', emsg, sim_time=time)
      larger(1:SIZE(memory)) = memory
      CALL MOVE_ALLOC(larger, memory)

   END SUBROUTINE grow_integer

   !> Makes the memory for logical values larger, and keeps its content.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE grow_logical(memory, n_needed, time)
      LOGICAL, ALLOCATABLE, INTENT(INOUT) :: memory(:)
      INTEGER(KIND=I_P), INTENT(IN) :: n_needed !! Number of values that must fit.
      REAL(KIND=R8P), INTENT(IN) :: time !! Simulation time [h], for messages.

      LOGICAL, ALLOCATABLE :: larger(:)
      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      ALLOCATE (larger(2*n_needed), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, 'larger', LOCATION//':grow_logical', emsg, sim_time=time)
      larger(1:SIZE(memory)) = memory
      CALL MOVE_ALLOC(larger, memory)

   END SUBROUTINE grow_logical

   !> Makes the memory for real values larger, and keeps its content.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE grow_real(memory, n_needed, time)
      REAL(KIND=R8P), ALLOCATABLE, INTENT(INOUT) :: memory(:)
      INTEGER(KIND=I_P), INTENT(IN) :: n_needed !! Number of values that must fit.
      REAL(KIND=R8P), INTENT(IN) :: time !! Simulation time [h], for messages.

      REAL(KIND=R8P), ALLOCATABLE :: larger(:)
      INTEGER(KIND=I_P) :: ios
      CHARACTER(LEN=LENGTH_LINE) :: emsg

      ALLOCATE (larger(2*n_needed), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, 'larger', LOCATION//':grow_real', emsg, sim_time=time)
      larger(1:SIZE(memory)) = memory
      CALL MOVE_ALLOC(larger, memory)

   END SUBROUTINE grow_real

   !> Stops the run, because the list of items was not the same for saving and restoring.
   !>
   !> @history
   !> | Date | Author | Description |
   !> |:-----|:-------|:------------|
   !> | 2026-12-23 | SvB | Initial version. |
   !> @endhistory
   SUBROUTINE raise_other_list(name, time)
      CHARACTER(LEN=*), INTENT(IN) :: name !! Item where the difference was found.
      REAL(KIND=R8P), INTENT(IN) :: time !! Simulation time [h].

      CALL RAISE_ERROR(ERRLVL_fatal, 1071, FID_logfile, 0, 0, &
                       'The state of the last step cannot be restored: another number of values at item '//name//'.', time)

   END SUBROUTINE raise_other_list

   !> Adds a value to the line; writes the line first if the value does not fit.
   SUBROUTINE writer_add(self, text, n)
      CLASS(value_writer), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: text !! The value.
      INTEGER(KIND=I_P), INTENT(IN) :: n !! Number of times it occurs.

      CHARACTER(LEN=40) :: entry
      INTEGER(KIND=I_P) :: length

      IF (n > 1) THEN
         WRITE (entry, '(1X,I0,2A)') n, '*', text
      ELSE
         entry = ' '//text
      END IF
      length = LEN_TRIM(entry)

      IF (self%length + length > LENGTH_OUTPUT) CALL self%flush()
      self%line(self%length + 1:self%length + length) = entry(1:length)
      self%length = self%length + length

   END SUBROUTINE writer_add

   !> Writes the line, if it is not empty.
   SUBROUTINE writer_flush(self)
      CLASS(value_writer), INTENT(INOUT) :: self

      IF (self%length > 0 .AND. self%ios == 0) &
         WRITE (self%unit, '(A)', IOSTAT=self%ios, IOMSG=self%emsg) self%line(1:self%length)
      self%length = 0

   END SUBROUTINE writer_flush

   !> Item of type integer, scalar.
   SUBROUTINE item_integer_0(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      INTEGER(KIND=I_P), INTENT(INOUT) :: values
      INTEGER(KIND=I_P) :: list(1)

      list(1) = values
      CALL self%transfer_integer(name, 0, [1, 1, 1], 1, list)
      values = list(1)

   END SUBROUTINE item_integer_0

   !> Item of type integer, rank 1.
   SUBROUTINE item_integer_1(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      INTEGER(KIND=I_P), INTENT(INOUT) :: values(:)

      CALL self%transfer_integer(name, 1, [SHAPE(values), 1, 1], SIZE(values), values)

   END SUBROUTINE item_integer_1

   !> Item of type integer, rank 2.
   SUBROUTINE item_integer_2(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      INTEGER(KIND=I_P), INTENT(INOUT) :: values(:, :)

      CALL self%transfer_integer(name, 2, [SHAPE(values), 1], SIZE(values), values)

   END SUBROUTINE item_integer_2

   !> Item of type integer, rank 3.
   SUBROUTINE item_integer_3(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      INTEGER(KIND=I_P), INTENT(INOUT) :: values(:, :, :)

      CALL self%transfer_integer(name, 3, [SHAPE(values)], SIZE(values), values)

   END SUBROUTINE item_integer_3

   !> Item of type logical, scalar.
   SUBROUTINE item_logical_0(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      LOGICAL, INTENT(INOUT) :: values
      LOGICAL :: list(1)

      list(1) = values
      CALL self%transfer_logical(name, 0, [1, 1, 1], 1, list)
      values = list(1)

   END SUBROUTINE item_logical_0

   !> Item of type logical, rank 1.
   SUBROUTINE item_logical_1(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      LOGICAL, INTENT(INOUT) :: values(:)

      CALL self%transfer_logical(name, 1, [SHAPE(values), 1, 1], SIZE(values), values)

   END SUBROUTINE item_logical_1

   !> Item of type logical, rank 2.
   SUBROUTINE item_logical_2(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      LOGICAL, INTENT(INOUT) :: values(:, :)

      CALL self%transfer_logical(name, 2, [SHAPE(values), 1], SIZE(values), values)

   END SUBROUTINE item_logical_2

   !> Item of type logical, rank 3.
   SUBROUTINE item_logical_3(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      LOGICAL, INTENT(INOUT) :: values(:, :, :)

      CALL self%transfer_logical(name, 3, [SHAPE(values)], SIZE(values), values)

   END SUBROUTINE item_logical_3

   !> Item of type real, scalar.
   SUBROUTINE item_real_0(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      REAL(KIND=R8P), INTENT(INOUT) :: values
      REAL(KIND=R8P) :: list(1)

      list(1) = values
      CALL self%transfer_real(name, 0, [1, 1, 1], 1, list)
      values = list(1)

   END SUBROUTINE item_real_0

   !> Item of type real, rank 1.
   SUBROUTINE item_real_1(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      REAL(KIND=R8P), INTENT(INOUT) :: values(:)

      CALL self%transfer_real(name, 1, [SHAPE(values), 1, 1], SIZE(values), values)

   END SUBROUTINE item_real_1

   !> Item of type real, rank 2.
   SUBROUTINE item_real_2(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      REAL(KIND=R8P), INTENT(INOUT) :: values(:, :)

      CALL self%transfer_real(name, 2, [SHAPE(values), 1], SIZE(values), values)

   END SUBROUTINE item_real_2

   !> Item of type real, rank 3.
   SUBROUTINE item_real_3(self, name, values)
      CLASS(state_store), INTENT(INOUT) :: self
      CHARACTER(LEN=*), INTENT(IN) :: name !! Name of the item.
      REAL(KIND=R8P), INTENT(INOUT) :: values(:, :, :)

      CALL self%transfer_real(name, 3, [SHAPE(values)], SIZE(values), values)

   END SUBROUTINE item_real_3

END MODULE mod_state_store
