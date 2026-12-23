!> Tests the hotstart file, [[mod_state_store]]. The argument names the case; `all`
!> runs all cases that do not stop the program. See `test/README.md`.
PROGRAM test_state_store

   USE MOD_PARAMETERS, ONLY: I_P, I8P, R8P, LENGTH_LINE
   USE mod_error, ONLY: FID_logfile
   USE SGLOBAL, ONLY: rootdir
   USE mod_state_store, ONLY: state_store, STORE_VERSION, STORE_VERSION_OLD
   USE shetran_test_support, ONLY: assert_equal_character, assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   INTEGER(KIND=I_P), PARAMETER :: UNIT_FILE = 28
   CHARACTER(LEN=32) :: case_name
   CHARACTER(LEN=:), ALLOCATABLE :: file_name

   !> Variables of all types and ranks.
   TYPE :: sample
      INTEGER(KIND=I_P) :: i0, i1(4), i2(2, 3), i3(2, 2, 2)
      LOGICAL :: l0, l1(5), l2(2, 2), l3(2, 1, 2)
      REAL(KIND=R8P) :: r0, r1(9), r2(3, 40), r3(2, 3, 4)
   END TYPE sample

   rootdir = '.'
   CALL GET_COMMAND_ARGUMENT(1, case_name)
   file_name = 'state_store_'//TRIM(case_name)//'.txt'
   OPEN (UNIT=FID_logfile, FILE='state_store_'//TRIM(case_name)//'.log', STATUS='REPLACE')
   SELECT CASE (TRIM(case_name))
   CASE ('all')
      CALL test_types()
      CALL test_long_values()
      CALL test_layout()
      CALL test_empty_item()
      CALL test_missing_item()
      CALL test_order()
      CALL test_several_dumps()
      CALL test_old_format()
      CALL test_write_after_read()
      CALL test_memory()
      CALL finish_tests()

      ! the following cases must stop with a fatal error
   CASE ('wrong_shape')
      CALL read_other_item(is_other_type=.FALSE.)
   CASE ('wrong_type')
      CALL read_other_item(is_other_type=.TRUE.)
   CASE ('damaged')
      CALL read_damaged()
   CASE ('list_longer')
      CALL restore_other_list(n_items=3)
   CASE ('list_shorter')
      CALL restore_other_list(n_items=1)
   CASE DEFAULT
      ERROR STOP 'unknown test case'
   END SELECT

CONTAINS

   !> Values that are hard to write exactly.
   FUNCTION new_sample() RESULT(s)
      TYPE(sample) :: s

      INTEGER(KIND=I_P) :: i, j

      s%i0 = -7
      s%i1 = [HUGE(1_I_P), 0, 0, -HUGE(1_I_P)]
      s%i2 = RESHAPE([1, 2, 3, 3, 3, 4], [2, 3])
      s%i3 = 5
      s%l0 = .TRUE.
      s%l1 = [.TRUE., .TRUE., .FALSE., .TRUE., .FALSE.]
      s%l2 = .FALSE.
      s%l3 = RESHAPE([.FALSE., .TRUE., .TRUE., .TRUE.], [2, 1, 2])
      s%r0 = 1.0_R8P/3.0_R8P
      s%r1 = [0.1_R8P, HUGE(1.0_R8P), TINY(1.0_R8P), -TINY(1.0_R8P)/1024.0_R8P, 0.0_R8P, -0.0_R8P, -0.0_R8P, &
              NEAREST(1.0_R8P, 1.0_R8P), 1.0E100_R8P]
      s%r1(6:7) = TRANSFER(IBSET(0_I8P, 63), 0.0_R8P) ! ifx takes −0.0 in the source as 0.0
      DO j = 1, SIZE(s%r2, 2)
         DO i = 1, SIZE(s%r2, 1)
            s%r2(i, j) = SQRT(REAL(i + 10*j, KIND=R8P))*10.0_R8P**(j - 20)
         END DO
      END DO
      s%r3 = 0.0_R8P
      s%r3(2, 2, 2:3) = 0.25_R8P

   END FUNCTION new_sample

   !> Writes or reads a sample.
   SUBROUTINE sample_state(store, s)
      TYPE(state_store), INTENT(INOUT) :: store
      TYPE(sample), INTENT(INOUT) :: s

      CALL store%item('test/i0', s%i0)
      CALL store%item('test/i1', s%i1)
      CALL store%item('test/i2', s%i2)
      CALL store%item('test/i3', s%i3)
      CALL store%item('test/l0', s%l0)
      CALL store%item('test/l1', s%l1)
      CALL store%item('test/l2', s%l2)
      CALL store%item('test/l3', s%l3)
      CALL store%item('test/r0', s%r0)
      CALL store%item('test/r1', s%r1)
      CALL store%item('test/r2', s%r2)
      CALL store%item('test/r3', s%r3)

   END SUBROUTINE sample_state

   !> Bit patterns are equal, so that −0 is not 0.
   ELEMENTAL LOGICAL FUNCTION is_same(a, b)
      REAL(KIND=R8P), INTENT(IN) :: a, b

      is_same = TRANSFER(a, 0_I8P) == TRANSFER(b, 0_I8P)

   END FUNCTION is_same

   SUBROUTINE assert_same(actual, expected, name)
      REAL(KIND=R8P), INTENT(IN) :: actual, expected
      CHARACTER(LEN=*), INTENT(IN) :: name

      CALL assert_true(is_same(actual, expected), name)

   END SUBROUTINE assert_same

   SUBROUTINE open_new()
      OPEN (UNIT=UNIT_FILE, FILE=file_name, STATUS='REPLACE', ACTION='WRITE')
   END SUBROUTINE open_new

   SUBROUTINE open_read(store)
      TYPE(state_store), INTENT(OUT) :: store

      CLOSE (UNIT_FILE)
      OPEN (UNIT=UNIT_FILE, FILE=file_name, STATUS='OLD', ACTION='READ', ACCESS='STREAM', FORM='FORMATTED')
      CALL store%scan(UNIT_FILE)

   END SUBROUTINE open_read

   !> A dump with one real item.
   SUBROUTINE write_dump(time, value, is_complete)
      REAL(KIND=R8P), INTENT(IN) :: time, value
      LOGICAL, INTENT(IN) :: is_complete

      TYPE(state_store) :: store
      REAL(KIND=R8P) :: values(3)

      values = value
      CALL store%start_write(UNIT_FILE, time, 0.5_R8P, 45)
      CALL store%item('test/values', values)
      IF (is_complete) CALL store%finish_write()

   END SUBROUTINE write_dump

   SUBROUTINE test_types()
      TYPE(state_store) :: store
      TYPE(sample) :: s, r

      s = new_sample()
      CALL open_new()
      CALL store%start_write(UNIT_FILE, 504.77_R8P, 1.0_R8P/3.0_R8P, 45)
      CALL assert_true(.NOT. store%is_reading(), 'types: a store that writes is not reading')
      CALL sample_state(store, s)
      CALL store%finish_write()

      CALL open_read(store)
      CALL assert_equal_integer(SIZE(store%dumps), 1, 'types: number of dumps')
      CALL assert_true(is_same(store%dumps(1)%time, 504.77_R8P), 'types: time')
      CALL assert_true(is_same(store%dumps(1)%step, 1.0_R8P/3.0_R8P), 'types: step')
      CALL assert_equal_integer(store%dumps(1)%n_cells, 45, 'types: cells')
      CALL assert_equal_integer(store%dumps(1)%version, STORE_VERSION, 'types: version')
      CALL assert_true(store%dumps(1)%is_complete, 'types: complete')

      r%i0 = 0; r%i1 = 0; r%i2 = 0; r%i3 = 0
      r%l0 = .FALSE.; r%l1 = .FALSE.; r%l2 = .TRUE.; r%l3 = .FALSE.
      r%r0 = 9.0_R8P; r%r1 = 9.0_R8P; r%r2 = 9.0_R8P; r%r3 = 9.0_R8P
      CALL store%start_read(1)
      CALL assert_true(store%is_reading(), 'types: a store that reads is reading')
      CALL sample_state(store, r)
      CALL store%finish_read()

      CALL assert_equal_integer(r%i0, s%i0, 'types: integer scalar')
      CALL assert_true(ALL(r%i1 == s%i1), 'types: integer rank 1')
      CALL assert_true(ALL(r%i2 == s%i2), 'types: integer rank 2')
      CALL assert_true(ALL(r%i3 == s%i3), 'types: integer rank 3')
      CALL assert_true(r%l0 .EQV. s%l0, 'types: logical scalar')
      CALL assert_true(ALL(r%l1 .EQV. s%l1), 'types: logical rank 1')
      CALL assert_true(ALL(r%l2 .EQV. s%l2), 'types: logical rank 2')
      CALL assert_true(ALL(r%l3 .EQV. s%l3), 'types: logical rank 3')
      CALL assert_true(is_same(r%r0, s%r0), 'types: real scalar')
      CALL assert_true(ALL(is_same(r%r1, s%r1)), 'types: real rank 1, special values')
      CALL assert_true(BTEST(TRANSFER(r%r1(7), 0_I8P), 63), 'types: sign of zero')
      CALL assert_true(ALL(is_same(r%r2, s%r2)), 'types: real rank 2')
      CALL assert_true(ALL(is_same(r%r3, s%r3)), 'types: real rank 3')
      CALL assert_equal_integer(LEN(store%missing), 0, 'types: nothing missing')
      CLOSE (UNIT_FILE)

   END SUBROUTINE test_types

   !> Every value over the range of the exponent comes back unchanged.
   SUBROUTINE test_long_values()
      INTEGER(KIND=I_P), PARAMETER :: N = 20000
      TYPE(state_store) :: store
      REAL(KIND=R8P), ALLOCATABLE :: a(:), b(:), u(:)

      ALLOCATE (a(N), b(N), u(N))
      CALL RANDOM_NUMBER(a)
      CALL RANDOM_NUMBER(u)
      a = (a + 0.1_R8P)*10.0_R8P**(600.0_R8P*u - 300.0_R8P)
      b = 0.0_R8P
      CALL open_new()
      CALL store%start_write(UNIT_FILE, 1.0_R8P, 1.0_R8P, 1)
      CALL store%item('test/a', a)
      CALL store%finish_write()
      CALL open_read(store)
      CALL store%start_read(1)
      CALL store%item('test/a', b)
      CALL assert_true(ALL(is_same(a, b)), 'long: values unchanged')
      CLOSE (UNIT_FILE)

   END SUBROUTINE test_long_values

   !> The text of a dump, with repeated values.
   SUBROUTINE test_layout()
      TYPE(state_store) :: store
      INTEGER(KIND=I_P) :: i, length, longest
      INTEGER(KIND=I_P) :: ios
      LOGICAL :: flags(3)
      REAL(KIND=R8P) :: values(2, 3)
      CHARACTER(LEN=LENGTH_LINE) :: line(6)

      values = 0.25_R8P
      values(2, 2:) = 0.0_R8P
      values(1, 3) = 0.0_R8P
      flags = [.TRUE., .TRUE., .FALSE.]
      CALL open_new()
      CALL store%start_write(UNIT_FILE, 504.75_R8P, 1.0_R8P, 45)
      CALL store%item('vss/psi', values)
      CALL store%item('vss/flag', flags)
      CALL store%finish_write()
      CLOSE (UNIT_FILE)

      OPEN (UNIT=UNIT_FILE, FILE=file_name, STATUS='OLD', ACTION='READ')
      READ (UNIT_FILE, '(A)') line
      CALL assert_equal_character(TRIM(line(1)), ' time=  5.0475000000000000E+002  1.0000000000000000E+000 45 version= 4', &
                                  'layout: first line')
      CALL assert_equal_character(TRIM(line(2)), 'item vss/psi real 2 3', 'layout: item')
      CALL assert_equal_character(TRIM(line(3)), ' 3*2.5000000000000000E-001 3*0.0', 'layout: repeated values')
      CALL assert_equal_character(TRIM(line(4)), 'item vss/flag logical 3', 'layout: logical item')
      CALL assert_equal_character(TRIM(line(5)), ' 2*T F', 'layout: logical values')
      CALL assert_equal_character(TRIM(line(6)), 'end_dump', 'layout: end')
      CLOSE (UNIT_FILE)

      ! lines stay short
      CALL test_types()
      OPEN (UNIT=UNIT_FILE, FILE=file_name, STATUS='OLD', ACTION='READ')
      longest = 0
      DO i = 1, 1000
         READ (UNIT_FILE, '(A)', IOSTAT=ios) line(1)
         IF (ios /= 0) EXIT
         length = LEN_TRIM(line(1))
         longest = MAX(longest, length)
      END DO
      CALL assert_true(longest <= 120, 'layout: length of the lines')
      CLOSE (UNIT_FILE)

   END SUBROUTINE test_layout

   !> An array without elements, between two others.
   SUBROUTINE test_empty_item()
      TYPE(state_store) :: store
      INTEGER(KIND=I_P) :: before, after
      REAL(KIND=R8P) :: nothing(3, 0)

      before = 3
      after = 4
      CALL open_new()
      CALL store%start_write(UNIT_FILE, 1.0_R8P, 1.0_R8P, 1)
      CALL store%item('test/before', before)
      CALL store%item('test/nothing', nothing)
      CALL store%item('test/after', after)
      CALL store%finish_write()
      before = 0
      after = 0
      CALL open_read(store)
      CALL store%start_read(1)
      CALL store%item('test/before', before)
      CALL store%item('test/nothing', nothing)
      CALL store%item('test/after', after)
      CALL assert_equal_integer(before, 3, 'empty: item before')
      CALL assert_equal_integer(after, 4, 'empty: item after')
      CALL assert_equal_integer(LEN(store%missing), 0, 'empty: not missing')
      CLOSE (UNIT_FILE)

   END SUBROUTINE test_empty_item

   !> A missing item keeps its value.
   SUBROUTINE test_missing_item()
      TYPE(state_store) :: store
      REAL(KIND=R8P) :: values(3)
      REAL(KIND=R8P) :: other
      INTEGER(KIND=I_P) :: number

      CALL open_new()
      CALL write_dump(1.0_R8P, 2.0_R8P, .TRUE.)
      CALL open_read(store)
      CALL store%start_read(1)
      other = 7.0_R8P
      number = 8
      CALL assert_true(store%has_item('test/values'), 'missing: item is there')
      CALL assert_true(.NOT. store%has_item('test/value'), 'missing: item is not there')
      CALL store%item('test/other', other)
      CALL store%item('test/values', values)
      CALL store%item('test/number', number)
      CALL assert_same(other, 7.0_R8P, 'missing: value is kept')
      CALL assert_equal_integer(number, 8, 'missing: integer is kept')
      CALL assert_same(values(3), 2.0_R8P, 'missing: the others are read')
      CALL assert_equal_character(store%missing, 'test/other, test/number', 'missing: list')
      CLOSE (UNIT_FILE)

   END SUBROUTINE test_missing_item

   !> Items are found in any order.
   SUBROUTINE test_order()
      TYPE(state_store) :: store
      INTEGER(KIND=I_P) :: a, b, c

      a = 1; b = 2; c = 3
      CALL open_new()
      CALL store%start_write(UNIT_FILE, 1.0_R8P, 1.0_R8P, 1)
      CALL store%item('a', a)
      CALL store%item('b', b)
      CALL store%item('c', c)
      CALL store%finish_write()
      a = 0; b = 0; c = 0
      CALL open_read(store)
      CALL store%start_read(1)
      CALL store%item('c', c)
      CALL store%item('a', a)
      CALL store%item('b', b)
      CALL assert_true(a == 1 .AND. b == 2 .AND. c == 3, 'order: values')
      CLOSE (UNIT_FILE)

   END SUBROUTINE test_order

   !> Several dumps in a file; the last one is not complete.
   SUBROUTINE test_several_dumps()
      TYPE(state_store) :: store
      REAL(KIND=R8P) :: values(3)
      INTEGER(KIND=I_P) :: i

      CALL open_new()
      DO i = 1, 40
         CALL write_dump(24.0_R8P*i, REAL(i, KIND=R8P), .TRUE.)
      END DO
      CALL write_dump(1000.0_R8P, 41.0_R8P, .FALSE.)
      CALL open_read(store)
      CALL assert_equal_integer(SIZE(store%dumps), 41, 'several: number')
      CALL assert_true(ALL(store%dumps(:40)%is_complete), 'several: complete')
      CALL assert_true(.NOT. store%dumps(41)%is_complete, 'several: the last one is not complete')
      CALL assert_same(store%dumps(41)%time, 1000.0_R8P, 'several: time of the last one')
      CALL assert_equal_integer(store%dumps(2)%last_line, 8, 'several: last line of the second one')
      DO i = 40, 1, -13
         CALL store%start_read(i)
         CALL store%item('test/values', values)
         CALL store%finish_read()
         CALL assert_same(values(1), REAL(i, KIND=R8P), 'several: values')
      END DO
      CLOSE (UNIT_FILE)

   END SUBROUTINE test_several_dumps

   !> The format without items, and a file with both.
   SUBROUTINE test_old_format()
      TYPE(state_store) :: store
      REAL(KIND=R8P) :: values(3)

      CALL open_new()
      WRITE (UNIT_FILE, '(A)') ' time=    24.0000   0.50000   45  cstore=', '  1.0 2.0', '  3.0'
      WRITE (UNIT_FILE, '(A)') ' time=    ****', '  1.0 2.0'
      CALL write_dump(48.0_R8P, 2.0_R8P, .TRUE.)
      CALL open_read(store)
      CALL assert_equal_integer(SIZE(store%dumps), 3, 'old: number')
      CALL assert_equal_integer(store%dumps(1)%version, STORE_VERSION_OLD, 'old: version')
      CALL assert_same(store%dumps(1)%time, 24.0_R8P, 'old: time')
      CALL assert_same(store%dumps(1)%step, 0.5_R8P, 'old: step')
      CALL assert_equal_integer(store%dumps(1)%last_line, 3, 'old: last line')
      CALL assert_equal_integer(store%dumps(2)%version, 0, 'old: a first line that cannot be read')
      CALL assert_equal_integer(store%dumps(3)%version, STORE_VERSION, 'old: new dump after it')
      CALL store%start_read(3)
      CALL store%item('test/values', values)
      CALL assert_same(values(1), 2.0_R8P, 'old: values of the new dump')
      CLOSE (UNIT_FILE)

   END SUBROUTINE test_old_format

   !> Continues a file after the dump that was read.
   SUBROUTINE test_write_after_read()
      TYPE(state_store) :: store
      REAL(KIND=R8P) :: values(3)
      INTEGER(KIND=I_P) :: i

      CALL open_new()
      CALL write_dump(1.0_R8P, 1.0_R8P, .TRUE.)
      CALL write_dump(2.0_R8P, 2.0_R8P, .TRUE.)
      CALL write_dump(3.0_R8P, 3.0_R8P, .TRUE.)
      CALL open_read(store)
      CLOSE (UNIT_FILE)
      OPEN (UNIT=UNIT_FILE, FILE=file_name, STATUS='OLD')
      DO i = 1, store%dumps(2)%last_line
         READ (UNIT_FILE, *)
      END DO
      CALL write_dump(4.0_R8P, 4.0_R8P, .TRUE.)
      CALL open_read(store)
      CALL assert_equal_integer(SIZE(store%dumps), 3, 'continued: number')
      CALL assert_same(store%dumps(2)%time, 2.0_R8P, 'continued: dump that was read')
      CALL assert_same(store%dumps(3)%time, 4.0_R8P, 'continued: new dump')
      CALL store%start_read(3)
      CALL store%item('test/values', values)
      CALL assert_same(values(2), 4.0_R8P, 'continued: values')
      CLOSE (UNIT_FILE)

   END SUBROUTINE test_write_after_read

   !> The copy in memory gives back all values, more than once, and a new copy replaces it.
   SUBROUTINE test_memory()
      TYPE(state_store) :: store
      TYPE(sample) :: s, original
      REAL(KIND=R8P) :: large(3000), large_original(3000)
      INTEGER(KIND=I_P) :: i, k

      original = new_sample()
      large_original = [(1.0_R8P/i, i=1, SIZE(large_original))]
      DO k = 1, 2
         s = original
         large = large_original
         CALL store%start_save(1.0_R8P)
         CALL assert_true(.NOT. store%is_reading(), 'memory: saving is not reading')
         CALL sample_state(store, s)
         CALL store%item('test/large', large) ! more than the memory holds at first
         CALL store%finish_save()

         DO i = 1, 2
            s = sample(i0=0, i1=0, i2=0, i3=0, l0=.FALSE., l1=.FALSE., l2=.TRUE., l3=.FALSE., r0=0.0_R8P, r1=0.0_R8P, &
                       r2=0.0_R8P, r3=0.0_R8P)
            large = 0.0_R8P
            CALL store%start_restore()
            CALL assert_true(store%is_reading(), 'memory: restoring is reading')
            CALL sample_state(store, s)
            CALL store%item('test/large', large)
            CALL store%finish_restore()
            CALL assert_true(s%i0 == original%i0 .AND. ALL(s%i1 == original%i1) .AND. ALL(s%i2 == original%i2) .AND. &
                             ALL(s%i3 == original%i3), 'memory: integers')
            CALL assert_true((s%l0 .EQV. original%l0) .AND. ALL(s%l1 .EQV. original%l1) .AND. ALL(s%l2 .EQV. original%l2) &
                             .AND. ALL(s%l3 .EQV. original%l3), 'memory: logicals')
            CALL assert_true(is_same(s%r0, original%r0) .AND. ALL(is_same(s%r1, original%r1)) .AND. &
                             ALL(is_same(s%r2, original%r2)) .AND. ALL(is_same(s%r3, original%r3)), 'memory: reals')
            CALL assert_true(ALL(is_same(large, large_original)), 'memory: many values')
         END DO

         ! other values for the second copy
         original%i0 = 99
         original%r0 = -1.0_R8P
         large_original = 2.0_R8P*large_original
      END DO

   END SUBROUTINE test_memory

   !> Saves two items and restores another number of them. Must stop with 1071.
   SUBROUTINE restore_other_list(n_items)
      INTEGER, INTENT(IN) :: n_items

      TYPE(state_store) :: store
      REAL(KIND=R8P) :: value
      INTEGER :: i

      value = 1.0_R8P
      CALL store%start_save(1.0_R8P)
      DO i = 1, 2
         CALL store%item('test/value', value)
      END DO
      CALL store%finish_save()
      CALL store%start_restore()
      DO i = 1, n_items
         CALL store%item('test/value', value)
      END DO
      CALL store%finish_restore()

   END SUBROUTINE restore_other_list

   !> Reads an item into a variable of another shape or type.
   SUBROUTINE read_other_item(is_other_type)
      LOGICAL, INTENT(IN) :: is_other_type

      TYPE(state_store) :: store
      REAL(KIND=R8P) :: values(4)
      INTEGER(KIND=I_P) :: numbers(3)

      CALL open_new()
      CALL write_dump(1.0_R8P, 2.0_R8P, .TRUE.)
      CALL open_read(store)
      CALL store%start_read(1)
      IF (is_other_type) THEN
         CALL store%item('test/values', numbers)
      ELSE
         CALL store%item('test/values', values)
      END IF

   END SUBROUTINE read_other_item

   !> Reads an item with too few values.
   SUBROUTINE read_damaged()
      TYPE(state_store) :: store
      REAL(KIND=R8P) :: values(3)

      CALL open_new()
      WRITE (UNIT_FILE, '(A)') ' time= 1.0 1.0 45 version= 2', 'item test/values real 3', ' 1.0 2.0', &
         'item test/other real 1', ' 1.0', 'end_dump'
      CALL open_read(store)
      CALL store%start_read(1)
      CALL store%item('test/values', values)

   END SUBROUTINE read_damaged

END PROGRAM test_state_store
