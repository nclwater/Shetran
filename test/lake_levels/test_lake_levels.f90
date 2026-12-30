!> Tests the flow between elements with deep water and nearly equal levels, `OCQGRD` and `OCQBNK` of [[OCmod2]].
!> See `test/README.md`.
PROGRAM test_lake_levels

   USE mod_parameters, ONLY: I_P, R8P
   USE sglobal, ONLY: NELEE, NLFEE, cellarea, DXQQ, DYQQ, ZGRUND
   USE OCmod2, ONLY: OCQGRD, OCQBNK, OCFIX, HRFZZ, QSAZZ
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   INTEGER(KIND=I_P), PARAMETER :: GRID = 1, BANK = 2 !! Formula: between two cells, over a drowned bank.
   CHARACTER(LEN=4), PARAMETER :: NAMES(2) = ['grid', 'bank']
   REAL(KIND=R8P), PARAMETER :: CONVEYANCE = 2150.0_R8P !! Factor C of Q = C*SQRT(dz) (m2.5/s).
   REAL(KIND=R8P), PARAMETER :: BED = 100.0_R8P, DEPTH = 2.0_R8P !! Ground and water depth (m).
   INTEGER(KIND=I_P) :: formula

   DO formula = GRID, BANK
      CALL test_flow(formula)
      CALL test_lake(formula)
   END DO
   CALL finish_tests()

CONTAINS

   !> Flow into the elements 0 and 1 and its derivatives. The depth of the higher one sets the conveyance of a cell, that of
   !> the lower one the conveyance over a bank.
   SUBROUTINE compute_flow(formula, level, q, dq)
      INTEGER(KIND=I_P), INTENT(IN) :: formula
      REAL(KIND=R8P), INTENT(IN) :: level(0:1)
      REAL(KIND=R8P), INTENT(OUT) :: q(0:1), dq(0:1, 0:1)

      REAL(KIND=R8P), PARAMETER :: LENGTHS(0:1) = 50.0_R8P, WIDTH = 100.0_R8P
      REAL(KIND=R8P), PARAMETER :: STRICKLER(0:1) = CONVEYANCE*10.0_R8P/(WIDTH*DEPTH**(5.0_R8P/3.0_R8P))

      IF (formula == GRID) THEN
         CALL OCQGRD(0, LENGTHS, [BED, BED], STRICKLER, WIDTH, level, q, dq)
      ELSE
         ! the bank is higher than the ground, so the formula is that of a weir
         CALL OCQBNK(CONVEYANCE/(4.42944_R8P*DEPTH), LENGTHS, [BED, BED - 0.5_R8P], STRICKLER, level, q, dq)
      END IF

   END SUBROUTINE compute_flow

   !> The flow is C*SQRT(dz) for all differences, with the direction of the levels. Below 4 mm, the slopes are Q/dz.
   SUBROUTINE test_flow(formula)
      INTEGER(KIND=I_P), INTENT(IN) :: formula

      REAL(KIND=R8P), PARAMETER :: DIFFERENCES(6) = [1.1E-6_R8P, 1.0E-4_R8P, 1.0E-3_R8P, 3.99E-3_R8P, 4.01E-3_R8P, 1.0E-2_R8P]
      REAL(KIND=R8P) :: q(0:1), dq(0:1, 0:1), level(0:1), dz
      INTEGER(KIND=I_P) :: i, high, low
      CHARACTER(LEN=60) :: name

      DO i = 1, SIZE(DIFFERENCES)
         DO high = 0, 1
            low = 1 - high
            level = BED + DEPTH
            level(high) = BED + DEPTH + DIFFERENCES(i)
            dz = level(high) - level(low)
            WRITE (name, '(2A,ES8.2,A,I0)') NAMES(formula), ', dz = ', dz, ', higher: ', high
            CALL compute_flow(formula, level, q, dq)
            CALL assert_true(ABS(q(low)/(CONVEYANCE*SQRT(dz)) - 1.0_R8P) < 0.01_R8P, TRIM(name)//': flow')
            CALL assert_true(ABS(q(0) + q(1)) <= 0.0_R8P .AND. ALL(ABS(dq(0, :) + dq(1, :)) <= 0.0_R8P), TRIM(name)//': balance')
            CALL assert_true(dq(low, high) > 0.0_R8P .AND. dq(low, low) < 0.0_R8P, TRIM(name)//': signs')
            IF (dz < 4.0E-3_R8P) THEN
               CALL assert_true(ABS(dq(low, high)*dz/q(low) - 1.0_R8P) < 1.0E-12_R8P .AND. &
                                ABS(dq(low, low) + dq(low, high)) <= 0.0_R8P, TRIM(name)//': secant')
            ELSE
               CALL assert_true(ABS(dq(low, low)*dz/q(low) + 0.5_R8P) < 0.02_R8P, TRIM(name)//': tangent')
            END IF
         END DO
      END DO

      CALL compute_flow(formula, [BED + DEPTH, BED + DEPTH], q, dq)
      CALL assert_true(ALL(ABS(q) <= 0.0_R8P) .AND. ABS(dq(0, 1)/(1.0E3_R8P*CONVEYANCE) - 1.0_R8P) < 0.01_R8P, &
                       NAMES(formula)//', equal levels')

   END SUBROUTINE test_flow

   !> A lake, the link at its outlet and a table, with constant inflow. Each step is computed as in the solver: one
   !> linearised implicit step, then the correction of `OCFIX`. The exact difference of the levels is 0.00003 mm.
   !>
   !> With the tangent, `OCFIX` changed each step, and the discharge was 30 % above that of the table.
   SUBROUTINE test_lake(formula)
      INTEGER(KIND=I_P), INTENT(IN) :: formula

      INTEGER(KIND=I_P), PARAMETER :: N_STEPS = 400, LINK = 1, LAKE = 2
      REAL(KIND=R8P), PARAMETER :: STEP = 1800.0_R8P !! (s)
      REAL(KIND=R8P), PARAMETER :: AREA(2) = [3718.0_R8P, 2.5E5_R8P] !! Link and lake (m2).
      REAL(KIND=R8P), PARAMETER :: INFLOW = 0.34_R8P, TABLE_SLOPE = 40.0_R8P !! (m3/s, m2/s)
      REAL(KIND=R8P), PARAMETER :: CREST = BED + DEPTH

      INTEGER(KIND=I_P), ALLOCATABLE :: neighbours(:, :), branches(:, :)
      REAL(KIND=R8P) :: level(0:1), change(0:1), q(0:1), dq(0:1, 0:1), out, a(0:1, 0:1), b(0:1), applied, table
      INTEGER(KIND=I_P) :: i, n_uphill, n_corrected
      CHARACTER(LEN=80) :: detail

      ALLOCATE (neighbours(NELEE, 12), branches(NLFEE, 6), SOURCE=0)
      neighbours(LINK, [5, 9]) = [LAKE, 3]
      neighbours(LAKE, [7, 11]) = [LINK, 1]
      cellarea(1:2) = AREA
      DXQQ(1:2) = SQRT(AREA)
      DYQQ(1:2) = SQRT(AREA)
      ZGRUND(1:2) = BED

      level = CREST + INFLOW/TABLE_SLOPE + [0.0_R8P, 1.0E-3_R8P]
      n_uphill = 0
      n_corrected = 0
      applied = 0.0_R8P
      table = 0.0_R8P
      DO i = 1, N_STEPS
         CALL compute_flow(formula, level, q, dq)
         out = TABLE_SLOPE*(level(0) - CREST)
         a = -dq
         a(0, 0) = a(0, 0) + AREA(LINK)/STEP + TABLE_SLOPE
         a(1, 1) = a(1, 1) + AREA(LAKE)/STEP
         b = q + [-out, INFLOW]
         change = [b(0)*a(1, 1) - b(1)*a(0, 1), b(1)*a(0, 0) - b(0)*a(1, 0)]/(a(0, 0)*a(1, 1) - a(0, 1)*a(1, 0))
         level = level + change
         q = q + MATMUL(dq, change)
         out = out + TABLE_SLOPE*change(0)
         IF (q(0)*(level(1) - level(0)) < 0.0_R8P) n_uphill = n_uphill + 1

         HRFZZ(1:2) = level
         QSAZZ(1:2, :) = 0.0_R8P
         QSAZZ(LINK, 1) = q(0)
         QSAZZ(LAKE, 3) = q(1)
         QSAZZ(LINK, 3) = -out
         QSAZZ(LAKE, 1) = INFLOW
         CALL OCFIX(neighbours, branches, 2, STEP)
         IF (ANY(ABS(HRFZZ(1:2) - level) > 0.0_R8P)) n_corrected = n_corrected + 1
         level = HRFZZ(1:2)
         applied = applied - QSAZZ(LINK, 3)
         table = table + TABLE_SLOPE*(level(0) - CREST)
      END DO

      CALL assert_equal_integer(n_uphill, 0, NAMES(formula)//': steps with uphill flow')
      CALL assert_equal_integer(n_corrected, 0, NAMES(formula)//': steps corrected by OCFIX')
      WRITE (detail, '(A,2F12.6)') 'applied, table (m3/s): ', applied/N_STEPS, table/N_STEPS
      CALL assert_true(ABS(applied/table - 1.0_R8P) < 1.0E-6_R8P, NAMES(formula)//': discharge of the table', detail)

   END SUBROUTINE test_lake

END PROGRAM test_lake_levels
