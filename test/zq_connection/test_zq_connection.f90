!> Tests the discharge between two elements, [[mod_zq_connection]]. See `test/README.md`.
PROGRAM test_zq_connection

   USE mod_parameters, ONLY: I_P, R8P
   USE mod_zq_gate, ONLY: zq_gate, zq_gate_state
   USE mod_zq_connection, ONLY: zq_connection, MODE_SYMMETRIC, MODE_ASYMMETRIC, MODE_ONE_WAY
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   CHARACTER(LEN=*), PARAMETER :: FN = 'zq_connection_test.txt'
   REAL(KIND=R8P), PARAMETER :: WIDTH = 0.005_R8P !! Width of the transition in the module (m).

   CALL test_modes()
   CALL test_slopes()
   CALL test_above()
   CALL test_steep_column()
   CALL test_two_basins(MODE_SYMMETRIC)
   CALL test_two_basins(MODE_ASYMMETRIC)
   CALL finish_tests()

CONTAINS

   !> An uncontrolled gate with a table.
   FUNCTION new_gate(columns, rows, cells) RESULT(gate)
      REAL(KIND=R8P), INTENT(IN) :: columns(:), rows(:), cells(:, :) !! `cells(column, row)`
      TYPE(zq_gate) :: gate

      TYPE(zq_gate_state) :: state(1)
      CHARACTER(LEN=:), ALLOCATABLE :: errors
      INTEGER(KIND=I_P) :: i, unit

      OPEN (NEWUNIT=unit, FILE=FN, STATUS='REPLACE', RECL=100000)
      WRITE (unit, '(I0,1X,I0)') SIZE(rows), SIZE(columns)
      WRITE (unit, '(*(ES25.17))') columns
      DO i = 1, SIZE(rows)
         WRITE (unit, '(*(ES25.17))') rows(i), cells(:, i)
      END DO
      CLOSE (unit)
      state(1)%filename = FN
      CALL state(1)%table%read(FN, errors)
      CALL assert_true(errors == '', 'table', errors)
      CALL gate%set_states(state, 0.0_R8P)

   END FUNCTION new_gate

   !> 10 m3/s per m above 100 m, and 1 m3/s per m of the other side above 100 m.
   FUNCTION linear_gate(factor) RESULT(gate)
      REAL(KIND=R8P), INTENT(IN) :: factor
      TYPE(zq_gate) :: gate

      gate = new_gate([100.0_R8P, 101.0_R8P, 110.0_R8P], [100.0_R8P, 110.0_R8P], &
                      factor*RESHAPE([0.0_R8P, 10.0_R8P, 100.0_R8P, 0.0_R8P, 20.0_R8P, 110.0_R8P], [3, 2]))

   END FUNCTION linear_gate

   SUBROUTINE check(connection, source, target, expected, gate_expected, name)
      TYPE(zq_connection), INTENT(IN) :: connection
      REAL(KIND=R8P), INTENT(IN) :: source, target, expected
      INTEGER(KIND=I_P), INTENT(IN) :: gate_expected
      CHARACTER(LEN=*), INTENT(IN) :: name

      REAL(KIND=R8P) :: q, slopes(2)
      INTEGER(KIND=I_P) :: gate, above(2)
      CHARACTER(LEN=80) :: detail

      CALL connection%evaluate(source, target, q, slopes(1), slopes(2), gate, above)
      WRITE (detail, '(2(A,G0))') 'expected ', expected, ', actual ', q
      CALL assert_true(ABS(q - expected) < 1.0E-9_R8P, name, detail)
      CALL assert_equal_integer(gate, gate_expected, name//': gate')
      CALL assert_true(ALL(above == 0), name//': within the table')

   END SUBROUTINE check

   SUBROUTINE test_modes()
      TYPE(zq_connection) :: symmetric, asymmetric, twice, one_way

      symmetric%mode = MODE_SYMMETRIC
      symmetric%gates = [linear_gate(1.0_R8P)]
      asymmetric%mode = MODE_ASYMMETRIC
      asymmetric%gates = [linear_gate(1.0_R8P), linear_gate(0.5_R8P)]
      twice%mode = MODE_ASYMMETRIC
      twice%gates = [linear_gate(1.0_R8P), linear_gate(1.0_R8P)]
      one_way%mode = MODE_ONE_WAY
      one_way%gates = [linear_gate(1.0_R8P)]

      CALL check(symmetric, 102.0_R8P, 99.0_R8P, 20.0_R8P, 1, 'symmetric, source higher')
      CALL check(symmetric, 99.0_R8P, 102.0_R8P, -20.0_R8P, 1, 'symmetric, target higher')
      CALL check(symmetric, 102.0_R8P, 102.0_R8P, 0.0_R8P, 0, 'symmetric, equal')
      CALL check(asymmetric, 102.0_R8P, 99.0_R8P, 20.0_R8P, 1, 'asymmetric, source higher')
      CALL check(asymmetric, 99.0_R8P, 102.0_R8P, -10.0_R8P, 2, 'asymmetric, target higher')
      CALL check(asymmetric, 102.0_R8P, 102.0_R8P, 0.0_R8P, 0, 'asymmetric, equal')
      CALL check(one_way, 102.0_R8P, 99.0_R8P, 20.0_R8P, 1, 'one way, source higher')
      CALL check(one_way, 99.0_R8P, 102.0_R8P, 0.0_R8P, 0, 'one way, target higher')
      CALL check(one_way, 102.0_R8P, 102.0_R8P, 0.0_R8P, 0, 'one way, equal')
      CALL check(symmetric, 99.9_R8P, 98.0_R8P, 0.0_R8P, 1, 'below the first header')
      CALL check(symmetric, 102.0_R8P, 101.0_R8P, 21.0_R8P, 1, 'influence of the other side')
      CALL compare_everywhere(symmetric, twice)

   END SUBROUTINE test_modes

   !> `asymmetric` with the same table twice is `symmetric`, to the last digit.
   SUBROUTINE compare_everywhere(a, b)
      TYPE(zq_connection), INTENT(IN) :: a, b

      REAL(KIND=R8P) :: result_a(3), result_b(3), levels(2)
      INTEGER(KIND=I_P) :: i, j, gate, above(2)
      LOGICAL :: is_equal

      is_equal = .TRUE.
      DO i = 0, 40
         DO j = 0, 40
            levels = [99.5_R8P + 0.1_R8P*i, 99.5_R8P + 0.1_R8P*j + 0.001_R8P*i]
            CALL a%evaluate(levels(1), levels(2), result_a(1), result_a(2), result_a(3), gate, above)
            CALL b%evaluate(levels(1), levels(2), result_b(1), result_b(2), result_b(3), gate, above)
            is_equal = is_equal .AND. ALL(ABS(result_a - result_b) <= 0.0_R8P)
         END DO
      END DO
      CALL assert_true(is_equal, 'asymmetric with the same table twice')

   END SUBROUTINE compare_everywhere

   !> The discharge is continuous over equal levels. The slopes agree with differences, but that of the other side is limited.
   SUBROUTINE test_slopes()
      REAL(KIND=R8P), PARAMETER :: H = 1.0E-6_R8P
      REAL(KIND=R8P), PARAMETER :: DIFFERENCES(8) = [-2.3_R8P, -0.0051_R8P, -0.0049_R8P, -0.001_R8P, &
                                                     0.001_R8P, 0.0049_R8P, 0.0051_R8P, 2.3_R8P]
      TYPE(zq_connection) :: connection
      REAL(KIND=R8P) :: q, before, after, slope(2), dummy(2), expected, limited
      INTEGER(KIND=I_P) :: i, gate, above(2)
      CHARACTER(LEN=60) :: name

      connection%mode = MODE_ASYMMETRIC
      connection%gates = [linear_gate(1.0_R8P), linear_gate(0.5_R8P)]
      DO i = 1, SIZE(DIFFERENCES)
         WRITE (name, '(A,F8.4)') 'slope, level difference ', DIFFERENCES(i)
         ASSOCIATE (source => 105.0_R8P + DIFFERENCES(i), target => 105.0_R8P)
            CALL connection%evaluate(source, target, q, slope(1), slope(2), gate, above)
            CALL assert_true(q*DIFFERENCES(i) > 0.0_R8P, TRIM(name)//': direction')
            ! part of the rise down the column that is left out
            limited = MERGE(1.0_R8P, 0.5_R8P, gate == 1)*0.1_R8P*10.0_R8P*MIN(1.0_R8P, ABS(DIFFERENCES(i))/WIDTH)

            CALL connection%evaluate(source - H, target, before, dummy(1), dummy(2), gate, above)
            CALL connection%evaluate(source + H, target, after, dummy(1), dummy(2), gate, above)
            expected = (after - before)/(2.0_R8P*H)
            IF (gate == 2) expected = expected + limited
            CALL assert_true(ABS(slope(1) - expected) < 1.0E-4_R8P*MAX(1.0_R8P, ABS(expected)), TRIM(name)//': source')

            CALL connection%evaluate(source, target - H, before, dummy(1), dummy(2), gate, above)
            CALL connection%evaluate(source, target + H, after, dummy(1), dummy(2), gate, above)
            expected = (after - before)/(2.0_R8P*H)
            IF (gate == 1) expected = expected - limited
            CALL assert_true(ABS(slope(2) - expected) < 1.0E-4_R8P*MAX(1.0_R8P, ABS(expected)), TRIM(name)//': target')
            CALL assert_true(slope(1) >= 0.0_R8P .AND. slope(2) <= 0.0_R8P, TRIM(name)//': signs')
         END ASSOCIATE
      END DO

      CALL connection%evaluate(105.0_R8P + 1.0E-9_R8P, 105.0_R8P, after, dummy(1), dummy(2), gate, above)
      CALL connection%evaluate(105.0_R8P - 1.0E-9_R8P, 105.0_R8P, before, dummy(1), dummy(2), gate, above)
      CALL assert_true(ABS(after) < 2.0E-5_R8P .AND. ABS(before) < 2.0E-5_R8P, 'continuous over equal levels')

   END SUBROUTINE test_slopes

   SUBROUTINE test_above()
      TYPE(zq_connection) :: connection
      REAL(KIND=R8P) :: q, slope(2)
      INTEGER(KIND=I_P) :: gate, above(2)

      connection%mode = MODE_ASYMMETRIC
      connection%gates = [linear_gate(1.0_R8P), linear_gate(0.5_R8P)]
      CALL connection%evaluate(99.0_R8P, 111.0_R8P, q, slope(1), slope(2), gate, above)
      CALL assert_true(gate == 2 .AND. ALL(above == [1, 0]), 'table of the second gate is exceeded')
      CALL assert_true(ABS(q + 55.0_R8P) < 1.0E-9_R8P, 'continued above its end')

   END SUBROUTINE test_above

   !> A small target element and a table whose discharge rises by 400 m3/s per m of its level. The storage of the element
   !> takes only 12 m3/s per m in a step. The level must follow the sum of the flows at the start of the step.
   SUBROUTINE test_steep_column()
      TYPE(zq_connection) :: connection

      connection%gates = [new_gate([100.0_R8P, 110.0_R8P], [100.0_R8P, 100.02_R8P], &
                                   RESHAPE([0.0_R8P, 4.0_R8P, 0.0_R8P, 12.0_R8P], [2, 2]))]
      CALL assert_equal_integer(count_wrong_steps(connection, use_limit=.TRUE.), 0, &
                                'steps in the wrong direction, slope limited')
      CALL assert_true(count_wrong_steps(connection, use_limit=.FALSE.) > 0, &
                       'without the limit, there are steps in the wrong direction')

   END SUBROUTINE test_steep_column

   !> Steps in which the level of the target element moves against the sum of its flows, from 60 levels around the rise.
   FUNCTION count_wrong_steps(connection, use_limit) RESULT(n_wrong)
      TYPE(zq_connection), INTENT(IN) :: connection
      LOGICAL, INTENT(IN) :: use_limit !! Slopes of the connection; otherwise those of the table.
      INTEGER(KIND=I_P) :: n_wrong

      REAL(KIND=R8P), PARAMETER :: STEP = 3600.0_R8P, AREA = 43400.0_R8P, SOURCE = 110.0_R8P
      REAL(KIND=R8P) :: level, q, slope(2), flow, change
      INTEGER(KIND=I_P) :: i, gate, above(2)

      n_wrong = 0
      DO i = 1, 300
         IF (MOD(i, 5) == 1) level = 99.99_R8P + 1.0E-4_R8P*i
         IF (use_limit) THEN
            CALL connection%evaluate(SOURCE, level, q, slope(1), slope(2), gate, above)
         ELSE
            CALL connection%gates(1)%evaluate(SOURCE, level, q, slope(1), slope(2), above)
         END IF
         flow = q - 8.0_R8P - 20.0_R8P*(level - 100.0_R8P) ! with the outflow of the element
         change = flow/(AREA/STEP + 20.0_R8P - slope(2))
         IF (change*flow < 0.0_R8P) n_wrong = n_wrong + 1
         level = level + change
      END DO

   END FUNCTION count_wrong_steps

   !> Two basins; the inflow changes the side every 12 h, so the flow reverses twice a day. Each step is linearised like that
   !> of the solver, and uphill flow is cut as in `OCFIX`. The reference is a wide transition of 0.05 m.
   SUBROUTINE test_two_basins(mode)
      INTEGER(KIND=I_P), INTENT(IN) :: mode

      REAL(KIND=R8P), PARAMETER :: STEPS(3) = [3600.0_R8P, 900.0_R8P, 112.5_R8P]
      TYPE(zq_connection) :: connection
      REAL(KIND=R8P) :: columns(301), cells(301, 2), drift, error
      REAL(KIND=R8P) :: reference(96), hourly(96)
      INTEGER(KIND=I_P) :: i
      CHARACTER(LEN=60) :: name

      DO i = 1, SIZE(columns)
         columns(i) = 100.0_R8P + 0.01_R8P*(i - 1)
         cells(i, :) = 62.5_R8P*(columns(i) - 100.0_R8P)**1.5_R8P
      END DO
      connection%mode = mode
      connection%gates = [new_gate(columns, [100.0_R8P, 101.0_R8P], cells)]
      IF (mode == MODE_ASYMMETRIC) connection%gates = [connection%gates, new_gate(columns, [100.0_R8P, 101.0_R8P], 0.3_R8P*cells)]

      DO i = 1, SIZE(STEPS)
         WRITE (name, '(A,I0,A,F0.1,A)') 'two basins, mode ', mode, ', ', STEPS(i), ' s'
         CALL compute_basins(connection, STEPS(i), 0.05_R8P, reference, drift)
         CALL compute_basins(connection, STEPS(i), -1.0_R8P, hourly, drift)
         error = SUM((hourly - reference)**2)/SUM((reference - SUM(reference)/96.0_R8P)**2)
         CALL assert_true(error < 1.0E-3_R8P, TRIM(name)//': as with a wide transition')
         CALL assert_true(drift < 1.0E-10_R8P, TRIM(name)//': volume')
         CALL assert_true(MINVAL(hourly) < -1.0_R8P .AND. MAXVAL(hourly) > 1.0_R8P, TRIM(name)//': the flow reverses')
         CALL compute_basins(connection, STEPS(i), 0.0_R8P, hourly, drift)
         error = SUM((hourly - reference)**2)/SUM((reference - SUM(reference)/96.0_R8P)**2)
         CALL assert_true(error > 0.03_R8P, TRIM(name)//': not without the transition')
      END DO

   END SUBROUTINE test_two_basins

   !> Discharge with another width of the transition than that of the module. The rows of the tables are equal.
   PURE SUBROUTINE evaluate_with(connection, width_used, levels, q, slope)
      TYPE(zq_connection), INTENT(IN) :: connection
      REAL(KIND=R8P), INTENT(IN) :: width_used !! Width (m); negative: the module itself.
      REAL(KIND=R8P), INTENT(IN) :: levels(2)
      REAL(KIND=R8P), INTENT(OUT) :: q, slope(2)

      INTEGER(KIND=I_P) :: gate, above(2), high, low
      REAL(KIND=R8P) :: factor

      IF (width_used < 0.0_R8P) THEN
         CALL connection%evaluate(levels(1), levels(2), q, slope(1), slope(2), gate, above)
         RETURN
      END IF
      high = MERGE(2, 1, levels(2) > levels(1))
      low = 3 - high
      gate = MIN(high, SIZE(connection%gates))
      CALL connection%gates(gate)%evaluate(levels(high), levels(low), q, slope(high), slope(low), above)
      factor = 1.0_R8P
      IF (levels(high) - levels(low) < width_used) THEN
         factor = (levels(high) - levels(low))/width_used
         slope(high) = factor*slope(high) + q/width_used
         slope(low) = -q/width_used
      END IF
      q = factor*q
      IF (high == 2) THEN
         q = -q
         slope = -slope
      END IF

   END SUBROUTINE evaluate_with

   SUBROUTINE compute_basins(connection, step, width_used, hourly, drift)
      TYPE(zq_connection), INTENT(IN) :: connection
      REAL(KIND=R8P), INTENT(IN) :: step !! (s)
      REAL(KIND=R8P), INTENT(IN) :: width_used !! (m)
      REAL(KIND=R8P), INTENT(OUT) :: hourly(:) !! Mean discharge of each hour (m3/s).
      REAL(KIND=R8P), INTENT(OUT) :: drift !! Largest error of the volume in a step, as a level (m).

      REAL(KIND=R8P), PARAMETER :: AREA = 2.0E4_R8P, CUT = 0.001_R8P, PI = 3.141592653589793_R8P
      REAL(KIND=R8P) :: level(2), change(2), inflow(2), out(2), slope_out(2), q, slope(2), a(2, 2), b(2), uphill, wave, before
      INTEGER(KIND=I_P) :: i, n

      n = NINT(3600.0_R8P/step)
      hourly = 0.0_R8P
      drift = 0.0_R8P
      level = [101.0_R8P, 100.5_R8P]
      DO i = 0, n*SIZE(hourly) - 1
         wave = 30.0_R8P*SIN(2.0_R8P*PI*i*step/86400.0_R8P)
         inflow = [MAX(wave, 0.0_R8P), MAX(-wave, 0.0_R8P)]
         out = 8.0_R8P*MAX(level - 100.0_R8P, 0.0_R8P)**1.5_R8P
         slope_out = 12.0_R8P*SQRT(MAX(level - 100.0_R8P, 0.0_R8P))
         CALL evaluate_with(connection, width_used, level, q, slope)

         a(1, :) = [AREA/step + slope(1) + slope_out(1), slope(2)]
         a(2, :) = [-slope(1), AREA/step - slope(2) + slope_out(2)]
         b = inflow - out + [-q, q]
         change = [b(1)*a(2, 2) - b(2)*a(1, 2), b(2)*a(1, 1) - b(1)*a(2, 1)]/(a(1, 1)*a(2, 2) - a(1, 2)*a(2, 1))
         q = q + SUM(slope*change)
         before = SUM(level)
         level = level + change
         IF (q*(level(1) - level(2)) < 0.0_R8P) THEN
            uphill = SIGN(MIN(ABS(q), (CUT + ABS(level(1) - level(2)))*AREA/(2.0_R8P*step)), q)
            level = level + [uphill, -uphill]*step/AREA
            q = q - uphill
         END IF
         drift = MAX(drift, ABS(SUM(level) - before - SUM(inflow - out - slope_out*change)*step/AREA))
         hourly(i/n + 1) = hourly(i/n + 1) + q/n
      END DO

   END SUBROUTINE compute_basins

END PROGRAM test_zq_connection
