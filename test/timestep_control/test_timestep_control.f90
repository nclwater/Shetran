!> Tests the base timestep selection, including the cuts made for component
!> feedback, in [[mod_timestep_control]]. See `test/README.md`.
PROGRAM test_timestep_control

   USE mod_timestep_control, ONLY: timestep_feedback_t, timestep_init, timestep_select_base, &
                                   rain_limit_first_window, rain_limit_next_window, timestep_is_valid, &
                                   TMAX, PALFA, PMAX, BSOFT
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   DOUBLE PRECISION, PARAMETER :: tol = 1.0d-12 !! Absolute tolerance for timestep comparisons (h).
   INTEGER, PARAMETER :: n_links = 1            !! Elements 1..n_links are channel links.
   INTEGER, PARAMETER :: n_elements = 4         !! Total number of elements in the synthetic catchment.
   INTEGER, PARAMETER :: n_met = 2              !! Number of meteorological sites.

   CALL test_init_cold_and_hot()

   CALL test_growth_limit()
   CALL test_tmax_ceiling()
   CALL test_soft_start()
   CALL test_hotstart_disables_soft_start()
   CALL test_snow_cap()
   CALL test_feedback_cuts()

   CALL test_rain_no_cut()
   CALL test_rain_cut_in_current_window()
   CALL test_rain_window_ends_first()
   CALL test_rain_next_no_cut()
   CALL test_rain_cut_in_next_window()
   CALL test_rain_driver_loop()
   CALL test_valid_threshold()

   CALL finish_tests()

CONTAINS

   ! ------------------------------------------------------------------
   ! timestep_init
   ! ------------------------------------------------------------------

   !> A cold start begins at TMAX; a hotstart keeps the step it read.
   SUBROUTINE test_init_cold_and_hot()
      DOUBLE PRECISION :: uz

      TMAX = 1.0d0
      uz = 0.25d0
      CALL timestep_init(uz, .FALSE.)
      CALL check(uz, 1.0d0, 'cold start begins at TMAX')

      uz = 0.25d0
      CALL timestep_init(uz, .TRUE.)
      CALL check(uz, 0.25d0, 'hotstart keeps UZNEXT')
   END SUBROUTINE test_init_cold_and_hot

   ! ------------------------------------------------------------------
   ! timestep_select_base
   ! ------------------------------------------------------------------

   !> Sets the module parameters for a case.
   SUBROUTINE setup(tmax_in, palfa_in, bsoft_in)
      DOUBLE PRECISION, INTENT(IN) :: tmax_in, palfa_in
      LOGICAL, INTENT(IN) :: bsoft_in

      TMAX = tmax_in
      PALFA = palfa_in
      BSOFT = bsoft_in
   END SUBROUTINE setup

   !> Runs the selection without snow and with a cold start. Without
   !> `feedback`, the components are taken to have reported nothing.
   FUNCTION select_plain(uz_in, nstep, tsoft, feedback) RESULT(uz)
      DOUBLE PRECISION, INTENT(IN) :: uz_in
      INTEGER, INTENT(IN) :: nstep
      DOUBLE PRECISION, INTENT(OUT), OPTIONAL :: tsoft
      TYPE(timestep_feedback_t), INTENT(IN), OPTIONAL :: feedback
      DOUBLE PRECISION :: uz, ts, ta(n_met), sd(n_elements)

      ta = 5.0d0
      sd = 0.0d0
      uz = uz_in
      IF (PRESENT(feedback)) THEN
         CALL timestep_select_base(uz, ts, nstep, .FALSE., .FALSE., n_met, ta, n_links, n_elements, sd, feedback)
      ELSE
         CALL timestep_select_base(uz, ts, nstep, .FALSE., .FALSE., n_met, ta, n_links, n_elements, sd, &
                                   timestep_feedback_t())
      END IF
      IF (PRESENT(tsoft)) tsoft = ts
   END FUNCTION select_plain

   SUBROUTINE check(actual, expected, name)
      DOUBLE PRECISION, INTENT(IN) :: actual, expected
      CHARACTER(*), INTENT(IN) :: name
      CHARACTER(160) :: msg

      WRITE (msg, '(A,A,ES23.15,A,ES23.15)') name, ': got', actual, ', expected', expected
      CALL assert_true(ABS(actual - expected) <= tol, TRIM(msg))
   END SUBROUTINE check

   SUBROUTINE test_growth_limit()
      CALL setup(1.0d0, 0.05d0, .FALSE.)
      CALL check(select_plain(0.1d0, 200), 0.1d0*(1.0d0 + 0.05d0), 'growth limit')
   END SUBROUTINE test_growth_limit

   SUBROUTINE test_tmax_ceiling()
      DOUBLE PRECISION :: tsoft

      CALL setup(1.0d0, 0.05d0, .FALSE.)
      CALL check(select_plain(1.0d0, 200, tsoft), 1.0d0, 'TMAX ceiling')
      CALL check(tsoft, 1.0d0, 'TSOFT is TMAX without soft start')
   END SUBROUTINE test_tmax_ceiling

   SUBROUTINE test_soft_start()
      DOUBLE PRECISION :: tsoft

      CALL setup(1.0d0, 0.05d0, .TRUE.)
      CALL check(select_plain(1.0d0, 0, tsoft), 1.0d0*0.05d0, 'soft start, first step')
      CALL check(tsoft, 1.0d0*0.05d0, 'soft start, first step, TSOFT')

      CALL setup(1.0d0, 0.05d0, .TRUE.)
      CALL check(select_plain(1.0d0, 10), 1.0d0*0.05d0*1.03d0**10, 'soft start, step 10')

      CALL setup(1.0d0, 0.05d0, .TRUE.)
      CALL check(select_plain(1.0d0, 103, tsoft), 1.0d0, 'soft start ended')
      CALL check(tsoft, 1.0d0, 'soft start ended, TSOFT is TMAX')
   END SUBROUTINE test_soft_start

   SUBROUTINE test_hotstart_disables_soft_start()
      DOUBLE PRECISION :: uz, tsoft, ta(n_met), sd(n_elements)

      CALL setup(1.0d0, 0.05d0, .TRUE.)
      ta = 5.0d0
      sd = 0.0d0
      uz = 1.0d0
      CALL timestep_select_base(uz, tsoft, 0, .TRUE., .FALSE., n_met, ta, n_links, n_elements, sd, &
                                timestep_feedback_t())
      CALL check(uz, 1.0d0, 'hotstart, no soft start')
      CALL assert_true(.NOT. BSOFT, 'hotstart switches BSOFT off')
   END SUBROUTINE test_hotstart_disables_soft_start

   SUBROUTINE test_snow_cap()
      CALL setup(1.0d0, 0.05d0, .FALSE.)
      CALL check(select_snow(.TRUE., [-1.0d0, 2.0d0], [0.0d0, 0.0d0, 3.0d0, 0.0d0]), 0.5d0, 'snow cap')
      CALL check(select_snow(.TRUE., [-1.0d0, 2.0d0], [5.0d0, 0.0d0, 0.0d0, 0.0d0]), 1.0d0, 'snow on a link only')
      CALL check(select_snow(.TRUE., [-1.0d0, 0.0d0], [0.0d0, 0.0d0, 3.0d0, 0.0d0]), 1.0d0, 'no warm station')
      CALL check(select_snow(.FALSE., [-1.0d0, 2.0d0], [0.0d0, 0.0d0, 3.0d0, 0.0d0]), 1.0d0, 'snow component off')
   END SUBROUTINE test_snow_cap

   FUNCTION select_snow(bexsm, ta, sd) RESULT(uz)
      LOGICAL, INTENT(IN) :: bexsm
      DOUBLE PRECISION, INTENT(IN) :: ta(n_met), sd(n_elements)
      DOUBLE PRECISION :: uz, tsoft

      uz = 1.0d0
      CALL timestep_select_base(uz, tsoft, 200, .FALSE., bexsm, n_met, ta, n_links, n_elements, sd, &
                                timestep_feedback_t())
   END FUNCTION select_snow

   !> Cuts for what the components reported in the previous step. The
   !> feedback is passed in, so there is no state carried between calls.
   SUBROUTINE test_feedback_cuts()
      TYPE(timestep_feedback_t) :: fb

      CALL setup(1.0d0, 0.0d0, .FALSE.)
      CALL check(select_plain(1.0d0, 200, feedback=timestep_feedback_t()), 1.0d0, 'defaults, no cut')

      fb = timestep_feedback_t()
      fb%oc_criteria_met = .FALSE.
      CALL check(select_plain(1.0d0, 200, feedback=fb), 0.1d0, 'OC criteria unmet cuts by 10')

      fb = timestep_feedback_t()
      fb%oc_depth_adjusted = .TRUE.
      CALL check(select_plain(1.0d0, 200, feedback=fb), 0.01d0, 'OC depth adjusted cuts by 100')

      fb = timestep_feedback_t()
      fb%oc_criteria_met = .FALSE.
      fb%oc_depth_adjusted = .TRUE.
      CALL check(select_plain(1.0d0, 200, feedback=fb), 0.1d0, 'unmet criteria win over depth adjusted')

      fb = timestep_feedback_t()
      fb%oc_depth_adjusted = .TRUE.
      CALL check(select_plain(0.01d0, 200, feedback=fb), 0.0003d0, 'cut floored at 0.0003 h')

      fb = timestep_feedback_t()
      fb%vs_converged = .FALSE.
      CALL check(select_plain(1.0d0, 200, feedback=fb), 1.0d0, 'VSS non-convergence, no cut yet')

      fb = timestep_feedback_t()
      fb%vs_converged = .FALSE.
      fb%oc_depth_adjusted = .TRUE.
      CALL check(select_plain(1.0d0, 200, feedback=fb), 0.01d0, 'VSS does not displace the OC cut')

      fb = timestep_feedback_t()
      fb%oc_depth_adjusted = .TRUE.
      CALL check(select_plain(1.0d0, 200, feedback=fb), 0.01d0, 'no hidden state, first call')
      CALL check(select_plain(1.0d0, 200, feedback=timestep_feedback_t()), 1.0d0, 'no hidden state, second call')
   END SUBROUTINE test_feedback_cuts

   ! ------------------------------------------------------------------
   ! rain_limit_first_window / rain_limit_next_window
   ! PMAX = 10 mm, two stations, UZNOW = 100 h. Expected values are worked
   ! out by hand from the formulas in the routine headers.
   ! ------------------------------------------------------------------

   SUBROUTINE check_window(uznext, ptot, exitt, uz_exp, ptot_exp, exitt_exp, name)
      DOUBLE PRECISION, INTENT(IN) :: uznext, ptot(2), uz_exp, ptot_exp(2)
      LOGICAL, INTENT(IN) :: exitt, exitt_exp
      CHARACTER(*), INTENT(IN) :: name

      CALL check(uznext, uz_exp, name//', UZNEXT')
      CALL check(ptot(1), ptot_exp(1), name//', PTOT(1)')
      CALL check(ptot(2), ptot_exp(2), name//', PTOT(2)')
      CALL assert_true(exitt .EQV. exitt_exp, name//', EXITT')
   END SUBROUTINE check_window

   !> Both stations stay below PMAX within the step.
   SUBROUTINE test_rain_no_cut()
      DOUBLE PRECISION :: uz, ptot(2)
      LOGICAL :: exitt

      PMAX = 10.0d0
      uz = 1.0d0
      CALL rain_limit_first_window(100.0d0, uz, 2, 102.0d0, [2.0d0, 4.0d0], ptot, exitt)
      CALL check_window(uz, ptot, exitt, 1.0d0, [2.0d0, 4.0d0], .FALSE., 'rain no cut')
   END SUBROUTINE test_rain_no_cut

   !> Station 2 would reach 20 mm: the step is cut to 10/20 = 0.5 h.
   SUBROUTINE test_rain_cut_in_current_window()
      DOUBLE PRECISION :: uz, ptot(2)
      LOGICAL :: exitt

      PMAX = 10.0d0
      uz = 1.0d0
      CALL rain_limit_first_window(100.0d0, uz, 2, 102.0d0, [2.0d0, 20.0d0], ptot, exitt)
      CALL check_window(uz, ptot, exitt, 0.5d0, [1.0d0, 10.0d0], .TRUE., 'rain cut in current window')
   END SUBROUTINE test_rain_cut_in_current_window

   !> The window ends at 100.4 h, before the step: depth up to 100.4 only.
   SUBROUTINE test_rain_window_ends_first()
      DOUBLE PRECISION :: uz, ptot(2)
      LOGICAL :: exitt

      PMAX = 10.0d0
      uz = 1.0d0
      CALL rain_limit_first_window(100.0d0, uz, 2, 100.4d0, [2.0d0, 4.0d0], ptot, exitt)
      CALL check_window(uz, ptot, exitt, 1.0d0, [0.8d0, 1.6d0], .FALSE., 'rain window ends first')
   END SUBROUTINE test_rain_window_ends_first

   !> Continues the previous case with a window 100.4-101.4 h at 1 mm/h:
   !> 0.6 h of it falls inside the step.
   SUBROUTINE test_rain_next_no_cut()
      DOUBLE PRECISION :: uz, ptot(2)
      LOGICAL :: exitt

      PMAX = 10.0d0
      uz = 1.0d0
      ptot = [0.8d0, 1.6d0]
      exitt = .FALSE.
      CALL rain_limit_next_window(100.0d0, uz, 2, 100.4d0, 101.4d0, [1.0d0, 1.0d0], ptot, exitt)
      CALL check_window(uz, ptot, exitt, 1.0d0, [1.4d0, 2.2d0], .FALSE., 'rain next window, no cut')
   END SUBROUTINE test_rain_next_no_cut

   !> As before but station 2 gets 30 mm/h in the new window: it reaches
   !> PMAX after (10 - 1.6)/30 = 0.28 h, so the step becomes 0.4 + 0.28 h.
   SUBROUTINE test_rain_cut_in_next_window()
      DOUBLE PRECISION :: uz, ptot(2)
      LOGICAL :: exitt

      PMAX = 10.0d0
      uz = 1.0d0
      ptot = [0.8d0, 1.6d0]
      exitt = .FALSE.
      CALL rain_limit_next_window(100.0d0, uz, 2, 100.4d0, 101.4d0, [1.0d0, 30.0d0], ptot, exitt)
      CALL check_window(uz, ptot, exitt, 0.68d0, [1.08d0, 10.0d0], .TRUE., 'rain cut in next window')
   END SUBROUTINE test_rain_cut_in_next_window

   !> Drives both routines with the same loop as [[rest:tmstep]], taking the
   !> next row of a window table where TMSTEP calls METIN. Returns the number
   !> of windows read.
   SUBROUTINE drive_windows(uznext, metime0, pinp0, win_end, win_pinp, ptot, exitt, n_read)
      DOUBLE PRECISION, INTENT(INOUT) :: uznext
      DOUBLE PRECISION, INTENT(IN) :: metime0, pinp0(2), win_end(:), win_pinp(:, :)
      DOUBLE PRECISION, INTENT(OUT) :: ptot(2)
      LOGICAL, INTENT(OUT) :: exitt
      INTEGER, INTENT(OUT) :: n_read
      DOUBLE PRECISION, PARAMETER :: uznow = 100.0d0
      DOUBLE PRECISION :: melast, metime, pinp(2)

      metime = metime0
      pinp = pinp0
      n_read = 0
      CALL rain_limit_first_window(uznow, uznext, 2, metime, pinp, ptot, exitt)
      DO WHILE (.NOT. exitt .AND. metime < uznow + uznext)
         IF (n_read == SIZE(win_end)) THEN
            CALL assert_true(.FALSE., 'driver loop ran out of windows')
            EXIT
         END IF
         ! stands for CALL METIN(1)
         n_read = n_read + 1
         melast = metime
         metime = win_end(n_read)
         pinp = win_pinp(:, n_read)
         CALL rain_limit_next_window(uznow, uznext, 2, melast, metime, pinp, ptot, exitt)
      END DO
   END SUBROUTINE drive_windows

   !> Current window to 100.3 h at (1, 2) mm/h, then 100.3-100.6 at (2, 1),
   !> 100.6-100.8 at (3, s2) and 100.8-102 at (1, 1).
   SUBROUTINE test_rain_driver_loop()
      DOUBLE PRECISION :: uz, ptot(2), win_end(3), win_pinp(2, 3)
      LOGICAL :: exitt
      INTEGER :: n_read

      PMAX = 10.0d0
      win_end = [100.6d0, 100.8d0, 102.0d0]

      ! s2 = 3: no cut. Depths 0.3*(1,2) + 0.3*(2,1) + 0.2*(3,3) + 0.2*(1,1)
      ! = (1.7, 1.7); all three windows are read.
      win_pinp = RESHAPE([2.0d0, 1.0d0, 3.0d0, 3.0d0, 1.0d0, 1.0d0], [2, 3])
      uz = 1.0d0
      CALL drive_windows(uz, 100.3d0, [1.0d0, 2.0d0], win_end, win_pinp, ptot, exitt, n_read)
      CALL check_window(uz, ptot, exitt, 1.0d0, [1.7d0, 1.7d0], .FALSE., 'driver loop, no cut')
      CALL assert_equal_integer(n_read, 3, 'driver loop, no cut, windows read')

      ! s2 = 60: after the second read station 2 has 0.9 mm and reaches PMAX
      ! after (10 - 0.9)/60 h, so UZNEXT = 0.6 + 9.1/60 and the third window
      ! is never read. PTOT(1) = 0.9 + 3*9.1/60.
      win_pinp(2, 2) = 60.0d0
      uz = 1.0d0
      CALL drive_windows(uz, 100.3d0, [1.0d0, 2.0d0], win_end, win_pinp, ptot, exitt, n_read)
      CALL check_window(uz, ptot, exitt, 0.6d0 + 9.1d0/60.0d0, [0.9d0 + 3.0d0*9.1d0/60.0d0, 10.0d0], .TRUE., &
                        'driver loop, cut in second window')
      CALL assert_equal_integer(n_read, 2, 'driver loop, cut, windows read')
   END SUBROUTINE test_rain_driver_loop

   ! ------------------------------------------------------------------
   ! timestep_is_valid
   ! ------------------------------------------------------------------

   SUBROUTINE test_valid_threshold()
      CALL assert_true(timestep_is_valid(5.0D-5), 'valid at 5.0D-5')
      CALL assert_true(.NOT. timestep_is_valid(4.9D-5), 'invalid at 4.9D-5')
      CALL assert_true(timestep_is_valid(1.0d0), 'valid at 1.0')
      CALL assert_true(.NOT. timestep_is_valid(0.0d0), 'invalid at 0.0')
   END SUBROUTINE test_valid_threshold

END PROGRAM test_timestep_control
