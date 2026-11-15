!> Tests the timestep reduction requests and the base timestep selection in
!> [[mod_timestep_control]]. See `test/README.md`.
PROGRAM test_timestep_control

   USE mod_timestep_control, ONLY: TSREQ_none, TSREQ_oc_unresolved, TSREQ_oc_adjusted, TSREQ_vs_unresolved, &
                                   request_timestep_reduction, take_timestep_reduction, &
                                   timestep_select_base, TMAX, PALFA, BSOFT
   USE shetran_test_support, ONLY: assert_equal_integer, assert_true, finish_tests

   IMPLICIT NONE

   DOUBLE PRECISION, PARAMETER :: tol = 1.0d-12 !! Absolute tolerance for timestep comparisons (h).
   INTEGER, PARAMETER :: n_links = 1            !! Elements 1..n_links are channel links.
   INTEGER, PARAMETER :: n_elements = 4         !! Total number of elements in the synthetic catchment.
   INTEGER, PARAMETER :: n_met = 2              !! Number of meteorological sites.

   ! Order matters for the first case only: it checks the initial state.
   CALL test_nothing_pending_at_start()
   CALL test_single_requests()
   CALL test_priority_all_three()
   CALL test_oc_adjusted_beats_vs()
   CALL test_unknown_reasons_ignored()

   CALL test_growth_limit()
   CALL test_tmax_ceiling()
   CALL test_soft_start()
   CALL test_hotstart_disables_soft_start()
   CALL test_snow_cap()
   CALL test_reduction_requests()

   CALL finish_tests()

CONTAINS

   !> Before any request, taking returns none (the first TMSTEP call).
   SUBROUTINE test_nothing_pending_at_start()
      CALL assert_equal_integer(take_timestep_reduction(), TSREQ_none, 'nothing pending at start')
   END SUBROUTINE test_nothing_pending_at_start

   !> Each reason on its own is returned once; a second take returns none.
   SUBROUTINE test_single_requests()
      INTEGER :: reasons(3), k
      CHARACTER(64) :: name

      reasons = [TSREQ_oc_unresolved, TSREQ_oc_adjusted, TSREQ_vs_unresolved]
      DO k = 1, SIZE(reasons)
         CALL request_timestep_reduction(reasons(k))
         WRITE (name, '(A,I0)') 'single request returned, reason ', reasons(k)
         CALL assert_equal_integer(take_timestep_reduction(), reasons(k), TRIM(name))
         WRITE (name, '(A,I0)') 'second take returns none, reason ', reasons(k)
         CALL assert_equal_integer(take_timestep_reduction(), TSREQ_none, TRIM(name))
      END DO
   END SUBROUTINE test_single_requests

   !> With all three pending, the lowest number wins whatever the request
   !> order, and all are cleared.
   SUBROUTINE test_priority_all_three()
      CALL request_timestep_reduction(TSREQ_vs_unresolved)
      CALL request_timestep_reduction(TSREQ_oc_adjusted)
      CALL request_timestep_reduction(TSREQ_oc_unresolved)
      CALL assert_equal_integer(take_timestep_reduction(), TSREQ_oc_unresolved, 'priority, requested 3-2-1')
      CALL assert_equal_integer(take_timestep_reduction(), TSREQ_none, 'all cleared after 3-2-1')

      CALL request_timestep_reduction(TSREQ_oc_unresolved)
      CALL request_timestep_reduction(TSREQ_oc_adjusted)
      CALL request_timestep_reduction(TSREQ_vs_unresolved)
      CALL assert_equal_integer(take_timestep_reduction(), TSREQ_oc_unresolved, 'priority, requested 1-2-3')
      CALL assert_equal_integer(take_timestep_reduction(), TSREQ_none, 'all cleared after 1-2-3')
   END SUBROUTINE test_priority_all_three

   !> A VSS request never displaces an OC request.
   SUBROUTINE test_oc_adjusted_beats_vs()
      CALL request_timestep_reduction(TSREQ_vs_unresolved)
      CALL request_timestep_reduction(TSREQ_oc_adjusted)
      CALL assert_equal_integer(take_timestep_reduction(), TSREQ_oc_adjusted, 'OC adjusted beats VSS')
      CALL assert_equal_integer(take_timestep_reduction(), TSREQ_none, 'cleared after OC adjusted + VSS')
   END SUBROUTINE test_oc_adjusted_beats_vs

   !> Reasons outside the known range are ignored.
   SUBROUTINE test_unknown_reasons_ignored()
      CALL request_timestep_reduction(0)
      CALL request_timestep_reduction(-1)
      CALL request_timestep_reduction(99)
      CALL assert_equal_integer(take_timestep_reduction(), TSREQ_none, 'unknown reasons ignored')
   END SUBROUTINE test_unknown_reasons_ignored

   ! ------------------------------------------------------------------
   ! timestep_select_base
   ! ------------------------------------------------------------------

   !> Clears any pending request and sets the module parameters for a case.
   SUBROUTINE setup(tmax_in, palfa_in, bsoft_in)
      DOUBLE PRECISION, INTENT(IN) :: tmax_in, palfa_in
      LOGICAL, INTENT(IN) :: bsoft_in
      INTEGER :: discard

      discard = take_timestep_reduction()
      TMAX = tmax_in
      PALFA = palfa_in
      BSOFT = bsoft_in
   END SUBROUTINE setup

   !> Runs the selection without snow and with a cold start.
   FUNCTION select_plain(uz_in, nstep, tsoft) RESULT(uz)
      DOUBLE PRECISION, INTENT(IN) :: uz_in
      INTEGER, INTENT(IN) :: nstep
      DOUBLE PRECISION, INTENT(OUT), OPTIONAL :: tsoft
      DOUBLE PRECISION :: uz, ts, ta(n_met), sd(n_elements)

      ta = 5.0d0
      sd = 0.0d0
      uz = uz_in
      CALL timestep_select_base(uz, ts, nstep, .FALSE., .FALSE., n_met, ta, n_links, n_elements, sd)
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
      CALL timestep_select_base(uz, tsoft, 0, .TRUE., .FALSE., n_met, ta, n_links, n_elements, sd)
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
      CALL timestep_select_base(uz, tsoft, 200, .FALSE., bexsm, n_met, ta, n_links, n_elements, sd)
   END FUNCTION select_snow

   SUBROUTINE test_reduction_requests()
      CALL setup(1.0d0, 0.0d0, .FALSE.)
      CALL request_timestep_reduction(TSREQ_oc_unresolved)
      CALL check(select_plain(1.0d0, 200), 0.1d0, 'OC unresolved cuts by 10')

      CALL setup(1.0d0, 0.0d0, .FALSE.)
      CALL request_timestep_reduction(TSREQ_oc_adjusted)
      CALL check(select_plain(1.0d0, 200), 0.01d0, 'OC adjusted cuts by 100')

      CALL setup(1.0d0, 0.0d0, .FALSE.)
      CALL request_timestep_reduction(TSREQ_oc_adjusted)
      CALL check(select_plain(0.01d0, 200), 0.0003d0, 'cut floored at 0.0003 h')

      CALL setup(1.0d0, 0.0d0, .FALSE.)
      CALL request_timestep_reduction(TSREQ_vs_unresolved)
      CALL check(select_plain(1.0d0, 200), 1.0d0, 'VSS request, no cut yet')

      CALL setup(1.0d0, 0.0d0, .FALSE.)
      CALL request_timestep_reduction(TSREQ_oc_adjusted)
      CALL check(select_plain(1.0d0, 200), 0.01d0, 'request used once, first call')
      CALL check(select_plain(1.0d0, 200), 1.0d0, 'request used once, second call')
   END SUBROUTINE test_reduction_requests

END PROGRAM test_timestep_control
