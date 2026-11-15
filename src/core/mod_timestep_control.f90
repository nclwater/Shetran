!> summary: Timestep parameters, reduction requests and the base timestep selection.
!> author: Sven Berendsen
!>
!> This module owns the part of SHETRAN's timestep control that does not
!> depend on the meteorological forcing:
!>
!> * the `:FR20` timestep parameters `TMAX`, `PALFA`, `PMAX` and `BSOFT`,
!>   read by [[frmod]];
!> * the requests for a shorter next timestep made by model components;
!> * [[timestep_select_base]], which applies the soft start, the snowmelt cap,
!>   the growth limit and any pending reduction request.
!>
!> The rainfall-depth (`PMAX`) limit and the forcing input for the chosen step
!> stay in [[rest:tmstep]], which calls [[timestep_select_base]] first.
!>
!> A component that finds the current step too long records a *reason* with
!> [[request_timestep_reduction]]. How much to cut is decided in
!> [[timestep_select_base]], next to the other timestep rules. Reasons are
!> numbered in priority order: when more than one is pending, the lowest
!> number is the one acted on, and taking a request clears all of them.
!>
!> | Reason | Requested by | Effect on the next step |
!> |:-------|:-------------|:------------------------|
!> | `TSREQ_oc_unresolved` | [[ocmod2:ocfix]], with warning 1060 | `UZNEXT/10`, lower-bounded by `0.0003` h |
!> | `TSREQ_oc_adjusted` | [[ocmod2:ocfix]], with warning 1024 or 1030 | `UZNEXT/100`, lower-bounded by `0.0003` h |
!> | `TSREQ_vs_unresolved` | [[vsmod:vscolm]] and [[vsmod:vssim]], with error 1036 or 1039 | none yet |
!>
!> Requests start as none and are not written to the hotstart file. The
!> triggering step itself is always accepted; only the next one is shortened.
!>
!> The module deliberately depends on nothing, so it can be used from any
!> layer and exercised by `test/timestep_control/test_timestep_control.f90`
!> without linking the model.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-11-15 | SvB | - | Created. Holds the reduction requests previously set by [[mod_error:RAISE_ERROR]] from the error number, the `:FR20` timestep parameters moved from [[al_d]] and [[frmod]], and the first block of [[rest:tmstep]]. |
!> @endhistory
MODULE mod_timestep_control

   IMPLICIT NONE
   PRIVATE

   PUBLIC :: TSREQ_none, TSREQ_oc_unresolved, TSREQ_oc_adjusted, TSREQ_vs_unresolved
   PUBLIC :: request_timestep_reduction, take_timestep_reduction
   PUBLIC :: TMAX, PALFA, PMAX, BSOFT
   PUBLIC :: timestep_select_base

   ! --------------------------------------------------------------------
   ! Timestep parameters read from :FR20 by [[frmod]]
   ! --------------------------------------------------------------------
   DOUBLEPRECISION :: PMAX    !! Maximum rainfall depth permitted in one model timestep (mm).
   DOUBLEPRECISION :: PALFA   !! Fractional timestep growth factor used by `TMSTEP`.
   DOUBLEPRECISION :: TMAX    !! Maximum/basic coupled model timestep, capped at two hours (h).
   LOGICAL :: BSOFT  !! Enable the shortened-timestep soft start.

   ! --------------------------------------------------------------------
   ! Reduction requests. Numbered in priority order: when more than one is
   ! pending, the lowest number is the one acted on.
   ! --------------------------------------------------------------------
   INTEGER, PARAMETER :: TSREQ_none = 0          !! No reduction requested.
   INTEGER, PARAMETER :: TSREQ_oc_unresolved = 1 !! OCFIX could not meet its flow criteria (error 1060).
   INTEGER, PARAMETER :: TSREQ_oc_adjusted = 2   !! OCFIX met its criteria but created or removed depth (errors 1024/1030).
   INTEGER, PARAMETER :: TSREQ_vs_unresolved = 3 !! VSS column or global solver hit its iteration limit (errors 1036/1039).
   INTEGER, PARAMETER :: TSREQ_count = 3         !! Number of request reasons.

   LOGICAL, SAVE :: pending(TSREQ_count) = .FALSE. !! Requests waiting for the next timestep selection.

CONTAINS

   !> Records a request to shorten the next timestep. Unknown reasons are
   !> ignored. Requests stay pending until [[take_timestep_reduction]].
   SUBROUTINE request_timestep_reduction(reason)
      INTEGER, INTENT(IN) :: reason !! One of the `TSREQ_*` constants.

      IF (reason >= 1 .AND. reason <= TSREQ_count) pending(reason) = .TRUE.
   END SUBROUTINE request_timestep_reduction

   !> Returns the pending request with the highest priority (lowest number),
   !> or `TSREQ_none`, and clears all pending requests.
   FUNCTION take_timestep_reduction() RESULT(reason)
      INTEGER :: reason
      INTEGER :: i

      reason = TSREQ_none
      DO i = 1, TSREQ_count
         IF (pending(i)) THEN
            reason = i
            EXIT
         END IF
      END DO
      pending = .FALSE.
   END FUNCTION take_timestep_reduction

   !> Selects the timestep before the rainfall-depth limit is applied.
   !>
   !> Starting from the previous timestep, this applies, in order:
   !>
   !> | Control | Expression | Notes |
   !> |:--------|:-----------|:------|
   !> | Soft start | `TSOFT = TMAX*0.05*1.03**NSTEP` while `NSTEP <= 102` | Only when `BSOFT`; a hotstart switches `BSOFT` off for the rest of the run. Otherwise `TSOFT = TMAX`, which is what normally enforces the `TMAX` ceiling. |
   !> | Snowmelt cap | `TSNOW = 0.5` h | When `BEXSM`, any site has `TA > 0` and any non-link element has `SD > 0`. Otherwise `TSNOW = TMAX`. |
   !> | Growth limit | `UZNEXT = MIN(UZNEXT*(1+PALFA), TSOFT, TSNOW)` | The only place where the step can grow. |
   !> | Reduction request | `MAX(0.0003, UZNEXT/10)` or `MAX(0.0003, UZNEXT/100)` | The pending request with the highest priority is taken and all requests are cleared; see the module description. `TSREQ_vs_unresolved` has no cut yet. |
   !>
   !> [[rest:tmstep]] then applies the rainfall-depth limit `PMAX` and reads
   !> the forcing for the chosen step.
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-11-15 | SvB | - | Moved unchanged from the first block of [[rest:tmstep]]. |
   !> @endhistory
   SUBROUTINE timestep_select_base(UZNEXT, TSOFT, NSTEP, BHOTRD, BEXSM, NM, TA, &
                                   total_no_links, total_no_elements, SD)
      DOUBLE PRECISION, INTENT(INOUT) :: UZNEXT !! In: previous timestep. Out: selected timestep (h).
      DOUBLE PRECISION, INTENT(OUT)   :: TSOFT  !! Soft-start cap that was applied (h); `TMAX` if none.
      INTEGER, INTENT(IN) :: NSTEP              !! Number of timesteps completed so far.
      LOGICAL, INTENT(IN) :: BHOTRD             !! Run was started from a hotstart file.
      LOGICAL, INTENT(IN) :: BEXSM              !! Snowmelt component is active.
      INTEGER, INTENT(IN) :: NM                 !! Number of meteorological sites.
      DOUBLE PRECISION, INTENT(IN) :: TA(NM)    !! Air temperature by meteorological site (degrees C).
      INTEGER, INTENT(IN) :: total_no_links     !! Number of channel links.
      INTEGER, INTENT(IN) :: total_no_elements  !! Number of elements.
      DOUBLE PRECISION, INTENT(IN) :: SD(total_no_elements) !! Snowpack depth by element.

      INTEGER          :: I, IEL
      DOUBLE PRECISION :: TSNOW
      LOGICAL          :: SMFLAG

      ! CALCULATE REDUCED TIMESTEP FOR SOFTSTART
      TSOFT = TMAX

      ! sb soft start not needed for hot start?
      IF (BHOTRD) BSOFT = .FALSE.

      IF (BSOFT .AND. NSTEP <= 102) TSOFT = TMAX*0.05d0*1.03d0**NSTEP

      ! CALCULATE REDUCED TIMESTEP FOR SNOWMELT
      TSNOW = TMAX
      IF (BEXSM) THEN
         SMFLAG = .FALSE.
         DO I = 1, NM
            IF (TA(I) > 0.0d0) SMFLAG = .TRUE.
         END DO

         IF (SMFLAG) THEN
            snowmelt_check: DO IEL = total_no_links + 1, total_no_elements
               IF (SD(IEL) > 0.0d0) THEN
                  TSNOW = 0.5d0
                  EXIT snowmelt_check
               END IF
            END DO snowmelt_check
         END IF
      END IF

      ! SET TIMESTEP LENGTH
      UZNEXT = MIN(UZNEXT*(1.0d0 + PALFA), TSOFT, TSNOW)

      ! SB 07072020 reduce timestep if a component requested it in the previous step
      SELECT CASE (take_timestep_reduction())
      CASE (TSREQ_oc_unresolved)
         ! TODO: a failed OCFIX gets a milder cut here than the adjusted
         ! case below. It might need a cut at least as strong.
         ! TODO: MAX(0.0003, ...) lengthens a step that is already below
         ! 0.0003 h (possible after a PMAX cut). A cap at the incoming
         ! UZNEXT might be needed, here and below.
         UZNEXT = MAX(0.0003d0, UZNEXT/10.0d0)
      CASE (TSREQ_oc_adjusted)
         UZNEXT = MAX(0.0003d0, UZNEXT/100.0d0)
      CASE (TSREQ_vs_unresolved)
         ! TODO: no cut yet for VSS non-convergence (errors 1036/1039).
         ! Decide a divisor, and how it combines with an OC request made
         ! in the same step, before enabling this.
         CONTINUE
      END SELECT

   END SUBROUTINE timestep_select_base

END MODULE mod_timestep_control
