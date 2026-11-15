!> summary: Timestep parameters and the timestep rules, as a calculator.
!> author: Sven Berendsen
!>
!> This module is a *calculator*: values go in, a timestep comes out. It owns
!>
!> * the `:FR20` timestep parameters `TMAX`, `PALFA`, `PMAX` and `BSOFT`,
!>   read by [[frmod]];
!> * the timestep rules: the first step of a cold start ([[timestep_init]]),
!>   the soft start, snowmelt cap, growth limit and the cuts for component
!>   feedback ([[timestep_select_base]]), the rainfall-depth (`PMAX`) limit
!>   ([[rain_limit_first_window]], [[rain_limit_next_window]]) and the
!>   smallest acceptable step ([[timestep_is_valid]]).
!>
!> Apart from those parameters it keeps no state between steps. Components
!> do not call it and it calls nobody. Only the driver moves data:
!> [[run_sim]] collects what the components report about a step in a
!> [[timestep_feedback_t]] and passes it to [[rest:tmstep]], which passes it
!> to [[timestep_select_base]] at the start of the next step. [[rest:tmstep]]
!> also reads the precipitation windows ([[rest:metin]]) and hands each one to
!> the rainfall routines here, and it reports fatal error 1025 when
!> [[timestep_is_valid]] fails.
!>
!> | `timestep_feedback_t` field | Set by | Effect on the next step |
!> |:----------------------------|:-------|:------------------------|
!> | `oc_criteria_met = .FALSE.` | [[ocmod2:ocfix]] via [[ocmod:ocsim]], with warning 1060 | `UZNEXT/10`, lower-bounded by `0.0003` h; takes precedence over the row below |
!> | `oc_depth_adjusted = .TRUE.` | [[ocmod2:ocfix]] via [[ocmod:ocsim]], with warning 1024 or 1030 | `UZNEXT/100`, lower-bounded by `0.0003` h |
!> | `vs_converged = .FALSE.` | [[vsmod:vscolm]] and [[vsmod:vssim]], with error 1036 or 1039 | none yet |
!>
!> The defaults mean "nothing to report". The feedback starts at the
!> defaults and is not written to the hotstart file, so the first step of a
!> run or of a hotstart applies no cut. The step that produced the feedback
!> is always accepted; only the next one is shortened.
!>
!> The module deliberately depends on nothing, so it can be used from any
!> layer and exercised by `test/timestep_control/test_timestep_control.f90`
!> without linking the model.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2026-11-15 | SvB | - | Created. Holds the reduction requests previously set by [[mod_error:RAISE_ERROR]] from the error number, the `:FR20` timestep parameters moved from [[al_d]] and [[frmod]], and the first block of [[rest:tmstep]]. |
!> | 2026-11-15 | SvB | - | Made a calculator: the reduction request routines, their reason constants and the saved pending flags are replaced by [[timestep_feedback_t]], passed in by the driver. Added [[timestep_init]] (from [[run_sim:simulation]]), and [[rain_limit_first_window]], [[rain_limit_next_window]] and [[timestep_is_valid]] (the `PMAX` arithmetic and the 1025 threshold test, moved from [[rest:tmstep]]). |
!> @endhistory
MODULE mod_timestep_control

   IMPLICIT NONE
   PRIVATE

   PUBLIC :: timestep_feedback_t
   PUBLIC :: TMAX, PALFA, PMAX, BSOFT
   PUBLIC :: timestep_init, timestep_select_base
   PUBLIC :: rain_limit_first_window, rain_limit_next_window, timestep_is_valid

   ! --------------------------------------------------------------------
   ! Timestep parameters read from :FR20 by [[frmod]]
   ! --------------------------------------------------------------------
   DOUBLEPRECISION :: PMAX    !! Maximum rainfall depth permitted in one model timestep (mm).
   DOUBLEPRECISION :: PALFA   !! Fractional timestep growth factor used by `TMSTEP`.
   DOUBLEPRECISION :: TMAX    !! Maximum/basic coupled model timestep, capped at two hours (h).
   LOGICAL :: BSOFT  !! Enable the shortened-timestep soft start.

   !> What the components reported about the step just completed. Held by
   !> [[run_sim]], reset to these defaults before each step's components run,
   !> and read by [[timestep_select_base]] at the start of the next step.
   TYPE :: timestep_feedback_t
      LOGICAL :: oc_criteria_met   = .TRUE.  !! `.FALSE.`: OCFIX could not meet its flow criteria (warning 1060).
      LOGICAL :: oc_depth_adjusted = .FALSE. !! OCFIX raised warning 1024 or 1030.
      LOGICAL :: vs_converged      = .TRUE.  !! `.FALSE.`: a VSS column or the global solver hit its iteration limit (1036/1039).
   END TYPE timestep_feedback_t

CONTAINS

   !> Sets the first timestep of a cold start to `TMAX`. A hotstart keeps the
   !> `UZNEXT` read from the hotstart file. Moved from [[run_sim:simulation]].
   SUBROUTINE timestep_init(UZNEXT, BHOTRD)
      DOUBLE PRECISION, INTENT(INOUT) :: UZNEXT !! First timestep (h).
      LOGICAL, INTENT(IN) :: BHOTRD             !! Run was started from a hotstart file.

      IF (.NOT. BHOTRD) UZNEXT = TMAX
   END SUBROUTINE timestep_init

   !> Selects the timestep before the rainfall-depth limit is applied.
   !>
   !> Starting from the previous timestep, this applies, in order:
   !>
   !> | Control | Expression | Notes |
   !> |:--------|:-----------|:------|
   !> | Soft start | `TSOFT = TMAX*0.05*1.03**NSTEP` while `NSTEP <= 102` | Only when `BSOFT`; a hotstart switches `BSOFT` off for the rest of the run. Otherwise `TSOFT = TMAX`, which is what normally enforces the `TMAX` ceiling. |
   !> | Snowmelt cap | `TSNOW = 0.5` h | When `BEXSM`, any site has `TA > 0` and any non-link element has `SD > 0`. Otherwise `TSNOW = TMAX`. |
   !> | Growth limit | `UZNEXT = MIN(UZNEXT*(1+PALFA), TSOFT, TSNOW)` | The only place where the step can grow. |
   !> | Component feedback | `MAX(0.0003, UZNEXT/10)` or `MAX(0.0003, UZNEXT/100)` | From `feedback`, what the components reported about the previous step: `/10` when `oc_criteria_met` is false, else `/100` when `oc_depth_adjusted` is true; see the module description. `vs_converged` causes no cut yet. |
   !>
   !> [[rest:tmstep]] then applies the rainfall-depth limit `PMAX` (through
   !> [[rain_limit_first_window]] and [[rain_limit_next_window]]) and reads
   !> the forcing for the chosen step.
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-11-15 | SvB | - | Moved unchanged from the first block of [[rest:tmstep]]. |
   !> | 2026-11-15 | SvB | - | The reduction is taken from the new `feedback` argument instead of the pending requests. Same rule and the same literals. |
   !> @endhistory
   SUBROUTINE timestep_select_base(UZNEXT, TSOFT, NSTEP, BHOTRD, BEXSM, NM, TA, &
                                   total_no_links, total_no_elements, SD, feedback)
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
      TYPE(timestep_feedback_t), INTENT(IN) :: feedback !! Component reports from the previous step.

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

      ! SB 07072020 reduce timestep if a component reported trouble in the previous step.
      ! Test the unmet criteria first: on OCFIX's last pass every remaining
      ! correction also raises 1024/1030, so oc_depth_adjusted is then always
      ! true and would otherwise hide it.
      IF (.NOT. feedback%oc_criteria_met) THEN
         ! TODO: a failed OCFIX gets a milder cut here than the adjusted
         ! case below. It might need a cut at least as strong.
         ! TODO: MAX(0.0003, ...) lengthens a step that is already below
         ! 0.0003 h (possible after a PMAX cut). A cap at the incoming
         ! UZNEXT might be needed, here and below.
         UZNEXT = MAX(0.0003d0, UZNEXT/10.0d0)
      ELSE IF (feedback%oc_depth_adjusted) THEN
         UZNEXT = MAX(0.0003d0, UZNEXT/100.0d0)
      END IF
      ! TODO: no cut yet for VSS non-convergence (.NOT. feedback%vs_converged,
      ! errors 1036/1039). Decide a divisor, and how it combines with an OC
      ! cut made for the same step, before enabling this.

   END SUBROUTINE timestep_select_base

   !> Applies the rainfall-depth limit `PMAX` inside the current
   !> precipitation window, which ends at `METIME`.
   !>
   !> The depth by station from `UZNOW` to the end of the step or of the
   !> window, whichever comes first, is
   !>
   !> \[
   !> PTOT_i = (\min(UZNOW+UZNEXT,\;METIME) - UZNOW)\,PINP_i.
   !> \]
   !>
   !> If any `PTOT_i > PMAX`, the step is cut to `MIN(UZNEXT, PMAX/PINP_i)`,
   !> `PTOT` is recomputed for the shorter step and `EXITT` is set.
   !>
   !> The caller owns the loop and the reading of windows: if `EXITT` is
   !> false and the step reaches beyond `METIME`, it reads the next window
   !> ([[rest:metin]]) and calls [[rain_limit_next_window]] for it.
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-11-15 | SvB | - | Moved unchanged from [[rest:tmstep]]. |
   !> @endhistory
   SUBROUTINE rain_limit_first_window(UZNOW, UZNEXT, NRAIN, METIME, PINP, PTOT, EXITT)
      DOUBLE PRECISION, INTENT(IN)    :: UZNOW       !! Current time (h).
      DOUBLE PRECISION, INTENT(INOUT) :: UZNEXT      !! In: step from [[timestep_select_base]]. Out: step after the `PMAX` cut, if any (h).
      INTEGER, INTENT(IN)             :: NRAIN       !! Number of rain stations.
      DOUBLE PRECISION, INTENT(IN)    :: METIME      !! End of the current precipitation window (h).
      DOUBLE PRECISION, INTENT(IN)    :: PINP(NRAIN) !! Rate by rain station in the current window (mm/h).
      DOUBLE PRECISION, INTENT(OUT)   :: PTOT(NRAIN) !! Depth by station from `UZNOW` to the end of the step or of the window, whichever is first (mm).
      LOGICAL, INTENT(OUT)            :: EXITT       !! The step was cut; no further window must be read.

      INTEGER          :: I
      DOUBLE PRECISION :: TEND

! set period of validity of current data
      EXITT = .FALSE.

      timestep_reduction_loop: DO
         TEND = MIN(UZNOW + UZNEXT, METIME)

         ! store first period of precipitation using array slicing
         PTOT(1:NRAIN) = (TEND - UZNOW)*PINP(1:NRAIN)

         IF (EXITT) EXIT timestep_reduction_loop

         ! test if timestep reduction required without reading any prec. data
         DO I = 1, NRAIN
            IF (PTOT(I) > PMAX) THEN
               EXITT = .TRUE.
               UZNEXT = MIN(UZNEXT, PMAX/PINP(I))
            END IF
         END DO

         ! If we didn't trigger an exit condition, break the loop naturally
         IF (.NOT. EXITT) EXIT timestep_reduction_loop
      END DO timestep_reduction_loop
   END SUBROUTINE rain_limit_first_window

   !> Applies the rainfall-depth limit `PMAX` for one newly read
   !> precipitation window, from `MELAST` to `METIME`, and adds its depth.
   !>
   !> Over all windows the depth by station is
   !>
   !> \[
   !> PTOT_i = \sum_m \Delta t_m\,PINP_{i,m},
   !> \]
   !>
   !> where \(\Delta t_m\) is the part of window `m` inside the step. If a
   !> station would pass `PMAX` in this window, the step is cut to the time
   !> it reaches `PMAX`,
   !>
   !> \[
   !> UZNEXT = \min\left(UZNEXT,\; MELAST - UZNOW + \frac{PMAX - PTOT_i}{PINP_i}\right),
   !> \]
   !>
   !> and `EXITT` is set. Then `PTOT` gains
   !> `(MIN(UZNOW+UZNEXT, METIME) - MELAST)*PINP`.
   !>
   !> The caller owns the loop and the reading of windows ([[rest:metin]]);
   !> it stops reading once `EXITT` is set or `METIME` reaches the end of
   !> the step.
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-11-15 | SvB | - | Moved unchanged from [[rest:tmstep]]. |
   !> @endhistory
   SUBROUTINE rain_limit_next_window(UZNOW, UZNEXT, NRAIN, MELAST, METIME, PINP, PTOT, EXITT)
      DOUBLE PRECISION, INTENT(IN)    :: UZNOW       !! Current time (h).
      DOUBLE PRECISION, INTENT(INOUT) :: UZNEXT      !! Step (h); cut if this window takes a station past `PMAX`.
      INTEGER, INTENT(IN)             :: NRAIN       !! Number of rain stations.
      DOUBLE PRECISION, INTENT(IN)    :: MELAST      !! Start of the newly read window (h).
      DOUBLE PRECISION, INTENT(IN)    :: METIME      !! End of the newly read window (h).
      DOUBLE PRECISION, INTENT(IN)    :: PINP(NRAIN) !! Rate by rain station in the newly read window (mm/h).
      DOUBLE PRECISION, INTENT(INOUT) :: PTOT(NRAIN) !! Accumulated depth by station (mm).
      LOGICAL, INTENT(INOUT)          :: EXITT       !! Set when the step was cut; the caller then stops reading windows.

      INTEGER          :: I
      DOUBLE PRECISION :: TEND, UZTEST

         DO I = 1, NRAIN
            IF (PTOT(I) + (METIME - MELAST)*PINP(I) > PMAX) THEN
               EXITT = .TRUE.
               UZTEST = MELAST - UZNOW + (PMAX - PTOT(I))/PINP(I)
               UZNEXT = MIN(UZNEXT, UZTEST)
            END IF
         END DO

         TEND = MIN(UZNOW + UZNEXT, METIME)

         ! Accumulate using array slicing
         PTOT(1:NRAIN) = PTOT(1:NRAIN) + (TEND - MELAST)*PINP(1:NRAIN)
   END SUBROUTINE rain_limit_next_window

   !> Returns `.FALSE.` when the selected timestep is below the smallest
   !> step the model accepts (`5.0D-5` h). Such a step normally means bad
   !> rainfall data; [[rest:tmstep]] then stops with fatal error 1025.
   !> The test is written so that it gives the same answer as the former
   !> `IF (UZNEXT < 5.0D-5)` for every value, including NaN.
   PURE FUNCTION timestep_is_valid(UZNEXT) RESULT(valid)
      DOUBLE PRECISION, INTENT(IN) :: UZNEXT !! Selected timestep (h).
      LOGICAL :: valid

      valid = .NOT. (UZNEXT < 5.0D-5)
   END FUNCTION timestep_is_valid

END MODULE mod_timestep_control
