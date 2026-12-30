!> summary: Reservoir stage-discharge lookup tables.
!>
!> `ZQmod` implements reservoir outflow lookup from user-supplied ZQ tables.
!> Each table relates upstream water level (stage, `Z`) to downstream discharge
!> (`Q`) for a channel link and face. [[FRmod:frinit]] calls [[ReadZQTable]] to
!> load the table metadata and values into module arrays, which
!> [[ocqdqmod:ocqdq]] and [[get_ZQTable_value]] use later during the simulation.
!>
!> The implementation is a tabulated stage-discharge relationship rather than a
!> fitted hydraulic formula: discharge is selected from the active column by
!> the current upstream stage.
!>
!> The ZQ file may contain several tables, one per reservoir/channel link. Each
!> table has a first column of stage values and one or more discharge columns
!> whose headers are of the form `ZQ>##.##`; these header values are treated as
!> operational stage thresholds for selecting the active discharge column.
!>
!> @history
!> | Date | Author | Version | Description |
!> |:-----|:-------|:--------|:------------|
!> | 2020 | DH/SB | SHETRAN 4.4.6.Res2 | Added reservoir ZQ lookup-table support. |
!> | 2026-04-03 | SvB | | Removed a non-standard trailing comma from a `WRITE` statement in [[ReadZQTable]] (accepted by some compilers as an extension, but not standard Fortran). |
!> | 2026-04-03 | SvB | | Modernised [[ReadZQTable]] to free-form style: replaced `GOTO`/labelled `STOP` error handling with `IOSTAT` checks and a centralised internal `handle_zq_error` subroutine, made the header-token counting and splitting loops robust to runs of multiple spaces via `ADJUSTL`, and switched to unlimited-repeat `(*(...))` format descriptors for the log output. |
!> | 2026-09-06 | SvB | | Replaced the internal `handle_zq_error` subroutine in [[ReadZQTable]] with the standardised [[mod_error]] status checks ([[mod_error:errstat_fileopen]], [[mod_error:errstat_read]]). |
!> | 2026-09-07 | SvB | | Status-checked the `output_readZQTable.txt` log `WRITE`s through [[mod_error:errstat_write]]. |
!> | 2026-12-23 | SvB | | A level above a table is a fatal error; [[ReadZQTable]] checks the order of the levels and thresholds, and reads longer headers. |
!> @endhistory
!>
!> @note The table parser assumes space-delimited input and ascending
!> `ZQ>threshold` headers; the token counting and splitting loops use
!> `ADJUSTL` so runs of multiple spaces between headers are handled correctly.
!> The lookup interpolates linearly between the rows. The active
!> discharge column is selected from the `ZQ>threshold` headers only when the
!> configured sluice operation hour crosses a new day.
!> @endnote
!>
!> @note `DTUZ` is imported from `AL_C` but not referenced anywhere in this
!> module; this is pre-existing unused-import legacy, not introduced by any
!> recent change.
!> @endnote
module ZQmod

   USE mod_time_control, ONLY: UZNOW, OCNOW ! simulation time and start of the channel step (hours)
   USE AL_D, ONLY: zqd, NoZQTables, ZQTableLink, ZQTableFace     ! module state shared with OCQDQ
   USE mod_parameters                                                          ! general parameters
   USE mod_state_store, ONLY: state_store
   USE mod_error, ONLY: errstat_alloc, errstat_fileclose, errstat_fileopen, errstat_read, errstat_rewind, errstat_write, &
                        RAISE_ERROR, ERRLVL_fatal, ERRLVL_warn, FID_logfile

   IMPLICIT NONE

   ! Module variables

   ! set everything to private by default
   PRIVATE

   INTEGER(kind=I_P), PARAMETER                    :: LENGTH_HEADER = 32       !! Longest header of a column, e.g. `ZQ>96.8`.

   ! module variables
   INTEGER(kind=I_P), DIMENSION(:), ALLOCATABLE    :: nZQcols                  !! Number of columns in each ZQ table.
   INTEGER(kind=I_P), DIMENSION(:), ALLOCATABLE    :: nZQrows                  !! Number of data rows in each ZQ table.
   INTEGER(kind=I_P), DIMENSION(:), ALLOCATABLE    :: zcol                     !! Currently active discharge-column index for each ZQ table.
   REAL(kind=R8P), DIMENSION(:, :), ALLOCATABLE     :: headerRealArray          !! Numeric stage thresholds parsed from `ZQ>threshold` headers.
   REAL(kind=R8P), DIMENSION(:, :, :), ALLOCATABLE   :: ZQ                       !! Stage-discharge table values, indexed by row, column, and table.
   INTEGER(kind=I_P), DIMENSION(:), ALLOCATABLE    :: ZQTableOpHour            !! Hour offset at which each reservoir's sluices are operated.
   INTEGER(kind=I_P)                               :: ZQTableRef               !! Reference number read for the current ZQ table.

   ! what is public from this module?
   PUBLIC                                          :: ReadZQTable, get_ZQTable_value   ! subroutine names
   PUBLIC                                          :: sluice_state, write_zq_test

CONTAINS

   !> Writes or reads the table column that is in use for each sluice.
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-23 | SvB | - | Initial version. |
   !> @endhistory
   SUBROUTINE sluice_state(store)
      TYPE(state_store), INTENT(INOUT) :: store !! Hotstart file.

      CALL store%item('sluice/table_column', zcol)

   END SUBROUTINE sluice_state

   !> Writes one line per table and accepted step to `zq_test.csv`, for `examples/check_zq_connections.py`.
   !>
   !> `table_discharge` is the discharge of the table at the levels of the end of the step. The test output is
   !> switched on with the environment variable `SHETRAN_TEST_ZQ=1`, see `test/README.md`. Discharges are
   !> positive from the link of the table to its neighbour.
   !>
   !> @history
   !> | Date | Author | Version | Description |
   !> |:-----|:-------|:--------|:------------|
   !> | 2026-12-30 | SvB | - | Initial version. |
   !> @endhistory
   SUBROUTINE write_zq_test(ZQref, step, level_link, level_other, discharge)
      INTEGER(KIND=I_P), INTENT(IN) :: ZQref       !! Index of the ZQ table.
      REAL(KIND=R8P), INTENT(IN)    :: step        !! Length of the step (h).
      REAL(KIND=R8P), INTENT(IN)    :: level_link  !! Water level at the link of the table (m).
      REAL(KIND=R8P), INTENT(IN)    :: level_other !! Water level at its neighbour (m).
      REAL(KIND=R8P), INTENT(IN)    :: discharge   !! Discharge that was applied (m3/s).

      LOGICAL, SAVE              :: is_first = .TRUE., is_on = .FALSE. !! First call; output is switched on.
      INTEGER(KIND=I_P), SAVE    :: fid = 0        !! Unit of the file.
      CHARACTER(LEN=8)           :: setting        !! Value of the environment variable.
      INTEGER(KIND=I_P)          :: ios            !! I/O status.
      CHARACTER(LEN=LENGTH_LINE) :: emsg           !! Text of an I/O error.
      REAL(KIND=R8P)             :: table_discharge, slope !! Result of the table, positive from the higher side.

      IF (is_first) THEN
         is_first = .FALSE.
         CALL GET_ENVIRONMENT_VARIABLE('SHETRAN_TEST_ZQ', setting)
         is_on = setting == '1'
         IF (is_on) THEN
            OPEN (NEWUNIT=fid, FILE='zq_test.csv', STATUS='replace', IOSTAT=ios, IOMSG=emsg)
            CALL errstat_fileopen(ios, 'zq_test.csv', emsg)
            WRITE (fid, '(A)', IOSTAT=ios, IOMSG=emsg) &
               'connection,time_h,step_h,level_source,level_target,discharge,table_discharge,state'
            CALL errstat_write(ios, 'ZQmod:write_zq_test', emsg, 'zq_test.csv')
         END IF
      END IF
      IF (.NOT. is_on) RETURN

      table_discharge = get_ZQTable_value(ZQref, MAX(level_link, level_other), slope)
      IF (level_other > level_link) table_discharge = -table_discharge
      WRITE (fid, '(I0,2('','',F0.6),2('','',F0.8),2('','',ES15.8),'','',I0)', IOSTAT=ios, IOMSG=emsg) &
         ZQref, UZNOW, step, level_link, level_other, discharge, table_discharge, zcol(ZQref) - 1
      CALL errstat_write(ios, 'ZQmod:write_zq_test', emsg, 'zq_test.csv')

   END SUBROUTINE write_zq_test

!---------------------------------------------------------------------------
!> Reads the user-defined reservoir ZQ table file.
!!
!! The routine reads the number of ZQ tables, scans each table to determine
!! its row and column count, allocates the module lookup arrays, rewinds the
!! file, then loads metadata and table values. Metadata include the table
!! reference, channel link, channel face, and sluice operation hour. Header
!! strings such as `ZQ>96.8` are converted to numeric stage thresholds and
!! stored in `headerRealArray`.
!!
!! Expected table layout:
!!
!! | File item | Code use |
!! |:----------|:---------|
!! | Number of tables | Allocates per-table metadata and lookup arrays. |
!! | Table reference | Read into `ZQTableRef` while loading each table. |
!! | Link and face | Stored in `ZQTableLink` and `ZQTableFace` for [[ocqdqmod:ocqdq]] dispatch. |
!! | Operation hour | Stored in `ZQTableOpHour`; controls when the active discharge column is reconsidered. |
!! | Header row | First column is stage `Z`; later columns are `ZQ>stage_threshold` discharge columns. |
!! | Data rows | Stage in column 1 and discharges in the selected lookup columns. |
!!
!! Input assumptions:
!!
!! | Assumption | Consequence in the code |
!! |:-----------|:------------------------|
!! | `ZQ>threshold` columns are in ascending threshold order. | Column selection scans from high to low. |
!! | Stage rows are in ascending stage order. | [[get_ZQTable_value]] interpolates up to the first row with `Zu <= ZQ(row,1,table)`. |
!!
!! [[check_ZQTable]] stops the run with error 1074 if one of them is not met.
!!
!! @note This routine has no dummy arguments. It reads from the globally
!! opened `zqd` unit, allocates module arrays, allocates ZQ metadata arrays
!! from `AL_D`, writes `output_readZQTable.txt`, closes `zqd`, and stops the
!! program through [[mod_error:errstat_read]] / [[mod_error:errstat_fileopen]]
!! if the log file cannot be opened or the table cannot be read.
!! @endnote
!!
!! @history
!! | Date | Author | Version | Description |
!! |:-----|:-------|:--------|:------------|
!! | 2020 | DH/SB | SHETRAN 4.4.6.Res2 | Added reservoir ZQ lookup-table support. |
!! | 2026-04-03 | SvB | | Replaced `GOTO`/labelled `STOP` error handling with `IOSTAT` checks and the internal `handle_zq_error` subroutine; made the header-token loops robust to runs of multiple spaces via `ADJUSTL`. |
!! | 2026-09-05 | SvB | - | Added STAT= and ERRMSG= reporting for all (de)allocations. |
!! | 2026-09-06 | SvB | - | Routed the log-file `OPEN` and every checked `READ` through the standardised [[mod_error]] status checks, reporting `IOSTAT`/`IOMSG`, and removed the internal `handle_zq_error` subroutine. |
!! | 2026-09-06 | SvB | - | Checked both `CLOSE` statements through [[mod_error:errstat_fileclose]]. |
!! | 2026-12-23 | SvB | - | Checked the order of levels and thresholds. The header line may have `LENGTH_LINE` characters (before: 120) and each header 32 (before: 9, longer ones lost digits). |
!! @endhistory
!---------------------------------------------------------------------------
   SUBROUTINE ReadZQTable()

      ! general variables
      INTEGER(KIND=I_P)                               :: i                                 !! Table and row loop index.
      INTEGER(KIND=I_P)                               :: j                                 !! Header, row, and column loop index.
      INTEGER(KIND=I_P)                               :: k                                 !! Implied-DO column index while reading table values.
      INTEGER(KIND=I_P)                               :: printRow                          !! Row index used when echoing a table to the log file.
      INTEGER(KIND=I_P)                               :: printCol                          !! Column index used when echoing a table to the log file.
      INTEGER(KIND=I_P)                               :: pos                               !! Position of the next space delimiter in `headerRaw`.
      INTEGER(KIND=I_P)                               :: ios                               !! I/O status integer.
      CHARACTER(LEN=LENGTH_LINE) :: emsg !! ERRMSG=/IOMSG= text from a failed (de)allocation, open, or read.
      CHARACTER(LEN=*), PARAMETER :: location = "ZQmod:ReadZQTable"                        !! Location string for error messages.

      ! specific variables
      CHARACTER(LEN=LENGTH_LINE)                      :: headerRaw                         !! Raw ZQ table header line while it is being split.
      CHARACTER(LEN=LENGTH_LINE)                      :: message                           !! Text of an error.
      CHARACTER(LEN=LENGTH_HEADER), DIMENSION(:, :), ALLOCATABLE :: headerRawArray          !! Raw header tokens by column and table.
      CHARACTER(LEN=LENGTH_HEADER), DIMENSION(:, :), ALLOCATABLE :: headerCharArray         !! Numeric part of each `ZQ>threshold` header as text.
      INTEGER(KIND=I_P)                               :: headerWidth                       !! Width of a header in the log file.
      INTEGER(KIND=I_P)                               :: maxnumberRows, maxnumberCols      !! Maximum row/column count over all ZQ tables.
      LOGICAL                                         :: IsZQreadOK = .FALSE.              !! Unused legacy read-status flag.

      INTEGER(KIND=I_P)                               :: fid_ZQ_log                        !! Unit number for `output_readZQTable.txt`.

      ! Code -----------------------------------------------------------------
      OPEN (NEWUNIT=fid_ZQ_log, FILE='output_readZQTable.txt', IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileopen(ios, 'output_readZQTable.txt', emsg)

      ! read ZQ tables
      READ (zqd, *, IOSTAT=ios, IOMSG=emsg)                                             ! skip line 1
      CALL errstat_read(ios, location, emsg)

      READ (zqd, *, IOSTAT=ios, IOMSG=emsg) NoZQTables                                  ! read line 2
      CALL errstat_read(ios, location, emsg)

      ALLOCATE (nZQcols(NoZQTables), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, "nZQcols", location, emsg)
      ALLOCATE (nZQrows(NoZQTables), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, "nZQrows", location, emsg)
      ALLOCATE (zcol(NoZQTables), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, "zcol", location, emsg)
      ALLOCATE (ZQTableLink(NoZQTables), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, "ZQTableLink", location, emsg)
      ALLOCATE (ZQTableFace(NoZQTables), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, "ZQTableFace", location, emsg)
      ALLOCATE (ZQTableOpHour(NoZQTables), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, "ZQTableOpHour", location, emsg)

      DO i = 1, NoZQTables                                                            ! loop through ZQtables
         DO j = 1, 9
            READ (zqd, *, IOSTAT=ios, IOMSG=emsg)                                     ! skip lines 3-11
            CALL errstat_read(ios, location, emsg)
         END DO

         READ (zqd, *, IOSTAT=ios, IOMSG=emsg) nZQrows(i)                             ! read line 12
         CALL errstat_read(ios, location, emsg)

         READ (zqd, *, IOSTAT=ios, IOMSG=emsg)                                        ! skip line 13
         CALL errstat_read(ios, location, emsg)

         READ (zqd, "(A)", IOSTAT=ios, IOMSG=emsg) headerRaw                          ! read line 14
         CALL errstat_read(ios, location, emsg)
         IF (LEN_TRIM(headerRaw) == LEN(headerRaw)) THEN
            WRITE (message, '(A,I0,A,I0,A)') 'Header line of ZQ table ', i, ' is too long: the limit is ', &
               LEN(headerRaw) - 1, ' characters.'
            CALL RAISE_ERROR(ERRLVL_fatal, 1074, FID_logfile, 0, 0, TRIM(message), UZNOW)
         END IF

         nZQcols(i) = 0                                                              ! initialise nZQcols counter

         ! Robust token counting loop
         headerRaw = ADJUSTL(headerRaw)
         DO WHILE (LEN_TRIM(headerRaw) > 0)
            pos = INDEX(headerRaw, " ")
            IF (pos == 0) THEN
               headerRaw = ""                                                      ! No more spaces, reached the last element
            ELSE
               headerRaw = ADJUSTL(headerRaw(pos + 1:))                              ! Advance string past space
            END IF
            nZQcols(i) = nZQcols(i) + 1
         END DO

         DO j = 1, nZQrows(i)
            READ (zqd, *, IOSTAT=ios, IOMSG=emsg)                                     ! read ZQ table as zqd
            CALL errstat_read(ios, location, emsg)
         END DO
      END DO

      maxnumberRows = MAXVAL(nZQrows)
      maxnumberCols = MAXVAL(nZQcols)

      ! allocate array dimensions using maxnumberRows and maxnumberCols
      ALLOCATE (ZQ(maxnumberRows, maxnumberCols, NoZQTables), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, "ZQ", location, emsg)
      ALLOCATE (headerRawArray(maxnumberCols, NoZQTables), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, "headerRawArray", location, emsg)
      ALLOCATE (headerCharArray(maxnumberCols, NoZQTables), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, "headerCharArray", location, emsg)
      ALLOCATE (headerRealArray(maxnumberCols, NoZQTables), STAT=ios, ERRMSG=emsg)
      CALL errstat_alloc(ios, "headerRealArray", location, emsg)
      REWIND (zqd, IOSTAT=ios, IOMSG=emsg)
      CALL errstat_rewind(ios, fid=zqd, iomsg=emsg)

      ! read ZQ metadata
      READ (zqd, *, IOSTAT=ios)                                                        ! skip line 1
      READ (zqd, *, IOSTAT=ios)                                                        ! skip line 2

      DO i = 1, NoZQTables

         zcol(i) = 2                                                                 ! set zcol=2 to start with

         READ (zqd, *, IOSTAT=ios, IOMSG=emsg)                                        ! skip line 3
         CALL errstat_read(ios, location, emsg)
         READ (zqd, *, IOSTAT=ios, IOMSG=emsg) ZQTableRef                             ! read line 4
         CALL errstat_read(ios, location, emsg)
         READ (zqd, *, IOSTAT=ios, IOMSG=emsg)                                        ! skip line 5
         CALL errstat_read(ios, location, emsg)
         READ (zqd, *, IOSTAT=ios, IOMSG=emsg) ZQTableLink(i)                         ! read line 6
         CALL errstat_read(ios, location, emsg)
         READ (zqd, *, IOSTAT=ios, IOMSG=emsg)                                        ! skip line 7
         CALL errstat_read(ios, location, emsg)
         READ (zqd, *, IOSTAT=ios, IOMSG=emsg) ZQTableFace(i)                         ! read line 8
         CALL errstat_read(ios, location, emsg)
         READ (zqd, *, IOSTAT=ios, IOMSG=emsg)                                        ! skip line 9
         CALL errstat_read(ios, location, emsg)
         READ (zqd, *, IOSTAT=ios, IOMSG=emsg) ZQTableOpHour(i)                       ! read line 10
         CALL errstat_read(ios, location, emsg)

         READ (zqd, *, IOSTAT=ios)                                                    ! skip line 11
         READ (zqd, *, IOSTAT=ios)                                                    ! skip line 12
         READ (zqd, *, IOSTAT=ios)                                                    ! skip line 13
         READ (zqd, "(A)", IOSTAT=ios, IOMSG=emsg) headerRaw                          ! read line 14
         CALL errstat_read(ios, location, emsg)

         ! convert headerRaw to headerRawArray
         headerRaw = ADJUSTL(headerRaw)
         DO j = 1, nZQcols(i)
            pos = INDEX(headerRaw, " ")
            IF (pos == 0) pos = LEN_TRIM(headerRaw) + 1
            IF (pos - 1 > LENGTH_HEADER) THEN
               WRITE (message, '(A,I0,3A,I0,A)') 'Column header of ZQ table ', i, ' is too long: "', &
                  headerRaw(1:MIN(pos - 1, 80)), '"; the limit is ', LENGTH_HEADER, ' characters.'
               CALL RAISE_ERROR(ERRLVL_fatal, 1074, FID_logfile, ZQTableLink(i), 0, TRIM(message), UZNOW)
            END IF
            headerRawArray(j, i) = headerRaw(1:pos - 1)
            IF (pos <= LEN(headerRaw)) THEN
               headerRaw = ADJUSTL(headerRaw(pos + 1:))
            ELSE
               headerRaw = ""
            END IF
         END DO

         ! convert headerRawArray to headerCharArray and then headerRealArray e.g. 'ZQ>96.8' -> 96.80
         headerCharArray(1, i) = 'Z'                                                  ! set the col/row header as 'Z'
         DO j = 2, nZQcols(i)
            pos = INDEX(headerRawArray(j, i), '>')
            headerCharArray(j, i) = headerRawArray(j, i) (pos + 1:)
            READ (headerCharArray(j, i), *, IOSTAT=ios, IOMSG=emsg) headerRealArray(j, i)
            CALL errstat_read(ios, location, emsg)
         END DO

         DO j = 1, nZQrows(i)
            READ (zqd, *, IOSTAT=ios, IOMSG=emsg) (ZQ(j, k, i), k=1, nZQcols(i))
            CALL errstat_read(ios, location, emsg)
         END DO

         CALL check_ZQTable(i)

         ! write ZQTables to fid_ZQ_log.fort
         ios = 0
         IF (ios == 0) WRITE (fid_ZQ_log, *, IOSTAT=ios, IOMSG=emsg) 'ZQTableRef   =', ZQTableRef
         IF (ios == 0) WRITE (fid_ZQ_log, *, IOSTAT=ios, IOMSG=emsg) 'ZQTableLink  =', ZQTableLink(i)
         IF (ios == 0) WRITE (fid_ZQ_log, *, IOSTAT=ios, IOMSG=emsg) 'ZQTableFace  =', ZQTableFace(i)
         IF (ios == 0) WRITE (fid_ZQ_log, *, IOSTAT=ios, IOMSG=emsg) 'ZQTableOpHour=', ZQTableOpHour(i)
         IF (ios == 0) WRITE (fid_ZQ_log, *, IOSTAT=ios, IOMSG=emsg) 'nZQcols      =', nZQcols(i)
         IF (ios == 0) WRITE (fid_ZQ_log, *, IOSTAT=ios, IOMSG=emsg) 'nZQrows      =', nZQrows(i)

         ! Uses the modern unlimited repeat formatter "(*(...))"
         headerWidth = MAX(9, MAXVAL(LEN_TRIM(headerRawArray(1:nZQcols(i), i))))
         IF (ios == 0) WRITE (fid_ZQ_log, '(A, *(1X, A))', IOSTAT=ios, IOMSG=emsg) 'ZQ headers: ', &
            headerRawArray(1:nZQcols(i), i) (1:headerWidth)

         DO printRow = 1, nZQrows(i)
            IF (ios == 0) WRITE (fid_ZQ_log, '(*(F12.3))', IOSTAT=ios, IOMSG=emsg) (ZQ(printRow, printCol, i), printCol=1, nZQcols(i))
         END DO
         CALL errstat_write(ios, location//' (ZQ table log)', emsg, 'output_readZQTable.txt')
      END DO

      CLOSE (zqd, IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileclose(ios, fid=zqd, iomsg=emsg)

      CLOSE (fid_ZQ_log, IOSTAT=ios, IOMSG=emsg)
      CALL errstat_fileclose(ios, 'output_readZQTable.txt', iomsg=emsg)

      RETURN

   END SUBROUTINE ReadZQTable

   !---------------------------------------------------------------------------
   !> Checks that the levels and the thresholds of a ZQ table increase.
   !!
   !! The lookup relies on this order. A table that does not fulfil it stops the
   !! run with error 1074.
   !!
   !! @history
   !! | Date | Author | Version | Description |
   !! |:-----|:-------|:--------|:------------|
   !! | 2026-12-23 | SvB | - | Initial version. |
   !! @endhistory
   SUBROUTINE check_ZQTable(ZQref)

      ! IO variables
      INTEGER(kind=I_P), INTENT(IN)   :: ZQref    !! Index of the ZQ table.

      ! general variables
      INTEGER(kind=I_P)               :: i        !! Row or column loop index.
      CHARACTER(LEN=LENGTH_LINE)      :: message  !! Text of an error.

      ! Code -----------------------------------------------------------------

      IF (nZQrows(ZQref) < 1 .OR. nZQcols(ZQref) < 2) THEN
         WRITE (message, '(A,I0,A)') 'ZQ table ', ZQref, ' needs at least one row and one column with a threshold.'
         CALL RAISE_ERROR(ERRLVL_fatal, 1074, FID_logfile, ZQTableLink(ZQref), 0, TRIM(message), UZNOW)
      END IF

      DO i = 2, nZQrows(ZQref)
         IF (ZQ(i, 1, ZQref) <= ZQ(i - 1, 1, ZQref)) THEN
            WRITE (message, '(A,I0,A,I0,2(A,F0.3),A)') 'ZQ table ', ZQref, ': the levels must increase, but row ', i, &
               ' is at ', ZQ(i, 1, ZQref), ' m, after a row at ', ZQ(i - 1, 1, ZQref), ' m.'
            CALL RAISE_ERROR(ERRLVL_fatal, 1074, FID_logfile, ZQTableLink(ZQref), 0, TRIM(message), UZNOW)
         END IF
      END DO

      DO i = 3, nZQcols(ZQref)
         IF (headerRealArray(i, ZQref) <= headerRealArray(i - 1, ZQref)) THEN
            WRITE (message, '(A,I0,A,I0,2(A,F0.3),A)') 'ZQ table ', ZQref, ': the thresholds must increase, but column ', i, &
               ' has ', headerRealArray(i, ZQref), ' m, after a column with ', headerRealArray(i - 1, ZQref), ' m.'
            CALL RAISE_ERROR(ERRLVL_fatal, 1074, FID_logfile, ZQTableLink(ZQref), 0, TRIM(message), UZNOW)
         END IF
      END DO

   END SUBROUTINE check_ZQTable

   !---------------------------------------------------------------------------
   !> Returns downstream discharge from a reservoir ZQ lookup table.
   !!
   !! The function selects the active discharge column for `ZQref` when a new
   !! operating day is crossed, using `ZQTableOpHour` and the current SHETRAN
   !! time. It then interpolates linearly between the two rows that enclose the
   !! stage, and returns the slope between them for the implicit solution. Below
   !! the first row, the discharge is that of the first row. A level above the last
   !! row stops the run with error 1074.
   !!
   !! Column selection is stepwise: on a sluice-operation boundary the highest
   !! header threshold lower than the current upstream stage is selected and
   !! held until the next operation boundary. If the stage is not above the
   !! lowest threshold, the column stays as it is, with warning 1074.
   !!
   !! @history
   !! | Date | Author | Version | Description |
   !! |:-----|:-------|:--------|:------------|
   !! | 2020 | DH/SB | SHETRAN 4.4.6.Res2 | Added reservoir ZQ lookup-table support; the routine was originally the `ZQTable` subroutine and was changed to the `get_ZQTable_value` function shortly afterwards. |
   !! | 2026-12-23 | SvB | - | A level above the table is fatal; before, the discharge was -999 m3/s. The warning about a level below the lowest threshold goes to the PRI file. |
   !! | 2026-12-30 | SvB | - | Interpolates between the rows, and returns the slope of the table. Before, the discharge was that of the next higher row. |
   !! @endhistory
   !!
   !! @note This routine uses `UZNOW`, `OCNOW`, `ZQTableOpHour`,
   !! `headerRealArray`, `nZQcols`, `nZQrows`, `zcol`, and `ZQ` from module or
   !! imported state.
   !! @endnote
   !!
   FUNCTION get_ZQTable_value(ZQref, zu, slope) RESULT(qd)

      ! IO variables
      INTEGER(kind=I_P), INTENT(IN)   :: ZQref    !! Index of the ZQ table to use for this reservoir/channel link.
      REAL(kind=R8P), INTENT(IN)      :: Zu       !! Upstream water level or stage used to query the ZQ table.
      REAL(kind=R8P), INTENT(OUT)     :: slope    !! Change of the discharge with the upstream level (m2/s), at least 0.
      REAL(kind=R8P)                  :: Qd       !! Downstream discharge returned from the selected ZQ table column.

      ! general variables
      INTEGER(kind=I_P)               :: i        !! Row or column loop index.
      INTEGER(kind=I_P)               :: col      !! Selected column.
      REAL(kind=R8P)                  :: height   !! Difference of the levels of two rows (m).
      REAL(kind=R8P)                  :: weight   !! Weight of the upper row, 0 to 1.
      CHARACTER(LEN=LENGTH_LINE)      :: message  !! Text of an error or warning.

      ! Code -----------------------------------------------------------------

      IF (Zu > ZQ(nZQrows(ZQref), 1, ZQref)) THEN
         WRITE (message, '(A,I0,2(A,F0.3),A)') 'Water level above ZQ table ', ZQref, ': level ', Zu, &
            ' m, last table row ', ZQ(nZQrows(ZQref), 1, ZQref), ' m'
         CALL RAISE_ERROR(ERRLVL_fatal, 1074, FID_logfile, ZQTableLink(ZQref), 0, TRIM(message), UZNOW)
      END IF

      ! start sluice operation loop
      IF (INT(UZNOW + ZQTableOpHour(ZQref))/24 >                            &
      &           INT(OCNOW + ZQTableOpHour(ZQref))/24) THEN               ! if current day integer > previous day INT(UZNOW), then operate sluices:
         !WRITE(778, *), 'new day'                                            ! write for test purposes

         ! select weir equation (Zcol) based on which range of stages Zu falls into
         DO i = nZQcols(ZQref), 2, -1                                        ! start loop in descending order of ZQ thresholds
            IF (Zu > headerRealArray(i, ZQref)) THEN                          ! test if Zu > ZQ threshold
               zcol(ZQref) = i                                             ! if TRUE, then pass i (nZQcol) to zcol...
               EXIT                                                        ! ...and exit
            ELSEIF (Zu > headerRealArray(2, ZQref)) THEN                      ! elseif Zu is greater than the minimum ZQ threshold ->restart loop
            ELSE                                                            ! else Zu is below threshold, raise warning and exit loop
               WRITE (message, '(A,I0,2(A,F0.3),A)') 'Water level not above the lowest threshold of ZQ table ', ZQref, &
                  ': level ', Zu, ' m, threshold ', headerRealArray(2, ZQref), ' m'
               CALL RAISE_ERROR(ERRLVL_warn, 1074, FID_logfile, ZQTableLink(ZQref), 0, TRIM(message), UZNOW)
               EXIT
            END IF
         END DO
      END IF                                                                   ! end sluice operation loop

      ! interpolate between the two rows that enclose Zu; below the first row, its discharge
      col = zcol(ZQref)
      Qd = ZQ(1, col, ZQref)
      slope = 0.0_R8P
      IF (Zu > ZQ(1, 1, ZQref)) THEN
         DO i = 2, nZQrows(ZQref)
            IF (Zu <= ZQ(i, 1, ZQref)) EXIT
         END DO
         height = ZQ(i, 1, ZQref) - ZQ(i - 1, 1, ZQref)
         weight = (Zu - ZQ(i - 1, 1, ZQref))/height
         Qd = (1.0_R8P - weight)*ZQ(i - 1, col, ZQref) + weight*ZQ(i, col, ZQref)
         slope = MAX((ZQ(i, col, ZQref) - ZQ(i - 1, col, ZQref))/height, 0.0_R8P)
      END IF

   END FUNCTION get_ZQTable_value

END MODULE ZQmod
