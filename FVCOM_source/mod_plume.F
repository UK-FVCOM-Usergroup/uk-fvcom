! ---------------------------------------------------------------------
! This model estimates the flux of tracer from a point release at the
! bottom. It is based on idealized physics proposed by Morton, Talyer &
! Turner, 1956: "Turbulent gravitational convection" (the MTT model)
      
! The tracer flux at the fluid-source interface is read, the model
! estimates the depth the plume will reach a hydrostatically stable
! configuration based on entrainment of water from the sides.
! A net flux of temperature, salinity and tracer is
! released at the depth predicted by the MTT model.

! Important note!:
! ---
! MTT theory assumes that the buoyancy flux and stratification is
! independent of time. However, the stratification changes with 
! with time in FVCOM, and this module updates the source buoyancy flux
! continuously since the sea water density changes with time.
!  This plume model assumes that the plume adapts to the changing 
! environment and reaches a stable configuration instantaneously. 
! This is not the case in nature, and should be accounted for in 
! the future development of this code.
       
! Copyright (c) Akaplan-niva 2019
! ----------------------------------------------------------------------
! REVISION HISTORY:
! Original authors: Håvard Espenes     (hes@akvaplan.niva.no)
!                   Qin Zhou           (qin@akvaplan.niva.no)
!                   Ole Anders Nøst    (oan@akvaplan.niva.no)
!                   -> March 2019

! Ps. To use this module, you must activate both "PLUME" and
!     "PLUME_CALCULATED" when you compile the code.

# if defined (PLUME_CALCULATED)
MODULE MOD_PLUME
    USE ALL_VARS
    USE MOD_UTILS
    USE MOD_PREC
# if defined (MULTIPROCESSOR)
    USE MOD_PAR
# endif
    IMPLICIT NONE
    SAVE
	
    CHARACTER(LEN=16) :: PLUME_MODEL = 'MTT'
    REAL(SP) :: LAGRANGIAN_MAX_SD = 350._SP
    ! Lagrangian elements with strong bending: 'none' (unchanged), 'stop' (end
    ! the plume when radius > radius of curvature R) or 'um3' (scale the
    ! entrainment by R/diameter when R < diameter)
    CHARACTER(LEN=8) :: PLUME_OVERLAP = 'none'
    ! Merging of jets from multiport diffusers: 'sudden' or 'gradual'
    CHARACTER(LEN=8) :: PLUME_MERGE = 'sudden'
    ! Compass bearing of the diffuser line (degrees). Unset: across the current.
    REAL(SP) :: PLUME_DIFFUSOR_BEARING = -999._SP
    ! Diffuser rows (lagrangian): ports in a row share direction and radius.
    ! Angles are as for PLUME_VERTICAL_ANGLE and PLUME_HORIZONTAL_ANGLE.
    INTEGER, PARAMETER :: MAX_PORT_ROWS = 10
    INTEGER :: PLUME_PORT_COUNT(MAX_PORT_ROWS) = 0
    REAL(SP) :: PLUME_PORT_VANGLE(MAX_PORT_ROWS) = 90._SP
    REAL(SP) :: PLUME_PORT_HANGLE(MAX_PORT_ROWS) = 0._SP
    REAL(SP) :: PLUME_PORT_RADIUS(MAX_PORT_ROWS) = 0._SP
    LOGICAL PLUME_CALCULATE_ON
    LOGICAL PLUME_DIFFUSOR_ON
    INTEGER(SP) :: PLUME_RELEASE_NODEID          ! GLOBAL NODE ID WHERE PLUME IS RELEASED
    INTEGER(SP) :: PLUME_RELEASE_SIGMALAYER      ! THE SIGMA LAYER WHERE PLUME IS RELEASED
    REAL(SP)    :: PLUME_DIFFUSOR_UP             ! Number of upward ports
    REAL(SP)    :: PLUME_DIFFUSOR_DOWN           ! Number of downward ports
    REAL(SP)    :: PLUME_DIFFUSOR_DISTANCE       ! Distance between diffusors
    REAL(SP)    :: PLUME_DIFFUSOR_RADIUS         ! Radius of the plume source
    REAL(SP)    :: PLUME_DIFFUSOR_DEPTH          ! Depth between bottom and diffusor
    ! PIPE_RADIUS here is a fallback for pre-09 run files only.

    NAMELIST /NML_PLUME_CALCULATED/            &
    & PLUME_MODEL, LAGRANGIAN_MAX_SD, PLUME_CALCULATE_ON,                      &
    & PLUME_OVERLAP,                           &
    & PLUME_MERGE, PLUME_DIFFUSOR_BEARING,     &
    & PLUME_PORT_COUNT, PLUME_PORT_VANGLE,     &
    & PLUME_PORT_HANGLE, PLUME_PORT_RADIUS,    &
    & PLUME_DIFFUSOR_ON,                       &
    & PLUME_DIFFUSOR_UP,                       &
    & PLUME_DIFFUSOR_DOWN,                     &
    & PLUME_DIFFUSOR_DISTANCE,                 &
    & PLUME_DIFFUSOR_RADIUS,                   &
    & PLUME_DIFFUSOR_DEPTH,                    &
    & PIPE_RADIUS
	
    ! Fluxes describe one of JETS identical rising jets. After coalescence
    ! they describe the entire plume and JETS is one.
    TYPE, PRIVATE :: PLUME_STATE
       REAL(SP) :: Q     ! Volume flux [m^3/s]
       REAL(SP) :: M     ! Kinematic momentum flux Q*u [m^4/s^2]
       REAL(SP) :: B     ! Buoyancy flux Q*g_reduced [m^4/s^3]
       REAL(SP) :: JETS  ! Number of identical jets
    END TYPE PLUME_STATE

    TYPE, PRIVATE :: LAGRANGIAN_STATE
       REAL(DP) :: Q, TEMP, SALT, VEL(3)=0, OFFSET(2)=0, DEPTH=-1, JETS=1
       REAL(DP) :: LENGTH=0, DS=0, OLD_DIR(2)=0, OLD_B=0, OLD_GP=0
       INTEGER :: START, STEPS=0
       LOGICAL :: TURNED=.FALSE.
    END TYPE LAGRANGIAN_STATE

    PRIVATE :: LAGRANGIAN_RATE, LAGRANGIAN_NEIGHBOUR, LAGRANGIAN_SEGMENT
    PRIVATE :: SOURCE_BUOYANCY, ADVANCE_PLUME, CURVATURE, MERGED_SECTION
    CONTAINS

!==============================================================================|
!   Input Parameters for the Plume Model                
!==============================================================================|

      SUBROUTINE PLUME_CALCULATE_NAMELIST_INITIALIZE
      USE control, only : casename
      IMPLICIT NONE
      
      PLUME_MODEL = 'MTT'
      LAGRANGIAN_MAX_SD = 350._SP
      PLUME_OVERLAP = 'none'
      PLUME_MERGE = 'sudden'
      PLUME_DIFFUSOR_BEARING = -999._SP
      PLUME_PORT_COUNT = 0
      PLUME_PORT_VANGLE = 90._SP
      PLUME_PORT_HANGLE = 0._SP
      PLUME_PORT_RADIUS = 0._SP
      PLUME_CALCULATE_ON            =  .FALSE.                
      PLUME_DIFFUSOR_ON             =  .FALSE. 
      PLUME_DIFFUSOR_UP             =  0.0_SP
      PLUME_DIFFUSOR_DOWN           =  0.0_SP
      PLUME_DIFFUSOR_DISTANCE       =  0.0_SP
      PLUME_DIFFUSOR_RADIUS         =  0.0_SP
      PLUME_DIFFUSOR_DEPTH          =  0.0_SP           
      PIPE_RADIUS                   =  0.0_SP
   
      RETURN
      END SUBROUTINE PLUME_CALCULATE_NAMELIST_INITIALIZE
   
!------------------------------------------------------------------------------|
      SUBROUTINE PLUME_CALCULATE_NAMELIST_PRINT
      USE CONTROL, ONLY : IPT
   
      IMPLICIT NONE
      
      WRITE(UNIT=IPT,NML=NML_PLUME_CALCULATED)
   
      RETURN
      END SUBROUTINE PLUME_CALCULATE_NAMELIST_PRINT  
   
!------------------------------------------------------------------------------|
      SUBROUTINE PLUME_CALCULATE_NAMELIST_READ    
      USE CONTROL, ONLY : casename,NMLUNIT
      USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
      
      IMPLICIT NONE
   
      INTEGER :: IOS, I
      CHARACTER(LEN=120) :: FNAME
      CHARACTER(LEN=160) :: PATHNFILE
   
      IF(DBG_SET(DBG_SBR)) &
      & WRITE(IPT,*) "Subroutine Begins: Read_Plume_Calculate_Namelist;"

      IOS = 0

      FNAME = "./"//trim(casename)//"_run.nml"

      CALL FOPEN(NMLUNIT,trim(FNAME),'cfr')

   !READ NAME LIST FILE
      REWIND(NMLUNIT)

      ! NAME_LIST_READ has already saved the individual NML_PLUME values.
      ! Never use the last source as the default for a different pipe.
      PIPE_RADIUS = 0._SP
      READ(UNIT=NMLUNIT, NML=NML_PLUME_CALCULATED,IOSTAT=ios)
      if(ios .NE. 0 ) Then
        if(DBG_SET(dbg_log)) write(UNIT=IPT,NML=NML_PLUME_CALCULATED) 
        Call Fatal_error("Can Not Read NameList NML_PLUME_CALCULATED from file: "//trim(FNAME))
        !"
      end if
      CLOSE(NMLUNIT)
      IF (PLUME_OVERLAP /= 'none' .AND. PLUME_OVERLAP /= 'stop' .AND. PLUME_OVERLAP /= 'um3') &
           CALL FATAL_ERROR("PLUME_OVERLAP must be 'none', 'stop' or 'um3'")
      IF (PLUME_MERGE /= 'sudden' .AND. PLUME_MERGE /= 'gradual') &
           CALL FATAL_ERROR("PLUME_MERGE must be 'sudden' or 'gradual'")

      IF (ANY(PLUME_PORT_COUNT /= 0)) THEN
         IF (PLUME_MODEL /= 'lagrangian' .OR. .NOT.PLUME_DIFFUSOR_ON) CALL FATAL_ERROR( &
              "PLUME_PORT_COUNT requires lagrangian with PLUME_DIFFUSOR_ON")
         IF (ANY(PLUME_PORT_COUNT < 0) .OR. ANY(PLUME_PORT_COUNT > 0 .AND. &
              (PLUME_PORT_RADIUS <= 0 .OR. ABS(PLUME_PORT_VANGLE) > 90 .OR. &
               PLUME_PORT_HANGLE < 0 .OR. PLUME_PORT_HANGLE > 360))) &
              CALL FATAL_ERROR("Invalid plume port row count, radius or angle")
      END IF

      ! Resolve the legacy default once on each rank. A supplied radius
      ! must be valid even when a legacy value is present.
      IF (ALLOCATED(PLUMES) .AND. .NOT.PLUME_DIFFUSOR_ON) THEN
         DO I = 1,SIZE(PLUMES)
            IF (PLUMES(I)%RADIUS == PIPE_RADIUS_UNSET) PLUMES(I)%RADIUS = PIPE_RADIUS
            IF (.NOT.IEEE_IS_FINITE(PLUMES(I)%RADIUS) .OR. PLUMES(I)%RADIUS <= ZERO) &
                 CALL FATAL_ERROR("Set a positive PIPE_RADIUS in PLUME_INFO_FILE for",PLUMES(I)%NAME)
         END DO
      END IF
      END SUBROUTINE PLUME_CALCULATE_NAMELIST_READ

!==============================================================================|
! Allocate variables output from the plume model	
!==============================================================================|
      SUBROUTINE PLUME_CALCULATE_INIT
      ALLOCATE(FLXPLM(0:MT,KB)) ;            FLXPLM     =   ZERO !  
      ALLOCATE(TPLM(0:MT,KB)) ;              TPLM       =   ZERO ! 
      ALLOCATE(SPLM(0:MT,KB)) ;              SPLM       =   ZERO !

!==============================================================================|
      END SUBROUTINE PLUME_CALCULATE_INIT
!==============================================================================|

!==============================================================================|
  ! FVCOM stores (density - 1000)/1000. Evaluate the source at the
  ! same pressure as the ambient water (DENS1 takes dbar, DENS3 bar).
  REAL(SP) FUNCTION SOURCE_BUOYANCY(SALT, TEMP, DEPTH, GRAVITY, AMBIENT, FLOW)
    USE EQS_OF_STATE
    IMPLICIT NONE
    REAL(SP), INTENT(IN) :: SALT, TEMP, DEPTH, GRAVITY, AMBIENT, FLOW
    REAL(SP) :: S_SRC(1), T_SRC(1), PRESSURE(1), RHO_SRC(1)

    S_SRC = SALT
    T_SRC = TEMP
    SELECT CASE (SEA_WATER_DENSITY_FUNCTION)
    CASE (SW_DENS1)
       PRESSURE = GRAVITY*1.025_SP*DEPTH*0.1_SP
       CALL FOFONOFF_MILLARD(S_SRC,T_SRC,PRESSURE,0.0_SP,RHO_SRC)
    CASE (SW_DENS2)
       CALL DENS2G(S_SRC,T_SRC,RHO_SRC)
    CASE (SW_DENS3)
       PRESSURE = GRAVITY*1.025_SP*DEPTH*0.01_SP
       CALL JACKET_MCDOUGALL(S_SRC,T_SRC,PRESSURE,RHO_SRC)
    CASE DEFAULT
       CALL FATAL_ERROR("Unsupported plume density function",SEA_WATER_DENSITY_FUNCTION)
    END SELECT
    SOURCE_BUOYANCY = GRAVITY*FLOW*(AMBIENT-RHO_SRC(1))/(1.0_SP+AMBIENT)
  END FUNCTION SOURCE_BUOYANCY

  ! Advance from one layer centre to the next using the same MTT equations
  ! for a pipe, individual diffuser jets and the combined plume.
  SUBROUTINE ADVANCE_PLUME(STATE, LAYER_DZ, N2, SPACING, ENTRAINED, REACHED)
    USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
    IMPLICIT NONE
    TYPE(PLUME_STATE), INTENT(INOUT) :: STATE
    REAL(SP), INTENT(IN) :: LAYER_DZ, N2, SPACING
    REAL(SP), INTENT(OUT) :: ENTRAINED
    LOGICAL, INTENT(OUT) :: REACHED
    REAL(SP), PARAMETER :: ENTCOEF = 0.07_SP
    INTEGER, PARAMETER :: DIFFUSER_STEPS = 10
    TYPE(PLUME_STATE) :: TRIAL
    REAL(SP) :: DZ_STEP, M2_NEW
    INTEGER :: STEP, NSTEPS

    ! A failed substep leaves both the last reachable state and the
    ! surrounding water unchanged, even if the jets have just merged.
    REACHED = .FALSE.
    ENTRAINED = 0.0_SP
    TRIAL = STATE
    NSTEPS = MERGE(DIFFUSER_STEPS,1,STATE%JETS > 1.0_SP)
    DZ_STEP = LAYER_DZ/REAL(NSTEPS,SP)
    DO STEP = 1,NSTEPS
       ! MTT (1956), eq. (3), with fluxes integrated over pi*b**2.
       ! Evaluate all three derivatives at the start of the substep.
       M2_NEW = TRIAL%M**2 + 2.0_SP*TRIAL%B*TRIAL%Q*DZ_STEP
       IF (.NOT.IEEE_IS_FINITE(M2_NEW)) CALL FATAL_ERROR("Non-finite plume momentum")
       IF (M2_NEW <= 0.0_SP) RETURN
       TRIAL%B = TRIAL%B - N2*TRIAL%Q*DZ_STEP
       TRIAL%Q = TRIAL%Q + 2.0_SP*ENTCOEF*SQRT(REAL(PI,SP)*TRIAL%M)*DZ_STEP
       TRIAL%M = SQRT(M2_NEW)

       ! When radii touch, sum volume, momentum and buoyancy fluxes.
       ! Finish this layer with the remaining substeps at the same dz.
       IF (TRIAL%JETS <= 1.0_SP) CYCLE
       IF (TRIAL%Q/SQRT(REAL(PI,SP)*TRIAL%M) >= SPACING/2.0_SP) THEN
          TRIAL%Q = TRIAL%Q*TRIAL%JETS
          TRIAL%M = TRIAL%M*TRIAL%JETS
          TRIAL%B = TRIAL%B*TRIAL%JETS
          TRIAL%JETS = 1.0_SP
       END IF
    END DO

    ENTRAINED = TRIAL%JETS*TRIAL%Q-STATE%JETS*STATE%Q
    STATE = TRIAL
    REACHED = .TRUE.
  END SUBROUTINE ADVANCE_PLUME

  SUBROUTINE CHECK_PIPE_SOURCE(PIPE)
    USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
    TYPE(PLUMETYPE), INTENT(IN) :: PIPE
    IF (.NOT.IEEE_IS_FINITE(PIPE%HEIGHT)) CALL FATAL_ERROR("Non-finite PLUME_F",PIPE%NAME)
    IF (PIPE%HEIGHT /= -1._SP .AND. PIPE%HEIGHT <= ZERO) &
         CALL FATAL_ERROR("Set positive PLUME_F or omit it for a sigma layer",PIPE%NAME)
    IF (.NOT.IEEE_IS_FINITE(PIPE%VERTICAL_ANGLE) .OR. .NOT.IEEE_IS_FINITE(PIPE%HORIZONTAL_ANGLE)) &
         CALL FATAL_ERROR("Non-finite plume angle",PIPE%NAME)
    IF (ABS(PIPE%VERTICAL_ANGLE) > 90._DP) &
         CALL FATAL_ERROR("PLUME_VERTICAL_ANGLE must be in [-90,90] degrees",PIPE%NAME)
    IF (PIPE%HORIZONTAL_ANGLE < 0._DP .OR. PIPE%HORIZONTAL_ANGLE > 360._DP) &
         CALL FATAL_ERROR("PLUME_HORIZONTAL_ANGLE must be in [0,360] degrees",PIPE%NAME)
    IF (PLUME_MODEL /= 'lagrangian' .OR. PLUME_DIFFUSOR_ON) THEN
       IF (PIPE%HEIGHT /= -1._SP .OR. PIPE%VERTICAL_ANGLE /= 90._DP .OR. PIPE%HORIZONTAL_ANGLE /= 0._DP) &
            CALL FATAL_ERROR("Pipe height and direction require lagrangian with diffusor off",PIPE%NAME)
    END IF
  END SUBROUTINE CHECK_PIPE_SOURCE

  ! Unit vector in model x,y,z. Elevation above horizontal, bearing clockwise
  ! from +y (grid north). Keep axes exact for vertical and cardinal jets.
  PURE FUNCTION PIPE_DIRECTION(ELEVATION,BEARING) RESULT(DIR)
    REAL(DP), INTENT(IN) :: ELEVATION, BEARING
    REAL(DP) :: DIR(3), HORIZONTAL
    HORIZONTAL = COS(ELEVATION*DEG2RAD)
    DIR = [HORIZONTAL*SIN(BEARING*DEG2RAD), HORIZONTAL*COS(BEARING*DEG2RAD), SIN(ELEVATION*DEG2RAD)]
    WHERE (ABS(DIR) < 4*EPSILON(1._DP)) DIR = 0._DP
  END FUNCTION PIPE_DIRECTION

  ! Lagrangian water plume under the Boussinesq approximation. Positive z is up.
  ! Divide element volume and momentum by the fixed h/speed time scale.
  ! q is TOTAL flow, including before identical vertical ports coalesce.
  REAL(DP) FUNCTION LAGRANGIAN_RATE(P,CURRENT,GP,B,SPEED,A) RESULT(RATE)
    TYPE(LAGRANGIAN_STATE), INTENT(IN) :: P
    ! Gradual merging: exposed arc, projected width and curvature factors.
    REAL(DP), OPTIONAL, INTENT(IN) :: A(3)
    REAL(DP) :: ARC, WIDTH, BEND
    REAL(DP), INTENT(IN) :: CURRENT(2), GP, B, SPEED
    REAL(DP), PARAMETER :: AJ=0.057_DP, AFR=0.544_DP, LIMIT=AFR/0.028_DP
    REAL(DP) :: UA, US, REL, SINE, COSINE, CROSS, FR2, AP, ALPHA, PROJECTED, OLD_COS
    UA = SQRT(SUM(CURRENT**2))
    US = DOT_PRODUCT(P%VEL(1:2),CURRENT)/SPEED
    REL = ABS(SPEED-US)
    SINE = P%VEL(3)/SPEED
    AP = 0
    IF (ABS(GP*SINE) > 1.E-15_DP) THEN
       FR2 = 4*REL**2*SQRT(2._DP)*1.2_DP**2/(ABS(GP)*B*(1+1.2_DP**2))
       IF (FR2 > LIMIT*ABS(SINE)) THEN
          AP = SIGN(AFR,GP)*SINE/FR2
       ELSE
          AP = SIGN(0.083_DP-AJ,GP)*FR2/(LIMIT*SINE)
       END IF
    END IF
    ALPHA = SQRT(2._DP)*(AJ+AP)*2*SPEED/(REL+SPEED)
    ARC = 1
    WIDTH = 1
    BEND = 1
    IF (PRESENT(A)) THEN
       ARC = A(1)
       WIDTH = A(2)
       BEND = A(3)
    END IF
    RATE = 2*PI*B*ALPHA*REL*ARC
    IF (UA > 0) THEN
       COSINE = MAX(-1._DP,MIN(1._DP,US/UA))
       CROSS = SQRT(MAX(0._DP,1-COSINE**2))
       IF (CROSS > 1.E-9_DP) THEN
          PROJECTED = 2*B*CROSS*WIDTH
          IF (P%DS > 0.001_DP*B) THEN
             OLD_COS = DOT_PRODUCT(P%OLD_DIR,CURRENT)/UA
             PROJECTED = PROJECTED+PI*B*(ARC*(B-P%OLD_B)*COSINE &
                     +BEND*0.5_DP*B*(COSINE-OLD_COS))/P%DS
          END IF
          RATE = MAX(RATE,UA*PROJECTED)
       END IF
    END IF
    RATE = RATE*SPEED*P%JETS
  END FUNCTION LAGRANGIAN_RATE

  ! Curvature (1/m) of the centreline from the momentum equation,
  ! dV/dt = (dQ/dt)/Q*(current-V) + GP*z
  PURE REAL(DP) FUNCTION CURVATURE(VEL,CURRENT,GP,DILUTION_RATE) RESULT(KAPPA)
    REAL(DP), INTENT(IN) :: VEL(3), CURRENT(2), GP, DILUTION_RATE
    REAL(DP) :: ACC(3), SPEED2
    SPEED2 = SUM(VEL**2)
    ACC = DILUTION_RATE*([CURRENT(1),CURRENT(2),0._DP]-VEL)
    ACC(3) = ACC(3)+GP
    ACC = ACC-DOT_PRODUCT(ACC,VEL)/SPEED2*VEL
    KAPPA = SQRT(SUM(ACC**2))/SPEED2
  END FUNCTION CURVATURE

  ! Mean cross-section of a row of JETS jets, cut midway between neighbours
  ! (distance HALF). The two end jets are cut on one side only; all share the
  ! radius R. R keeps the mean area of free jets with radius B0, and
  ! phi = acos(HALF/R). A: exposed arc, projected width and curvature factor,
  ! each relative to a free jet of radius R.
  PURE SUBROUTINE MERGED_SECTION(B0,HALF,JETS,R,A)
    REAL(DP), INTENT(IN) :: B0, HALF, JETS
    REAL(DP), INTENT(OUT) :: R, A(3)
    REAL(DP) :: LOW, HIGH, PHI, CUT
    INTEGER :: I
    R = B0
    A = 1
    IF (B0 <= HALF) RETURN
    LOW = B0
    HIGH = B0
    DO I = 1,60
       HIGH = 2*HIGH
       IF (AREA(HIGH) >= PI*B0**2) EXIT
    END DO
    DO I = 1,60
       R = 0.5_DP*(LOW+HIGH)
       IF (AREA(R) > PI*B0**2) THEN
          HIGH = R
       ELSE
          LOW = R
       END IF
    END DO
    PHI = ACOS(HALF/R)
    ! Cut sides per jet, relative to an interior jet.
    CUT = (JETS-1)/JETS
    A(1) = 1-CUT*2*PHI/PI
    A(2) = 1-CUT*(1-HALF/R)
    A(3) = 1-CUT*(2*PHI-SIN(2*PHI))/PI
  CONTAINS
    PURE REAL(DP) FUNCTION AREA(RADIUS)
      REAL(DP), INTENT(IN) :: RADIUS
      REAL(DP) :: ANGLE
      ANGLE = ACOS(MIN(1._DP,HALF/RADIUS))
      AREA = RADIUS**2*(PI-(JETS-1)/JETS*(2*ANGLE-SIN(2*ANGLE)))
    END FUNCTION AREA
  END SUBROUTINE MERGED_SECTION

  ! Move only over mesh edges. Keep the metre offset from the chosen
  ! node, including the part smaller than one control volume.
  SUBROUTINE LAGRANGIAN_NEIGHBOUR(NODE,OFFSET,NEXT)
    INTEGER, INTENT(IN) :: NODE
    REAL(DP), INTENT(INOUT) :: OFFSET(2)
    INTEGER, INTENT(INOUT) :: NEXT
    INTEGER :: L, J, GID
    REAL(DP) :: DELTA(2), BEST(2), DIST2, MIN2
# if defined (SPHERICAL)
    REAL(DP), PARAMETER :: RAD=3.141592653589793_DP/180
# endif
    BEST = OFFSET
    MIN2 = SUM(OFFSET**2)
    DO L = 1,NTSN(NODE)
       J = NBSN(NODE,L)
       IF (J < 1 .OR. J > MT .OR. J == NODE) CYCLE
# if defined (SPHERICAL)
       DELTA(1) = MODULO(REAL(LON(J),DP)-LON(NODE)+180,360._DP)-180
       DELTA(1) = DELTA(1)*COS(0.5_DP*RAD*(REAL(LAT(J),DP)+LAT(NODE)))
       DELTA(2) = REAL(LAT(J),DP)-LAT(NODE)
       DELTA = DELTA*(6371000._DP*RAD)
# else
       DELTA = [REAL(VX(J),DP)-VX(NODE),REAL(VY(J),DP)-VY(NODE)]
# endif
       DIST2 = SUM((OFFSET-DELTA)**2)
       GID = J
# if defined (MULTIPROCESSOR)
       IF (PAR) GID = NGID_X(J)
# endif
       IF (DIST2 < MIN2 .OR. (DIST2 == MIN2 .AND. GID < NEXT)) THEN
          MIN2 = DIST2
          BEST = OFFSET-DELTA
          NEXT = GID
       END IF
    END DO
    OFFSET = BEST
  END SUBROUTINE LAGRANGIAN_NEIGHBOUR

  ! Advance until a control volume changes, or the near field ends.
  ! A new column may have different sigma depths. Track physical depth.
  SUBROUTINE LAGRANGIAN_SEGMENT(P,NODE,GID,SPACING,MAX_LENGTH,K,NEXT,AREA,DONE,TRACE_UNIT)
    USE MOD_PLUME_GRID, ONLY: BED_CONTACT
    INTEGER, OPTIONAL, INTENT(IN) :: TRACE_UNIT
    TYPE(LAGRANGIAN_STATE), INTENT(INOUT) :: P
    INTEGER, INTENT(IN) :: NODE,GID
    REAL(DP), INTENT(IN) :: SPACING,MAX_LENGTH
    INTEGER, INTENT(OUT) :: K,NEXT
    REAL(SP), INTENT(OUT) :: AREA
    LOGICAL, INTENT(OUT) :: DONE
    REAL(DP) :: CURRENT(2), SPEED, B, RATE, STEP, DQ, GP, DZ_CELL, UPPER, LOWER, VNEW(3), W_OLD
    REAL(DP) :: SAFE_STEP,HIT_STEP,DX(2),NEW_DEPTH
    LOGICAL :: BOTTOM
    REAL(SP) :: PRESSURE_DEPTH
    INTEGER :: L, ELEM, ITER
    REAL(DP) :: LOW, HIGH, FACTOR
    REAL(DP) :: A(3), B0, HALF, SIN_LINE
    CHARACTER(LEN=16) :: REASON
    IF (D(NODE) <= ZERO .OR. ART1(NODE) <= ZERO .OR. NTVE(NODE) <= 0) &
         CALL FATAL_ERROR("Lagrangian plume requires wet cells with adjacent elements")
    IF (P%DEPTH < 0) P%DEPTH = -ZZ(NODE,P%START)*D(NODE)
    K = 1
    DO WHILE (K < KBM1)
       IF (P%DEPTH < -REAL(Z(NODE,K+1),DP)*D(NODE)) EXIT
       K = K+1
    END DO
    NEXT = GID
    UPPER = -REAL(Z(NODE,K),DP)*D(NODE)
    LOWER = -REAL(Z(NODE,K+1),DP)*D(NODE)
    DZ_CELL = LOWER-UPPER
    IF (DZ_CELL <= 0) CALL FATAL_ERROR("Invalid sigma interfaces for Lagrangian plume")
    PRESSURE_DEPTH = -ZZ(NODE,K)*D(NODE)
# if defined (ICESHELF)
    PRESSURE_DEPTH = PRESSURE_DEPTH+ZISF(NODE)
# endif
    CURRENT = 0
    DO L = 1,NTVE(NODE)
       ELEM = NBVE(NODE,L)
       CURRENT = CURRENT+[U(ELEM,K),V(ELEM,K)]
    END DO
    CURRENT = CURRENT/NTVE(NODE)
    REASON = "bottom"
    DONE = BED_CONTACT(NODE,P%OFFSET,P%DEPTH,P%VEL,P%Q,P%JETS)
    DO WHILE (.NOT.DONE)
       SPEED = SQRT(SUM(P%VEL**2))
       GP = SOURCE_BUOYANCY(REAL(P%SALT,SP),REAL(P%TEMP,SP),PRESSURE_DEPTH, &
                            GRAV_N(NODE),RHO1(NODE,K),1._SP)
       ! First neutral crossing AFTER vertical momentum has reversed.
       IF (SPEED < 1.E-5_DP .OR. (P%TURNED .AND. GP*P%OLD_GP <= 0)) THEN
          REASON = "neutral return"
          IF (SPEED < 1.E-5_DP) REASON = "stagnation"
          DONE = .TRUE.
          EXIT
       END IF
       B = SQRT(P%Q/(P%JETS*PI*SPEED))
       A = 1
       IF (P%JETS > 1 .AND. PLUME_MERGE == 'gradual') THEN
          ! Effective spacing shrinks as the line turns along the current.
          SIN_LINE = 1
          IF (PLUME_DIFFUSOR_BEARING > -999._SP .AND. NORM2(CURRENT) > 1.E-6_DP) &
               SIN_LINE = ABS(SIN(PLUME_DIFFUSOR_BEARING*DEG2RAD)*CURRENT(2) &
                             -COS(PLUME_DIFFUSOR_BEARING*DEG2RAD)*CURRENT(1))/NORM2(CURRENT)
          HALF = 0.5_DP*SPACING*MAX(SIN_LINE,SIN(20*REAL(DEG2RAD,DP)))
          B0 = B
          CALL MERGED_SECTION(B0,HALF,P%JETS,B,A)
       ELSE IF (P%JETS > 1 .AND. 2*B >= SPACING) THEN
          B = B*SQRT(P%JETS)
          P%JETS = 1
          P%DS = 0  ! no artificial expansion term across the merger
          DONE = BED_CONTACT(NODE,P%OFFSET,P%DEPTH,P%VEL,P%Q,P%JETS)
          IF (DONE) EXIT
       END IF
       IF (PRESENT(TRACE_UNIT) .AND. P%STEPS == 0) &
            WRITE(TRACE_UNIT,*) 'POINT ',GID,K,0._DP,0._DP,P%DEPTH,B,P%Q,P%JETS
       RATE = LAGRANGIAN_RATE(P,CURRENT,GP,B,SPEED,A)
       IF (PLUME_OVERLAP == 'stop') THEN
          IF (CURVATURE(P%VEL,CURRENT,GP,RATE/P%Q)*B > 1) THEN
             REASON = "overlap"
             DONE = .TRUE.
             EXIT
          END IF
       ELSE IF (PLUME_OVERLAP == 'um3') THEN
          IF (2*B*CURVATURE(P%VEL,CURRENT,GP,RATE/P%Q) > 1) THEN
             ! Factor = R/(2b), with R following from the reduced entrainment.
             LOW = 0
             HIGH = 1
             DO ITER = 1,40
                FACTOR = 0.5_DP*(LOW+HIGH)
                IF (FACTOR*2*B*CURVATURE(P%VEL,CURRENT,GP,FACTOR*RATE/P%Q) > 1) THEN
                   HIGH = FACTOR
                ELSE
                   LOW = FACTOR
                END IF
             END DO
             RATE = RATE*LOW
          END IF
       END IF
       ! Resolve radius, cell geometry, acceleration and dilution.
       STEP = MIN(60._DP,MIN(0.1_DP*B,0.05_DP*DZ_CELL,0.1_DP*SQRT(REAL(ART1(NODE),DP)), &
                  MAX_LENGTH-P%LENGTH)/SPEED)
       IF (ABS(GP) > 0) STEP = MIN(STEP,SQRT(0.1_DP*DZ_CELL/ABS(GP)))
       IF (RATE > 0) STEP = MIN(STEP,0.05_DP*P%Q/RATE)
       ! Bracket contact before committing fluxes. Re-evaluate momentum,
       ! radius and depth with the shorter time, including entrainment.
       W_OLD = P%VEL(3)
       CALL TRIAL_STEP
       IF (BOTTOM) THEN
          SAFE_STEP = 0
          HIT_STEP = STEP
          DO L = 1,32
             STEP = (SAFE_STEP+HIT_STEP)/2
             CALL TRIAL_STEP
             IF (BOTTOM) THEN
                HIT_STEP = STEP
             ELSE
                SAFE_STEP = STEP
             END IF
          END DO
          STEP = HIT_STEP
          CALL TRIAL_STEP
       END IF
       P%TEMP = (P%Q*P%TEMP+DQ*T1(NODE,K))/(P%Q+DQ)
       P%SALT = (P%Q*P%SALT+DQ*S1(NODE,K))/(P%Q+DQ)
       P%Q = P%Q+DQ
       P%OLD_DIR = P%VEL(1:2)/SPEED
       P%OLD_B = B
       P%OLD_GP = GP
       P%DS = STEP*SPEED
       P%LENGTH = P%LENGTH+P%DS
       P%OFFSET = P%OFFSET+DX
       P%DEPTH = NEW_DEPTH
       ! Record the displacement before the offset is rebased at a new node.
       IF (PRESENT(TRACE_UNIT)) WRITE(TRACE_UNIT,*) 'POINT ',GID,K, &
            DX,P%DEPTH, &
            SQRT(P%Q/(P%JETS*PI*MAX(NORM2(VNEW),1.E-5_DP))),P%Q,P%JETS
       P%VEL = VNEW
       IF (W_OLD > 0 .AND. VNEW(3) <= 0) P%TURNED = .TRUE.
       P%STEPS = P%STEPS+1
       DONE = P%DEPTH <= 0 .OR. BOTTOM .OR. P%STEPS >= 50000 .OR. &
              P%LENGTH >= MAX_LENGTH*(1-1.E-12_DP)
       IF (DONE) THEN
          IF (P%STEPS >= 50000) REASON = "step limit"
          IF (P%LENGTH >= MAX_LENGTH*(1-1.E-12_DP)) REASON = "length limit"
          IF (P%DEPTH <= 0) REASON = "surface"
          IF (BOTTOM) REASON = "bottom"
          EXIT
       END IF
       CALL LAGRANGIAN_NEIGHBOUR(NODE,P%OFFSET,NEXT)
       IF (NEXT /= GID .OR. P%DEPTH < UPPER .OR. P%DEPTH >= LOWER) EXIT
    END DO
    AREA = REAL(P%Q/MAX(SQRT(SUM(P%VEL**2)),1.E-5_DP),SP)
    IF (DONE .AND. PRESENT(TRACE_UNIT)) THEN
       IF (P%STEPS == 0) WRITE(TRACE_UNIT,*) 'POINT ',GID,K,0._DP,0._DP,P%DEPTH, &
            SQRT(REAL(AREA,DP)/(PI*P%JETS)),P%Q,P%JETS
       WRITE(TRACE_UNIT,*) 'END ',GID,K,' ',TRIM(REASON)
    END IF
    IF (DONE .AND. DBG_SET(DBG_SBR)) WRITE(IPT,*) 'lagrangian ',TRIM(REASON), &
         ' node, layer, path (m), Q (m3/s), velocity (m/s) ',GID,K,P%LENGTH,P%Q,P%VEL
  CONTAINS
    SUBROUTINE TRIAL_STEP
      DQ = RATE*STEP
      VNEW = P%Q*P%VEL
      VNEW(1:2) = VNEW(1:2)+DQ*CURRENT
      VNEW(3) = VNEW(3)+STEP*P%Q*GP
      VNEW = VNEW/(P%Q+DQ)
      DX = 0.5_DP*STEP*(VNEW(1:2)+P%VEL(1:2))
      NEW_DEPTH = P%DEPTH-0.5_DP*STEP*(VNEW(3)+W_OLD)
      BOTTOM = BED_CONTACT(NODE,P%OFFSET+DX,NEW_DEPTH,VNEW,P%Q+DQ,P%JETS)
    END SUBROUTINE TRIAL_STEP
  END SUBROUTINE LAGRANGIAN_SEGMENT

  ! Optional diagnostic stream for a single-source serial replay.
  SUBROUTINE UPDATE_PLUMES_CALCULATED(TRACE_UNIT)
    USE MOD_PLUME_GRID
# if defined (FABM)
    USE MOD_FABM_DATA
# endif
    IMPLICIT NONE
    INTEGER, OPTIONAL, INTENT(IN) :: TRACE_UNIT
    LOGICAL :: LAGRANGIAN
    INTEGER :: II, INODE, K, I, J, NUM, NFAB
    INTEGER, ALLOCATABLE :: SOURCE(:,:), NODES(:), OUTLET(:)
    REAL(SP), ALLOCATABLE :: FORCING(:,:), PATH(:,:,:), WEIGHT(:)
    ! Sum the small per-source load table in double precision. Withdrawals
    ! can exceed the external scalar load by several orders of magnitude.
    REAL(DP), ALLOCATABLE :: TRANSPORT(:,:)
    TYPE(RELEASE_MAP), ALLOCATABLE :: RELEASE(:)
    REAL(SP) :: OLD_FLUX, NEW_FLUX, PART
# if defined (MULTIPROCESSOR)
    INTEGER :: IERR
# endif
# if defined (FABM)
    REAL(SP), ALLOCATABLE :: BUFFER(:,:)
# endif
    INTEGER :: ROW, NROW, NJOB, JOB
    REAL(DP) :: SHARE

    FLXPLM = 0.0_SP
    TPLM = T1
    SPLM = S1
    NFAB = 0
# if defined (FABM)
    IF (FABM_MODEL) THEN
       NFAB = SIZE(FABM_ALL,3)
       IF (.NOT.ALLOCATED(FABMPLM)) ALLOCATE(FABMPLM(0:MT,KB,NFAB))
       FABMPLM = FABM_ALL
    END IF
# endif
    IF (NUMPLM_GL == 0) RETURN
    LAGRANGIAN = PLUME_MODEL == 'lagrangian'
    IF (.NOT.LAGRANGIAN .AND. PLUME_MODEL /= 'MTT') CALL FATAL_ERROR("Unknown PLUME_MODEL",PLUME_MODEL)

    ! MOD_FORCE stores the source list only on MSR. Share the small
    ! forcing table, never the water columns of the whole domain.
    ALLOCATE(SOURCE(2,NUMPLM_GL),FORCING(3+NFAB,NUMPLM_GL))
    IF (MSR) THEN
       DO II = 1,NUMPLM_GL
          SOURCE(:,II) = [INODEPLM(II),KSIGPLM(II)]
          FORCING(1:3,II) = [QPLMDIS(II),TPLMDIS(II),SPLMDIS(II)]
# if defined (FABM)
          IF (FABM_MODEL) FORCING(4:,II) = FABMPLMDIS(II,1:NFAB)
# endif
       END DO
    END IF
# if defined (MULTIPROCESSOR)
    IF (PAR) THEN
       CALL MPI_BCAST(SOURCE,SIZE(SOURCE),MPI_INTEGER,MSRID-1,MPI_COMM_WORLD,IERR)
       CALL MPI_BCAST(FORCING,SIZE(FORCING),MPI_F,MSRID-1,MPI_COMM_WORLD,IERR)
    END IF
# endif

    ! For MTT one owner integrates each source column. PATH holds footprint area
    ! and signed volume per layer (negative intake, positive discharge).
    ! One job per source and diffuser row: JOB = II+(ROW-1)*NUMPLM_GL
    NROW = MAX(1,COUNT(PLUME_PORT_COUNT > 0))
    NJOB = NROW*NUMPLM_GL
    ALLOCATE(PATH(2,KBM1,NJOB),OUTLET(NJOB))
    PATH = 0.0_SP
    DO II = 1,NUMPLM_GL
       IF (FORCING(1,II) <= ZERO) CYCLE
       IF (SOURCE(1,II) < 1 .OR. SOURCE(1,II) > MGL) CALL FATAL_ERROR("Invalid plume source node")
       IF (PLUMES(II)%HEIGHT <= 0 .AND. (SOURCE(2,II) < 1 .OR. SOURCE(2,II) > KBM1)) &
            CALL FATAL_ERROR("Invalid plume source sigma layer")
       INODE = OWNED_PLUME_NODE(SOURCE(1,II))
       IF (.NOT.LAGRANGIAN .AND. INODE > 0) CALL RISE(II,INODE)
    END DO
# if defined (MULTIPROCESSOR)
    IF (PAR .AND. .NOT.LAGRANGIAN) CALL MPI_ALLREDUCE(MPI_IN_PLACE,PATH,SIZE(PATH),MPI_F,MPI_SUM,MPI_COMM_WORLD,IERR)
# endif

    ! Accumulate on owned cells only. No discharge changes the ambient
    ! water seen by another plume, even for overlapping footprints.
    ALLOCATE(NODES(MT),WEIGHT(MT),TRANSPORT(2+NFAB,NJOB))
    IF (LAGRANGIAN) ALLOCATE(RELEASE(NJOB))
    TRANSPORT = 0.0_DP
    DO II = 1,NUMPLM_GL
       IF (FORCING(1,II) <= ZERO) CYCLE
       JOB = II
       IF (LAGRANGIAN) THEN
          ! MAX_PORT_ROWS slots; empty ones are skipped. Flow by port area.
          JOB = II-NUMPLM_GL
          DO ROW = 1,MAX_PORT_ROWS
             SHARE = 1
             IF (ANY(PLUME_PORT_COUNT > 0)) THEN
                IF (PLUME_PORT_COUNT(ROW) == 0) CYCLE
                SHARE = PLUME_PORT_COUNT(ROW)*REAL(PLUME_PORT_RADIUS(ROW),DP)**2 &
                     /SUM(PLUME_PORT_COUNT*REAL(PLUME_PORT_RADIUS,DP)**2)
             END IF
             JOB = JOB+NUMPLM_GL
             IF (OWNED_PLUME_NODE(SOURCE(1,II)) > 0) &
                  TRANSPORT(:,JOB) = SHARE*FORCING(1,II)*FORCING(2:,II)
             CALL TRACK_LAGRANGIAN(II,ROW,SHARE)
             IF (.NOT.ANY(PLUME_PORT_COUNT > 0)) EXIT
          END DO
          CYCLE
       END IF
       IF (OWNED_PLUME_NODE(SOURCE(1,II)) > 0) TRANSPORT(:,II) = REAL(FORCING(1,II),DP)*FORCING(2:,II)
       OUTLET(II) = MAXLOC(PATH(2,:,II),DIM=1)
       IF (PATH(2,OUTLET(II),II) <= ZERO) CALL FATAL_ERROR("Missing plume discharge")
       CALL EXTEND_FOOTPRINT(II,SOURCE(1,II),MAXVAL(PATH(1,:,II)))
       DO K = SOURCE(2,II),OUTLET(II)+1,-1
          CALL INTAKE(II,K,PATH(1,K,II),-PATH(2,K,II))
       END DO
    END DO
# if defined (MULTIPROCESSOR)
    IF (PAR) CALL MPI_ALLREDUCE(MPI_IN_PLACE,TRANSPORT,SIZE(TRANSPORT),MPI_DP,MPI_SUM,MPI_COMM_WORLD,IERR)
# endif

    DO JOB = 1,NJOB
       II = MOD(JOB-1,NUMPLM_GL)+1
       IF (FORCING(1,II) <= ZERO) CYCLE
       IF (LAGRANGIAN) THEN
          NUM = RELEASE(JOB)%COUNT
       ELSE
          K = OUTLET(II)
          CALL PLUME_WEIGHTS(II,PATH(1,K,II),NODES,WEIGHT,NUM)
       END IF
       DO I = 1,NUM
          IF (LAGRANGIAN) THEN
             J = RELEASE(JOB)%CELL(I)%NODE
             K = RELEASE(JOB)%CELL(I)%LAYER
             PART = REAL(RELEASE(JOB)%CELL(I)%WEIGHT,SP)
          ELSE
             J = NODES(I)
             PART = WEIGHT(I)
          END IF
          OLD_FLUX = FLXPLM(J,K)
          NEW_FLUX = OLD_FLUX+PART*PATH(2,OUTLET(JOB),JOB)
          IF (NEW_FLUX == ZERO) CALL FATAL_ERROR("Cancelling plume fluxes in one cell")
          TPLM(J,K) = (OLD_FLUX*TPLM(J,K)+PART*TRANSPORT(1,JOB))/NEW_FLUX
          SPLM(J,K) = (OLD_FLUX*SPLM(J,K)+PART*TRANSPORT(2,JOB))/NEW_FLUX
# if defined (FABM)
          IF (FABM_MODEL) FABMPLM(J,K,:) = (OLD_FLUX*FABMPLM(J,K,:)+PART*TRANSPORT(3:,JOB))/NEW_FLUX
# endif
          FLXPLM(J,K) = NEW_FLUX
       END DO
    END DO
    CALL EXCHANGE_PLUME(FLXPLM,TPLM,SPLM)
# if defined (FABM) && defined (MULTIPROCESSOR)
    IF (PAR .AND. FABM_MODEL) THEN
       ALLOCATE(BUFFER(0:MT,KB))
       DO I = 1,NFAB
          BUFFER = FABMPLM(:,:,I)
          CALL EXCHANGE_PLUME(BUFFER)
          FABMPLM(:,:,I) = BUFFER
       END DO
    END IF
# endif

  CONTAINS

    SUBROUTINE INTAKE(II,K,AREA,FLOW)
      INTEGER, INTENT(IN) :: II,K
      REAL(SP), INTENT(IN) :: AREA,FLOW
      INTEGER :: NUM
      CALL PLUME_WEIGHTS(II,AREA,NODES,WEIGHT,NUM)
      CALL APPLY_INTAKE(II,K,FLOW,NUM)
    END SUBROUTINE INTAKE

    SUBROUTINE APPLY_INTAKE(II,K,FLOW,NUM)
      INTEGER, INTENT(IN) :: II,K,NUM
      REAL(SP), INTENT(IN) :: FLOW
      INTEGER :: I,J
      REAL(DP) :: VOLUME
      DO I = 1,NUM
         J = NODES(I)
         ! Account for the actual rounded change in the FVCOM flux field.
         VOLUME = FLXPLM(J,K)
         FLXPLM(J,K) = FLXPLM(J,K)-FLOW*WEIGHT(I)
         VOLUME = VOLUME-FLXPLM(J,K)
         TRANSPORT(1,JOB) = TRANSPORT(1,JOB)+VOLUME*T1(J,K)
         TRANSPORT(2,JOB) = TRANSPORT(2,JOB)+VOLUME*S1(J,K)
# if defined (FABM)
         IF (FABM_MODEL) TRANSPORT(3:,JOB) = TRANSPORT(3:,JOB)+VOLUME*FABM_ALL(J,K,:)
# endif
      END DO
    END SUBROUTINE APPLY_INTAKE

    SUBROUTINE TRACK_LAGRANGIAN(ID,IROW,SHARE_OF_FLOW)
      INTEGER, INTENT(IN) :: ID, IROW
      REAL(DP), INTENT(IN) :: SHARE_OF_FLOW
      REAL(DP) :: VANGLE, HANGLE
      TYPE(LAGRANGIAN_STATE) :: P
      INTEGER :: GID, NODE, NEXT, LEVEL
      LOGICAL :: DONE
      REAL(SP) :: AREA, PREVIOUS
      REAL(DP) :: RADIUS, MAX_LENGTH, SPACING
# if defined (MULTIPROCESSOR)
      INTEGER :: NSEG, SEG, ROOT, NLOCAL
      REAL(SP) :: FLOW
      REAL(DP) :: MSG(25)
      REAL(DP), ALLOCATABLE :: PENDING(:,:), LARGER(:,:)
# endif
      GID = SOURCE(1,ID)
      P%START = SOURCE(2,ID)
      SPACING = 0
      RADIUS = PLUMES(ID)%RADIUS
      IF (PLUME_DIFFUSOR_ON .AND. .NOT.ANY(PLUME_PORT_COUNT > 0)) THEN
         P%JETS = PLUME_DIFFUSOR_UP
         RADIUS = PLUME_DIFFUSOR_RADIUS
         SPACING = PLUME_DIFFUSOR_DISTANCE
         IF (PLUME_DIFFUSOR_DOWN /= ZERO .OR. P%JETS < 1 .OR. P%JETS /= ANINT(P%JETS)) &
              CALL FATAL_ERROR("lagrangian supports integer upward ports only")
         IF (P%JETS > 1 .AND. SPACING < 2*RADIUS) CALL FATAL_ERROR("Overlapping Lagrangian plume ports")
      END IF
      IF (PLUME_DIFFUSOR_ON) SPACING = PLUME_DIFFUSOR_DISTANCE
      VANGLE = PLUMES(ID)%VERTICAL_ANGLE
      HANGLE = PLUMES(ID)%HORIZONTAL_ANGLE
      IF (ANY(PLUME_PORT_COUNT > 0)) THEN
         P%JETS = PLUME_PORT_COUNT(IROW)
         RADIUS = PLUME_PORT_RADIUS(IROW)
         VANGLE = PLUME_PORT_VANGLE(IROW)
         HANGLE = PLUME_PORT_HANGLE(IROW)
         IF (P%JETS > 1 .AND. SPACING < 2*RADIUS) CALL FATAL_ERROR("Overlapping Lagrangian plume ports")
      END IF
      IF (RADIUS <= 0) CALL FATAL_ERROR("Lagrangian plume requires a positive source radius")
      IF (LAGRANGIAN_MAX_SD <= 0) CALL FATAL_ERROR("LAGRANGIAN_MAX_SD must be positive")
      MAX_LENGTH = LAGRANGIAN_MAX_SD*2*RADIUS
      P%Q = SHARE_OF_FLOW*FORCING(1,ID)
      P%TEMP = FORCING(2,ID)
      P%SALT = FORCING(3,ID)
      ! The same instantaneous Q drives speed, entrainment and scalar loads.
      P%VEL = (P%Q/(P%JETS*PI*RADIUS**2))* &
           PIPE_DIRECTION(VANGLE,HANGLE)
      IF (PLUMES(ID)%HEIGHT > 0) THEN
         ! Recompute depth only at the source for each hydrodynamic update.
         NODE = OWNED_PLUME_NODE(GID)
         IF (NODE > 0) THEN
            IF (PLUMES(ID)%HEIGHT >= D(NODE)) &
                 CALL FATAL_ERROR("PLUME_F must be below the current water surface",PLUMES(ID)%NAME)
            P%DEPTH = REAL(D(NODE),DP)-PLUMES(ID)%HEIGHT
         END IF
      END IF
      DO
         PREVIOUS = REAL(P%Q,SP)
         NODE = OWNED_PLUME_NODE(GID)
# if defined (MULTIPROCESSOR)
         IF (PAR) THEN
            ! March across all columns owned by this rank. No MPI in
            ! the local loop. Later segments do not sample FLXPLM.
            MSG = 0
            NSEG = 0
            IF (NODE > 0) THEN
               DO
                  CALL LAGRANGIAN_SEGMENT(P,NODE,GID,SPACING,MAX_LENGTH,LEVEL,NEXT,AREA,DONE,TRACE_UNIT)
                  FLOW = REAL(P%Q,SP)-PREVIOUS
                  PREVIOUS = REAL(P%Q,SP)
                  IF (FLOW /= 0._SP) THEN
                     ! After the first halo intake defer the rest of this
                     ! owner's path too, preserving order on revisited cells.
                     NLOCAL = 0
                     IF (NSEG == 0) CALL LOCAL_INTAKE_WEIGHTS(GID,AREA,NODES,WEIGHT,NLOCAL)
                     IF (NLOCAL > 0) THEN
                        CALL APPLY_INTAKE(ID,LEVEL,FLOW,NLOCAL)
                     ELSE
                        IF (.NOT.ALLOCATED(PENDING)) ALLOCATE(PENDING(4,KBM1))
                        IF (NSEG == SIZE(PENDING,2)) THEN
                           ALLOCATE(LARGER(4,2*NSEG))
                           LARGER(:,1:NSEG) = PENDING
                           CALL MOVE_ALLOC(LARGER,PENDING)
                        END IF
                        NSEG = NSEG+1
                        PENDING(:,NSEG) = [REAL(GID,DP),REAL(LEVEL,DP),REAL(AREA,DP),REAL(FLOW,DP)]
                     END IF
                  END IF
                  IF (DONE) EXIT
                  NODE = OWNED_PLUME_NODE(NEXT)
                  IF (NODE == 0) EXIT
                  GID = NEXT
               END DO
               MSG = [P%Q,P%TEMP,P%SALT,P%VEL,P%OFFSET,P%DEPTH,P%JETS,P%LENGTH, &
                    P%DS,P%OLD_DIR,P%OLD_B,P%OLD_GP,REAL(P%STEPS,DP),MERGE(1._DP,0._DP,P%TURNED), &
                    REAL(GID,DP),REAL(NEXT,DP),MERGE(1._DP,0._DP,DONE),REAL(LEVEL,DP),REAL(AREA,DP), &
                    REAL(NSEG,DP),REAL(MYID,DP)]
            END IF
            ! All ranks agree on the next owner or the terminal column,
            ! and on whether a distributed intake needs replaying.
            CALL MPI_ALLREDUCE(MPI_IN_PLACE,MSG,SIZE(MSG),MPI_DP,MPI_SUM,MPI_COMM_WORLD,IERR)
            P%Q = MSG(1)
            P%TEMP = MSG(2)
            P%SALT = MSG(3)
            P%VEL = MSG(4:6)
            P%OFFSET = MSG(7:8)
            P%DEPTH = MSG(9)
            P%JETS = MSG(10)
            P%LENGTH = MSG(11)
            P%DS = MSG(12)
            P%OLD_DIR = MSG(13:14)
            P%OLD_B = MSG(15)
            P%OLD_GP = MSG(16)
            P%STEPS = NINT(MSG(17))
            P%TURNED = MSG(18) > 0
            GID = NINT(MSG(19))
            NEXT = NINT(MSG(20))
            DONE = MSG(21) > 0
            LEVEL = NINT(MSG(22))
            AREA = REAL(MSG(23),SP)
            NSEG = NINT(MSG(24))
            ROOT = NINT(MSG(25))-1
            IF (NEXT < 1 .OR. ROOT < 0 .OR. ROOT >= NPROCS) CALL FATAL_ERROR("Missing Lagrangian plume owner")
            IF (NSEG > 0) THEN
               IF (MYID-1 /= ROOT) ALLOCATE(PENDING(4,NSEG))
               CALL MPI_BCAST(PENDING,4*NSEG,MPI_DP,ROOT,MPI_COMM_WORLD,IERR)
               DO SEG = 1,NSEG
                  CALL EXTEND_FOOTPRINT(ID,NINT(PENDING(1,SEG)),REAL(PENDING(3,SEG),SP))
                  CALL INTAKE(ID,NINT(PENDING(2,SEG)),REAL(PENDING(3,SEG),SP),REAL(PENDING(4,SEG),SP))
               END DO
               DEALLOCATE(PENDING)
            END IF
         ELSE
# endif
            CALL LAGRANGIAN_SEGMENT(P,NODE,GID,SPACING,MAX_LENGTH,LEVEL,NEXT,AREA,DONE,TRACE_UNIT)
            CALL EXTEND_FOOTPRINT(ID,GID,AREA)
            CALL INTAKE(ID,LEVEL,AREA,REAL(P%Q,SP)-PREVIOUS)
# if defined (MULTIPROCESSOR)
         END IF
# endif
         IF (DONE) EXIT
         GID = NEXT
      END DO
      ! Keep the total flow at the terminal index. Each receiving cell has
      ! its own sigma index and the same area fraction for every transport.
      CALL TERMINAL_WEIGHTS(ID,GID,P%OFFSET,P%DEPTH,P%VEL,AREA,RELEASE(JOB))
      OUTLET(JOB) = LEVEL
      PATH(:,LEVEL,JOB) = [AREA,REAL(P%Q,SP)]
    END SUBROUTINE TRACK_LAGRANGIAN

    SUBROUTINE RISE(ID,INODE)
      INTEGER, INTENT(IN) :: ID, INODE
      TYPE(PLUME_STATE) :: STATE
      LOGICAL :: REACHED
      INTEGER :: K
      REAL(SP) :: DEPTH, GRAVITY, N2, LAYER_DZ, RADIUS, ENTRAINED

      K = SOURCE(2,ID)
      IF (ART1(INODE) <= ZERO .OR. D(INODE) <= ZERO) &
           CALL FATAL_ERROR("Plume requires positive cell area and water depth")
      GRAVITY = GRAV_N(INODE)
      DEPTH = -ZZ(INODE,K)*D(INODE)
# if defined (ICESHELF)
      DEPTH = DEPTH+ZISF(INODE)
# endif
      ! The source geometry determines only the initial jet count and radius.
      IF (PLUME_DIFFUSOR_ON) THEN
         STATE%JETS = PLUME_DIFFUSOR_UP+PLUME_DIFFUSOR_DOWN
         RADIUS = PLUME_DIFFUSOR_RADIUS
         IF (STATE%JETS < 1.0_SP .OR. RADIUS <= ZERO .OR. 2.0_SP*RADIUS > PLUME_DIFFUSOR_DISTANCE) &
              CALL FATAL_ERROR("Invalid plume diffusor count, radius or spacing")
      ELSE
         STATE%JETS = 1.0_SP
         RADIUS = PLUMES(ID)%RADIUS
      END IF
      STATE%Q = FORCING(1,ID)/STATE%JETS
      STATE%M = STATE%Q**2/(REAL(PI,SP)*RADIUS**2)
      STATE%B = SOURCE_BUOYANCY(FORCING(3,ID),FORCING(2,ID),DEPTH, &
                               GRAVITY,RHO1(INODE,K),STATE%Q)

      DO
         PATH(1,K,ID) = STATE%JETS*STATE%Q**2/STATE%M
         IF (PRESENT(TRACE_UNIT)) WRITE(TRACE_UNIT,*) 'POINT ',INODE,K,0._DP,0._DP, &
              -ZZ(INODE,K)*D(INODE),SQRT(PATH(1,K,ID)/(PI*STATE%JETS)),STATE%Q*STATE%JETS,STATE%JETS
         IF (K == 1) EXIT
         LAYER_DZ = DZZ(INODE,K-1)*D(INODE)
         IF (LAYER_DZ <= ZERO) CALL FATAL_ERROR("Non-positive plume layer spacing")
         N2 = MAX(0.0_SP,GRAVITY*(RHO1(INODE,K)-RHO1(INODE,K-1))/LAYER_DZ)
         CALL ADVANCE_PLUME(STATE,LAYER_DZ,N2,PLUME_DIFFUSOR_DISTANCE,ENTRAINED,REACHED)
         IF (.NOT.REACHED) EXIT

         PATH(2,K,ID) = -ENTRAINED
         K = K-1
      END DO
      PATH(2,K,ID) = STATE%JETS*STATE%Q
      IF (PRESENT(TRACE_UNIT)) WRITE(TRACE_UNIT,*) 'END ',INODE,K,' ',MERGE('surface layer','rise stopped ',K==1)
    END SUBROUTINE RISE
  END SUBROUTINE UPDATE_PLUMES_CALCULATED
END MODULE MOD_PLUME
# endif
