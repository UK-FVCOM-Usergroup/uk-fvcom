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
	
    LOGICAL PLUME_CALCULATE_ON
    LOGICAL PLUME_DIFFUSOR_ON
    INTEGER(SP) :: PLUME_RELEASE_NODEID          ! GLOBAL NODE ID WHERE PLUME IS RELEASED
    INTEGER(SP) :: PLUME_RELEASE_SIGMALAYER      ! THE SIGMA LAYER WHERE PLUME IS RELEASED
    REAL(SP)    :: PLUME_DIFFUSOR_UP             ! Number of upward ports
    REAL(SP)    :: PLUME_DIFFUSOR_DOWN           ! Number of downward ports
    REAL(SP)    :: PLUME_DIFFUSOR_DISTANCE       ! Distance between diffusors
    REAL(SP)    :: PLUME_DIFFUSOR_RADIUS         ! Radius of the plume source
    REAL(SP)    :: PLUME_DIFFUSOR_DEPTH          ! Depth between bottom and diffusor
    REAL(SP)    :: PIPE_RADIUS                   ! RADIUS OF THE PIPE PROVIDING THE VOLUMEFLUX

    NAMELIST /NML_PLUME_CALCULATED/            &
    & PLUME_CALCULATE_ON,                      &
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
       REAL(SP) :: FLOW, ROOT_MOM, BUOYANCY, JETS
    END TYPE PLUME_STATE

    PRIVATE :: PLUME_WEIGHTS, SOURCE_BUOYANCY, ADVANCE_PLUME
    CONTAINS

!==============================================================================|
!   Input Parameters for the Plume Model                
!==============================================================================|

      SUBROUTINE PLUME_CALCULATE_NAMELIST_INITIALIZE
      USE control, only : casename
      IMPLICIT NONE
      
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

   ! Read IO Information
      READ(UNIT=NMLUNIT, NML=NML_PLUME_CALCULATED,IOSTAT=ios)
      if(ios .NE. 0 ) Then
        if(DBG_SET(dbg_log)) write(UNIT=IPT,NML=NML_PLUME_CALCULATED) 
        Call Fatal_error("Can Not Read NameList NML_PLUME_CALCULATED from file: "//trim(FNAME))
        !"
      end if
      CLOSE(NMLUNIT)
 
      RETURN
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
    REAL(SP) :: DZ_STEP, MOMENTUM_SQUARED
    INTEGER :: STEP, NSTEPS

    ! A failed substep leaves both the last reachable state and the
    ! surrounding water unchanged, even if the jets have just merged.
    REACHED = .FALSE.
    ENTRAINED = 0.0_SP
    TRIAL = STATE
    NSTEPS = MERGE(DIFFUSER_STEPS,1,STATE%JETS > 1.0_SP)
    DZ_STEP = LAYER_DZ/REAL(NSTEPS,SP)
    DO STEP = 1,NSTEPS
       MOMENTUM_SQUARED = TRIAL%ROOT_MOM**4+2.0_SP*TRIAL%BUOYANCY*TRIAL%FLOW*DZ_STEP
       IF (.NOT.IEEE_IS_FINITE(MOMENTUM_SQUARED)) CALL FATAL_ERROR("Non-finite plume momentum")
       IF (MOMENTUM_SQUARED <= 0.0_SP) RETURN
       TRIAL%BUOYANCY = TRIAL%BUOYANCY-N2*TRIAL%FLOW*DZ_STEP
       TRIAL%FLOW = TRIAL%FLOW+2.0_SP*ENTCOEF*TRIAL%ROOT_MOM*DZ_STEP
       TRIAL%ROOT_MOM = SQRT(SQRT(MOMENTUM_SQUARED))

       ! When radii touch, sum volume, momentum and buoyancy fluxes.
       ! Finish this layer with the remaining substeps at the same dz.
       IF (TRIAL%JETS <= 1.0_SP) CYCLE
       IF (TRIAL%FLOW/TRIAL%ROOT_MOM >= SPACING/2.0_SP) THEN
          TRIAL%FLOW = TRIAL%FLOW*TRIAL%JETS
          TRIAL%ROOT_MOM = TRIAL%ROOT_MOM*SQRT(TRIAL%JETS)
          TRIAL%BUOYANCY = TRIAL%BUOYANCY*TRIAL%JETS
          TRIAL%JETS = 1.0_SP
       END IF
    END DO

    ENTRAINED = TRIAL%JETS*TRIAL%FLOW-STATE%JETS*STATE%FLOW
    STATE = TRIAL
    REACHED = .TRUE.
  END SUBROUTINE ADVANCE_PLUME

  ! Fill complete rings of neighbouring control volumes. Share the
  ! remaining footprint across the outer ring in proportion to cell area.
  SUBROUTINE PLUME_WEIGHTS(INODE, FOOTPRINT, NODES, WEIGHT, SEEN, COUNT_NODES)
    USE MOD_PLUME_GRID
    IMPLICIT NONE
    INTEGER, INTENT(IN) :: INODE
    REAL(SP), INTENT(IN) :: FOOTPRINT
    INTEGER, INTENT(OUT) :: NODES(:), COUNT_NODES
    REAL(SP), INTENT(OUT) :: WEIGHT(:)
    LOGICAL, INTENT(INOUT) :: SEEN(:)
    INTEGER :: FIRST, LAST, I, J, NEIGHBOUR
    REAL(SP) :: COVERED, RING_AREA

    FIRST = 1
    COUNT_NODES = 1
    NODES(1) = INODE
    SEEN(INODE) = .TRUE.
    COVERED = ART1_G(INODE)
    WEIGHT(1) = COVERED
    DO WHILE (COVERED < FOOTPRINT)
       LAST = COUNT_NODES
       DO I = FIRST,LAST
          DO J = 1,NTSN_G(NODES(I))
             NEIGHBOUR = NBSN_G(NODES(I),J)
             IF (NEIGHBOUR < 1 .OR. NEIGHBOUR > MGL) CYCLE
             IF (SEEN(NEIGHBOUR)) CYCLE
             IF (ART1_G(NEIGHBOUR) <= ZERO) CYCLE
             SEEN(NEIGHBOUR) = .TRUE.
             COUNT_NODES = COUNT_NODES+1
             NODES(COUNT_NODES) = NEIGHBOUR
             WEIGHT(COUNT_NODES) = ART1_G(NEIGHBOUR)
          END DO
       END DO
       IF (COUNT_NODES == LAST) EXIT  ! All reachable nodes are included.
       FIRST = LAST+1
       RING_AREA = SUM(WEIGHT(FIRST:COUNT_NODES))
       IF (RING_AREA >= FOOTPRINT-COVERED) THEN
          WEIGHT(FIRST:COUNT_NODES) = WEIGHT(FIRST:COUNT_NODES)*((FOOTPRINT-COVERED)/RING_AREA)
          COVERED = FOOTPRINT
          EXIT
       END IF
       COVERED = COVERED+RING_AREA
    END DO
    WEIGHT(1:COUNT_NODES) = WEIGHT(1:COUNT_NODES)/COVERED
    SEEN(NODES(1:COUNT_NODES)) = .FALSE.
  END SUBROUTINE PLUME_WEIGHTS

  SUBROUTINE UPDATE_PLUMES_CALCULATED
    USE MOD_PLUME_GRID
# if defined (FABM)
    USE MOD_FABM_DATA
# endif
    IMPLICIT NONE
    REAL(SP), ALLOCATABLE :: PT(:,:), PS(:,:), RHO1_G(:,:), PFLUX_G(:,:), D_G(:)
# if defined (ICESHELF)
    REAL(SP), ALLOCATABLE :: DRAFT_G(:)
# endif
    INTEGER, ALLOCATABLE :: NODES(:)
    REAL(SP), ALLOCATABLE :: WEIGHT(:)
    LOGICAL, ALLOCATABLE :: SEEN(:)
    ! Delay releases until all plumes have sampled the same ambient water.
    TYPE RELEASE
       INTEGER :: LAYER
       INTEGER, ALLOCATABLE :: NODE(:)
       REAL(SP), ALLOCATABLE :: FRACTION(:)
       REAL(SP) :: VOLUME, HEAT, SALT
# if defined (FABM)
       REAL(SP), ALLOCATABLE :: TRACER(:)
# endif
    END TYPE RELEASE
    TYPE(RELEASE), ALLOCATABLE :: OUTLET(:)
    INTEGER :: II
# if defined (FABM)
    INTEGER :: NFAB
    REAL(SP), ALLOCATABLE :: PTR(:,:,:)
    NFAB = 0
    IF (FABM_MODEL) THEN
       NFAB = SIZE(FABM_ALL,3)
       IF (.NOT.ALLOCATED(FABMPLM)) ALLOCATE(FABMPLM(0:MT,KB,NFAB))
    END IF
# endif

    ! Only horizontal geometry and sigma coordinates are time independent.
    ! Use the same current water depth as the equation of state.
# if defined (MULTIPROCESSOR)
    IF (PAR) THEN
       ALLOCATE(PT(0:MGL,KB),PS(0:MGL,KB),RHO1_G(0:MGL,KB),D_G(0:MGL))
       CALL ACOLLECT(MYID,MSRID,NPROCS,NMAP,T1,PT)
       CALL ACOLLECT(MYID,MSRID,NPROCS,NMAP,S1,PS)
       CALL ACOLLECT(MYID,MSRID,NPROCS,NMAP,RHO1,RHO1_G)
       CALL ACOLLECT(MYID,MSRID,NPROCS,NMAP,D,D_G)
# if defined (ICESHELF)
       ALLOCATE(DRAFT_G(0:MGL))
       CALL ACOLLECT(MYID,MSRID,NPROCS,NMAP,ZISF,DRAFT_G)
# endif
# if defined (FABM)
       IF (FABM_MODEL) THEN
          ALLOCATE(PTR(0:MGL,KB,NFAB))
          CALL ACOLLECT(MYID,MSRID,NPROCS,NMAP,FABM_ALL,PTR)
       END IF
# endif
    ELSE
# endif
       ALLOCATE(PT,SOURCE=T1)
       ALLOCATE(PS,SOURCE=S1)
       ALLOCATE(RHO1_G,SOURCE=RHO1)
       ALLOCATE(D_G,SOURCE=D)
# if defined (ICESHELF)
       ALLOCATE(DRAFT_G,SOURCE=ZISF)
# endif
# if defined (FABM)
       IF (FABM_MODEL) ALLOCATE(PTR,SOURCE=FABM_ALL)
# endif
# if defined (MULTIPROCESSOR)
    END IF
# endif

    ALLOCATE(PFLUX_G(0:MGL,KB))
    PFLUX_G = ZERO
    IF (MSR) THEN
       ALLOCATE(NODES(MGL),WEIGHT(MGL),SEEN(MGL),OUTLET(NUMPLM_GL))
       SEEN = .FALSE.
       DO II = 1,NUMPLM_GL
          IF (QPLMDIS(II) > ZERO) CALL RISE(II,OUTLET(II))
       END DO
       DO II = 1,NUMPLM_GL
          IF (QPLMDIS(II) > ZERO) CALL DISCHARGE(OUTLET(II))
       END DO
    END IF

# if defined (MULTIPROCESSOR)
    IF (PAR) THEN
       CALL ADEAL(MYID,MSRID,NPROCS,NXMAP,PS,SPLM)
       CALL ADEAL(MYID,MSRID,NPROCS,NXMAP,PT,TPLM)
       CALL ADEAL(MYID,MSRID,NPROCS,NXMAP,PFLUX_G,FLXPLM)
# if defined (FABM)
       IF (FABM_MODEL) CALL ADEAL(MYID,MSRID,NPROCS,NXMAP,PTR,FABMPLM)
# endif
       RETURN
    END IF
# endif
    SPLM = PS
    TPLM = PT
    FLXPLM = PFLUX_G
# if defined (FABM)
    IF (FABM_MODEL) FABMPLM = PTR
# endif

  CONTAINS

    SUBROUTINE RISE(SOURCE_ID,RESULT)
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: SOURCE_ID
      TYPE(RELEASE), INTENT(OUT) :: RESULT
      TYPE(PLUME_STATE) :: STATE
      LOGICAL :: REACHED
      INTEGER :: INODE, K, I, J, NUM_NODES
      REAL(SP) :: DEPTH, GRAVITY, N2, LAYER_DZ, FOOTPRINT, RADIUS
      REAL(SP) :: TEMP_FLUX, SALT_FLUX, ENTRAINED, VOLUME
# if defined (FABM)
      REAL(SP) :: TRACER_FLUX(NFAB)
# endif

      INODE = INODEPLM(SOURCE_ID)
      K = KSIGPLM(SOURCE_ID)
      IF (INODE < 1 .OR. INODE > MGL .OR. K < 1 .OR. K > KBM1) &
           CALL FATAL_ERROR("Invalid plume source node or sigma layer")
      IF (ART1_G(INODE) <= ZERO .OR. D_G(INODE) <= ZERO) &
           CALL FATAL_ERROR("Plume requires positive cell area and water depth")
      GRAVITY = GRAV_GN(INODE)
      DEPTH = -ZZ_G(INODE,K)*D_G(INODE)
# if defined (ICESHELF)
      DEPTH = DEPTH+DRAFT_G(INODE)
# endif
      TEMP_FLUX = QPLMDIS(SOURCE_ID)*TPLMDIS(SOURCE_ID)
      SALT_FLUX = QPLMDIS(SOURCE_ID)*SPLMDIS(SOURCE_ID)
# if defined (FABM)
      IF (FABM_MODEL) TRACER_FLUX = QPLMDIS(SOURCE_ID)*FABMPLMDIS(SOURCE_ID,1:NFAB)
# endif
      ! The source geometry determines only the initial jet count and radius.
      IF (PLUME_DIFFUSOR_ON) THEN
         STATE%JETS = PLUME_DIFFUSOR_UP+PLUME_DIFFUSOR_DOWN
         RADIUS = PLUME_DIFFUSOR_RADIUS
         IF (STATE%JETS < 1.0_SP .OR. RADIUS <= ZERO .OR. 2.0_SP*RADIUS > PLUME_DIFFUSOR_DISTANCE) &
              CALL FATAL_ERROR("Invalid plume diffusor count, radius or spacing")
      ELSE
         IF (PIPE_RADIUS <= ZERO) CALL FATAL_ERROR("PIPE_RADIUS must be positive")
         STATE%JETS = 1.0_SP
         RADIUS = PIPE_RADIUS
      END IF
      STATE%FLOW = QPLMDIS(SOURCE_ID)/STATE%JETS
      STATE%ROOT_MOM = STATE%FLOW/RADIUS
      STATE%BUOYANCY = SOURCE_BUOYANCY(SPLMDIS(SOURCE_ID),TPLMDIS(SOURCE_ID),DEPTH, &
                                      GRAVITY,RHO1_G(INODE,K),STATE%FLOW)

      DO
         FOOTPRINT = REAL(PI,SP)*STATE%JETS*(STATE%FLOW/STATE%ROOT_MOM)**2
         CALL PLUME_WEIGHTS(INODE,FOOTPRINT,NODES,WEIGHT,SEEN,NUM_NODES)
         IF (K == 1) EXIT
         LAYER_DZ = DZZ_G(INODE,K-1)*D_G(INODE)
         IF (LAYER_DZ <= ZERO) CALL FATAL_ERROR("Non-positive plume layer spacing")
         N2 = MAX(0.0_SP,GRAVITY*(RHO1_G(INODE,K)-RHO1_G(INODE,K-1))/LAYER_DZ)
         CALL ADVANCE_PLUME(STATE,LAYER_DZ,N2,PLUME_DIFFUSOR_DISTANCE,ENTRAINED,REACHED)
         IF (.NOT.REACHED) EXIT

         ! Subtract exactly the water and tracers taken from each cell.
         DO I = 1,NUM_NODES
            J = NODES(I)
            VOLUME = ENTRAINED*WEIGHT(I)
            PFLUX_G(J,K) = PFLUX_G(J,K)-VOLUME
            TEMP_FLUX = TEMP_FLUX+VOLUME*PT(J,K)
            SALT_FLUX = SALT_FLUX+VOLUME*PS(J,K)
# if defined (FABM)
            IF (FABM_MODEL) TRACER_FLUX = TRACER_FLUX+VOLUME*PTR(J,K,:)
# endif
         END DO
         K = K-1
      END DO

      RESULT%LAYER = K
      RESULT%NODE = NODES(1:NUM_NODES)
      RESULT%FRACTION = WEIGHT(1:NUM_NODES)
      RESULT%VOLUME = STATE%JETS*STATE%FLOW
      RESULT%HEAT = TEMP_FLUX
      RESULT%SALT = SALT_FLUX
# if defined (FABM)
      IF (FABM_MODEL) RESULT%TRACER = TRACER_FLUX
# endif
    END SUBROUTINE RISE

    SUBROUTINE DISCHARGE(RESULT)
      TYPE(RELEASE), INTENT(IN) :: RESULT
      INTEGER :: I, J, K
      REAL(SP) :: OLD_FLUX, NEW_FLUX, PART
      K = RESULT%LAYER
      DO I = 1,SIZE(RESULT%NODE)
         J = RESULT%NODE(I)
         PART = RESULT%FRACTION(I)
         OLD_FLUX = PFLUX_G(J,K)
         NEW_FLUX = OLD_FLUX+PART*RESULT%VOLUME
         ! FVCOM represents scalar transport as net flow times concentration.
         IF (NEW_FLUX == ZERO) CALL FATAL_ERROR("Cancelling plume fluxes in one cell")
         PT(J,K) = (OLD_FLUX*PT(J,K)+PART*RESULT%HEAT)/NEW_FLUX
         PS(J,K) = (OLD_FLUX*PS(J,K)+PART*RESULT%SALT)/NEW_FLUX
# if defined (FABM)
         IF (FABM_MODEL) PTR(J,K,:) = (OLD_FLUX*PTR(J,K,:)+PART*RESULT%TRACER)/NEW_FLUX
# endif
         PFLUX_G(J,K) = NEW_FLUX
      END DO
    END SUBROUTINE DISCHARGE
  END SUBROUTINE UPDATE_PLUMES_CALCULATED
END MODULE MOD_PLUME
# endif
