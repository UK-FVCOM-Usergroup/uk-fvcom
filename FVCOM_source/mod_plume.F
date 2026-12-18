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

    PRIVATE :: SOURCE_BUOYANCY, ADVANCE_PLUME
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

  SUBROUTINE UPDATE_PLUMES_CALCULATED
    USE MOD_PLUME_GRID
# if defined (FABM)
    USE MOD_FABM_DATA
# endif
    IMPLICIT NONE
    INTEGER :: II, INODE, K, I, J, NUM, NFAB
    INTEGER, ALLOCATABLE :: SOURCE(:,:), NODES(:), OUTLET(:)
    REAL(SP), ALLOCATABLE :: FORCING(:,:), PATH(:,:,:), TRANSPORT(:,:), WEIGHT(:)
    REAL(SP) :: VOLUME, OLD_FLUX, NEW_FLUX, PART
# if defined (MULTIPROCESSOR)
    INTEGER :: IERR
# endif
# if defined (FABM)
    REAL(SP), ALLOCATABLE :: BUFFER(:,:)
# endif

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

    ! One owner integrates each source column. PATH holds footprint area
    ! and signed volume per layer (negative intake, positive discharge).
    ALLOCATE(PATH(2,KBM1,NUMPLM_GL),OUTLET(NUMPLM_GL))
    PATH = 0.0_SP
    DO II = 1,NUMPLM_GL
       IF (FORCING(1,II) <= ZERO) CYCLE
       IF (SOURCE(1,II) < 1 .OR. SOURCE(1,II) > MGL .OR. SOURCE(2,II) < 1 .OR. SOURCE(2,II) > KBM1) &
            CALL FATAL_ERROR("Invalid plume source node or sigma layer")
       INODE = OWNED_PLUME_NODE(SOURCE(1,II))
       IF (INODE > 0) CALL RISE(II,INODE)
    END DO
# if defined (MULTIPROCESSOR)
    IF (PAR) CALL MPI_ALLREDUCE(MPI_IN_PLACE,PATH,SIZE(PATH),MPI_F,MPI_SUM,MPI_COMM_WORLD,IERR)
# endif

    ! Accumulate on owned cells only. No discharge changes the ambient
    ! water seen by another plume, even for overlapping footprints.
    ALLOCATE(NODES(MT),WEIGHT(MT),TRANSPORT(2+NFAB,NUMPLM_GL))
    TRANSPORT = 0.0_SP
    DO II = 1,NUMPLM_GL
       IF (FORCING(1,II) <= ZERO) CYCLE
       OUTLET(II) = MAXLOC(PATH(2,:,II),DIM=1)
       IF (PATH(2,OUTLET(II),II) <= ZERO) CALL FATAL_ERROR("Missing plume discharge")
       CALL EXTEND_FOOTPRINT(II,SOURCE(1,II),MAXVAL(PATH(1,:,II)))
       IF (OWNED_PLUME_NODE(SOURCE(1,II)) > 0) TRANSPORT(:,II) = FORCING(1,II)*FORCING(2:,II)
       DO K = SOURCE(2,II),OUTLET(II)+1,-1
          CALL PLUME_WEIGHTS(II,PATH(1,K,II),NODES,WEIGHT,NUM)
          DO I = 1,NUM
             J = NODES(I)
             VOLUME = -PATH(2,K,II)*WEIGHT(I)
             FLXPLM(J,K) = FLXPLM(J,K)-VOLUME
             TRANSPORT(1,II) = TRANSPORT(1,II)+VOLUME*T1(J,K)
             TRANSPORT(2,II) = TRANSPORT(2,II)+VOLUME*S1(J,K)
# if defined (FABM)
             IF (FABM_MODEL) TRANSPORT(3:,II) = TRANSPORT(3:,II)+VOLUME*FABM_ALL(J,K,:)
# endif
          END DO
       END DO
    END DO
# if defined (MULTIPROCESSOR)
    IF (PAR) CALL MPI_ALLREDUCE(MPI_IN_PLACE,TRANSPORT,SIZE(TRANSPORT),MPI_F,MPI_SUM,MPI_COMM_WORLD,IERR)
# endif

    DO II = 1,NUMPLM_GL
       IF (FORCING(1,II) <= ZERO) CYCLE
       K = OUTLET(II)
       CALL PLUME_WEIGHTS(II,PATH(1,K,II),NODES,WEIGHT,NUM)
       DO I = 1,NUM
          J = NODES(I)
          PART = WEIGHT(I)
          OLD_FLUX = FLXPLM(J,K)
          NEW_FLUX = OLD_FLUX+PART*PATH(2,K,II)
          IF (NEW_FLUX == ZERO) CALL FATAL_ERROR("Cancelling plume fluxes in one cell")
          TPLM(J,K) = (OLD_FLUX*TPLM(J,K)+PART*TRANSPORT(1,II))/NEW_FLUX
          SPLM(J,K) = (OLD_FLUX*SPLM(J,K)+PART*TRANSPORT(2,II))/NEW_FLUX
# if defined (FABM)
          IF (FABM_MODEL) FABMPLM(J,K,:) = (OLD_FLUX*FABMPLM(J,K,:)+PART*TRANSPORT(3:,II))/NEW_FLUX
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
         IF (PIPE_RADIUS <= ZERO) CALL FATAL_ERROR("PIPE_RADIUS must be positive")
         STATE%JETS = 1.0_SP
         RADIUS = PIPE_RADIUS
      END IF
      STATE%FLOW = FORCING(1,ID)/STATE%JETS
      STATE%ROOT_MOM = STATE%FLOW/RADIUS
      STATE%BUOYANCY = SOURCE_BUOYANCY(FORCING(3,ID),FORCING(2,ID),DEPTH, &
                                      GRAVITY,RHO1(INODE,K),STATE%FLOW)

      DO
         PATH(1,K,ID) = REAL(PI,SP)*STATE%JETS*(STATE%FLOW/STATE%ROOT_MOM)**2
         IF (K == 1) EXIT
         LAYER_DZ = DZZ(INODE,K-1)*D(INODE)
         IF (LAYER_DZ <= ZERO) CALL FATAL_ERROR("Non-positive plume layer spacing")
         N2 = MAX(0.0_SP,GRAVITY*(RHO1(INODE,K)-RHO1(INODE,K-1))/LAYER_DZ)
         CALL ADVANCE_PLUME(STATE,LAYER_DZ,N2,PLUME_DIFFUSOR_DISTANCE,ENTRAINED,REACHED)
         IF (.NOT.REACHED) EXIT

         PATH(2,K,ID) = -ENTRAINED
         K = K-1
      END DO
      PATH(2,K,ID) = STATE%JETS*STATE%FLOW
    END SUBROUTINE RISE
  END SUBROUTINE UPDATE_PLUMES_CALCULATED
END MODULE MOD_PLUME
# endif
