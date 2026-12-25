! Numerically independent kernels for the first phase of FVCOM type-4 nesting.
! This module deliberately does not modify the external-mode volume transport.
MODULE MOD_NESTING_TYPE4
  USE MOD_PREC, ONLY : SP, DP
  USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY : IEEE_IS_FINITE
  IMPLICIT NONE
  PRIVATE
  PUBLIC :: NEST4_RELAX_WEIGHT, NEST4_RELAX_SHEAR, NEST4_PROJECT_TRANSPORT, &
       & NEST4_TRANSPORT_TARGET, NEST4_EDGE_NORMAL, NEST4_CHARACTERISTIC_PAIR, &
       & NEST4_MATCH_EDGE_NORMALS, NEST4_FLATHER_NORMAL, NEST4_RAMP_WEIGHT, &
       & NEST4_SPATIAL_PROFILE, NEST4_ZETA_TARGET

CONTAINS

  ! Parent-model transport target in the directions normal and tangent to OBC.
  ! NX, NY is a unit normal; the tangential unit vector is (-NY, NX).
  ! The conservative projection can modify this soft target.
  PURE SUBROUTINE NEST4_TRANSPORT_TARGET(DU,DV,DEPTH,NX,NY,WN,WT,QX,QY)
    REAL(SP), INTENT(IN) :: DU,DV,DEPTH,NX,NY,WN,WT
    REAL(SP), INTENT(OUT) :: QX,QY
    REAL(SP) :: DN,DT
    DN = DU*NX + DV*NY
    DT = -DU*NY + DV*NX
    QX = DEPTH*(WN*DN*NX - WT*DT*NY)
    QY = DEPTH*(WN*DN*NY + WT*DT*NX)
  END SUBROUTINE NEST4_TRANSPORT_TARGET

  ! Unit outward normal to an open edge, using the third vertex/centroid to
  ! distinguish the interior side. Coordinates must be in metres.
  PURE SUBROUTINE NEST4_EDGE_NORMAL(DX,DY,IX,IY,NX,NY,EDGE_LENGTH)
    REAL(SP), INTENT(IN) :: DX,DY,IX,IY
    REAL(SP), INTENT(OUT) :: NX,NY,EDGE_LENGTH
    EDGE_LENGTH = SQRT(DX*DX+DY*DY)
    NX=0.0_SP; NY=0.0_SP
    IF(EDGE_LENGTH<=TINY(EDGE_LENGTH)) RETURN
    NX=DY/EDGE_LENGTH
    NY=-DX/EDGE_LENGTH
    IF(NX*IX+NY*IY>0.0_SP) THEN
       NX=-NX
       NY=-NY
    END IF
  END SUBROUTINE NEST4_EDGE_NORMAL

  ! Linear subcritical shallow-water characteristics, outward normal positive.
  ! Return both elevation and outward normal velocity from ONE incoming parent
  ! characteristic and ONE outgoing FVCOM characteristic.
  PURE SUBROUTINE NEST4_CHARACTERISTIC_PAIR(UN_INT,ETA_INT,UN_EXT,ETA_EXT,G,DEPTH, &
       & UN_BC,ETA_BC)
    REAL(SP), INTENT(IN) :: UN_INT,ETA_INT,UN_EXT,ETA_EXT,G,DEPTH
    REAL(SP), INTENT(OUT) :: UN_BC,ETA_BC
    REAL(SP) :: A,R_PLUS,R_MINUS
    A=SQRT(G/DEPTH)
    R_PLUS=UN_INT+A*ETA_INT
    R_MINUS=UN_EXT-A*ETA_EXT
    UN_BC=0.5_SP*(R_PLUS+R_MINUS)
    ETA_BC=0.5_SP*(R_PLUS-R_MINUS)/A
  END SUBROUTINE NEST4_CHARACTERISTIC_PAIR

  ! Flather's incoming subcritical characteristic at an outward normal edge.
  ! UN - sqrt(g/D)*ETA is inherited from the parent model, while ETA_LOCAL
  ! comes from FVCOM's own RK continuity update.
  PURE REAL(SP) FUNCTION NEST4_FLATHER_NORMAL(ETA_LOCAL,ETA_PARENT, &
       & UN_PARENT,G,DEPTH) RESULT(UN_BC)
    REAL(SP), INTENT(IN) :: ETA_LOCAL,ETA_PARENT,UN_PARENT,G,DEPTH
    UN_BC=UN_PARENT+SQRT(G/DEPTH)*(ETA_LOCAL-ETA_PARENT)
  END FUNCTION NEST4_FLATHER_NORMAL

  ! Impose one or two edge-normal velocity conditions on a B-grid cell.
  ! With one open edge, retain its tangential component from the model.
  ! With two open edges, uniquely reconstruct the Cartesian cell velocity.
  PURE SUBROUTINE NEST4_MATCH_EDGE_NORMALS(U,V,NEDGE,NX,NY,UN_TARGET,U_NEW,V_NEW,INFO)
    REAL(SP), INTENT(IN) :: U,V,NX(:),NY(:),UN_TARGET(:)
    INTEGER, INTENT(IN) :: NEDGE
    REAL(SP), INTENT(OUT) :: U_NEW,V_NEW
    INTEGER, INTENT(OUT) :: INFO
    REAL(SP) :: DET,DELTA
    U_NEW=U; V_NEW=V; INFO=0
    IF(NEDGE==1) THEN
       DELTA=UN_TARGET(1)-U*NX(1)-V*NY(1)
       U_NEW=U+DELTA*NX(1)
       V_NEW=V+DELTA*NY(1)
    ELSE IF(NEDGE==2) THEN
       DET=NX(1)*NY(2)-NX(2)*NY(1)
       IF(ABS(DET)<1.0E-3_SP) THEN
          INFO=1
          RETURN
       END IF
       U_NEW=(UN_TARGET(1)*NY(2)-UN_TARGET(2)*NY(1))/DET
       V_NEW=(NX(1)*UN_TARGET(2)-NX(2)*UN_TARGET(1))/DET
    ELSE
       INFO=2
    END IF
  END SUBROUTINE NEST4_MATCH_EDGE_NORMALS

  ! Cosine ramp with zero time derivative at both endpoints.
  ! HOURS is validated by MOD_NESTING when ramping is enabled.
  PURE REAL(SP) FUNCTION NEST4_RAMP_WEIGHT(ELAPSED_SECONDS,HOURS) RESULT(W)
    REAL(DP), INTENT(IN) :: ELAPSED_SECONDS
    REAL(SP), INTENT(IN) :: HOURS
    REAL(DP) :: FRACTION
    IF(ELAPSED_SECONDS <= 0.0_DP) THEN
       W=0.0_SP
    ELSE IF(ELAPSED_SECONDS >= 3600.0_DP*REAL(HOURS,DP)) THEN
       W=1.0_SP
    ELSE
       FRACTION=ELAPSED_SECONDS/(3600.0_DP*REAL(HOURS,DP))
       W=REAL(0.5_DP*(1.0_DP-COS(ACOS(-1.0_DP)*FRACTION)),SP)
    END IF
  END FUNCTION NEST4_RAMP_WEIGHT

  ! The reference is fixed throughout spin-up. Keep the endpoints exact.
  ELEMENTAL REAL(SP) FUNCTION NEST4_ZETA_TARGET(INITIAL,PARENT,R) RESULT(ETA)
    REAL(SP), INTENT(IN) :: INITIAL,PARENT,R
    IF(R<=0.0_SP) THEN
       ETA=INITIAL
    ELSEIF(R>=1.0_SP) THEN
       ETA=PARENT
    ELSE
       ETA=INITIAL+R*(PARENT-INITIAL)
    END IF
  END FUNCTION NEST4_ZETA_TARGET

  PURE SUBROUTINE NEST4_SPATIAL_PROFILE(NEIGHBORS, AT_OBC, AT_INTERIOR, ALPHA)
    INTEGER, INTENT(IN) :: NEIGHBORS(:,:)
    LOGICAL, INTENT(IN) :: AT_OBC(:), AT_INTERIOR(:)
    REAL(SP), INTENT(OUT) :: ALPHA(:)
    REAL(DP), PARAMETER :: INNER_ALPHA = 0.1_DP
    INTEGER, ALLOCATABLE :: TO_OBC(:), TO_INTERIOR(:)
    INTEGER :: I
    REAL(DP) :: X

    ALLOCATE(TO_OBC(SIZE(ALPHA)), TO_INTERIOR(SIZE(ALPHA)))
    CALL NEST4_LAYER_DISTANCE(NEIGHBORS, AT_OBC, TO_OBC)
    CALL NEST4_LAYER_DISTANCE(NEIGHBORS, AT_INTERIOR, TO_INTERIOR)
    DO I=1,SIZE(ALPHA)
       IF(TO_OBC(I)<0) THEN
          ! A component without access to an OBC has only weak relaxation.
          ALPHA(I)=REAL(INNER_ALPHA,SP)
       ELSE IF(TO_OBC(I)==0 .OR. TO_INTERIOR(I)<0) THEN
          ! OBC takes precedence if a one-row strip touches both sides.
          ! A fully nested component has no inner interface to taper toward.
          ALPHA(I)=1.0_SP
       ELSE
          ! Distance to both sides adapts the taper to the local strip width.
          ! This cubic has zero slope at both ends within the nesting zone.
          X=REAL(TO_INTERIOR(I),DP)/REAL(TO_OBC(I)+TO_INTERIOR(I),DP)
          ALPHA(I)=REAL(INNER_ALPHA+(1.0_DP-INNER_ALPHA)*X*X*(3.0_DP-2.0_DP*X),SP)
       END IF
    END DO
  END SUBROUTINE NEST4_SPATIAL_PROFILE

  PURE SUBROUTINE NEST4_LAYER_DISTANCE(NEIGHBORS, STARTS, DISTANCE)
    INTEGER, INTENT(IN) :: NEIGHBORS(:,:)
    LOGICAL, INTENT(IN) :: STARTS(:)
    INTEGER, INTENT(OUT) :: DISTANCE(:)
    INTEGER, ALLOCATABLE :: QUEUE(:)
    INTEGER :: FIRST, LAST, I, J, K

    ! A multi-source breadth-first walk counts rows through connected wet-grid
    ! topology. Coastlines and gaps cannot be crossed by straight-line shortcuts.
    ALLOCATE(QUEUE(SIZE(DISTANCE)))
    DISTANCE=-1
    FIRST=1
    LAST=0
    DO I=1,SIZE(DISTANCE)
       IF(.NOT. STARTS(I)) CYCLE
       LAST=LAST+1
       QUEUE(LAST)=I
       DISTANCE(I)=0
    END DO
    DO WHILE(FIRST<=LAST)
       I=QUEUE(FIRST)
       FIRST=FIRST+1
       DO K=1,SIZE(NEIGHBORS,1)
          J=NEIGHBORS(K,I)
          IF(J==0) CYCLE
          IF(DISTANCE(J)>=0) CYCLE
          DISTANCE(J)=DISTANCE(I)+1
          LAST=LAST+1
          QUEUE(LAST)=J
       END DO
    END DO
  END SUBROUTINE NEST4_LAYER_DISTANCE

  PURE REAL(SP) FUNCTION NEST4_RELAX_WEIGHT(ALPHA_NEST, DT, TAU, ON_OBC) RESULT(W)
    REAL(SP), INTENT(IN) :: ALPHA_NEST, DT, TAU
    LOGICAL, INTENT(IN) :: ON_OBC

    ! OBC is a hard Dirichlet boundary, not an artificially short timescale.
    IF (ON_OBC) THEN
       W = 1.0_SP
    ELSE IF (ALPHA_NEST <= 0.0_SP .OR. DT <= 0.0_SP) THEN
       W = 0.0_SP
    ELSE
       ! Input validation (ALPHA_NEST in [0,1], TAU>0) is done by MOD_NESTING.
       W = REAL(1.0_DP - EXP(-REAL(ALPHA_NEST,DP)*REAL(DT,DP)/REAL(TAU,DP)),SP)
    END IF
  END FUNCTION NEST4_RELAX_WEIGHT

  PURE SUBROUTINE NEST4_RELAX_SHEAR(MODEL, PARENT, DZ, W, RESULT)
    REAL(SP), INTENT(IN) :: MODEL(:), PARENT(:), DZ(:), W
    REAL(SP), INTENT(OUT) :: RESULT(:)
    REAL(DP) :: DZSUM, MODEL_MEAN, PARENT_MEAN, NEW_MEAN

    ! Preserve the input model's depth mean (already corrected by ADJUST2D3D).
    ! Only the zero-depth-mean vertical structure is relaxed to the parent.
    IF (W <= 0.0_SP) THEN
       RESULT = MODEL
       RETURN
    END IF
    DZSUM = SUM(REAL(DZ,DP))
    IF (DZSUM <= 0.0_DP) THEN
       RESULT = MODEL
       RETURN
    END IF
    MODEL_MEAN  = SUM(REAL(MODEL,DP)*REAL(DZ,DP))/DZSUM
    PARENT_MEAN = SUM(REAL(PARENT,DP)*REAL(DZ,DP))/DZSUM
    RESULT = REAL(MODEL_MEAN,SP) + (1.0_SP-W)*(MODEL-REAL(MODEL_MEAN,SP)) &
         & + W*(PARENT-REAL(PARENT_MEAN,SP))

    ! Remove the small residual caused by SP rounding; keeps 2D/3D consistent.
    NEW_MEAN = SUM(REAL(RESULT,DP)*REAL(DZ,DP))/DZSUM
    RESULT = RESULT + REAL(MODEL_MEAN-NEW_MEAN,SP)
  END SUBROUTINE NEST4_RELAX_SHEAR


  ! Minimum-magnitude correction to element-integrated transports.
  ! The operator B is FVCOM's unmodified EXTEL_EDGE CV half-edge divergence:
  ! F_e = -qy_x * DLTYE + qy_y * DLTXE,  B(q)(ia)-=F, B(q)(ib)+=F.
  ! All constraints are on owned NON-OBC nodes. OBC nodes take up the residual
  ! as a real open-boundary volume exchange, not as an interior source.
  ! Optional TANX/TANY: a unit tangent per cell (zero elsewhere). Where it is
  ! non-zero the mobility acts along it only, so the correction there stays
  ! along the tangent (land cells: no flow across the coast). Without them,
  ! the computation is unchanged.
  SUBROUTINE NEST4_PROJECT_TRANSPORT(M,MT,NT,NCV,TRI,ENDS,DX,DY, &
       & AREA, BTYPE, MOBILITY, DELTA_ETA, QX_SOFT,QY_SOFT,DT, &
       & DQX,DQY,INFO,ITER,RELRES,EXCHANGE_NODE,EXCHANGE_CELL,GLOBAL_SUM, &
       & GLOBAL_SUM_PAIR,N_OWNED,TANX,TANY)
    INTEGER, INTENT(IN) :: M,MT,NT,NCV,N_OWNED
    INTEGER, INTENT(IN) :: TRI(:),ENDS(:,:),BTYPE(0:MT)
    REAL(SP), INTENT(IN) :: DX(:),DY(:),AREA(0:MT),MOBILITY(0:NT)
    REAL(SP), INTENT(IN) :: DELTA_ETA(0:MT), QX_SOFT(0:NT),QY_SOFT(0:NT),DT
    REAL(SP), INTENT(OUT) :: DQX(0:NT),DQY(0:NT),RELRES
    INTEGER, INTENT(OUT) :: INFO,ITER
    REAL(SP), INTENT(IN), OPTIONAL :: TANX(0:NT),TANY(0:NT)
    INTERFACE
       SUBROUTINE EXCHANGE_NODE(F)
         IMPORT SP
         REAL(SP), ALLOCATABLE, INTENT(INOUT) :: F(:)
       END SUBROUTINE
       SUBROUTINE EXCHANGE_CELL(FX,FY)
         IMPORT SP
         REAL(SP), ALLOCATABLE, INTENT(INOUT) :: FX(:),FY(:)
       END SUBROUTINE
       SUBROUTINE GLOBAL_SUM_PAIR(VALUES)
         IMPORT DP
         REAL(DP), INTENT(INOUT) :: VALUES(2)
       END SUBROUTINE
       FUNCTION GLOBAL_SUM(X) RESULT(Y)
         IMPORT DP
         REAL(DP), INTENT(IN) :: X
         REAL(DP) :: Y
       END FUNCTION
    END INTERFACE
    REAL(SP), ALLOCATABLE :: PHI(:),RES(:),DIR(:),Z(:),AP(:),RHS(:),DIAG(:)
    REAL(SP), ALLOCATABLE :: AX(:),AY(:),DIV(:)
    REAL(SP), ALLOCATABLE :: TX(:),TY(:)
    LOGICAL :: HAS_TAN
    REAL(DP) :: RHSNORM2,RHO,RHO_NEW,PDOT,STEP,BETA,NORM2
    REAL(DP) :: DOTS(2)
    INTEGER, ALLOCATABLE :: EDGES(:)
    INTEGER :: E,IA,IB,C,I,UNREACHABLE,NEDGES
    LOGICAL :: NONFINITE
    INTEGER, PARAMETER :: MAXITER = 350
    REAL(DP), PARAMETER :: TOL = 5.0E-6_DP

    INFO = 0; ITER = 0; RELRES = 0.0_SP
    DQX = 0.0_SP; DQY = 0.0_SP
    ! INFO=6 rejects nonfinite data. Make this decision collectively before
    ! any rank can leave the solver; a local early return could deadlock MPI.
    ! NEST4_INIT_GEOMETRY validates the fixed AREA, DX, DY and mobility
    ! weights once. Only the targets and time step can change here.
    NONFINITE = .NOT. IEEE_IS_FINITE(DT) .OR. &
         & .NOT. ALL(IEEE_IS_FINITE(DELTA_ETA(1:M))) .OR. &
         & .NOT. ALL(IEEE_IS_FINITE(QX_SOFT)) .OR. &
         & .NOT. ALL(IEEE_IS_FINITE(QY_SOFT))
    IF(GLOBAL_SUM(REAL(MERGE(1,0,NONFINITE),DP))>0.0_DP) THEN
       INFO=6; RETURN
    END IF
    IF (DT <= 0.0_SP) THEN
       INFO = 4; RETURN
    END IF
    ALLOCATE(PHI(0:MT),RES(0:MT),DIR(0:MT),Z(0:MT),AP(0:MT), &
         & RHS(0:MT),DIAG(0:MT),AX(0:NT),AY(0:NT),DIV(0:MT))
    HAS_TAN = PRESENT(TANX) .AND. PRESENT(TANY)
    ALLOCATE(TX(0:NT),TY(0:NT))
    TX=0.0_SP; TY=0.0_SP
    IF(HAS_TAN) THEN
       TX=TANX; TY=TANY
    END IF
    ! Preserve the original half-edge order. Only skip owned cells whose
    ! prescribed transport and mobility are both zero. A halo may receive a
    ! nonzero correction from its owner even when the local inputs are zero.
    ALLOCATE(EDGES(NCV))
    NEDGES=0
    DO E=1,NCV
       C=TRI(E)
       IF(C<=N_OWNED .AND. MOBILITY(C)==0.0_SP .AND. &
            & QX_SOFT(C)==0.0_SP .AND. QY_SOFT(C)==0.0_SP) CYCLE
       NEDGES=NEDGES+1
       EDGES(NEDGES)=E
    END DO
    CALL APPLY_B(QX_SOFT,QY_SOFT,DIV)
    RHS=0.0_SP; DIAG=0.0_SP
    DO I=1,M
       IF(BTYPE(I) /= 2) RHS(I) = -AREA(I)*DELTA_ETA(I)/DT-DIV(I)
    END DO

    ! Jacobi approximation from per-half-edge contributions. A is B W B^T.
    DO E=1,NCV
       C=TRI(E); IA=ENDS(E,1); IB=ENDS(E,2)
       IF (MOBILITY(C) <= 0.0_SP) CYCLE
       IF (HAS_TAN .AND. TX(C)**2+TY(C)**2 > 0.0_SP) THEN
          ! Only the half-edge flux of the along-tangent transport counts.
          DIAG(IA)=DIAG(IA)+MOBILITY(C)*(-DY(E)*TX(C)+DX(E)*TY(C))**2
          DIAG(IB)=DIAG(IB)+MOBILITY(C)*(-DY(E)*TX(C)+DX(E)*TY(C))**2
          CYCLE
       END IF
       DIAG(IA)=DIAG(IA)+MOBILITY(C)*(DX(E)**2+DY(E)**2)
       DIAG(IB)=DIAG(IB)+MOBILITY(C)*(DX(E)**2+DY(E)**2)
    END DO
    RHSNORM2=GLOBAL_SUM(SUM(REAL(RHS(1:M),DP)**2))
    IF(.NOT. IEEE_IS_FINITE(RHSNORM2)) THEN
       INFO=6; RETURN
    END IF
    IF(RHSNORM2 <= 1.0E-60_DP) THEN
       DQX=QX_SOFT; DQY=QY_SOFT
       RETURN
    END IF
    UNREACHABLE=0
    DO I=1,M
       IF(BTYPE(I) /= 2 .AND. DIAG(I) <= 0.0_SP .AND. ABS(RHS(I)) > 0.0_SP) &
            & UNREACHABLE=1
    END DO
    ! All ranks must see the same failure before any further collective.
    IF(GLOBAL_SUM(REAL(UNREACHABLE,DP))>0.0_DP) THEN
       INFO=3; RETURN
    END IF

    PHI=0.0_SP; RES=RHS; Z=0.0_SP; DIR=0.0_SP
    DO I=1,M
       IF(BTYPE(I) /= 2 .AND. DIAG(I)>0.0_SP) Z(I)=RES(I)/DIAG(I)
    END DO
    DIR=Z
    RHO=GLOBAL_SUM(SUM(REAL(RES(1:M),DP)*REAL(Z(1:M),DP)))
    IF(.NOT. IEEE_IS_FINITE(RHO) .OR. RHO <= 0.0_DP) THEN
       INFO=2; RETURN
    END IF

    DO ITER=1,MAXITER
       CALL APPLY_A(DIR,AP)
       PDOT=GLOBAL_SUM(SUM(REAL(DIR(1:M),DP)*REAL(AP(1:M),DP)))
       IF(.NOT. IEEE_IS_FINITE(PDOT) .OR. PDOT <= 0.0_DP) THEN
          INFO=2; EXIT
       END IF
       STEP=RHO/PDOT
       DO I=1,M
          IF(BTYPE(I) == 2) CYCLE
          PHI(I)=PHI(I)+REAL(STEP,SP)*DIR(I)
          RES(I)=RES(I)-REAL(STEP,SP)*AP(I)
       END DO
       ! Both dot products depend on the updated residual. Reduce the pair
       ! together, but still test convergence before requiring positive rho.
       DO I=1,M
          IF(BTYPE(I) /= 2 .AND. DIAG(I)>0.0_SP) Z(I)=RES(I)/DIAG(I)
       END DO
       DOTS(1)=SUM(REAL(RES(1:M),DP)**2)
       DOTS(2)=SUM(REAL(RES(1:M),DP)*REAL(Z(1:M),DP))
       CALL GLOBAL_SUM_PAIR(DOTS)
       NORM2=DOTS(1)
       IF(.NOT. IEEE_IS_FINITE(NORM2)) THEN
          INFO=6; RETURN
       END IF
       RELRES=REAL(SQRT(NORM2/RHSNORM2),SP)
       IF(RELRES <= TOL) EXIT
       RHO_NEW=DOTS(2)
       IF(.NOT. IEEE_IS_FINITE(RHO_NEW) .OR. RHO_NEW<=0.0_DP) THEN
          INFO=2; EXIT
       END IF
       BETA=RHO_NEW/RHO
       DIR=Z+REAL(BETA,SP)*DIR
       RHO=RHO_NEW
    END DO
    IF(INFO /= 0) RETURN
    IF(RELRES>TOL) THEN
       INFO=1; RETURN
    END IF

    CALL EXCHANGE_NODE(PHI)
    CALL APPLY_BT(PHI,AX,AY)
    IF(HAS_TAN) THEN
       AX=MOBILITY*AX; AY=MOBILITY*AY
       CALL TANGENT_ONLY(AX,AY)
       AX=QX_SOFT+AX; AY=QY_SOFT+AY
    ELSE
       AX=QX_SOFT+MOBILITY*AX
       AY=QY_SOFT+MOBILITY*AY
    END IF
    CALL EXCHANGE_CELL(AX,AY)
    DQX=AX
    DQY=AY
    NONFINITE = .NOT. ALL(IEEE_IS_FINITE(DQX)) .OR. .NOT. ALL(IEEE_IS_FINITE(DQY))
    IF(GLOBAL_SUM(REAL(MERGE(1,0,NONFINITE),DP))>0.0_DP) THEN
       INFO=6; RETURN
    END IF
    ! Final residual check for the actual returned transport and state change.
    CALL APPLY_B(DQX,DQY,DIV)
    NORM2=0.0_DP
    DO I=1,M
       IF(BTYPE(I) /= 2) NORM2=NORM2+REAL(DIV(I)+AREA(I)*DELTA_ETA(I)/DT,DP)**2
    END DO
    NORM2=GLOBAL_SUM(NORM2)
    IF(.NOT. IEEE_IS_FINITE(NORM2)) THEN
       INFO=6; RETURN
    END IF
    RELRES=REAL(SQRT(NORM2/RHSNORM2),SP)
    IF(RELRES > 2.0E-5_SP) INFO=5

  CONTAINS
    ! Keep only the component along the cell's tangent, where it has one.
    SUBROUTINE TANGENT_ONLY(QX,QY)
      REAL(SP), INTENT(INOUT) :: QX(0:NT),QY(0:NT)
      INTEGER :: K
      REAL(SP) :: P
      DO K=0,NT
         IF(TX(K)**2+TY(K)**2 <= 0.0_SP) CYCLE
         P=QX(K)*TX(K)+QY(K)*TY(K)
         QX(K)=P*TX(K); QY(K)=P*TY(K)
      END DO
    END SUBROUTINE TANGENT_ONLY

    SUBROUTINE APPLY_B(QX,QY,OUT)
      REAL(SP), INTENT(IN) :: QX(0:NT),QY(0:NT)
      REAL(SP), INTENT(OUT) :: OUT(0:MT)
      REAL(SP) :: FLUX
      INTEGER :: J,A,B,K,L
      OUT=0.0_SP
      DO L=1,NEDGES
         J=EDGES(L)
         K=TRI(J); A=ENDS(J,1); B=ENDS(J,2)
         FLUX=-QX(K)*DY(J)+QY(K)*DX(J)
         OUT(A)=OUT(A)-FLUX
         OUT(B)=OUT(B)+FLUX
      END DO
    END SUBROUTINE APPLY_B

    SUBROUTINE APPLY_BT(POT,QX,QY)
      REAL(SP), INTENT(IN) :: POT(0:MT)
      REAL(SP), INTENT(OUT) :: QX(0:NT),QY(0:NT)
      INTEGER :: J,K,A,B,L
      REAL(SP) :: DIFF
      QX=0.0_SP; QY=0.0_SP
      DO L=1,NEDGES
         J=EDGES(L)
         K=TRI(J); A=ENDS(J,1); B=ENDS(J,2)
         DIFF=POT(B)-POT(A)
         QX(K)=QX(K)-DY(J)*DIFF
         QY(K)=QY(K)+DX(J)*DIFF
      END DO
    END SUBROUTINE APPLY_BT

    SUBROUTINE APPLY_A(POT,OUT)
      REAL(SP), ALLOCATABLE, INTENT(INOUT) :: POT(:)
      REAL(SP), INTENT(OUT) :: OUT(0:MT)
      CALL EXCHANGE_NODE(POT)
      CALL APPLY_BT(POT,AX,AY)
      AX=AX*MOBILITY; AY=AY*MOBILITY
      IF(HAS_TAN) CALL TANGENT_ONLY(AX,AY)
      CALL EXCHANGE_CELL(AX,AY)
      CALL APPLY_B(AX,AY,OUT)
      DO I=1,MT
         IF(BTYPE(I) == 2) OUT(I)=0.0_SP
      END DO
    END SUBROUTINE APPLY_A
  END SUBROUTINE NEST4_PROJECT_TRANSPORT

END MODULE MOD_NESTING_TYPE4
