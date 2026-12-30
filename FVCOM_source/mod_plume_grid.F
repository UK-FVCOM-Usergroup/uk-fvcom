# if defined (PLUME_CALCULATED)
MODULE MOD_PLUME_GRID
  USE ALL_VARS
# if defined (WET_DRY)
  USE MOD_WD, ONLY: ISWETN
# endif
  USE MOD_UTILS, ONLY: FATAL_ERROR
# if defined (MULTIPROCESSOR)
  USE MOD_PAR, ONLY: NMAP, NXMAP, NLID_X, AEXCHANGE
  USE MOD_TYPES, ONLY: COMM
# endif
  IMPLICIT NONE
  PRIVATE
  PUBLIC :: SETUP_PLUME_GRID, OWNED_PLUME_NODE, OWNED_PLUME_NODE_LOCAL, EXTEND_FOOTPRINT, PLUME_WEIGHTS, EXCHANGE_PLUME

  PUBLIC :: LOCAL_INTAKE_WEIGHTS
  PUBLIC :: RELEASE_MAP, TERMINAL_WEIGHTS, BED_CONTACT
  TYPE RELEASE_CELL
     INTEGER :: NODE,LAYER
     REAL(DP) :: WEIGHT
  END TYPE
  TYPE RELEASE_MAP
     INTEGER :: COUNT
     TYPE(RELEASE_CELL), ALLOCATABLE :: CELL(:)
  END TYPE
  TYPE TERMINAL_DISC
     REAL(DP) :: ORIGIN(2),OFFSET(2),DEPTH,RADIUS,TOL,BASIS(2,2),VERTICAL
  END TYPE
  TYPE POLYGON
     INTEGER :: COUNT
     REAL(DP) :: XY(2,10)
  END TYPE

  ! Each node is stored and integrated on just one rank. Only the area
  ! and cumulative area of a ring are common to all ranks.
  TYPE RING
     INTEGER, ALLOCATABLE :: NODE(:)
     REAL(SP) :: AREA, COVERED
  END TYPE
  TYPE FOOTPRINT
     INTEGER :: SOURCE = 0, COUNT = 0
     LOGICAL :: EXHAUSTED = .FALSE.
     TYPE(RING), ALLOCATABLE :: RINGS(:)
  END TYPE
  TYPE(FOOTPRINT), ALLOCATABLE :: PATCH(:)
  ! Never let an owner-only search change a collective footprint.
  TYPE(FOOTPRINT) :: LOCAL_PATCH
  LOGICAL, ALLOCATABLE :: OWNED(:)
# if defined (MULTIPROCESSOR)
  TYPE(COMM), ALLOCATABLE :: TO_COPIES(:), TO_OWNER(:)
# endif

CONTAINS

  SUBROUTINE SETUP_PLUME_GRID
# if defined (MULTIPROCESSOR)
    INTEGER, ALLOCATABLE :: OWNER(:), SEND(:), RECV(:)
    INTEGER :: P, I, J, NS, NR, SENT, RECEIVED
# endif
    LOCAL_PATCH = FOOTPRINT()
    IF (ALLOCATED(PATCH)) DEALLOCATE(PATCH)
    IF (ALLOCATED(OWNED)) DEALLOCATE(OWNED)
    ALLOCATE(OWNED(0:MT))
    OWNED = .FALSE.
    OWNED(1:M) = .TRUE.
# if defined (MULTIPROCESSOR)
    IF (.NOT.PAR) RETURN
    ! A boundary node can be internal on several ranks. Match ACOLLECT's
    ! last-writer rule using the existing FVCOM maps, retaining local IDs only.
    ALLOCATE(OWNER(0:MT),SEND(MT),RECV(MT))
    OWNER = 0
    DO P = 1,NPROCS
       DO I = 1,NMAP(P)%NSIZE
          J = NLID_X(NMAP(P)%LOC_2_GL(I))
          IF (J > 0) OWNER(J) = P
       END DO
    END DO
    IF (ANY(OWNER(1:MT) == 0)) CALL FATAL_ERROR("Plume node without owner")
    OWNED = OWNER == MYID

    ! Send in the receiver's local order, including shared nodes and halos.
    ! The reverse map has one inbox slot per copy so simultaneous requests
    ! for the same node cannot overwrite one another.
    IF (ALLOCATED(TO_COPIES)) THEN
       DO P = 1,NPROCS
          DEALLOCATE(TO_COPIES(P)%SNDP,TO_COPIES(P)%RCVP,TO_OWNER(P)%RCVP)
       END DO
       DEALLOCATE(TO_COPIES,TO_OWNER)
    END IF
    ALLOCATE(TO_COPIES(NPROCS),TO_OWNER(NPROCS))
    SENT = 0
    RECEIVED = 0
    DO P = 1,NPROCS
       NS = 0
       NR = 0
       IF (P /= MYID) THEN
          DO I = 1,NXMAP(P)%NSIZE
             J = NLID_X(NXMAP(P)%LOC_2_GL(I))
             IF (.NOT.OWNED(J)) CYCLE
             NS = NS+1
             SEND(NS) = J
          END DO
          DO I = 1,MT
             IF (OWNER(I) /= P) CYCLE
             NR = NR+1
             RECV(NR) = I
          END DO
       END IF
       TO_COPIES(P)%NSND = NS
       TO_COPIES(P)%NRCV = NR
       TO_COPIES(P)%RCPT = RECEIVED
       ALLOCATE(TO_COPIES(P)%SNDP(NS),TO_COPIES(P)%RCVP(NR))
       TO_COPIES(P)%SNDP = SEND(1:NS)
       TO_COPIES(P)%RCVP = RECV(1:NR)
       TO_OWNER(P)%NSND = NR
       TO_OWNER(P)%NRCV = NS
       TO_OWNER(P)%RCPT = SENT
       TO_OWNER(P)%SNDP => TO_COPIES(P)%RCVP
       ALLOCATE(TO_OWNER(P)%RCVP(NS))
       TO_OWNER(P)%RCVP = [(MT+SENT+I,I=1,NS)]
       SENT = SENT+NS
       RECEIVED = RECEIVED+NR
    END DO
# endif
  END SUBROUTINE SETUP_PLUME_GRID

  INTEGER FUNCTION OWNED_PLUME_NODE(GLOBAL_ID) RESULT(LOCAL_ID)
    INTEGER, INTENT(IN) :: GLOBAL_ID
    LOCAL_ID = GLOBAL_ID
# if defined (MULTIPROCESSOR)
    IF (PAR) LOCAL_ID = NLID_X(GLOBAL_ID)
# endif
    IF (.NOT.OWNED(LOCAL_ID)) LOCAL_ID = 0
  END FUNCTION OWNED_PLUME_NODE

  LOGICAL FUNCTION OWNED_PLUME_NODE_LOCAL(J)
    INTEGER, INTENT(IN) :: J
    OWNED_PLUME_NODE_LOCAL = OWNED(J)
  END FUNCTION OWNED_PLUME_NODE_LOCAL

  SUBROUTINE EXCHANGE_PLUME(A,B,C)
    REAL(SP), ALLOCATABLE, TARGET, INTENT(INOUT) :: A(:,:)
    REAL(SP), ALLOCATABLE, TARGET, INTENT(INOUT), OPTIONAL :: B(:,:), C(:,:)
# if defined (MULTIPROCESSOR)
    IF (PAR) CALL AEXCHANGE(TO_COPIES,MYID,NPROCS,A,B,C)
# endif
  END SUBROUTINE EXCHANGE_PLUME

  ! Expand the static graph only when a plume outgrows its cached rings.
  ! All ranks participate, even those with no local nodes in the last ring.
  SUBROUTINE EXTEND_FOOTPRINT(ID,GLOBAL_ID,TARGET_AREA)
    INTEGER, INTENT(IN) :: ID, GLOBAL_ID
    REAL(SP), INTENT(IN) :: TARGET_AREA
    IF (ALLOCATED(PATCH)) THEN
       IF (SIZE(PATCH) /= NUMPLM_GL) DEALLOCATE(PATCH)
    END IF
    IF (.NOT.ALLOCATED(PATCH)) ALLOCATE(PATCH(NUMPLM_GL))
    CALL GROW_FOOTPRINT(PATCH(ID),GLOBAL_ID,TARGET_AREA)
  END SUBROUTINE EXTEND_FOOTPRINT

  ! Probe the actual intake rings, not the entire neighbourhood of
  ! the centre. Do not trust a halo copy's area or scalar fields.
  SUBROUTINE LOCAL_INTAKE_WEIGHTS(GLOBAL_ID,TARGET_AREA,NODES,WEIGHT,NUM)
    INTEGER, INTENT(IN) :: GLOBAL_ID
    REAL(SP), INTENT(IN) :: TARGET_AREA
    INTEGER, INTENT(OUT) :: NODES(:),NUM
    REAL(SP), INTENT(OUT) :: WEIGHT(:)
    LOGICAL :: HALO
    INTEGER :: J
    J = OWNED_PLUME_NODE(GLOBAL_ID)
    NUM = 0
    IF (J == 0) RETURN
    IF (ART1(J) >= TARGET_AREA) THEN
       NODES(1) = J
       WEIGHT(1) = 1._SP
       NUM = 1
       RETURN
    END IF
    CALL GROW_FOOTPRINT(LOCAL_PATCH,GLOBAL_ID,TARGET_AREA,HALO)
    IF (HALO) RETURN
    CALL RING_WEIGHTS(LOCAL_PATCH,TARGET_AREA,NODES,WEIGHT,NUM)
  END SUBROUTINE LOCAL_INTAKE_WEIGHTS

  ! With HALO present, commit complete local rings only. A partially
  ! filled outer ring still needs the area of every node in that ring.
  SUBROUTINE GROW_FOOTPRINT(F,GLOBAL_ID,TARGET_AREA,HALO)
    TYPE(FOOTPRINT), INTENT(INOUT) :: F
    INTEGER, INTENT(IN) :: GLOBAL_ID
    REAL(SP), INTENT(IN) :: TARGET_AREA
    LOGICAL, OPTIONAL, INTENT(OUT) :: HALO
    INTEGER :: I, J, K, L, R, NUM, INBOX
    INTEGER, ALLOCATABLE :: CANDIDATE(:), REQUEST(:)
    LOGICAL, ALLOCATABLE :: SEEN(:)
    TYPE(RING), ALLOCATABLE :: LARGER(:)
    REAL(SP) :: AREA, COVERED
# if defined (MULTIPROCESSOR)
    INTEGER :: P, IERR
# endif
    IF (PRESENT(HALO)) HALO = .FALSE.
    IF (F%SOURCE /= GLOBAL_ID) THEN
       F = FOOTPRINT()
       F%SOURCE = GLOBAL_ID
       ALLOCATE(F%RINGS(4))
    END IF
    COVERED = 0.0_SP
    IF (F%COUNT > 0) COVERED = F%RINGS(F%COUNT)%COVERED
    IF (F%EXHAUSTED .OR. COVERED >= TARGET_AREA) RETURN
    INBOX = 0
# if defined (MULTIPROCESSOR)
    IF (PAR .AND. .NOT.PRESENT(HALO)) INBOX = SUM(TO_OWNER%NRCV)
# endif
    ALLOCATE(SEEN(MT),CANDIDATE(MT))
    IF (.NOT.PRESENT(HALO)) ALLOCATE(REQUEST(0:MT+INBOX))
    SEEN = .FALSE.
    DO R = 1,F%COUNT
       SEEN(F%RINGS(R)%NODE) = .TRUE.
    END DO
    DO WHILE (COVERED < TARGET_AREA)
       R = F%COUNT
       NUM = 0
       IF (R == 0) THEN
          J = OWNED_PLUME_NODE(GLOBAL_ID)
          IF (J > 0) CALL ADD_NODE(J)
       ELSE
          IF (ALLOCATED(REQUEST)) REQUEST = 0
          DO I = 1,SIZE(F%RINGS(R)%NODE)
             J = F%RINGS(R)%NODE(I)
             DO K = 1,NTSN(J)
                L = NBSN(J,K)
                IF (L < 1 .OR. L > MT) CYCLE
                IF (OWNED(L)) THEN
                   CALL ADD_NODE(L)
                ELSE IF (PRESENT(HALO)) THEN
                   HALO = .TRUE.
                   RETURN
                ELSE
                   REQUEST(L) = 1
                END IF
             END DO
          END DO
# if defined (MULTIPROCESSOR)
          IF (PAR .AND. .NOT.PRESENT(HALO)) THEN
             CALL AEXCHANGE(TO_OWNER,MYID,NPROCS,REQUEST)
             DO P = 1,NPROCS
                DO I = 1,TO_OWNER(P)%NRCV
                   IF (REQUEST(TO_OWNER(P)%RCVP(I)) /= 0) CALL ADD_NODE(TO_COPIES(P)%SNDP(I))
                END DO
             END DO
          END IF
# endif
       END IF
       AREA = SUM(ART1(CANDIDATE(1:NUM)))
# if defined (MULTIPROCESSOR)
       IF (PAR .AND. .NOT.PRESENT(HALO)) CALL MPI_ALLREDUCE(MPI_IN_PLACE,AREA,1,MPI_F,MPI_SUM,MPI_COMM_WORLD,IERR)
# endif
       IF (AREA <= 0.0_SP) THEN
          IF (R == 0) CALL FATAL_ERROR("Missing plume source or non-positive area")
          F%EXHAUSTED = .TRUE.
          EXIT
       END IF
       IF (R == SIZE(F%RINGS)) THEN
          ALLOCATE(LARGER(2*R))
          LARGER(1:R) = F%RINGS
          CALL MOVE_ALLOC(LARGER,F%RINGS)
       END IF
       COVERED = COVERED+AREA
       F%COUNT = R+1
       F%RINGS(R+1)%NODE = CANDIDATE(1:NUM)
       F%RINGS(R+1)%AREA = AREA
       F%RINGS(R+1)%COVERED = COVERED
    END DO
  CONTAINS
    SUBROUTINE ADD_NODE(NODE)
      INTEGER, INTENT(IN) :: NODE
      IF (SEEN(NODE) .OR. ART1(NODE) <= ZERO) RETURN
      SEEN(NODE) = .TRUE.
      NUM = NUM+1
      CANDIDATE(NUM) = NODE
    END SUBROUTINE ADD_NODE
  END SUBROUTINE GROW_FOOTPRINT

  ! Normalize local weights by the global covered area. Only the outer
  ! ring can be partially filled. An exhausted component uses its full area.
  SUBROUTINE PLUME_WEIGHTS(ID,TARGET_AREA,NODES,WEIGHT,NUM)
    INTEGER, INTENT(IN) :: ID
    REAL(SP), INTENT(IN) :: TARGET_AREA
    INTEGER, INTENT(OUT) :: NODES(:), NUM
    REAL(SP), INTENT(OUT) :: WEIGHT(:)
    CALL RING_WEIGHTS(PATCH(ID),TARGET_AREA,NODES,WEIGHT,NUM)
  END SUBROUTINE PLUME_WEIGHTS

  SUBROUTINE RING_WEIGHTS(F,TARGET_AREA,NODES,WEIGHT,NUM)
    TYPE(FOOTPRINT), INTENT(IN) :: F
    REAL(SP), INTENT(IN) :: TARGET_AREA
    INTEGER, INTENT(OUT) :: NODES(:), NUM
    REAL(SP), INTENT(OUT) :: WEIGHT(:)
    INTEGER :: R, FIRST
    REAL(SP) :: COVERED
    NUM = 0
    COVERED = 0.0_SP
    DO R = 1,F%COUNT
       ASSOCIATE(BAND => F%RINGS(R))
         FIRST = NUM+1
         NUM = NUM+SIZE(BAND%NODE)
         NODES(FIRST:NUM) = BAND%NODE
         WEIGHT(FIRST:NUM) = ART1(BAND%NODE)
         IF (R > 1 .AND. BAND%AREA >= TARGET_AREA-COVERED) THEN
            WEIGHT(FIRST:NUM) = WEIGHT(FIRST:NUM)*((TARGET_AREA-COVERED)/BAND%AREA)
            COVERED = TARGET_AREA
            EXIT
         END IF
         COVERED = BAND%COVERED
         IF (COVERED >= TARGET_AREA) EXIT
       END ASSOCIATE
    END DO
    WEIGHT(1:NUM) = WEIGHT(1:NUM)/COVERED
  END SUBROUTINE RING_WEIGHTS

  ! Local metric coordinates relative to the last trajectory node.
  FUNCTION METRES(J,ORIGIN) RESULT(XY)
    INTEGER, INTENT(IN) :: J
    REAL(DP), INTENT(IN) :: ORIGIN(2)
    REAL(DP) :: XY(2)
# if defined (SPHERICAL)
    REAL(DP), PARAMETER :: RAD = PI/180
    XY = [MODULO(REAL(LON(J),DP)-ORIGIN(1)+180,360._DP)-180, REAL(LAT(J),DP)-ORIGIN(2)]
    XY(1) = XY(1)*COS(0.5_DP*RAD*(REAL(LAT(J),DP)+ORIGIN(2)))
    XY = XY*(6371000._DP*RAD)
# else
    XY = [VX(J),VY(J)]-ORIGIN
# endif
  END FUNCTION METRES

  ! Sutherland-Hodgman clipping in the plane of the unit disc. A square
  ! intersected with four dual-cell edges and two layer faces has <=10 vertices.
  SUBROUTINE CLIP_FACE(POLY,NORMAL,LIMIT)
    TYPE(POLYGON), INTENT(INOUT) :: POLY
    REAL(DP), INTENT(IN) :: NORMAL(2),LIMIT
    TYPE(POLYGON) :: OUT
    INTEGER :: I
    REAL(DP) :: A(2),B(2),FA,FB
    IF (POLY%COUNT == 0) RETURN
    OUT%COUNT = 0
    A = POLY%XY(:,POLY%COUNT)
    FA = DOT_PRODUCT(NORMAL,A)-LIMIT
    DO I = 1,POLY%COUNT
       B = POLY%XY(:,I)
       FB = DOT_PRODUCT(NORMAL,B)-LIMIT
       IF ((FA < 0 .AND. FB > 0) .OR. (FA > 0 .AND. FB < 0)) THEN
          OUT%COUNT = OUT%COUNT+1
          OUT%XY(:,OUT%COUNT) = A+(B-A)*(FA/(FA-FB))
       END IF
       IF (FB <= 0) THEN
          OUT%COUNT = OUT%COUNT+1
          OUT%XY(:,OUT%COUNT) = B
       END IF
       A = B
       FA = FB
    END DO
    POLY = OUT
  END SUBROUTINE CLIP_FACE

  ! Signed area of the intersection with the unit circle. Split each
  ! polygon edge at its circle crossings. Inside pieces contribute a
  ! triangle, outside pieces the corresponding circular sector.
  REAL(DP) FUNCTION DISC_AREA(POLY) RESULT(AREA)
    TYPE(POLYGON), INTENT(IN) :: POLY
    REAL(DP) :: A(2),B(2),EDGE(2),P(2),Q(2),DET,T(4),L2,MID,SPAN
    INTEGER :: I,J
    AREA = 0
    IF (POLY%COUNT < 3) RETURN
    A = POLY%XY(:,POLY%COUNT)
    DO I = 1,POLY%COUNT
       B = POLY%XY(:,I)
       EDGE = B-A
       L2 = DOT_PRODUCT(EDGE,EDGE)
       IF (L2 > 0) THEN
          MID = -DOT_PRODUCT(A,EDGE)/L2
          SPAN = SQRT(MAX(0._DP,(1-SUM((A+MID*EDGE)**2))/L2))
          T = [0._DP,MAX(0._DP,MIN(1._DP,MID-SPAN)),MAX(0._DP,MIN(1._DP,MID+SPAN)),1._DP]
          DO J = 1,3
             IF (T(J+1) <= T(J)) CYCLE
             P = A+T(J)*EDGE
             Q = A+T(J+1)*EDGE
             DET = P(1)*Q(2)-P(2)*Q(1)
             IF (J == 2) THEN
                AREA = AREA+DET
             ELSE
                AREA = AREA+ATAN2(DET,DOT_PRODUCT(P,Q))
             END IF
          END DO
       END IF
       A = B
    END DO
    AREA = MAX(0._DP,0.5_DP*AREA)
  END FUNCTION DISC_AREA

  SUBROUTINE DISC_AXES(DISC,VEL)
    TYPE(TERMINAL_DISC), INTENT(INOUT) :: DISC
    REAL(DP), INTENT(IN) :: VEL(3)
    REAL(DP) :: SPEED,HORIZ,AXIS(2)
    DISC%TOL = 64*EPSILON(1._DP)*MAX(1._DP,DISC%RADIUS)
    ! In disc coordinates the second axis points down. FVCOM w is upward.
    SPEED = NORM2(VEL)
    HORIZ = NORM2(VEL(1:2))
    DISC%BASIS = 0
    DISC%VERTICAL = 0
    IF (HORIZ > 0) THEN
       AXIS = VEL(1:2)/HORIZ
       DISC%BASIS(:,1) = DISC%RADIUS*[-AXIS(2),AXIS(1)]
       DISC%BASIS(:,2) = DISC%RADIUS*AXIS*(VEL(3)/SPEED)
       DISC%VERTICAL = DISC%RADIUS*(HORIZ/SPEED)
    ELSE
       DISC%BASIS(1,1) = DISC%RADIUS
       DISC%BASIS(2,2) = DISC%RADIUS
    END IF
  END SUBROUTINE DISC_AXES

  SUBROUTINE CLIP_COLUMN(J,ELEM,DISC,A,BASE,SHARE)
    INTEGER, INTENT(IN) :: J,ELEM
    TYPE(TERMINAL_DISC), INTENT(IN) :: DISC
    REAL(DP), INTENT(IN) :: A(2)
    TYPE(POLYGON), INTENT(INOUT) :: BASE
    REAL(DP), INTENT(INOUT) :: SHARE
    REAL(DP) :: B(2),C(2),VERTEX(2,4),EDGE(2),NORMAL(2),PROJECTED(2),LIMIT,FACE_TOL
    INTEGER :: L,FACE
    L = FINDLOC(NV(ELEM,1:3),J,DIM=1)
    IF (L == 0) CALL FATAL_ERROR("Invalid plume node-element adjacency")
    B = METRES(NV(ELEM,MOD(L,3)+1),DISC%ORIGIN)-DISC%OFFSET
    C = METRES(NV(ELEM,MOD(L+1,3)+1),DISC%ORIGIN)-DISC%OFFSET
    VERTEX(:,1) = A
    VERTEX(:,2) = (A+B)/2
    VERTEX(:,3) = (A+B+C)/3
    VERTEX(:,4) = (A+C)/2
    DO FACE = 1,4
       EDGE = VERTEX(:,MOD(FACE,4)+1)-VERTEX(:,FACE)
       NORMAL = [EDGE(2),-EDGE(1)]
       IF (DOT_PRODUCT(NORMAL,VERTEX(:,MOD(FACE+1,4)+1)-VERTEX(:,FACE)) > 0) NORMAL = -NORMAL
       PROJECTED = MATMUL(NORMAL,DISC%BASIS)
       LIMIT = DOT_PRODUCT(NORMAL,VERTEX(:,FACE))
       ! A vertical section exactly along a shared face belongs
       ! half to each side. Avoid counting the same strip twice.
       ! Node coordinates are stored in SP. Include the rounding
       ! of the metric projection from longitude and latitude.
       FACE_TOL = MAX(DISC%TOL,4*EPSILON(1._SP)*NORM2(EDGE))
# if defined (SPHERICAL)
       FACE_TOL = MAX(FACE_TOL,1.E-8_DP)
# endif
       IF (MAXVAL(ABS(PROJECTED))+ABS(LIMIT) <= FACE_TOL*NORM2(NORMAL)) THEN
          SHARE = 0.5_DP*SHARE
       ELSE
          CALL CLIP_FACE(BASE,PROJECTED,LIMIT)
       END IF
       IF (BASE%COUNT == 0) EXIT
    END DO
  END SUBROUTINE CLIP_COLUMN

  ! A tangent point suffices for contact, even when the area is zero.
  ! The clipped polygon is inside the unit square. If it contains the
  ! circle, its sides touch it, otherwise look for the closest edge.
  LOGICAL FUNCTION TOUCHES_DISC(POLY) RESULT(HIT)
    TYPE(POLYGON), INTENT(IN) :: POLY
    REAL(DP) :: A(2),EDGE(2),L2,T
    INTEGER :: I
    HIT = .FALSE.
    IF (POLY%COUNT == 0) RETURN
    A = POLY%XY(:,POLY%COUNT)
    DO I=1,POLY%COUNT
       EDGE = POLY%XY(:,I)-A
       L2 = DOT_PRODUCT(EDGE,EDGE)
       T = 0
       IF (L2>0) T = MAX(0._DP,MIN(1._DP,-DOT_PRODUCT(A,EDGE)/L2))
       HIT = SUM((A+T*EDGE)**2) <= 1+64*EPSILON(1._DP)
       IF (HIT) RETURN
       A = POLY%XY(:,I)
    END DO
  END FUNCTION TOUCHES_DISC

  ! Use the same inclined section and nodal beds as the terminal release.
  ! The centre owner has its incident triangles including halo nodes.
  LOGICAL FUNCTION BED_CONTACT(NODE,OFFSET,DEPTH,VEL,Q,JETS) RESULT(HIT)
    INTEGER, INTENT(IN) :: NODE
    REAL(DP), INTENT(IN) :: OFFSET(2),DEPTH,VEL(3),Q,JETS
    TYPE(TERMINAL_DISC) :: DISC
    TYPE(POLYGON) :: BASE
    REAL(DP) :: SPEED,CLEARANCE,TOL,A(2),SHARE
    INTEGER :: I,ELEM,L,J
    HIT = DEPTH >= D(NODE)
    SPEED = NORM2(VEL)
    IF (HIT .OR. SPEED < 1.E-5_DP) RETURN
    DISC%RADIUS = SQRT(Q/(JETS*PI*SPEED))
    CALL DISC_AXES(DISC,VEL)
    ! Allow for SP rounding of the prescribed nozzle flux.
    TOL = 2*EPSILON(1._SP)*DISC%VERTICAL
    IF (.NOT.ALLOCATED(NV)) THEN
       ! Profile replay supplies node depths but no triangle connectivity.
       HIT = D(NODE)-DEPTH <= DISC%VERTICAL+TOL
       RETURN
    END IF
# if defined (SPHERICAL)
    DISC%ORIGIN = [LON(NODE),LAT(NODE)]
# else
    DISC%ORIGIN = [VX(NODE),VY(NODE)]
# endif
    DISC%OFFSET = OFFSET
    DO I=1,NTVE(NODE)
       ELEM = NBVE(NODE,I)
       DO L=1,3
          J = NV(ELEM,L)
          IF (D(J) <= 0 .OR. ART1(J) <= 0) CYCLE
          CLEARANCE = D(J)-DEPTH
          IF (ALLOCATED(EL)) CLEARANCE = CLEARANCE+REAL(EL(NODE),DP)-EL(J)
          IF (CLEARANCE > DISC%VERTICAL+TOL) CYCLE
# if defined (WET_DRY)
          IF (ALLOCATED(ISWETN)) THEN
             IF (ISWETN(J) == 0) CYCLE
          END IF
# endif
          A = METRES(J,DISC%ORIGIN)-OFFSET
          BASE%COUNT = 4
          BASE%XY(:,1:4) = RESHAPE([-1, -1, 1, -1, 1, 1, -1, 1],[2,4])
          SHARE = 1
          CALL CLIP_COLUMN(J,ELEM,DISC,A,BASE,SHARE)
          ! Retain only the part at or below this column's bed.
          CALL CLIP_FACE(BASE,[0._DP,-DISC%VERTICAL],TOL-CLEARANCE)
          HIT = TOUCHES_DISC(BASE)
          IF (HIT) RETURN
       END DO
    END DO
  END FUNCTION BED_CONTACT

  ! Project a nodal control volume onto the terminal section, one adjacent
  ! triangle at a time. Each dual piece is bounded by the node, two edge
  ! midpoints and the element centroid, as in CELL_AREA.
  SUBROUTINE COLUMN_OVERLAP(J,DISC,FRACTIONS,CENTRE_ONLY)
    INTEGER, INTENT(IN) :: J
    TYPE(TERMINAL_DISC), INTENT(IN) :: DISC
    REAL(DP), INTENT(OUT) :: FRACTIONS(:)
    LOGICAL, INTENT(IN) :: CENTRE_ONLY
    TYPE(POLYGON) :: BASE,SLICE
    REAL(DP) :: A(2),DEPTH,TOP,BOTTOM,SHARE
    INTEGER :: I,K
    FRACTIONS = 0
    DEPTH = DISC%DEPTH
    IF (ALLOCATED(EL)) DEPTH = DEPTH+EL(J)
    A = METRES(J,DISC%ORIGIN)-DISC%OFFSET
    DO I = 1,MERGE(1,NTVE(J),CENTRE_ONLY)
       BASE%COUNT = 4
       BASE%XY(:,1:4) = RESHAPE([-1, -1, 1, -1, 1, 1, -1, 1],[2,4])
       SHARE = 1
       IF (.NOT.CENTRE_ONLY) THEN
          CALL CLIP_COLUMN(J,NBVE(J,I),DISC,A,BASE,SHARE)
          IF (BASE%COUNT < 3) CYCLE
       END IF
       DO K = 1,KBM1
          TOP = -REAL(Z(J,K),DP)*D(J)
          BOTTOM = -REAL(Z(J,K+1),DP)*D(J)
          IF (TOP > DEPTH+DISC%VERTICAL) EXIT
          IF (BOTTOM < DEPTH-DISC%VERTICAL) CYCLE
          IF (BOTTOM <= TOP) CYCLE
          IF (DISC%VERTICAL <= DISC%TOL) THEN
             ! Horizontal disc exactly on an internal interface goes below.
             IF (K < KBM1 .AND. DEPTH >= BOTTOM) CYCLE
             FRACTIONS(K) = FRACTIONS(K)+SHARE*DISC_AREA(BASE)
             EXIT
          END IF
          SLICE = BASE
          CALL CLIP_FACE(SLICE,[0._DP,-DISC%VERTICAL],DEPTH-TOP)
          CALL CLIP_FACE(SLICE,[0._DP, DISC%VERTICAL],BOTTOM-DEPTH)
          FRACTIONS(K) = FRACTIONS(K)+SHARE*DISC_AREA(SLICE)
       END DO
    END DO
  END SUBROUTINE COLUMN_OVERLAP

  ! Extend the existing MPI ring cache until the outer ring cannot
  ! intersect the bounding circle, including the centre's subcell offset.
  SUBROUTINE COVER_DISC(ID,GID,DISC)
    INTEGER, INTENT(IN) :: ID,GID
    TYPE(TERMINAL_DISC), INTENT(IN) :: DISC
    INTEGER :: R,I,J,L,NEIGH,NEED_MORE
    REAL(DP) :: XY(2),REACH,DISTANCE
    REAL(SP) :: TARGET
# if defined (MULTIPROCESSOR)
    INTEGER :: IERR
# endif
    REACH = DISC%RADIUS+NORM2(DISC%OFFSET)
    DO WHILE (.NOT.PATCH(ID)%EXHAUSTED)
       R = PATCH(ID)%COUNT
       NEED_MORE = 0
       DO I = 1,SIZE(PATCH(ID)%RINGS(R)%NODE)
          J = PATCH(ID)%RINGS(R)%NODE(I)
          XY = METRES(J,DISC%ORIGIN)
          DISTANCE = NORM2(XY)-REACH
          IF (DISTANCE <= 0) THEN
             NEED_MORE = 1
             EXIT
          END IF
          ! Midpoints and centroids lie within 2/3 of the longest edge
          ! from the node. No point of this dual piece can be farther.
          DO L = 1,NTSN(J)
             NEIGH = NBSN(J,L)
             IF (NEIGH <= 0 .OR. NEIGH > MT) CYCLE
             IF (NORM2(METRES(NEIGH,DISC%ORIGIN)-XY) >= 1.5_DP*DISTANCE) NEED_MORE = 1
          END DO
          IF (NEED_MORE == 1) EXIT
       END DO
# if defined (MULTIPROCESSOR)
       IF (PAR) CALL MPI_ALLREDUCE(MPI_IN_PLACE,NEED_MORE,1,MPI_INTEGER,MPI_MAX,MPI_COMM_WORLD,IERR)
# endif
       IF (NEED_MORE == 0) EXIT
       TARGET = NEAREST(PATCH(ID)%RINGS(R)%COVERED,1._SP)
       CALL EXTEND_FOOTPRINT(ID,GID,TARGET)
    END DO
  END SUBROUTINE COVER_DISC

  SUBROUTINE TERMINAL_WEIGHTS(ID,GID,OFFSET,DEPTH,VEL,AREA,RELEASE)
    INTEGER, INTENT(IN) :: ID,GID
    REAL(DP), INTENT(IN) :: OFFSET(2),DEPTH,VEL(3)
    REAL(SP), INTENT(IN) :: AREA
    TYPE(RELEASE_MAP), INTENT(OUT) :: RELEASE
    TYPE(TERMINAL_DISC) :: DISC
    TYPE(RELEASE_CELL), ALLOCATABLE :: LARGER(:)
    INTEGER :: CENTRE,I,J,K,R,PASS
    REAL(DP) :: ANCHOR(3),TOTAL,FRACTIONS(KBM1)
# if defined (MULTIPROCESSOR)
    INTEGER :: IERR
# endif
    ANCHOR = 0
    CENTRE = OWNED_PLUME_NODE(GID)
    IF (CENTRE > 0) THEN
# if defined (SPHERICAL)
       ANCHOR(1:2) = [LON(CENTRE),LAT(CENTRE)]
# else
       ANCHOR(1:2) = [VX(CENTRE),VY(CENTRE)]
# endif
       ANCHOR(3) = MAX(0._DP,MIN(DEPTH,REAL(D(CENTRE),DP)))
       IF (ALLOCATED(EL)) ANCHOR(3) = ANCHOR(3)-EL(CENTRE)
    END IF
# if defined (MULTIPROCESSOR)
    IF (PAR) CALL MPI_ALLREDUCE(MPI_IN_PLACE,ANCHOR,3,MPI_DP,MPI_SUM,MPI_COMM_WORLD,IERR)
# endif
    DISC%ORIGIN = ANCHOR(1:2)
    DISC%DEPTH = ANCHOR(3)
    DISC%OFFSET = OFFSET
    DISC%RADIUS = SQRT(REAL(AREA,DP)/PI)
    CALL DISC_AXES(DISC,VEL)
    CALL EXTEND_FOOTPRINT(ID,GID,AREA)
    IF (ALLOCATED(NV)) CALL COVER_DISC(ID,GID,DISC)
    ALLOCATE(RELEASE%CELL(16))
    RELEASE%COUNT = 0
    ! The trajectory can leave the mesh at an open boundary. If the
    ! entire disc misses wet cells, retain its vertical distribution at
    ! the last node. The profile-only replay has no element connectivity.
    DO PASS = 1,2
       TOTAL = 0
       DO R = 1,PATCH(ID)%COUNT
          IF (PASS == 2 .AND. R > 1) EXIT
          IF (PASS == 1 .AND. .NOT.ALLOCATED(NV)) EXIT
          DO I = 1,SIZE(PATCH(ID)%RINGS(R)%NODE)
             J = PATCH(ID)%RINGS(R)%NODE(I)
             IF (D(J) <= 0 .OR. ART1(J) <= 0) CYCLE
# if defined (WET_DRY)
             IF (ALLOCATED(ISWETN)) THEN
                IF (ISWETN(J) == 0) CYCLE
             END IF
# endif
             CALL COLUMN_OVERLAP(J,DISC,FRACTIONS,PASS == 2)
             DO K = 1,KBM1
                IF (FRACTIONS(K) <= 128*EPSILON(1._DP)) CYCLE
                IF (RELEASE%COUNT == SIZE(RELEASE%CELL)) THEN
                   ALLOCATE(LARGER(2*RELEASE%COUNT))
                   LARGER(1:RELEASE%COUNT) = RELEASE%CELL
                   CALL MOVE_ALLOC(LARGER,RELEASE%CELL)
                END IF
                RELEASE%COUNT = RELEASE%COUNT+1
                RELEASE%CELL(RELEASE%COUNT) = RELEASE_CELL(J,K,FRACTIONS(K))
                TOTAL = TOTAL+FRACTIONS(K)
             END DO
          END DO
       END DO
# if defined (MULTIPROCESSOR)
       IF (PAR) CALL MPI_ALLREDUCE(MPI_IN_PLACE,TOTAL,1,MPI_DP,MPI_SUM,MPI_COMM_WORLD,IERR)
# endif
       IF (TOTAL > 0) EXIT
    END DO
    IF (TOTAL <= 0) CALL FATAL_ERROR("No wet cells at Lagrangian plume outlet")
    RELEASE%CELL(:RELEASE%COUNT)%WEIGHT = RELEASE%CELL(:RELEASE%COUNT)%WEIGHT/TOTAL
  END SUBROUTINE TERMINAL_WEIGHTS
END MODULE MOD_PLUME_GRID
# endif
