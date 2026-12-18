# if defined (PLUME_CALCULATED)
MODULE MOD_PLUME_GRID
  USE ALL_VARS
  USE MOD_UTILS, ONLY: FATAL_ERROR
# if defined (MULTIPROCESSOR)
  USE MOD_PAR, ONLY: NMAP, NXMAP, NLID_X, AEXCHANGE
  USE MOD_TYPES, ONLY: COMM
# endif
  IMPLICIT NONE
  PRIVATE
  PUBLIC :: SETUP_PLUME_GRID, OWNED_PLUME_NODE, EXTEND_FOOTPRINT, PLUME_WEIGHTS, EXCHANGE_PLUME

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
    INTEGER :: I, J, K, L, R, NUM, INBOX
    INTEGER, ALLOCATABLE :: CANDIDATE(:), REQUEST(:)
    LOGICAL, ALLOCATABLE :: SEEN(:)
    TYPE(RING), ALLOCATABLE :: LARGER(:)
    REAL(SP) :: AREA, COVERED
# if defined (MULTIPROCESSOR)
    INTEGER :: P, IERR
# endif
    IF (ALLOCATED(PATCH)) THEN
       IF (SIZE(PATCH) /= NUMPLM_GL) DEALLOCATE(PATCH)
    END IF
    IF (.NOT.ALLOCATED(PATCH)) ALLOCATE(PATCH(NUMPLM_GL))
    ASSOCIATE(F => PATCH(ID))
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
      IF (PAR) INBOX = SUM(TO_OWNER%NRCV)
# endif
      ALLOCATE(SEEN(MT),CANDIDATE(MT),REQUEST(0:MT+INBOX))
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
            REQUEST = 0
            DO I = 1,SIZE(F%RINGS(R)%NODE)
               J = F%RINGS(R)%NODE(I)
               DO K = 1,NTSN(J)
                  L = NBSN(J,K)
                  IF (L < 1 .OR. L > MT) CYCLE
                  IF (OWNED(L)) THEN
                     CALL ADD_NODE(L)
                  ELSE
                     REQUEST(L) = 1
                  END IF
               END DO
            END DO
# if defined (MULTIPROCESSOR)
            IF (PAR) THEN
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
         IF (PAR) CALL MPI_ALLREDUCE(MPI_IN_PLACE,AREA,1,MPI_F,MPI_SUM,MPI_COMM_WORLD,IERR)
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
    END ASSOCIATE
  CONTAINS
    SUBROUTINE ADD_NODE(NODE)
      INTEGER, INTENT(IN) :: NODE
      IF (SEEN(NODE) .OR. ART1(NODE) <= ZERO) RETURN
      SEEN(NODE) = .TRUE.
      NUM = NUM+1
      CANDIDATE(NUM) = NODE
    END SUBROUTINE ADD_NODE
  END SUBROUTINE EXTEND_FOOTPRINT

  ! Normalize local weights by the global covered area. Only the outer
  ! ring can be partially filled. An exhausted component uses its full area.
  SUBROUTINE PLUME_WEIGHTS(ID,TARGET_AREA,NODES,WEIGHT,NUM)
    INTEGER, INTENT(IN) :: ID
    REAL(SP), INTENT(IN) :: TARGET_AREA
    INTEGER, INTENT(OUT) :: NODES(:), NUM
    REAL(SP), INTENT(OUT) :: WEIGHT(:)
    INTEGER :: R, FIRST
    REAL(SP) :: COVERED
    NUM = 0
    COVERED = 0.0_SP
    DO R = 1,PATCH(ID)%COUNT
       ASSOCIATE(BAND => PATCH(ID)%RINGS(R))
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
  END SUBROUTINE PLUME_WEIGHTS
END MODULE MOD_PLUME_GRID
# endif
