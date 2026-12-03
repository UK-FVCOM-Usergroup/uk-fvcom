!/===========================================================================/
! Copyright (c) 2007, The University of Massachusetts Dartmouth 
! Produced at the School of Marine Science & Technology 
! Marine Ecosystem Dynamics Modeling group
! All rights reserved.
!
! FVCOM has been developed by the joint UMASSD-WHOI research team. For 
! details of authorship and attribution of credit please see the FVCOM
! technical manual or contact the MEDM group.
!
! 
! This file is part of FVCOM. For details, see http://fvcom.smast.umassd.edu 
! The full copyright notice is contained in the file COPYRIGHT located in the 
! root directory of the FVCOM code. This original header must be maintained
! in all distributed versions.
!
! THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" 
! AND ANY EXPRESS OR  IMPLIED WARRANTIES, INCLUDING,  BUT NOT  LIMITED TO,
! THE IMPLIED WARRANTIES OF MERCHANTABILITY AND  FITNESS FOR A PARTICULAR
! PURPOSE ARE DISCLAIMED.  
!
!/---------------------------------------------------------------------------/
! CVS VERSION INFORMATION
! $Id$
! $Name$
! $Revision$
!/===========================================================================/

!==============================================================================|
!     CALCULATE THE BAROCLINIC PRESSURE GRADIENT IN SIGMA COORDINATES          |
!==============================================================================|

! Keep the ordinary entry point unchanged. Only the interval entry receives
! an update event from INTERNAL_STEP's existing RHO_MEAN scheduler.
SUBROUTINE BAROPG
  IMPLICIT NONE
  CALL BAROPG_REFERENCE_CORE(.FALSE.)
END SUBROUTINE BAROPG

SUBROUTINE BAROPG_INTERVAL(REFRESH_REFERENCE)
  IMPLICIT NONE
  LOGICAL, INTENT(IN) :: REFRESH_REFERENCE
  CALL BAROPG_REFERENCE_CORE(REFRESH_REFERENCE)
END SUBROUTINE BAROPG_INTERVAL

   SUBROUTINE BAROPG_REFERENCE_CORE(REFRESH_INTERVAL)

!==============================================================================|
   USE ALL_VARS
   USE MOD_SPHERICAL
   USE MOD_NORTHPOLE
   USE MOD_WD
   USE MOD_UTILS, ONLY: FATAL_ERROR
   USE MOD_PAR, ONLY: NGID_X
# if defined (MULTIPROCESSOR)
   USE MOD_PAR, ONLY: AEXCHANGE, NC
# endif
   
# if defined (ICESHELF)
    USE MOD_ISF
# endif


   IMPLICIT NONE
   LOGICAL, INTENT(IN) :: REFRESH_INTERVAL
   ! Work shared by all methods: edge values and the two sigma integrals.
   REAL(SP) :: RIJK(0:N,3,KBM1), DRIJK1(0:N,3,KBM1), DRIJK2(0:N,KBM1)
   ! Reusable per-triangle work avoids allocating profiles inside the cell loop.
   REAL(SP) :: LOCAL_RHO(3,KBM1), LOCAL_RHO_C(KBM1)
   REAL(DP) :: REFERENCE_Z(3,KBM1), REFERENCE_RAW(3,KBM1), REFERENCE_RHO_AT_Z(3,KBM1)
   INTEGER :: PATCH_NODES(3+6*MX_NBR_ELEM), PATCH_COUNT
   ! Connectivity and global-ID ordering do not change during a model run.
   ! Store the unique vertex rings compactly, rather than rebuilding each step.
   INTEGER, ALLOCATABLE, SAVE :: PATCH_OFFSET(:), PATCH_NODE_CACHE(:)
   INTEGER, SAVE :: PATCH_SHAPE(10)=0
   LOGICAL, SAVE :: PATCH_PAR=.FALSE.
   ! Live donor validity lasts ONE call; frozen donor validity lasts as long as
   ! its private snapshot. Shared nodes need only one full profile check.
   LOGICAL, ALLOCATABLE :: DONOR_CHECKED(:)
   LOGICAL :: PATCH_CHECKED(3+6*MX_NBR_ELEM)
   REAL(DP) :: PATCH_Z(3+6*MX_NBR_ELEM,KBM1), PATCH_RHO(3+6*MX_NBR_ELEM,KBM1)
   REAL(DP) :: PATCH_TOP(3+6*MX_NBR_ELEM), PATCH_BOTTOM(3+6*MX_NBR_ELEM)
   ! A private halo copy is refreshed per adaptive call and released on return.
   REAL(SP), ALLOCATABLE, TARGET :: REFERENCE_RHO(:,:)
   ! Separate snapshots preserve permanently frozen and interval references
   ! independently. Neither changes global RHO1/RHO or RMEAN1/RMEAN.
   TYPE REFERENCE_SNAPSHOT
     REAL(DP), ALLOCATABLE :: ZD(:,:), TOP(:), BOTTOM(:)
     REAL(SP), ALLOCATABLE :: RHO(:,:)
     LOGICAL, ALLOCATABLE :: DONOR_CHECKED(:)
     LOGICAL :: PAR=.FALSE.
   END TYPE REFERENCE_SNAPSHOT
   TYPE(REFERENCE_SNAPSHOT), TARGET, SAVE :: FROZEN_CACHE, INTERVAL_CACHE
   TYPE(REFERENCE_SNAPSHOT), POINTER :: STORED_REFERENCE
   LOGICAL :: USE_NEIGHBOR_REFERENCE, USE_STORED_REFERENCE, USE_INTERVAL_REFERENCE
# if defined (ICESHELF)
   REAL(SP) :: DRIJK3(0:N,KBM1), TMPZI(0:MT), TMPZI1(0:NT)
# endif

   IF(DBG_SET(DBG_SBR)) WRITE(IPT,*) "Start: baropg.F"

   ! 1. Select the reference and prepare any private donor/cache state.
   CALL SELECT_REFERENCE_METHOD
   CALL CHECK_REFERENCE_SUPPORT
   IF(USE_NEIGHBOR_REFERENCE) CALL PREPARE_REFERENCE_STATE

   ! The native domain method temporarily subtracts global reference fields.
   ! Every local method instead uses private anomalies built below.
   IF(.NOT. USE_NEIGHBOR_REFERENCE)THEN
     RHO1(:,1:KBM1) = RHO1(:,1:KBM1) - RMEAN1(:,1:KBM1)
     RHO = RHO - RMEAN
   END IF
   CALL INITIALIZE_PRESSURE_WORK

   ! 2. Reference-dependent density construction; shared sigma quadrature.
   IF(USE_NEIGHBOR_REFERENCE) THEN
     CALL BUILD_LOCAL_DENSITY_TERMS
   ELSE
     CALL BUILD_DOMAIN_EDGE_DENSITY
   END IF
   CALL INTEGRATE_EDGE_DENSITY
   IF(.NOT. USE_NEIGHBOR_REFERENCE) CALL INTEGRATE_DOMAIN_CENTER_DENSITY
   CALL PREPARE_ICESHELF_TERMS

   ! 3. The same native geometric pressure stencil for every reference choice.
   CALL APPLY_NATIVE_PRESSURE_STENCIL
# if defined (SPHERICAL) && !defined (ICESHELF)
   CALL BAROPG_XY(DRIJK1,DRIJK2)
# endif
   CALL SCALE_PRESSURE_FORCE

   ! Restore the native domain path's density fields before returning.
   IF(.NOT. USE_NEIGHBOR_REFERENCE)THEN
     RHO1 = RHO1 + RMEAN1
     RHO  = RHO  + RMEAN
   END IF
   IF(DBG_SET(DBG_SBR)) WRITE(IPT,*) "End: baropg.F"
   RETURN

   CONTAINS

   ! Reference selection and triangle builders use the shared scratch arrays
   ! above. The numerical interpolation kernels below have explicit arguments.

   SUBROUTINE SELECT_REFERENCE_METHOD()
     ! Select current, permanently frozen, or scheduled neighborhood donors.
     ! Reject unsupported names even when called outside INTERNAL_STEP.
     USE_NEIGHBOR_REFERENCE=.FALSE.
     USE_STORED_REFERENCE=.FALSE.
     USE_INTERVAL_REFERENCE=.FALSE.
     NULLIFY(STORED_REFERENCE)
     SELECT CASE (BAROCLINIC_PRESSURE_GRADIENT)
     CASE ('sigma levels')
       ! Original domain-wide reference, handled by the native path.
     CASE ('sigma levels neighborhood mean')
       USE_NEIGHBOR_REFERENCE=.TRUE.
     CASE ('sigma levels neighborhood mean frozen')
       USE_NEIGHBOR_REFERENCE=.TRUE.
       USE_STORED_REFERENCE=.TRUE.
       STORED_REFERENCE=>FROZEN_CACHE
     CASE ('sigma levels neighborhood mean interval')
       USE_NEIGHBOR_REFERENCE=.TRUE.
       USE_STORED_REFERENCE=.TRUE.
       USE_INTERVAL_REFERENCE=.TRUE.
       STORED_REFERENCE=>INTERVAL_CACHE
     CASE DEFAULT
       CALL FATAL_ERROR('Unsupported sigma pressure-gradient method',TRIM(BAROCLINIC_PRESSURE_GRADIENT))
     END SELECT
   END SUBROUTINE SELECT_REFERENCE_METHOD

   SUBROUTINE PREPARE_REFERENCE_STATE()
     ! Refresh private halos only when current donor density is needed. Stored
     ! methods capture on first use; interval mode also captures on scheduler events.
     LOGICAL :: NEED_DONOR_RHO, REFRESH_SNAPSHOT

     CALL PREPARE_NEIGHBOR_TOPOLOGY
     IF(.NOT.USE_STORED_REFERENCE) THEN
       ALLOCATE(DONOR_CHECKED(0:MT))
       DONOR_CHECKED=.FALSE.
     END IF
     REFRESH_SNAPSHOT=.FALSE.
     IF(USE_STORED_REFERENCE) THEN
       REFRESH_SNAPSHOT=.NOT.ALLOCATED(STORED_REFERENCE%RHO)
       IF(USE_INTERVAL_REFERENCE .AND. REFRESH_INTERVAL) REFRESH_SNAPSHOT=.TRUE.
     END IF
     NEED_DONOR_RHO = .NOT.USE_STORED_REFERENCE .OR. REFRESH_SNAPSHOT
     IF(NEED_DONOR_RHO .AND. PAR) THEN
       ! Refresh a PRIVATE density copy for halo donors. No global field is written.
       ALLOCATE(REFERENCE_RHO(0:MT,KB))
       REFERENCE_RHO=RHO1
# if defined (MULTIPROCESSOR)
       CALL AEXCHANGE(NC,MYID,NPROCS,REFERENCE_RHO)
# endif
     END IF
     IF(USE_STORED_REFERENCE) CALL CAPTURE_LOCAL_REFERENCE(REFRESH_SNAPSHOT)
   END SUBROUTINE PREPARE_REFERENCE_STATE

   SUBROUTINE PREPARE_NEIGHBOR_TOPOLOGY()
     ! NV, NTVE, NBVE and NGID_X are fixed after grid/partition setup. Validate,
     ! deduplicate and sort every owned cell's ring once. Two setup passes keep
     ! only the actual donor IDs, not the much larger worst-case rectangular list.
     ! A changed layout/execution mode rebuilds the cache. Replacing connectivity
     ! in place with the same dimensions is outside FVCOM's fixed-grid lifecycle.
     INTEGER :: CELL,STATUS,SHAPE_NOW(10),FIRST,LAST

     SHAPE_NOW=[N,NT,M,MT,SIZE(NV,1),SIZE(NTVE),SIZE(NBVE,1),SIZE(NBVE,2),MX_NBR_ELEM,MYID]
     IF(ALLOCATED(PATCH_OFFSET)) THEN
       IF(ALL(PATCH_SHAPE==SHAPE_NOW) .AND. (PATCH_PAR.EQV.PAR)) RETURN
       DEALLOCATE(PATCH_OFFSET,PATCH_NODE_CACHE)
     END IF
     ALLOCATE(PATCH_OFFSET(0:N))
     PATCH_OFFSET(0)=0
     DO CELL=1,N
       CALL REFERENCE_NEIGHBORS(CELL,PATCH_NODES,PATCH_COUNT,STATUS)
       IF(STATUS/=0) CALL FATAL_ERROR('Incomplete topology for neighborhood reference')
       PATCH_OFFSET(CELL)=PATCH_OFFSET(CELL-1)+PATCH_COUNT
     END DO
     ALLOCATE(PATCH_NODE_CACHE(PATCH_OFFSET(N)))
     DO CELL=1,N
       CALL REFERENCE_NEIGHBORS(CELL,PATCH_NODES,PATCH_COUNT,STATUS)
       IF(STATUS/=0) CALL FATAL_ERROR('Incomplete topology for neighborhood reference')
       FIRST=PATCH_OFFSET(CELL-1)+1
       LAST=PATCH_OFFSET(CELL)
       PATCH_NODE_CACHE(FIRST:LAST)=PATCH_NODES(1:PATCH_COUNT)
     END DO
     PATCH_SHAPE=SHAPE_NOW
     PATCH_PAR=PAR
   END SUBROUTINE PREPARE_NEIGHBOR_TOPOLOGY

   SUBROUTINE CHECK_REFERENCE_SUPPORT()
     ! Preserve the explicit guard: local references do not yet have consistent
     ! ice-draft pressure terms. Native ICESHELF sigma calculations remain valid.

#  if defined (ICESHELF)
     IF(USE_NEIGHBOR_REFERENCE) CALL FATAL_ERROR('Local reference is not implemented for ICESHELF')
#  endif
#  if defined (ENKF)
     IF(USE_INTERVAL_REFERENCE) CALL FATAL_ERROR('Interval neighborhood reference is not implemented for ENKF')
#  endif
   END SUBROUTINE CHECK_REFERENCE_SUPPORT

   SUBROUTINE INITIALIZE_PRESSURE_WORK()
     ! RIJK stores edge density; DRIJK1 its vertical integral; DRIJK2 the
     ! element-density metric integral. Preserve the domain method's row-0 reset.

     DRHOX      = 0.0_SP
     DRHOY      = 0.0_SP
     IF(.NOT. USE_NEIGHBOR_REFERENCE)THEN
       RMEAN(0,:) = 0.0_SP
       RHO(0,:)   = 0.0_SP
     END IF
     RIJK       = 0.0_SP
     DRIJK1     = 0.0_SP
     DRIJK2     = 0.0_SP
# if defined (ICESHELF)
     DRIJK3     = 0.0_SP
     TMPZI      = 0.0_SP
     TMPZI1     = 0.0_SP
# endif

   END SUBROUTINE INITIALIZE_PRESSURE_WORK

   SUBROUTINE BUILD_LOCAL_DENSITY_TERMS()
     ! Build private neighborhood anomalies, then apply the
     ! same edge averaging, center metric term and native pressure-force stencil.
     INTEGER :: CELL,J,J1,J2,K

     DO CELL=1,N
# if defined (WET_DRY)
       ! Use the force stencils wet mask before touching any local profiles.
       IF(ISWETCT(CELL)*ISWETC(CELL) /= 1) CYCLE
       IF(ALL(H(NV(CELL,:)) <= STATIC_SSH_ADJ)) CYCLE
# endif
       CALL BUILD_LOCAL_REFERENCE_ANOMALIES(CELL,LOCAL_RHO,LOCAL_RHO_C)
       DO K=1,KBM1
         DO J=1,3
           J1=J+1-INT((J+1)/4)*3
           J2=J+2-INT((J+2)/4)*3
           RIJK(CELL,J,K)=0.5_SP*(LOCAL_RHO(J1,K)+LOCAL_RHO(J2,K))
         END DO
       END DO
       ! The vertical/metric term must use the same corrected density as the edges.
       DO K=2,KBM1
         DRIJK2(CELL,K)=0.5_SP*(ZZ1(CELL,K-1)+ZZ1(CELL,K))*(LOCAL_RHO_C(K)-LOCAL_RHO_C(K-1))
         DRIJK2(CELL,K)=DRIJK2(CELL,K-1)+DRIJK2(CELL,K)
       END DO
     END DO
   END SUBROUTINE BUILD_LOCAL_DENSITY_TERMS

   SUBROUTINE BUILD_LOCAL_REFERENCE_ANOMALIES(CELL,NODE_DENSITY,CELL_DENSITY)
     ! All neighborhood methods subtract ONE common z reference, evaluated at
     ! each corner's own rest depth (REST_COLUMN). Subtract the
     ! interpolated reference from the live element RHO as well, preserving any
     ! difference between RHO and a fresh arithmetic mean of RHO1.
     INTEGER, INTENT(IN) :: CELL
     REAL(SP), INTENT(OUT) :: NODE_DENSITY(3,KBM1),CELL_DENSITY(KBM1)
     INTEGER :: STATUS,J,NODE_ID

     CALL LOAD_TRIANGLE_REFERENCE_QUERY(CELL)
     CALL BUILD_NEIGHBOR_REFERENCE(CELL,STATUS)
     IF(STATUS==2) THEN
       IF(USE_STORED_REFERENCE) CALL FATAL_ERROR('Stored reference has no wet donor at target depth')
       ! No wet donor covers a target (e.g. shoreline): retain original reference.
       DO J=1,3
         NODE_ID=NV(CELL,J)
         NODE_DENSITY(J,:)=RHO1(NODE_ID,1:KBM1)-RMEAN1(NODE_ID,1:KBM1)
       END DO
       CELL_DENSITY=RHO(CELL,1:KBM1)-RMEAN(CELL,1:KBM1)
     ELSE
       IF(STATUS/=0) CALL FATAL_ERROR('Invalid wet column in local reference')
       NODE_DENSITY=REAL(REFERENCE_RAW,SP)-REAL(REFERENCE_RHO_AT_Z,SP)
       CELL_DENSITY=RHO(CELL,1:KBM1)-ONE_THIRD*(REAL(REFERENCE_RHO_AT_Z(1,:),SP) &
         +REAL(REFERENCE_RHO_AT_Z(2,:),SP)+REAL(REFERENCE_RHO_AT_Z(3,:),SP))
     END IF
   END SUBROUTINE BUILD_LOCAL_REFERENCE_ANOMALIES

   SUBROUTINE LOAD_TRIANGLE_REFERENCE_QUERY(CELL)
     ! Targets use the rest geometry (REST_COLUMN), not ZZ*D + EL: a reference
     ! taken at the current depths follows the free surface, and the lagged
     ! baroclinic force then feeds surface seiches. Donors use the same geometry.
     INTEGER, INTENT(IN) :: CELL
     INTEGER :: J,IJK
     REAL(DP) :: TOP,THICKNESS

     DO J=1,3
       IJK=NV(CELL,J)
       CALL REST_COLUMN(IJK,TOP,THICKNESS)
       REFERENCE_Z(J,:)=REAL(ZZ(IJK,1:KBM1),DP)*THICKNESS+TOP
       REFERENCE_RAW(J,:)=REAL(RHO1(IJK,1:KBM1),DP)
     END DO
   END SUBROUTINE LOAD_TRIANGLE_REFERENCE_QUERY

   SUBROUTINE REST_COLUMN(NODE,TOP,THICKNESS)
     ! A node's column with the sea level at rest (EL = 0; under the ice draft
     ! with ICE_EMBEDDING). Layer centres at ZZ*THICKNESS + TOP are fixed on
     ! sigma, as RMEAN1 is, so the anomaly does not follow the free surface.
     ! With WET_DRY a column is kept at least MIN_DEPTH thick on its bottom, so
     ! wet nodes above the rest level stay ordered.
     INTEGER, INTENT(IN) :: NODE
     REAL(DP), INTENT(OUT) :: TOP,THICKNESS

     TOP=0.0_DP
# if defined (ICE_EMBEDDING)
     TOP=TOP-REAL(QTHICE(NODE),DP)
# endif
     THICKNESS=TOP+REAL(H(NODE),DP)
# if defined (WET_DRY)
     IF(WETTING_DRYING_ON .AND. THICKNESS<REAL(MIN_DEPTH,DP)) THEN
       THICKNESS=REAL(MIN_DEPTH,DP)
       TOP=THICKNESS-REAL(H(NODE),DP)
     END IF
# endif
   END SUBROUTINE REST_COLUMN

   SUBROUTINE BUILD_NEIGHBOR_REFERENCE(CELL,STATUS)
     ! One vertex ring, unique nodes, current or frozen columns. The helper mean
     ! includes each wet donor only over its own (rest) water column.
     INTEGER, INTENT(IN) :: CELL
     INTEGER, INTENT(OUT) :: STATUS

     PATCH_COUNT=PATCH_OFFSET(CELL)-PATCH_OFFSET(CELL-1)
     PATCH_NODES(1:PATCH_COUNT)=PATCH_NODE_CACHE(PATCH_OFFSET(CELL-1)+1:PATCH_OFFSET(CELL))
     CALL LOAD_NEIGHBOR_COLUMNS(USE_STORED_REFERENCE)
     CALL EVALUATE_NEIGHBOR_REFERENCE(USE_STORED_REFERENCE,STATUS)
   END SUBROUTINE BUILD_NEIGHBOR_REFERENCE

   SUBROUTINE LOAD_NEIGHBOR_COLUMNS(FROZEN)
     ! Reuse the shared patch buffers for current or initial donor profiles.
     ! A zero-thickness water column is excluded before density is read.
     ! Current density halos come from REFERENCE_RHO, never a global-field write.
     LOGICAL, INTENT(IN) :: FROZEN
     INTEGER :: P,NODE_ID
     REAL(DP) :: THICKNESS

     DO P=1,PATCH_COUNT
       NODE_ID=PATCH_NODES(P)
       IF(FROZEN) THEN
         PATCH_BOTTOM(P)=STORED_REFERENCE%BOTTOM(NODE_ID)
         PATCH_TOP(P)=STORED_REFERENCE%TOP(NODE_ID)
         IF(PATCH_TOP(P)<=PATCH_BOTTOM(P)) THEN
           PATCH_Z(P,:)=0.0_DP
           PATCH_RHO(P,:)=0.0_DP
           CYCLE
         END IF
         ! Wet profiles are assigned in full; do not zero them just beforehand.
         PATCH_Z(P,:)=STORED_REFERENCE%ZD(NODE_ID,:)+PATCH_TOP(P)
         PATCH_RHO(P,:)=REAL(STORED_REFERENCE%RHO(NODE_ID,:),DP)
         CYCLE
       END IF
       PATCH_BOTTOM(P)=-REAL(H(NODE_ID),DP)
       CALL REST_COLUMN(NODE_ID,PATCH_TOP(P),THICKNESS)
# if defined (WET_DRY)
       IF(WETTING_DRYING_ON .AND. ISWETN(NODE_ID)==0) PATCH_TOP(P)=PATCH_BOTTOM(P)
# endif
       IF(PATCH_TOP(P)<=PATCH_BOTTOM(P)) THEN
         PATCH_Z(P,:)=0.0_DP
         PATCH_RHO(P,:)=0.0_DP
         CYCLE
       END IF
       PATCH_Z(P,:)=REAL(ZZ(NODE_ID,1:KBM1),DP)*THICKNESS+PATCH_TOP(P)
       IF(PAR) THEN
         PATCH_RHO(P,:)=REAL(REFERENCE_RHO(NODE_ID,1:KBM1),DP)
       ELSE
         PATCH_RHO(P,:)=REAL(RHO1(NODE_ID,1:KBM1),DP)
       END IF
     END DO
   END SUBROUTINE LOAD_NEIGHBOR_COLUMNS

   SUBROUTINE EVALUATE_NEIGHBOR_REFERENCE(FROZEN,STATUS)
     ! A frozen mean is continued constantly above its highest initial surface.
     ! Current means retain the existing uncovered-depth status for fallback.
     LOGICAL, INTENT(IN) :: FROZEN
     INTEGER, INTENT(OUT) :: STATUS

     IF(FROZEN) THEN
       PATCH_CHECKED(1:PATCH_COUNT)=STORED_REFERENCE%DONOR_CHECKED(PATCH_NODES(1:PATCH_COUNT))
     ELSE
       PATCH_CHECKED(1:PATCH_COUNT)=DONOR_CHECKED(PATCH_NODES(1:PATCH_COUNT))
     END IF
     IF(FROZEN) THEN
       ! Extend the entire frozen mean constantly above its initial surface.
       CALL NEIGHBOR_RMEAN(KBM1,PATCH_Z(1:PATCH_COUNT,:),PATCH_RHO(1:PATCH_COUNT,:), &
         PATCH_TOP(1:PATCH_COUNT),PATCH_BOTTOM(1:PATCH_COUNT),REFERENCE_Z,REFERENCE_RHO_AT_Z,STATUS, &
         TOP_CAP=MAXVAL(PATCH_TOP(1:PATCH_COUNT), &
           MASK=PATCH_TOP(1:PATCH_COUNT)>PATCH_BOTTOM(1:PATCH_COUNT)), &
         DONOR_CHECKED=PATCH_CHECKED(1:PATCH_COUNT))
     ELSE
       CALL NEIGHBOR_RMEAN(KBM1,PATCH_Z(1:PATCH_COUNT,:),PATCH_RHO(1:PATCH_COUNT,:), &
         PATCH_TOP(1:PATCH_COUNT),PATCH_BOTTOM(1:PATCH_COUNT),REFERENCE_Z,REFERENCE_RHO_AT_Z,STATUS, &
         DONOR_CHECKED=PATCH_CHECKED(1:PATCH_COUNT))
     END IF
     IF(FROZEN) THEN
       STORED_REFERENCE%DONOR_CHECKED(PATCH_NODES(1:PATCH_COUNT))=PATCH_CHECKED(1:PATCH_COUNT)
     ELSE
       DONOR_CHECKED(PATCH_NODES(1:PATCH_COUNT))=PATCH_CHECKED(1:PATCH_COUNT)
     END IF
   END SUBROUTINE EVALUATE_NEIGHBOR_REFERENCE

   SUBROUTINE BUILD_DOMAIN_EDGE_DENSITY()
     ! Native sigma path: RHO1 has already had RMEAN1 subtracted in the caller.
     ! Keep the original loop order and edge arithmetic.
     INTEGER :: I,J,J1,J2,K

     DO K=1,KBM1
       DO I=1,N
         DO J=1,3
           J1=J+1-INT((J+1)/4)*3
           J2=J+2-INT((J+2)/4)*3
           RIJK(I,J,K)  = 0.5_SP*(RHO1(NV(I,J1),K)+RHO1(NV(I,J2),K))
         END DO
       END DO
     END DO
   END SUBROUTINE BUILD_DOMAIN_EDGE_DENSITY

   SUBROUTINE INTEGRATE_EDGE_DENSITY()
     ! Hydrostatic trapezoidal integration on each triangle edge in sigma.
     ! DRIJK1 contains the unscaled vertical integral used by the common stencil.
     INTEGER :: I,J,K

     DO I=1,N
       DO J=1,3
         DRIJK1(I,J,1)=RIJK(I,J,1)*(-ZZ1(I,1))
         DO K=2,KBM1
           DRIJK1(I,J,K)=0.5_SP*(RIJK(I,J,K-1)+RIJK(I,J,K))*(ZZ1(I,K-1)-ZZ1(I,K))
           DRIJK1(I,J,K)=DRIJK1(I,J,K)+DRIJK1(I,J,K-1)
         END DO
       END DO
     END DO
   END SUBROUTINE INTEGRATE_EDGE_DENSITY

   SUBROUTINE INTEGRATE_DOMAIN_CENTER_DENSITY()
     ! Native sigma metric integral from the live element RHO after RMEAN was
     ! subtracted. Local methods filled DRIJK2 from their private element anomalies.
     INTEGER :: I,K

     DO I=1,N
       DRIJK2(I,1)=0.0_SP
       DO K=2,KBM1
         DRIJK2(I,K)=0.5_SP*(ZZ1(I,K-1)+ZZ1(I,K))*(RHO(I,K)-RHO(I,K-1))
         DRIJK2(I,K)=DRIJK2(I,K-1)+DRIJK2(I,K)
       END DO
     END DO
   END SUBROUTINE INTEGRATE_DOMAIN_CENTER_DENSITY

   SUBROUTINE PREPARE_ICESHELF_TERMS()
     ! Extra native ice-draft density terms. Local methods are rejected earlier.
# if defined (ICESHELF)
     INTEGER :: I,K
# endif

# if defined (ICESHELF)
      DO K=1,KBM1
          DO I=1,N
                DRIJK3(I,K)  = RHO(I,1)-RHO(I,K)
          END DO
      END DO
     ! replace zisf with h+el-d to avoid computing pressure gradient with absolute
     ! ice draft on dry nodes
       TMPZI  = H  +  EL - D
       TMPZI1 = H1 + EL1 - D1
# endif
   END SUBROUTINE PREPARE_ICESHELF_TERMS

   SUBROUTINE APPLY_NATIVE_PRESSURE_STENCIL()
     ! Combine the hydrostatic edge integral and sigma metric integral using the
     ! original FVCOM edge geometry. Reference selection does not alter this stencil.
     ! Gravity, layer thickness and ramp are applied once afterwards.
     INTEGER :: I,J,J1,J2,K,IJK
     REAL(SP) :: DIJ,DRHO1,DRHO2
# if defined (SPHERICAL)
     REAL(SP) :: XTMP,XTMP1
# endif
# if defined (ICESHELF)
     REAL(SP) :: DRHO3,DRHO4,ZISFIJ,R1IJ
# endif

     DO I = 1, N
#  if defined (WET_DRY)
       IF(ISWETCT(I)*ISWETC(I) == 1 .AND. &
         (H(NV(I,1)) > STATIC_SSH_ADJ .OR. H(NV(I,2)) > STATIC_SSH_ADJ .OR. H(NV(I,3)) > STATIC_SSH_ADJ))THEN
#  endif
       DO K=1,KBM1
         DO J = 1, 3
           J1=J+1-INT((J+1)/4)*3
           J2=J+2-INT((J+2)/4)*3
           IJK=NBE(I,J)
           DIJ=0.5_SP*(DT(NV(I,J1))+DT(NV(I,J2)))
#        if defined (ICESHELF)
           ZISFIJ=0.5_SP*(TMPZI(NV(I,J1))+TMPZI(NV(I,J2)))
           R1IJ  =0.5_SP*(RHO1(NV(I,J1),1)+RHO1(NV(I,J2),1))
#         endif
#    if defined (SPHERICAL)
           DRHO1=-DELTUY(I,J)*DRIJK1(I,J,K)*DT1(I)
           DRHO2=-DELTUY(I,J)*DIJ*DRIJK2(I,K)
#         if defined (ICESHELF)
           DRHO3=-DELTUY(I,J)*DRIJK3(I,K)*ZISFIJ
           DRHO4=TMPZI1(I)*(-DELTUY(I,J))*(R1IJ-(DRDZ*1e-3)*ZISFIJ)
#         endif
#    else
           DRHO1=(VY(NV(I,J1))-VY(NV(I,J2)))*DRIJK1(I,J,K)*DT1(I)
           DRHO2=(VY(NV(I,J1))-VY(NV(I,J2)))*DIJ*DRIJK2(I,K)
#       if defined (ICESHELF)
           DRHO3=(VY(NV(I,J1))-VY(NV(I,J2)))*DRIJK3(I,K)*ZISFIJ
           DRHO4=TMPZI1(I)*(VY(NV(I,J1))-VY(NV(I,J2)))*(R1IJ-(DRDZ*1e-3)*ZISFIJ)
#       endif
#    endif

#  if defined (ICESHELF)
           DRHOX(I,K)=DRHOX(I,K)+DRHO1+DRHO2+DRHO3+DRHO4
#  else
           DRHOX(I,K)=DRHOX(I,K)+DRHO1+DRHO2
#  endif


#    if defined (SPHERICAL)
           XTMP  = VX(NV(I,J2))*TPI-VX(NV(I,J1))*TPI
           XTMP1 = VX(NV(I,J2))-VX(NV(I,J1))
           IF(XTMP1 >  180.0_SP)THEN
             XTMP = -360.0_SP*TPI+XTMP
           ELSE IF(XTMP1 < -180.0_SP)THEN
             XTMP =  360.0_SP*TPI+XTMP
           END IF

           DRHO1=XTMP*COS(DEG2RAD*YC(I))*DRIJK1(I,J,K)*DT1(I)
           DRHO2=XTMP*COS(DEG2RAD*YC(I))*DIJ*DRIJK2(I,K)
#       if defined (ICESHELF)
           DRHO3=XTMP*COS(DEG2RAD*YC(I))*DRIJK3(I,K)*ZISFIJ
           DRHO4=TMPZI1(I)*XTMP*COS(DEG2RAD*YC(I))*(R1IJ-(DRDZ*1e-3)*ZISFIJ)
#       endif

#    else
           DRHO1=(VX(NV(I,J2))-VX(NV(I,J1)))*DRIJK1(I,J,K)*DT1(I)
           DRHO2=(VX(NV(I,J2))-VX(NV(I,J1)))*DIJ*DRIJK2(I,K)
#        if defined (ICESHELF)
           DRHO3=(VX(NV(I,J2))-VX(NV(I,J1)))*DRIJK3(I,K)*ZISFIJ
           DRHO4=TMPZI1(I)*(VX(NV(I,J2))-VX(NV(I,J1)))*(R1IJ-(DRDZ*1e-3)*ZISFIJ)
#        endif

#        endif

#  if defined (ICESHELF)
           DRHOY(I,K)=DRHOY(I,K)+DRHO1+DRHO2+DRHO3+DRHO4
#  else
           DRHOY(I,K)=DRHOY(I,K)+DRHO1+DRHO2
#  endif
         END DO
       END DO
#  if defined (WET_DRY)
       END IF
#  endif
     END DO
   END SUBROUTINE APPLY_NATIVE_PRESSURE_STENCIL

   SUBROUTINE SCALE_PRESSURE_FORCE()
     ! Final native volume/gravity scaling; RAMP is computed by INTERNAL_STEP.
     INTEGER :: K

     DO K=1,KBM1
       DRHOX(:,K)=DRHOX(:,K)*DT1(:)*DZ1(:,K)*GRAV_E(:)*RAMP
       DRHOY(:,K)=DRHOY(:,K)*DT1(:)*DZ1(:,K)*GRAV_E(:)*RAMP
     END DO
   END SUBROUTINE SCALE_PRESSURE_FORCE

   ! Capture current donor density on the rest geometry (REST_COLUMN). Between
   ! scheduled updates it is a fixed function of rest z, so of sigma: it does
   ! not follow the free surface.
   SUBROUTINE CAPTURE_LOCAL_REFERENCE(REPLACE_SNAPSHOT)
     LOGICAL, INTENT(IN) :: REPLACE_SNAPSHOT
     INTEGER :: NODE
     REAL(DP) :: THICKNESS
     IF(ALLOCATED(STORED_REFERENCE%RHO)) THEN
       IF(SIZE(STORED_REFERENCE%RHO,1)/=MT+1 .OR. SIZE(STORED_REFERENCE%RHO,2)/=KBM1 .OR. (STORED_REFERENCE%PAR.NEQV.PAR)) &
         CALL FATAL_ERROR('Stored reference grid or execution mode changed')
       IF(.NOT.REPLACE_SNAPSHOT) RETURN
     ELSE
       ALLOCATE(STORED_REFERENCE%RHO(0:MT,KBM1),STORED_REFERENCE%ZD(0:MT,KBM1))
       ALLOCATE(STORED_REFERENCE%TOP(0:MT),STORED_REFERENCE%BOTTOM(0:MT))
       ALLOCATE(STORED_REFERENCE%DONOR_CHECKED(0:MT))
     END IF
     STORED_REFERENCE%DONOR_CHECKED=.FALSE.
     IF(PAR) THEN
       STORED_REFERENCE%RHO=REFERENCE_RHO(:,1:KBM1)
     ELSE
       STORED_REFERENCE%RHO=RHO1(:,1:KBM1)
     END IF
     STORED_REFERENCE%TOP=0.0_DP
     STORED_REFERENCE%BOTTOM=-REAL(H,DP)
     STORED_REFERENCE%ZD=0.0_DP
     DO NODE=1,MT
       CALL REST_COLUMN(NODE,STORED_REFERENCE%TOP(NODE),THICKNESS)
# if defined (WET_DRY)
       IF(WETTING_DRYING_ON .AND. ISWETN(NODE)==0) STORED_REFERENCE%TOP(NODE)=STORED_REFERENCE%BOTTOM(NODE)
# endif
       IF(STORED_REFERENCE%TOP(NODE)<=STORED_REFERENCE%BOTTOM(NODE)) CYCLE
       STORED_REFERENCE%ZD(NODE,:)=REAL(ZZ(NODE,1:KBM1),DP)*THICKNESS
     END DO
     STORED_REFERENCE%PAR=PAR
     IF(SERIAL .OR. MYID==1) THEN
       IF(USE_INTERVAL_REFERENCE) THEN
         WRITE(IPT,*) 'BAROPG: interval neighborhood reference captured (rest depths)'
       ELSE
         WRITE(IPT,*) 'BAROPG: neighborhood reference frozen at first call (rest depths)'
       END IF
     END IF
   END SUBROUTINE CAPTURE_LOCAL_REFERENCE

   ! Topology-only helper: one unique vertex-ring neighborhood per triangle.
   PURE SUBROUTINE REFERENCE_NEIGHBORS(CELL,NODES,NCOUNT,STATUS)
     ! Union of all nodes in triangles incident on any target-triangle vertex.
     ! genmap includes this full vertex star in the normal MPI halo.
     INTEGER, INTENT(IN) :: CELL
     INTEGER, INTENT(OUT) :: NODES(:),NCOUNT,STATUS
     INTEGER :: VERTEX,SEED,K,ELEMENT,J,ID,A,B,KEY,OTHER
     STATUS=1
     NCOUNT=3
     NODES=0
     NODES(1:3)=NV(CELL,:)
     DO VERTEX=1,3
       SEED=NV(CELL,VERTEX)
       IF(SEED<1 .OR. SEED>UBOUND(NBVE,1)) RETURN
       IF(NTVE(SEED)<1 .OR. NTVE(SEED)>SIZE(NBVE,2)) RETURN
       DO K=1,NTVE(SEED)
         ELEMENT=NBVE(SEED,K)
         IF(ELEMENT<1 .OR. ELEMENT>UBOUND(NV,1)) RETURN
         DO J=1,3
           ID=NV(ELEMENT,J)
           IF(ID<1 .OR. ID>MT) RETURN
           IF(ANY(NODES(1:NCOUNT)==ID)) CYCLE
           IF(NCOUNT==SIZE(NODES)) RETURN
           NCOUNT=NCOUNT+1
           NODES(NCOUNT)=ID
         END DO
       END DO
     END DO
     ! Canonical global-node order keeps summation independent of MPI numbering.
     DO A=2,NCOUNT
       ID=NODES(A)
       KEY=ID
       IF(PAR) KEY=NGID_X(ID)
       B=A-1
       DO WHILE(B>=1)
         OTHER=NODES(B)
         IF(PAR) OTHER=NGID_X(OTHER)
         IF(OTHER<=KEY) EXIT
         NODES(B+1)=NODES(B)
         B=B-1
       END DO
       NODES(B+1)=ID
     END DO
     STATUS=0
   END SUBROUTINE REFERENCE_NEIGHBORS

   ! Physical-z neighborhood mean, with depth-dependent donor coverage.
   PURE SUBROUTINE NEIGHBOR_RMEAN(NLAY,Z,R,TOP,BOTTOM,QUERY_Z,REF,STATUS,TOP_CAP,DONOR_CHECKED)
     ! Equal-weight mean at each physical z; each unique wet node counts once.
     ! End values are constant only between sample centres and that node's
     ! water boundary. A donor never contributes below its physical bottom.
     USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
     INTEGER, INTENT(IN) :: NLAY
     REAL(DP), INTENT(IN) :: Z(:,:),R(:,:),TOP(:),BOTTOM(:),QUERY_Z(3,NLAY)
     REAL(DP), INTENT(OUT) :: REF(3,NLAY)
     INTEGER, INTENT(OUT) :: STATUS
     REAL(DP), OPTIONAL, INTENT(IN) :: TOP_CAP
     ! Optional validity belongs to immutable donor columns, never query depths.
     ! Production resets live donors at every BAROPG entry. Standalone callers
     ! omit this argument to retain full validation on every invocation.
     LOGICAL, OPTIONAL, INTENT(INOUT) :: DONOR_CHECKED(:)
     LOGICAL :: CHECK_COLUMN
     INTEGER :: COUNT(3,NLAY),DONOR,NODE,K,LOWER
     REAL(DP) :: QUERY,VALUE,WEIGHT
     STATUS=1
     REF=0.0_DP
     COUNT=0
     IF(NLAY<1 .OR. SIZE(Z,1)<1) RETURN
     IF(PRESENT(DONOR_CHECKED)) THEN
       IF(SIZE(DONOR_CHECKED)/=SIZE(Z,1)) RETURN
     END IF
     IF(.NOT.ALL(IEEE_IS_FINITE(QUERY_Z))) RETURN
     IF(NLAY>1) THEN
       IF(ANY(QUERY_Z(:,1:NLAY-1)<=QUERY_Z(:,2:NLAY))) RETURN
     END IF
     DO DONOR=1,SIZE(Z,1)
       CHECK_COLUMN=.TRUE.
       IF(PRESENT(DONOR_CHECKED)) CHECK_COLUMN=.NOT.DONOR_CHECKED(DONOR)
       IF(CHECK_COLUMN) THEN
         IF(.NOT.IEEE_IS_FINITE(TOP(DONOR)) .OR. .NOT.IEEE_IS_FINITE(BOTTOM(DONOR))) RETURN
         IF(TOP(DONOR)>BOTTOM(DONOR)) THEN
           IF(.NOT.ALL(IEEE_IS_FINITE(Z(DONOR,:))) .OR. .NOT.ALL(IEEE_IS_FINITE(R(DONOR,:)))) RETURN
           IF(Z(DONOR,1)>TOP(DONOR) .OR. Z(DONOR,NLAY)<BOTTOM(DONOR)) RETURN
           IF(NLAY>1) THEN
             IF(ANY(Z(DONOR,1:NLAY-1)<=Z(DONOR,2:NLAY))) RETURN
           END IF
         END IF
         IF(PRESENT(DONOR_CHECKED)) DONOR_CHECKED(DONOR)=.TRUE.
       END IF
       IF(TOP(DONOR)<=BOTTOM(DONOR)) CYCLE
       DO NODE=1,3
         LOWER=1
         DO K=1,NLAY
           QUERY=QUERY_Z(NODE,K)
           IF(PRESENT(TOP_CAP)) QUERY=MIN(QUERY,TOP_CAP)
           IF(QUERY>TOP(DONOR) .OR. QUERY<BOTTOM(DONOR)) CYCLE
           IF(QUERY>=Z(DONOR,1)) THEN
             VALUE=R(DONOR,1)
           ELSE IF(QUERY<=Z(DONOR,NLAY)) THEN
             VALUE=R(DONOR,NLAY)
           ELSE
             DO WHILE(LOWER<NLAY-1)
               IF(QUERY>=Z(DONOR,LOWER+1)) EXIT
               LOWER=LOWER+1
             END DO
             WEIGHT=(Z(DONOR,LOWER)-QUERY)/(Z(DONOR,LOWER)-Z(DONOR,LOWER+1))
             VALUE=R(DONOR,LOWER)+WEIGHT*(R(DONOR,LOWER+1)-R(DONOR,LOWER))
           END IF
           REF(NODE,K)=REF(NODE,K)+VALUE
           COUNT(NODE,K)=COUNT(NODE,K)+1
         END DO
       END DO
     END DO
     IF(ANY(COUNT==0)) THEN
       STATUS=2
       RETURN
     END IF
     REF=REF/REAL(COUNT,DP)
     STATUS=0
   END SUBROUTINE NEIGHBOR_RMEAN

   END SUBROUTINE BAROPG_REFERENCE_CORE
