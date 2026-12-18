! Run with "make ENABLE_PLUME_CALCULATED=ON check-plume" in a clean
! hydrostatic FVCOM build. In an MPI build also run
! "mpirun -n 2 ./plume_regression" for shared nodes and
! "mpirun -n 4 ./plume_regression" for a partitioned chain.
program plume_regression
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  use, intrinsic :: ieee_exceptions, only: ieee_set_halting_mode, ieee_invalid, ieee_divide_by_zero, ieee_overflow
  use all_vars
  use mod_plume
  use mod_plume_grid
# if defined (MULTIPROCESSOR)
  use mod_par, only: nmap, nxmap, nlid_x
# endif
  use eqs_of_state, only: dens1, dens2, dens3, dens2g
  implicit none
  integer :: layer, eos, top
  real(sp) :: reference(0:3,31), denominator, expected, momentum4
  character(len=5), parameter :: density(3) = ['dens1','dens2','dens3']

# if defined (MULTIPROCESSOR)
  integer :: ierr, rank
  call mpi_init(ierr)
  call mpi_comm_rank(mpi_comm_world,rank,ierr)
  call mpi_comm_size(mpi_comm_world,nprocs,ierr)
  myid = rank+1
  msrid = 1
  msr = myid == msrid
  serial = nprocs == 1
  par = .not.serial
# else
  msr = .true.
  serial = .true.
  par = .false.
# endif
  ! Enable traps after MPI initialization, which may probe hardware.
  call ieee_set_halting_mode(ieee_invalid, .true.)
  call ieee_set_halting_mode(ieee_divide_by_zero, .true.)
  call ieee_set_halting_mode(ieee_overflow, .true.)
  dbg_lvl = 0
# if defined (MULTIPROCESSOR)
  if (nprocs > 2) then
     call partition_test
     call mpi_finalize(ierr)
     stop
  end if
# endif
  m = 3
  mt = m
  mgl = m
  nt = 0
  kb = 31
  kbm1 = kb-1
  numplm_gl = 1
  allocate(s1(0:m,kb),t1(0:m,kb),rho1(0:m,kb),rho(0:nt,kb))
  allocate(grav_n(0:m),art1(0:m),d(0:m),zz(0:m,kb),dzz(0:m,kb))
  allocate(nbsn(m,4),ntsn(0:m),inodeplm(2),ksigplm(2),qplmdis(2),splmdis(2),tplmdis(2))
  allocate(pa_air(0:m))
  t1 = 8.0_sp
  s1 = 34.0_sp
  grav_n = 9.81_sp
  art1 = 10000.0_sp
  d = 30.0_sp
  do layer = 1,kb
     zz(:,layer) = -(layer-0.5_sp)/kbm1
  end do
  dzz = 1.0_sp/kbm1
  dzz(:,kbm1:kb) = 0.0_sp
  ntsn = 4
  nbsn(1,:) = [1,2,3,2]
  nbsn(2,:) = [2,1,3,1]
  nbsn(3,:) = [3,1,2,1]
  inodeplm = 1
  ksigplm = kbm1
  tplmdis = 8.0_sp
  splmdis = 32.0_sp
  qplmdis = 0.05_sp
  pipe_radius = 0.1_sp
  plume_diffusor_on = .false.
  plume_diffusor_distance = 0.0_sp
# if defined (MULTIPROCESSOR)
  ! Node 1 is shared. The last internal owner supplies its column.
  if (par) then
     allocate(nmap(2),nxmap(2),nlid_x(0:m))
     nlid_x = [0,1,2,3]
     do rank = 1,2
        nxmap(rank)%nsize = m
        allocate(nxmap(rank)%loc_2_gl(m))
        nxmap(rank)%loc_2_gl = [1,2,3]
     end do
     nmap(1)%nsize = 3
     nmap(2)%nsize = 1
     allocate(nmap(1)%loc_2_gl(3),nmap(2)%loc_2_gl(1))
     nmap(1)%loc_2_gl = [1,2,3]
     nmap(2)%loc_2_gl = [1]
  end if
# endif
# if defined (ICESHELF)
  allocate(zisf(0:m))
  zisf = 0.0_sp
# endif
# if defined (FABM)
  fabm_model = .false.
# endif
  call setup_plume_grid
  call plume_calculate_init

  do eos = 1,3
     sea_water_density_function = density(eos)
     select case(eos)
     case(1)
        call dens1
     case(2)
        call dens2
     case(3)
        call dens3
     end select
     pa_air = 0.0_sp
     call run_case
     reference = flxplm
     pa_air = 1013.0_sp
     call run_case
     if (any(reference /= flxplm)) error stop 'air pressure changed plume flux'
     if (maxloc(flxplm(1,:),1) /= 1) error stop 'buoyant plume stopped early'
     if (msr) print *, density(eos), ' rise (m)', kbm1-maxloc(flxplm(1,:),1)
  end do

  ! Check the second entrainment increment against the MTT equations.
  sea_water_density_function = sw_dens2
  call dens2
  call run_case
  call dens2g(splmdis,tplmdis,reference(1,1:2))
  denominator = 1.0_sp+rho1(1,kbm1)
  momentum4 = (qplmdis(1)/pipe_radius)**4+2.0_sp*grav_n(1)*qplmdis(1)**2* &
       (rho1(1,kbm1)-reference(1,1))/denominator
  expected = -0.14_sp*sqrt(sqrt(momentum4))
  if (abs(flxplm(1,kbm1-1)-expected) > 2.e-6_sp) error stop 'incorrect reduced gravity'

  ! Deliberately nonuniform neighbouring water and unequal cell areas.
  art1(1:3) = [1.0_sp,20.0_sp,40.0_sp]
  call setup_plume_grid
  t1(2,:) = 5.0_sp
  s1(3,:) = 31.0_sp
  call run_case
  if (any(flxplm(1:3,1) <= 0.0_sp)) error stop 'missing neighbouring release'
  if (abs(flxplm(3,1)/flxplm(2,1)-2.0_sp) > 1.e-5_sp) error stop 'wrong ring weights'
  art1 = 0.01_sp
  call setup_plume_grid
  call run_case  ! footprint exceeds the entire connected area
  art1 = 10000.0_sp
  call setup_plume_grid

  ! A stratified column must arrest a weak, initially buoyant jet.
  do layer = 1,kbm1
     s1(:,layer) = 34.0_sp-0.5_sp*(kbm1-layer)
  end do
  splmdis = 33.9_sp
  call dens2
  call run_case
  top = maxloc(flxplm(1,:),1)
  if (top <= 1 .or. top >= kbm1) error stop 'expected intermediate release'
  if (msr) print *, 'stratified release layer', top

  ! A negatively buoyant low-momentum source cannot cross one layer.
  splmdis = 36.0_sp
  qplmdis = 0.001_sp
  call run_case
  if (flxplm(1,kbm1) /= qplmdis(1)) error stop 'overshot the discharge layer'
  ksigplm = 1
  call run_case
  if (flxplm(1,1) /= qplmdis(1)) error stop 'surface release'
  qplmdis = 0.0_sp
  call run_case
  if (any(flxplm /= 0.0_sp)) error stop 'stale discharge'

  s1 = 34.0_sp
  t1 = 8.0_sp
  call dens2
  ksigplm = kbm1

  ! A single port and a pipe of the same radius follow the same trajectory.
  qplmdis = 0.05_sp
  splmdis = 32.0_sp
  call run_case
  reference = flxplm
  plume_diffusor_on = .true.
  plume_diffusor_up = 1.0_sp
  plume_diffusor_down = 0.0_sp
  plume_diffusor_radius = pipe_radius
  plume_diffusor_distance = 0.4_sp
  call run_case
  if (any(flxplm /= reference)) error stop 'single port differs from pipe'

  ! Neutral jets grow by 0.014 m per substep. Starting at 0.03 m they
  ! cross half the 0.19 m spacing on substep 5 of 10. The remaining
  ! half layer sees one jet with twice the original root momentum.
  splmdis = 34.0_sp
  plume_diffusor_up = 4.0_sp
  plume_diffusor_radius = 0.03_sp
  plume_diffusor_distance = 0.19_sp
  call run_case
  expected = -0.14_sp*qplmdis(1)/(4.0_sp*plume_diffusor_radius)
  if (abs(flxplm(1,kbm1)-3*expected) > 2.e-6_sp) error stop 'incorrect merger height'
  if (abs(flxplm(1,kbm1-1)-2*expected) > 2.e-6_sp) error stop 'merged jet restarted'
  plume_diffusor_distance = 1000.0_sp
  call run_case
  if (abs(flxplm(1,kbm1)-4*expected) > 2.e-6_sp) error stop 'jets merged too early'

  plume_diffusor_on = .false.
  numplm_gl = 2
  qplmdis = [0.05_sp,0.02_sp]
  splmdis = [32.0_sp,31.0_sp]
  tplmdis = [8.0_sp,9.0_sp]
  call run_case
  plume_diffusor_on = .true.
  plume_diffusor_distance = 0.4_sp
  call run_case
  plume_diffusor_distance = 1000.0_sp
  call run_case
  ! One source releases inside the entrainment path of another source.
  plume_diffusor_on = .false.
  ksigplm = [15,kbm1]
  qplmdis = [0.001_sp,0.05_sp]
  splmdis = [36.0_sp,32.0_sp]
  call run_case
  reference = flxplm*splm
  ksigplm = ksigplm(2:1:-1)
  qplmdis = qplmdis(2:1:-1)
  tplmdis = tplmdis(2:1:-1)
  splmdis = splmdis(2:1:-1)
  call run_case
  if (maxval(abs(reference-flxplm*splm)) > 1.e-5_sp) error stop 'source order changed transport'
  if (msr) print *, 'plume regression passed'

# if defined (MULTIPROCESSOR)
  call mpi_finalize(ierr)
# endif
contains
# if defined (MULTIPROCESSOR)
  ! Compare every local cell, including stale copies, with a serial oracle.
  ! Each rank has two unique owners, a shared node on its right and a halo
  ! on its left. No rank sees the full chain. Sources lie on different ranks.
  subroutine partition_test
    integer, parameter :: levels(6) = [3,12,30,30,3,30]
    integer :: p, i, j, step, lo, hi, g
    integer, allocatable :: ids(:)
    real(sp), allocatable :: truth(:,:,:,:)
    real(sp) :: err(3), worst(3)
    mgl = 2*nprocs
    nt = 0
    kb = 31
    kbm1 = kb-1
    numplm_gl = 2
    sea_water_density_function = sw_dens2
    plume_diffusor_on = .false.
    plume_diffusor_distance = 0.0_sp
    pipe_radius = 0.1_sp
# if defined (FABM)
    fabm_model = .false.
# endif

    ! Compute the reference locally before setting up the partitions.
    par = .false.
    serial = .true.
    msr = .true.
    m = mgl
    mt = m
    ids = [(i,i=1,m)]
    call chain_grid(ids)
    allocate(truth(mgl,kbm1,3,size(levels)))
    do step = 1,size(levels)
       ksigplm = levels(step)
       call run_case
       truth(:,:,1,step) = flxplm(1:m,1:kbm1)
       truth(:,:,2,step) = tplm(1:m,1:kbm1)
       truth(:,:,3,step) = splm(1:m,1:kbm1)
    end do
    if (any(truth(:,1,1,3) <= 0)) error stop 'test plume did not span the chain'
    deallocate(t1,s1,rho1,art1,grav_n,d,zz,dzz,nbsn,ntsn,flxplm,tplm,splm)
    deallocate(inodeplm,ksigplm,qplmdis,splmdis,tplmdis)
# if defined (ICESHELF)
    deallocate(zisf)
# endif

    par = .true.
    serial = .false.
    msr = myid == msrid
    allocate(nmap(nprocs),nxmap(nprocs),nlid_x(0:mgl))
    do p = 1,nprocs
       lo = 2*p-1
       hi = min(lo+2,mgl)
       ids = [(i,i=lo,hi)]
       nmap(p)%nsize = size(ids)
       allocate(nmap(p)%loc_2_gl(size(ids)))
       nmap(p)%loc_2_gl = ids
       if (p > 1) ids = [ids,lo-1]
       nxmap(p)%nsize = size(ids)
       allocate(nxmap(p)%loc_2_gl(size(ids)))
       nxmap(p)%loc_2_gl = ids
    end do
    ids = nxmap(myid)%loc_2_gl
    m = nmap(myid)%nsize
    mt = size(ids)
    nlid_x = 0
    nlid_x(ids) = [(i,i=1,mt)]
    call chain_grid(ids)
    ! Only MSR has forcing. Corrupt all copies to detect accidental use.
    do j = 1,mt
       if (owned_plume_node(ids(j)) == j) cycle
       art1(j) = -1.0_sp
       d(j) = -1.0_sp
       t1(j,:) = -999.0_sp
       s1(j,:) = -999.0_sp
    end do
    err = 0.0_sp
    do step = 1,size(levels)
       if (msr) ksigplm = levels(step)
       call update_plumes_calculated
       if (.not.all(ieee_is_finite(flxplm)) .or. .not.all(ieee_is_finite(tplm)) .or. &
           .not.all(ieee_is_finite(splm))) error stop 'non-finite distributed plume'
       do j = 1,mt
          g = ids(j)
          err(1) = max(err(1),maxval(abs(flxplm(j,1:kbm1)-truth(g,:,1,step))))
          err(2) = max(err(2),maxval(abs(tplm(j,1:kbm1)-truth(g,:,2,step))))
          err(3) = max(err(3),maxval(abs(splm(j,1:kbm1)-truth(g,:,3,step))))
       end do
    end do
    call mpi_allreduce(err,worst,3,mpi_f,mpi_max,mpi_comm_world,ierr)
    if (msr) print *, 'maximum flow, temperature, salinity differences',worst
    if (any(worst > 64*epsilon(1.0_sp)*[1.0_sp,10.0_sp,40.0_sp])) error stop 'partition dependence'
    if (msr) print *, 'distributed plume regression passed'
  end subroutine partition_test

  subroutine chain_grid(ids)
    integer, intent(in) :: ids(:)
    integer :: i,j,g,k
    allocate(t1(0:mt,kb),s1(0:mt,kb),rho1(0:mt,kb),d(0:mt),grav_n(0:mt),art1(0:mt))
    allocate(zz(0:mt,kb),dzz(0:mt,kb),ntsn(0:mt),nbsn(mt,2))
# if defined (ICESHELF)
    allocate(zisf(0:mt))
    zisf = 0.0_sp
# endif
    d = 30.0_sp
    grav_n = 9.81_sp
    dzz = 1.0_sp/kbm1
    do k = 1,kb
       zz(:,k) = -(k-0.5_sp)/kbm1
    end do
    ntsn = 0
    t1 = 8.0_sp
    s1 = 34.0_sp
    do i = 1,mt
       g = ids(i)
       ! Bound total chain area even when testing with many ranks.
       art1(i) = (1.0_sp+0.125_sp*mod(g-1,8))*min(1.0_sp,8.0_sp/mgl)
       t1(i,:) = 8.0_sp+0.05_sp*mod(g,16)
       s1(i,:) = 34.0_sp+0.02_sp*mod(g,16)
       do j = 1,mt
          if (abs(ids(j)-g) /= 1) cycle
          ntsn(i) = ntsn(i)+1
          nbsn(i,ntsn(i)) = j
       end do
    end do
    do k = 1,kb
       call dens2g(s1(:,k),t1(:,k),rho1(:,k))
    end do
    numplm = merge(numplm_gl,0,msr)
    allocate(inodeplm(numplm),ksigplm(numplm),qplmdis(numplm),splmdis(numplm),tplmdis(numplm))
    if (msr) then
       inodeplm = [3,mgl]
       qplmdis = [0.05_sp,0.025_sp]
       tplmdis = 8.0_sp
       splmdis = 32.0_sp
    end if
    call setup_plume_grid
    call plume_calculate_init
  end subroutine chain_grid
# endif

  subroutine run_case
    call update_plumes_calculated
    if (.not.all(ieee_is_finite(flxplm))) error stop 'non-finite flow'
    if (.not.all(ieee_is_finite(splm))) error stop 'non-finite salinity'
    if (.not.all(ieee_is_finite(tplm))) error stop 'non-finite temperature'
    call balance(flxplm,qplmdis)
    call balance(flxplm*splm,qplmdis*splmdis)
    call balance(flxplm*tplm,qplmdis*tplmdis)
  end subroutine run_case

  subroutine balance(field,input)
    real(sp), intent(in) :: field(0:,:),input(:)
    real(dp) :: residual, scale
    residual = sum(real(field,dp))-sum(real(input(1:numplm_gl),dp))
    scale = sum(abs(real(field,dp)))
    if (abs(residual) > 32*epsilon(1.0_sp)*scale) error stop 'flux budget failed'
  end subroutine balance
end program plume_regression
