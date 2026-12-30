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
# if defined (WET_DRY)
  use mod_wd, only: iswetn
# endif
# if defined (MULTIPROCESSOR)
  use mod_par, only: nmap, nxmap, nlid_x, ngid_x
# endif
  use eqs_of_state, only: dens1, dens2, dens3, dens2g
  implicit none
  integer :: layer, eos, top
  real(sp) :: reference(0:3,31), expected, pipe_area, m_initial, m_next, b_initial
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
  allocate(plumes(2))
  plume_model = 'MTT'
  plumes%radius = 0.1_sp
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
  ! Use physical momentum M = Q*u, independently of the solver scaling.
  ! Both steps span one metre in this grid.
  pipe_area = real(pi,sp)*plumes(1)%radius**2
  m_initial = qplmdis(1)**2/pipe_area
  b_initial = grav_n(1)*qplmdis(1)*(rho1(1,kbm1)-reference(1,1))/(1.0_sp+rho1(1,kbm1))
  m_next = sqrt(m_initial**2+2.0_sp*b_initial*qplmdis(1))
  expected = -0.14_sp*sqrt(real(pi,sp)*m_next)
  if (abs(flxplm(1,kbm1-1)-expected) > 2.e-6_sp) error stop 'incorrect MTT momentum scaling'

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
  plumes(1)%port_count(1) = 1
  plumes(1)%port_radius(1) = plumes(1)%radius
  plumes(1)%port_spacing = 0.4_sp
  call run_case
  if (any(flxplm /= reference)) error stop 'single port differs from pipe'

  ! Neutral jets grow by 0.014 m per substep. Starting at 0.03 m they
  ! cross half the 0.19 m spacing on substep 5 of 10. The remaining
  ! half layer sees one jet with four times the momentum flux of one port.
  splmdis = 34.0_sp
  plumes(1)%port_count(1) = 4
  plumes(1)%port_radius(1) = 0.03_sp
  plumes(1)%port_spacing = 0.19_sp
  call run_case
  expected = -0.14_sp*qplmdis(1)/(4.0_sp*plumes(1)%port_radius(1))
  if (abs(flxplm(1,kbm1)-3*expected) > 2.e-6_sp) error stop 'incorrect merger height'
  if (abs(flxplm(1,kbm1-1)-2*expected) > 2.e-6_sp) error stop 'merged jet restarted'
  plumes(1)%port_spacing = 1000.0_sp
  call run_case
  if (abs(flxplm(1,kbm1)-4*expected) > 2.e-6_sp) error stop 'jets merged too early'

  call single_pipes
  numplm_gl = 2
  qplmdis = [0.05_sp,0.02_sp]
  splmdis = [32.0_sp,31.0_sp]
  tplmdis = [8.0_sp,9.0_sp]
  call run_case
  do rank = 1,2
     plumes(rank)%port_count(1) = 4
     plumes(rank)%port_radius(1) = 0.03_sp
     plumes(rank)%port_spacing = 0.4_sp
  end do
  call run_case
  plumes%port_spacing = 1000.0_sp
  call run_case
  ! One source releases inside the entrainment path of another source.
  call single_pipes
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
  call lagrangian_cases
  call pipe_cases
  call terminal_cases
  if (msr) print *, 'plume regression passed'

# if defined (MULTIPROCESSOR)
  call mpi_finalize(ierr)
# endif
contains
  subroutine single_pipes
    integer :: i
    do i = 1,size(plumes)
       plumes(i)%port_count = 0
       plumes(i)%port_radius = pipe_radius_unset
       plumes(i)%port_spacing = 0
    end do
  end subroutine single_pipes

  subroutine lagrangian_grid(ids)
    integer, intent(in) :: ids(:)
    integer :: i
    allocate(u(0:mt,kb),v(0:mt,kb),ntve(0:mt),nbve(mt,1),z(0:mt,kb))
    allocate(vx(0:mt),vy(0:mt),lon(0:mt),lat(0:mt))
    vx(0) = 0
    vx(1:mt) = 2.0_sp*(ids-1)
    vy = 0
    lon = vx/111195.0_sp
    lat = 0
    ntve = 1
    nbve(:,1) = [(i,i=1,mt)]
    ! One unit element per node, so MXPLM and QINPLM are totals.
    if (allocated(art)) deallocate(art)
    allocate(art(0:mt))
    art = 1.0_sp
    u = 0.2_sp
    v = 0
    do i = 1,kb
       z(:,i) = -(i-1.0_sp)/kbm1
    end do
# if defined (MULTIPROCESSOR)
    if (par) then
       allocate(ngid_x(0:mt))
       ngid_x = [0,ids]
    end if
# endif
  end subroutine lagrangian_grid

  ! Released momentum minus removed momentum must equal the nozzle momentum.
  subroutine momentum_budget
    real(sp), parameter :: current(3) = [0.0_sp,0.2_sp,-0.2_sp]
    real(sp) :: nozzle, mx, my, angle, elevation
    integer :: i
    angle = plumes(1)%horizontal_angle
    plumes(1)%horizontal_angle = 90
    elevation = plumes(1)%vertical_angle
    plumes(1)%vertical_angle = 0
    nozzle = qplmdis(1)**2/(acos(-1.0_sp)*plumes(1)%radius**2) &
         *cos(plumes(1)%vertical_angle*deg2rad)
    do i = 1,size(current)
       u = current(i)
       call update_plumes_calculated
       mx = sum(mxplm)-current(i)*sum(qinplm)
       my = sum(myplm)
       if (msr) print *, 'momentum budget',current(i),mx,my,nozzle
       if (sum(qinplm) <= 0) error stop 'no entrainment in momentum test'
       if (abs(mx-nozzle) > 1.0e-4_sp*sum(abs(mxplm))) error stop 'x momentum budget'
       if (abs(my) > 1.0e-4_sp*nozzle) error stop 'y momentum budget'
    end do
    u = 0
    plumes(1)%horizontal_angle = angle
    plumes(1)%vertical_angle = elevation
  end subroutine momentum_budget

  subroutine lagrangian_cases
    integer :: k, peak, release
    real(sp) :: east(3,30)
    call lagrangian_grid([1,2,3])
    plume_model = 'lagrangian'
    numplm_gl = 1
    inodeplm = 2
    ksigplm = kbm1
    qplmdis = 0.05_sp
    splmdis = 32.0_sp
    tplmdis = 8.0_sp
    u = 0
    call run_case
    if (flxplm(2,1) <= 0 .or. any(flxplm([1,3],:) /= 0)) error stop 'lagrangian calm rise'
    call momentum_budget
    call run_case
    ! In neutral still water, Q/Q0 = 1+2*sqrt(2)*alpha_j*s/b0.
    ! A ten-diameter path ends in layer 28 after traversing 2 m.
    splmdis = 34
    lagrangian_max_sd = 10
    call run_case
    if (maxloc(flxplm(2,:),1) /= 28) error stop 'lagrangian length limit'
    expected = qplmdis(1)*(1+2*sqrt(2._sp)*0.057_sp*1.5_sp/plumes(1)%radius)
    ! Net discharge includes the withdrawal in layer 28. It equals
    ! the flow at entry to layer 28, up to one integration substep.
    if (abs(flxplm(2,28)-expected) > 0.03_sp*expected) error stop 'neutral lagrangian dilution'
    lagrangian_max_sd = 350
    splmdis = 32
    call run_case
    reference = flxplm
    plumes(1)%port_count(1) = 1
    plumes(1)%port_radius(1) = plumes(1)%radius
    call run_case
    if (any(reference /= flxplm)) error stop 'lagrangian pipe and port differ'
    plumes(1)%port_count(1) = 4
    plumes(1)%port_spacing = 0.25_sp
    call run_case
    reference = flxplm
    plumes(1)%port_spacing = 1000
    call run_case
    if (reference(2,1) >= flxplm(2,1)) error stop 'lagrangian merger'
    ! Two identical rows of two ports carry the same total flow.
    plumes(1)%port_count(1:2) = 2
    plumes(1)%port_radius(1:2) = plumes(1)%radius
    call run_case
    if (abs(sum(flxplm)-qplmdis(1)) > 1.e-3_sp*qplmdis(1)) error stop 'rows lost discharge'
    call single_pipes

    u = 0.2_sp
    call run_case
    east = flxplm(1:3,1:30)
    if (maxval(east(3,:)) <= 0 .or. minval(east(3,:)) >= 0) error stop 'missing eastward path'
    u = -u
    call run_case
    if (any(east(3:1:-1,:) /= flxplm(1:3,1:30))) error stop 'current reversal'
    u = 0
    v = 0.2_sp
    vy = vx
    vx = 0
    lat = lon
    lon = 0
    call run_case
    if (any(east /= flxplm(1:3,1:30))) error stop 'rotation of crossflow'
    do k = 1,kbm1
       s1(:,k) = 34.0_sp-0.2_sp*(kbm1-k)
    end do
    call dens2
    call run_case
    peak = findloc(any(flxplm(1:3,1:kbm1) < 0,dim=1),.true.,dim=1)
    release = maxloc(sum(flxplm(1:3,1:kbm1),dim=1),dim=1)
    if (msr) print *, 'lagrangian peak and release layers',peak,release
    if (peak < 2 .or. release <= peak .or. release >= kbm1) error stop 'lagrangian fallback'
    qplmdis = 0
    call run_case
    if (any(flxplm /= 0)) error stop 'stale lagrangian flux'
  end subroutine lagrangian_cases

  ! A triangle with a dual face at x=3 between y=0 and y=2. On two
  ! ranks node 1 and node 2 have different owners, both with ghost copies.
  subroutine terminal_cases
    real(dp) :: weights(3,30),fraction,centre,radius,flux
    numplm_gl = 1
    vx(1:3) = [0,6,3]
    vy(1:3) = [0,0,6]
    lon = vx/real(pi*6371000._dp/180,sp)
    lat = vy/real(pi*6371000._dp/180,sp)
    allocate(nv(0:1,4),el(0:mt))
    nv(1,1:3) = [1,2,3]
    nbve = 1
    el = 0
    art1 = 6
    d = 30
    d(2) = 60
    call setup_plume_grid
    ! A horizontal jet spreads vertically. Node 2 has twice the water
    ! depth, so the same physical height straddles different layers.
    call disc_case(3._dp,10._dp,[0._dp,1._dp,0._dp],weights)
    if (count(weights>0) /= 4 .or. maxval(abs(weights(1,10:11)-0.25_dp))>2.e-6_dp .or. &
        maxval(abs(weights(2,5:6)-0.25_dp))>2.e-6_dp) error stop 'terminal sigma overlap'
    ! Offset the centre by half a radius. The small circular cap is
    ! [acos(1/2) - sqrt(3)/4]/pi of the disc.
    call disc_case(3.4_dp,10._dp,[0._dp,1._dp,0._dp],weights)
    fraction = (acos(0.5_dp)-sqrt(3._dp)/4)/pi
    if (abs(sum(weights(1,:))-fraction)>2.e-6_dp) error stop 'terminal offset cap'
    ! Changing water level moves only the receiving column interfaces.
    el(2) = 1
    call disc_case(3._dp,10._dp,[0._dp,1._dp,0._dp],weights)
    if (count(weights>0)/=3 .or. abs(weights(2,6)-0.5_dp)>2.e-6_dp) error stop 'terminal free surface'
    el = 0
    call disc_case(3._dp,10.5_dp,[0._dp,0.6_dp,0.8_dp],weights)
    if (count(weights>0)/=2 .or. weights(1,11)<=0 .or. weights(2,6)<=0) error stop 'tilted disc thickness'
    call disc_case(3._dp,10.8_dp,[0._dp,0._dp,1._dp],weights)
    if (count(weights>0)/=2 .or. weights(1,11)<=0 .or. weights(2,6)<=0) error stop 'vertical disc thickness'
    call disc_case(3._dp,0._dp,[0._dp,1._dp,0._dp],weights)
    if (count(weights>0)/=2 .or. abs(sum(weights(:,1))-1)>1.e-10_dp) error stop 'surface clipping'
    call disc_case(3._dp,30._dp,[0._dp,1._dp,0._dp],weights)
    if (abs(weights(1,30)-1._dp/3)>2.e-6_dp .or. count(weights>0)/=3) error stop 'bed clipping'
    call disc_case(3._dp,10._dp,[1._dp,0._dp,0._dp],weights)
    if (abs(sum(weights(1,:))-0.5_dp)>2.e-6_dp) error stop 'coincident dual face'
    ! A fully off-grid section is returned in the last wet column.
    call disc_case(-4._dp,10._dp,[0._dp,1._dp,0._dp],weights)
    if (count(weights>0)/=2 .or. abs(sum(weights(1,:))-1)>1.e-10_dp) error stop 'off-grid section'
# if defined (WET_DRY)
    allocate(iswetn(0:mt))
    iswetn = 1
    iswetn(2) = 0
    call disc_case(3._dp,10._dp,[0._dp,1._dp,0._dp],weights)
    if (any(weights(2,:)>0) .or. abs(sum(weights(1,:))-1)>1.e-10_dp) error stop 'dry outlet'
    deallocate(iswetn)
# endif
    ! End-to-end, including intake and the FVCOM tracer and volume budgets.
    ! The terminal disc extends into node 2 although the original area
    ! ring has only node 1. This must hold on the two MPI owners too.
    inodeplm(1) = 1
    plumes(1)%height_above_bed = 20
    plumes(1)%vertical_angle = 0
    plumes(1)%horizontal_angle = atan2(3._dp,1._dp)/deg2rad
    lagrangian_max_sd = sqrt(10._sp)/(2*plumes(1)%radius)
    qplmdis(1) = real(pi*plumes(1)%radius**2*sqrt(10._dp),sp)
    call run_case
    if (any(flxplm(2,5:6)<=0) .or. any(flxplm(3,:)/=0)) error stop 'terminal flux coupling'
    ! The neighbour starts at x=3. For a jet along y the section is
    ! in the x-depth plane. The edge must reach the submerged corner,
    ! not merely overlap this column in vertical or horizontal projection.
    ! The lowest part of this tilted section projects over deeper water.
    if (bed_contact(1,[2.9_dp,1._dp],29.6_dp,[0.6_dp,0._dp,0.8_dp],pi*0.8_dp**2,1._dp)) &
         error stop 'deep side of bed step'
    d(2) = 10.4_sp
    if (bed_contact(1,[2.2_dp,1._dp],10._dp,[0._dp,1._dp,0._dp],pi*0.8_dp**2,1._dp)) &
         error stop 'premature shoal contact'
    if (.not.bed_contact(1,[2.4_dp,1._dp],10._dp,[0._dp,1._dp,0._dp],pi*0.8_dp**2,1._dp)) &
         error stop 'missed shoal contact'
    if (bed_contact(1,[2.4_dp,1._dp],10._dp,[0._dp,1._dp,0._dp],pi*0.8_dp**2,4._dp)) &
         error stop 'unmerged jet radius'
    ! The same trajectory as above now contacts the shoal before the
    ! centre reaches the face. The terminal water and tracer budgets hold.
    call run_case
    if (serial) then
       call bed_trace(centre,radius,flux)
       if (abs(centre-10._dp)>1.e-6_dp .or. radius<=0.4_dp) error stop 'shoal trajectory'
    end if
    if (msr) print *, 'terminal disc overlap and flux budgets passed'
  end subroutine terminal_cases

  subroutine disc_case(x0,depth0,velocity,weights)
    real(dp), intent(in) :: x0,depth0,velocity(3)
    real(dp), intent(out) :: weights(:,:)
    type(release_map) :: result
    integer :: i
    weights = 0
    call terminal_weights(1,1,[x0,1._dp],depth0,velocity,real(pi*0.8_dp**2,sp),result)
    do i = 1,result%count
       associate(cell=>result%cell(i))
          weights(cell%node,cell%layer) = cell%weight
       end associate
    end do
# if defined (MULTIPROCESSOR)
    if (par) call mpi_allreduce(mpi_in_place,weights,size(weights),mpi_dp,mpi_sum,mpi_comm_world,ierr)
# endif
    if (abs(sum(weights)-1)>1.e-10_dp .or. any(weights<0)) error stop 'terminal weight normalization'
  end subroutine disc_case

  subroutine bed_cases(flow)
    real(sp), intent(in) :: flow
    real(dp) :: centre,radius,flux
    type(plumetype) :: saved_pipe
    saved_pipe = plumes(1)
    ! Neutral water and zero current keep the direction fixed. Verify
    ! the geometry with the actual last POINT, not just the release layer.
    if (serial) then
       call bed_trace(centre,radius,flux)
       if (abs(centre+0.6_dp*radius-30)>1.e-6_dp .or. centre>=30) error stop 'inclined bed contact'
    end if
    plumes(1)%vertical_angle = 0
    plumes(1)%horizontal_angle = 90
    plumes(1)%height_above_bed = 0.25_sp
    call run_case
    if (any(flxplm(3,:)/=0)) error stop 'horizontal bed contact'
    if (serial) then
       call bed_trace(centre,radius,flux)
       if (abs(centre-29.75_dp)>1.e-6_dp .or. abs(radius-0.25_dp)>1.e-6_dp) error stop 'growth at bed'
       ! Q*speed is constant for this neutral jet. No entrainment past contact.
       if (abs(flux-2.5_dp*flow)>1.e-6_dp) error stop 'flow at contact'
    end if
    plumes(1)%height_above_bed = plumes(1)%radius
    call run_case
    if (serial) then
       call bed_trace(centre,radius,flux)
       if (abs(flux-flow)>1.e-7_dp) error stop 'nozzle already touching'
    end if
    plumes(1)%vertical_angle = -90
    plumes(1)%height_above_bed = 1.5_sp
    call run_case
    if (serial) then
       call bed_trace(centre,radius,flux)
       if (abs(centre-30)>1.e-7_dp) error stop 'vertical bed contact'
    end if
    plumes(1) = saved_pipe
    if (msr) print *, 'plume rim contact with bed passed'
  end subroutine bed_cases

  subroutine bed_trace(centre,radius,flux)
    real(dp), intent(out) :: centre,radius,flux
    real(dp) :: dx,dy
    integer :: unit,node,k
    character(256) :: line
    character(16) :: tag,reason
    open(newunit=unit,status='scratch',action='readwrite')
    call update_plumes_calculated(unit)
    rewind(unit)
    centre = -1
    do
       read(unit,'(A)') line
       read(line,*) tag
       if (tag=='END') exit
       read(line,*) tag,node,k,dx,dy,centre,radius,flux
    end do
    read(line,*) tag,node,k,reason
    close(unit)
    if (reason/='bottom' .or. centre<0) error stop 'missing bed termination'
  end subroutine bed_trace

  subroutine pipe_cases
    character(len=160) :: record
    real(sp) :: q(2)
    real(dp) :: dir(3)
    if (any(pipe_direction(0._dp,0._dp) /= [0,1,0])) error stop 'north'
    if (any(pipe_direction(0._dp,90._dp) /= [1,0,0])) error stop 'east'
    if (any(pipe_direction(0._dp,180._dp) /= [0,-1,0])) error stop 'south'
    if (any(pipe_direction(0._dp,270._dp) /= [-1,0,0])) error stop 'west'
    if (any(pipe_direction(0._dp,360._dp) /= [0,1,0])) error stop 'bearing wrap'
    if (any(pipe_direction(90._dp,123._dp) /= [0,0,1])) error stop 'vertical up'
    if (any(pipe_direction(-90._dp,123._dp) /= [0,0,-1])) error stop 'vertical down'
    dir = pipe_direction(30._dp,45._dp)
    if (maxval(abs(dir-[sqrt(0.375_dp),sqrt(0.375_dp),0.5_dp])) > 1.e-14_dp) error stop 'inclined NE'
    ! The preceding test rotated the grid into the y direction.
    s1 = 34
    t1 = 8
    call dens2
    u = 0
    v = 0
    splmdis = 34
    tplmdis = 8
    ksigplm = -1
    lagrangian_max_sd = 10
    record = '&NML_PLUME PLUME_GRID_LOCATION=2, PIPE_RADIUS=0.10, PLUME_HEIGHT_ABOVE_BED=2.5, ' // &
         'PLUME_VERTICAL_ANGLE=0., PLUME_HORIZONTAL_ANGLE=0. /'
    read(record,nml=nml_plume)
    inodeplm(1) = plume_grid_location
    plumes(1)%radius = pipe_radius(1)
    plumes(1)%height_above_bed = plume_height_above_bed
    plumes(1)%vertical_angle = plume_vertical_angle(1)
    plumes(1)%horizontal_angle = plume_horizontal_angle(1)
    call check_pipe_source(plumes(1))
    qplmdis = real(pi*0.1_dp**2*1.2_dp,sp)
    call run_case
    if (flxplm(3,28) <= 0 .or. flxplm(2,28) >= 0) error stop 'horizontal pipe failed'
    reference = flxplm
    qplmdis = qplmdis*0.5_sp
    call run_case
    ! For this neutral jet in still water, the same path carries half the flow.
    if (abs(flxplm(3,28)-0.5_sp*reference(3,28)) > 1.e-5_sp*abs(reference(3,28))) &
         error stop 'horizontal pipe ignored Q change'
    ! Same direction at the equivalent sigma centre.
    plumes(1)%height_above_bed = -1
    ksigplm(1) = 28
    call check_pipe_source(plumes(1))
    call run_case
    if (flxplm(3,28) <= 0) error stop 'angle at sigma layer'
    plumes(1)%height_above_bed = 2.5_sp
    ksigplm(1) = -1
    plumes(1)%horizontal_angle = 180
    call run_case
    if (flxplm(1,28) <= 0) error stop 'negative v'
    d = 60
    call run_case
    if (flxplm(1,29) <= 0) error stop 'fixed height at changed depth'
    d = 30

    ! Restore x orientation. A 3:4 jet travels about 1.2 m horizontally
    ! and 1.6 m vertically before reaching the 2 m path limit.
    vx = vy
    vy = 0
    lon = lat
    lat = 0
    plumes(1)%vertical_angle = atan2(4._dp,3._dp)/deg2rad
    plumes(1)%horizontal_angle = 90
    qplmdis = real(pi*0.1_dp**2,sp)
    call run_case
    if (flxplm(3,26) <= 0) error stop 'tilted pipe failed'
    plumes(1)%vertical_angle = -plumes(1)%vertical_angle
    call run_case
    if (flxplm(3,30) <= 0) error stop 'downward pipe failed'
    plumes(1)%height_above_bed = 1.5_sp
    call run_case
    ! The lower edge now touches at x=0.963 m, before the node switch
    ! at 1 m. Waiting for centreline contact would release at node 3.
    if (flxplm(2,30) <= 0 .or. any(flxplm(3,:) /= 0)) error stop 'late bed intersection'
    call bed_cases(qplmdis(1))
    qplmdis = 0
    call run_case
    if (any(flxplm /= 0)) error stop 'zero Q left pipe active'

    ! Inclined bed-relative and vertical sigma sources coexist.
    plumes(1)%height_above_bed = 2.5_sp  ! keep this routing check clear of the bed
    numplm_gl = 2
    inodeplm = [2,1]
    ksigplm = [-1,10]
    qplmdis = [real(pi*0.1_dp**2,sp),0.02_sp]
    splmdis = [32._sp,33._sp]
    tplmdis = [11._sp,9._sp]
    call run_case
    if (maxval(flxplm(1,:)) <= 0 .or. maxval(flxplm(3,:)) <= 0) error stop 'mixed pipe modes'
    ! Equal speeds, different pipe areas. With a ten-diameter limit the
    ! two neutral vertical jets must travel 2 m and 4 m respectively.
    record = '&NML_PLUME PLUME_GRID_LOCATION=3, PIPE_RADIUS=0.20 /'
    read(record,nml=nml_plume)
    plumes(2)%radius = pipe_radius(1)
    inodeplm = [1,plume_grid_location]
    plumes%height_above_bed = 6.5_sp
    plumes%vertical_angle = 90
    plumes%horizontal_angle = 0
    ksigplm = -1
    splmdis = 34
    tplmdis = 8
    q = real(pi*1.2_dp*[0.1_dp,0.2_dp]**2,sp)
    qplmdis = q
    call run_case
    if (maxloc(flxplm(1,:),1) /= 22 .or. maxloc(flxplm(3,:),1) /= 20) error stop 'pipe diameter limit'
    if (abs(sum(flxplm(1,:))-q(1)) > 1.e-6_sp .or. abs(sum(flxplm(3,:))-q(2)) > 1.e-6_sp) &
         error stop 'individual pipe flow'
    if (msr) print *, 'pipe flows (m3/s)',sum(flxplm(1,:)),sum(flxplm(3,:))
    if (msr) print *, 'pipe angles, flow, height and radius tests passed'
  end subroutine pipe_cases

# if defined (MULTIPROCESSOR)
  ! Compare every local cell, including stale copies, with a serial oracle.
  ! Each rank has two unique owners, a shared node on its right and a halo
  ! on its left. No rank sees the full chain. Sources lie on different ranks.
  subroutine partition_test
    integer, parameter :: levels(8) = [3,12,30,30,3,30,30,30]
    integer :: p, i, j, step, lo, hi, g, count_local, local_nodes(4)
    real(sp) :: local_weight(4), target
    integer, allocatable :: ids(:)
    real(sp), allocatable :: truth(:,:,:,:)
    real(sp) :: err(3), worst(3)
    mgl = 2*nprocs
    nt = 0
    kb = 31
    kbm1 = kb-1
    numplm_gl = 2
    sea_water_density_function = sw_dens2
    call single_pipes
    plumes(2)%radius = 0.12_sp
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
       if (step >= size(levels)-1) plume_model = 'lagrangian'
       if (step == size(levels)) then
          plumes(1)%height_above_bed = 3.5_sp
          plumes(1)%vertical_angle = atan(0.2_dp)/deg2rad
          plumes(1)%horizontal_angle = 90
       end if
       ksigplm = levels(step)
       call run_case
       truth(:,:,1,step) = flxplm(1:m,1:kbm1)
       truth(:,:,2,step) = tplm(1:m,1:kbm1)
       truth(:,:,3,step) = splm(1:m,1:kbm1)
    end do
    if (any(truth(:,1,1,3) <= 0)) error stop 'test plume did not span the chain'
    plume_model = 'MTT'
    plumes(1)%height_above_bed = -1
    plumes(1)%vertical_angle = 90
    plumes(1)%horizontal_angle = 0
    deallocate(u,v,ntve,nbve,z,vx,vy,lon,lat)
    deallocate(t1,s1,rho1,art1,grav_n,d,zz,dzz,nbsn,ntsn,flxplm,tplm,splm)
    deallocate(mxplm,myplm,qinplm,art)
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
    ! Only one rank probes each footprint. No collective is permitted.
    ! On rank 1 node 3 is internal but belongs to rank 2. On rank 2
    ! node 2 is a halo. Neither copy has a usable control-volume area.
    if (myid == 1) then
       target = art1(1)+0.5_sp*art1(2)
       call local_intake_weights(1,target,local_nodes,local_weight,count_local)
       if (count_local /= 2) error stop 'missed local intake ring'
       if (any(local_nodes(1:2) /= [1,2])) error stop 'local intake order'
       if (abs(sum(local_weight(1:2))-1._sp) > 4*epsilon(1._sp)) error stop 'local intake weights'
       call local_intake_weights(1,art1(1)+2*art1(2),local_nodes,local_weight,count_local)
       if (count_local /= 0) error stop 'shared copy used as owner'
       call local_intake_weights(1,target,local_nodes,local_weight,count_local)
       if (count_local /= 2) error stop 'failed halo probe damaged local cache'
    else if (myid == 2) then
       call local_intake_weights(3,2*art1(1),local_nodes,local_weight,count_local)
       if (count_local /= 0) error stop 'halo used as owner'
    end if
    err = 0.0_sp
    do step = 1,size(levels)
       if (step >= size(levels)-1) plume_model = 'lagrangian'
       if (step == size(levels)) then
          plumes(1)%height_above_bed = 3.5_sp
          plumes(1)%vertical_angle = atan(0.2_dp)/deg2rad
          plumes(1)%horizontal_angle = 90
       end if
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
    call lagrangian_grid(ids)
    call setup_plume_grid
    call plume_calculate_init
  end subroutine chain_grid
# endif

  subroutine run_case
    real(sp) :: input_q(numplm_gl)
    input_q = qplmdis(1:numplm_gl)
    call update_plumes_calculated
    if (.not.all(ieee_is_finite(flxplm))) error stop 'non-finite flow'
    if (.not.all(ieee_is_finite(splm))) error stop 'non-finite salinity'
    if (.not.all(ieee_is_finite(tplm))) error stop 'non-finite temperature'
    call balance(flxplm,input_q)
    call balance(flxplm*splm,input_q*splmdis(1:numplm_gl))
    call balance(flxplm*tplm,input_q*tplmdis(1:numplm_gl))
  end subroutine run_case

  subroutine balance(field,input)
    real(sp), intent(in) :: field(0:,:),input(:)
    real(dp) :: residual, scale
    residual = sum(real(field,dp))-sum(real(input(1:numplm_gl),dp))
    scale = sum(abs(real(field,dp)))
    if (abs(residual) > 32*epsilon(1.0_sp)*scale) error stop 'flux budget failed'
  end subroutine balance
end program plume_regression
