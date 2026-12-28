! Replay one plume in a frozen FVCOM snapshot. fvtools supplies the local
! submesh, one velocity average per node, and the instantaneous forcing.
program plume_replay
  use mod_plume
  use mod_plume_grid
  use eqs_of_state, only: dens2g, fofonoff_millard, jacket_mcdougall
  use iso_fortran_env, only: output_unit
  implicit none
  real(sp) :: up, down, spacing, radius
  integer :: j, k, max_neighbours, version, ports
  real(sp), allocatable :: pressure(:)
  real(dp) :: old_vector(3)
  character(len=32) :: arg
# if defined (SPHERICAL)
  character(*), parameter :: grid_kind='spherical'
# else
  character(*), parameter :: grid_kind='cartesian'
# endif
  call get_command_argument(1,arg)
  if (arg=='--grid') then
     print '(a)',grid_kind
     stop
  end if
  par=.false.
  msr=.true.
  serial=.true.
  myid=1
  nprocs=1
  ipt=output_unit
  dbg_lvl=0
  numplm_gl=1
  numplm=1
  read(*,*) version,arg,m,kbm1,max_neighbours,plume_model,sea_water_density_function
  if ((version/=1 .and. version/=2) .or. arg/=grid_kind) error stop 'Incompatible replay format or grid'
  if (m<1 .or. kbm1<1 .or. max_neighbours<0) error stop 'Invalid replay dimensions'
  mgl=m
  mt=m
  kb=kbm1+1
  nt=m
  allocate(plumes(1),inodeplm(1),ksigplm(1),qplmdis(1),splmdis(1),tplmdis(1))
  if (version==2) then
     read(*,*) inodeplm,ksigplm,plumes(1)%radius,plumes(1)%height_above_bed, &
          plumes(1)%vertical_angle,plumes(1)%horizontal_angle
  else
     ! Protocol 1 had no direction fields. Accept only ordinary sigma releases.
     read(*,*) inodeplm,ksigplm,plumes(1)%radius,plumes(1)%height_above_bed,old_vector
     if (plumes(1)%height_above_bed>0 .or. any(old_vector/=0)) error stop 'Use replay v2 with Q, elevation and bearing'
     plumes(1)%height_above_bed=-1
  end if
  read(*,*) qplmdis,tplmdis,splmdis,lagrangian_max_sd
  read(*,*) ports,up,down,spacing,radius
  if (ports/=0) then
     plumes(1)%port_count(1)=nint(up+down)
     plumes(1)%port_spacing=spacing
     plumes(1)%port_radius(1)=radius
  end if
  plumes(1)%name='replay'
  call check_pipe_source(plumes(1))
  allocate(s1(0:m,kb),t1(0:m,kb),rho1(0:m,kb),grav_n(0:m),art1(0:m),d(0:m))
  allocate(zz(0:m,kb),z(0:m,kb),dzz(0:m,kb),pressure(m))
  allocate(vx(0:m),vy(0:m),nbsn(m,max(1,max_neighbours)),ntsn(0:m))
  allocate(ntve(0:m),nbve(m,1),u(0:m,kb),v(0:m,kb))
  t1=0
  s1=0
  ntve=1
  do j=1,m
     nbve(j,1)=j
     read(*,*) vx(j),vy(j),d(j),art1(j),grav_n(j),ntsn(j)
     if (ntsn(j)<0 .or. ntsn(j)>max_neighbours) error stop 'Invalid node degree'
     if (ntsn(j)>0) read(*,*) nbsn(j,1:ntsn(j))
     read(*,*) z(j,:)
     read(*,*) zz(j,1:kbm1)
     read(*,*) t1(j,1:kbm1)
     read(*,*) s1(j,1:kbm1)
     read(*,*) u(j,1:kbm1)
     read(*,*) v(j,1:kbm1)
     dzz(j,1:kbm1-1)=zz(j,1:kbm1-1)-zz(j,2:kbm1)
  end do
# if defined (SPHERICAL)
  allocate(lon(0:m),lat(0:m))
  lon=vx
  lat=vy
# endif
  do k=1,kbm1
     pressure=-zz(1:m,k)*d(1:m)*grav_n(1:m)*1.025_sp
     select case(sea_water_density_function)
     case(sw_dens1)
        pressure=pressure*0.1_sp
        call fofonoff_millard(s1(1:m,k),t1(1:m,k),pressure,0._sp,rho1(1:m,k))
     case(sw_dens2)
        call dens2g(s1(1:m,k),t1(1:m,k),rho1(1:m,k))
     case(sw_dens3)
        pressure=pressure*0.01_sp
        call jacket_mcdougall(s1(1:m,k),t1(1:m,k),pressure,rho1(1:m,k))
     case default
        error stop 'Unknown density function'
     end select
  end do
  call setup_plume_grid
  call plume_calculate_init
  call update_plumes_calculated(output_unit)
end program
