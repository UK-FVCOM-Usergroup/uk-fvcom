# Calculated plume regression

Use a clean hydrostatic build with the site's usual compiler, MPI, NetCDF,
METIS and Julian settings. In `FVCOM_source` run

```sh
make ENABLE_PLUME_CALCULATED=ON check-plume
mpirun -n 2 ./plume_regression
mpirun -n 4 ./plume_regression
```

The last two commands require an MPI build. The test supplies its own grid and
forcing and uses the FVCOM equations of state, plume routines and MPI maps.
It does not run a complete hydrodynamic time step. The two-rank test gives
the second rank ownership of the shared discharge node.
With three or more ranks, a separate test compares each local result with a
serial reference. Two sources spread across a chain of subdomains. The test
changes the release layer to grow, reuse and shrink the active footprint.
It deliberately corrupts non-owner inputs and checks all copies on return.
Only the master has source forcing arrays of nonzero length.

The reference case has 30 layers of 1 m, water at 8 °C and salinity 34,
and a bottom discharge at 8 °C and salinity 32 through a pipe of radius
0.1 m at 0.05 m³/s. A surface release is 29 m above the source centre.
Changing the atmospheric pressure field must leave all plume fluxes unchanged.
A second case with salinity decreasing by 0.5 per metre and source salinity
33.9 must stop inside the water column.

The test checks the signed sums of volume, temperature transport and salt
transport against the external source inputs. It also covers unequal cell
areas, repeated neighbours, a footprint larger than the grid, zero discharge,
overlapping plumes, source order and diffuser jets with and without coalescence.

A single port must give the same volume fluxes as a pipe of equal radius.
Four neutral jets spaced 0.19 m apart merge after five of ten substeps in
the first metre. Their combined entrainment must equal that of three
individual jets over that metre and two over the next. With wide spacing
all four jets remain separate.

## CMake on Ubuntu or Debian (including WSL)

The `plume-wsl` preset uses GNU Fortran, Open MPI, Ninja, NetCDF Fortran
and the local Julian and METIS archives. It requires CMake 3.20 or later.
From the repository root, with a normal Linux user account:

```sh
sudo apt update
sudo apt install build-essential gfortran cmake cmake-curses-gui ninja-build patch pkg-config libnetcdf-dev libnetcdff-dev openmpi-bin libopenmpi-dev
cmake --preset plume-wsl
ccmake "$HOME/fvcom-build/plume-wsl"
cmake --build --preset plume-wsl
ctest --preset plume-wsl
```

The build directory is in the Linux home directory. Under WSL the source
directory can remain on the Windows drive. Use the same build directory
for subsequent changes with `ccmake`. Press **c** to configure, repeat
if new options appear, then press **g** to generate. Rerun the build and
test commands after each change. Use a separate build directory for
other checkouts.

* `ENABLE_SPHERICAL` is OFF for projected coordinates in metres. Switch it
  ON for longitude and latitude in degrees.
* `ENABLE_PLUME_CALCULATED` builds both MTT and lagrangian. Select the
  model at run time with `PLUME_MODEL`.
* `ENABLE_MULTIPROCESSOR` enables MPI. The MPI tests use 2 and 4 ranks.
* `CMAKE_BUILD_TYPE` starts at Debug. Select Release for production.

The executables are in `$HOME/fvcom-build/plume-wsl/FVCOM_source/`.
Run `./plume_replay --grid` there to verify the coordinate system.
The main program is named `FVCOM_exe`.

## Distributed MTT calculation

The source owner integrates the vertical profile with `ADVANCE_PLUME`.
Other ranks need only the footprint area and signed volume at each level.
The master broadcasts the forcing table. Two reductions per update combine
the profiles and the transport totals for each source. No plume-specific
array is indexed by global node and layer. As elsewhere in FVCOM,
`NMAP`, `NXMAP` and `NLID_X` must be available at setup.

The highest internal rank in `NMAP` owns a shared node, matching the former
gather order. The owner expands through its local connectivity and sends
requests for non-owned neighbours back to their owners. Each new ring
requires a boundary exchange (except the centre) and a global area sum.
The cache stores only owned nodes and ring areas. Re-run `SETUP_PLUME_GRID`
if the mesh, partition or control-volume areas change.

Only owners accumulate intake and discharge. FVCOM boundary exchanges
synchronize the output fields on shared nodes and halos. MPI summation
order can affect the last digits of scalar concentrations. The vertical
profile of a single source remains sequential. Overhead depends on source
count, boundary size and how often a previously unseen ring is needed.

## MTT interpretation

The solver uses the uniform profile of Morton, Taylor & Turner (1956),
equation (3), with fluxes integrated over the full circular cross-section.
For each jet, Q is the discharge (m^3/s), M = Q*u the kinematic momentum
flux (m^4/s^2), and B = Q*g' the buoyancy flux (m^4/s^3). With radius b,

    M = Q^2/(pi*b^2)       area = Q^2/M
    dQ/dz = 2*0.07*sqrt(pi*M)
    d(M^2)/dz = 2*B*Q
    dB/dz = -N^2*Q

Previously ROOT_MOM = Q/b = sqrt(pi*M), so its fourth power required
a factor pi^2 in the momentum increment. Using M directly avoids that
scaling. Each step spans adjacent layer centres. The plume releases
at the last centre reachable with positive momentum. The model does not
resolve overshoot and fallback to neutral buoyancy between layers.

The same `ADVANCE_PLUME` routine integrates a pipe, equal rising diffuser
jets and the merged plume. When a layer starts with multiple jets, the
routine uses ten substeps for that layer. The model combines their
volume, momentum and buoyancy fluxes when neighbouring radii touch, then
continues from that height. It does not resolve downward jet trajectories.
The horizontal distribution approximates the footprint with rings of
neighbouring control volumes. Review real discharge and stratification
profiles before using the predicted rise heights for operational work.

## Lagrangian plume for water discharges

Build with `ENABLE_PLUME_CALCULATED=ON`. Edit the existing
`&NML_PLUME_CALCULATED` block in the run namelist, for example

```fortran
 PLUME_CALCULATE_ON = .TRUE.,
 PLUME_MODEL = 'lagrangian',
 PLUME_DIFFUSOR_ON = .FALSE.,
 LAGRANGIAN_MAX_SD = 350.,
```

The model name is case-sensitive. The default remains `MTT`.
The selection applies to all calculated sources.
By default a positive discharge starts vertically upward at the specified
sigma layer centre with the flow rate from `plume_flux`. Zero and negative
discharges are inactive. No Python dependency or extra forcing variables
are required.

### Radius per pipe

Specify a positive `PIPE_RADIUS` in metres in each `&NML_PLUME` block in
`PLUME_INFO_FILE`. Both `MTT` and `lagrangian` use the local pipe radius.
The radius and time-dependent discharge set the initial speed. The Lagrangian plume
path limit in metres also scales with the individual diameter.

A legacy `PIPE_RADIUS` in `&NML_PLUME_CALCULATED` applies only to pipes
with an omitted radius. Remove that line when all pipes have a radius
in the source file. Missing radii without a fallback and nonpositive
or nonfinite pipe radii cause an input error. Diffuser ports retain
`PLUME_DIFFUSOR_RADIUS` in the run namelist.

### Pipe angles, discharge and height above the bed

For `lagrangian` with the diffuser disabled, specify a fixed orientation per
pipe in `PLUME_INFO_FILE`. The example represents a horizontal eastward jet,
2.5 m above the bed, with an internal diameter of 0.20 m.

```fortran
&NML_PLUME
 PLUME_NAME = 'pipe1',
 PLUME_FILE = 'plume.nc',
 PLUME_GRID_LOCATION = 1234,
 PIPE_RADIUS = 0.10,
 PLUME_F = 2.5,
 PLUME_VERTICAL_ANGLE = 0.,
 PLUME_HORIZONTAL_ANGLE = 90.,
/
```

* `PLUME_VERTICAL_ANGLE` is elevation in degrees above horizontal,
  ranging from -90 (down) through 0 (horizontal) to +90 (up, default).
* `PLUME_HORIZONTAL_ANGLE` is the direction of travel in degrees clockwise
  from model north. North is 0 (default) or 360, east 90, south 180 and west
  270. Spherical coordinates use east and north. In Cartesian coordinates
  +x and +y define grid east and grid north. Convert true bearings to grid
  bearings before use on a rotated or projected grid.
* Use `PLUME_SIGMA_LAYER` for a layer centre or `PLUME_F` for metres above
  the seabed. A positive height takes precedence. The owner computes
  D(t) - f using the local water column at each update. An active pipe
  requires 0 < f < D(t). A pipe above the surface stops the run.
* Set the volume flow Q0(t) in `plume_flux` (m³/s per pipe). Zero or negative
  values turn off a pipe. FVCOM selects the nearest forcing record. Both
  the trajectory and the external temperature, salt and FABM loads use
  this flow. Specify concentrations in the file. At 0.05 m³/s the example
  has an initial speed of 1.592 m/s. Halving Q0 halves that speed and each
  external load at constant concentration. No ambient velocity is added at
  the nozzle. The pipe area is normal to the jet.

Rebuild all objects after changing PLUMETYPE. Remove PLUME_U, PLUME_V
and PLUME_W from old namelists. To retain a previous direction, use
elevation = atan2(W, hypot(U,V)) and bearing = atan2(U,V), converted
to degrees with the bearing wrapped into [0,360). Use bearing zero for a
vertical pipe. Replace any unit on/off flags with physical discharges
before using old forcing files. Existing sigma sources without angles
remain vertical. MTT and diffuser sources retain their vertical settings.

With `PLUME_DIFFUSOR_ON`, supply an integer `PLUME_DIFFUSOR_UP` of at least
one, zero `PLUME_DIFFUSOR_DOWN`, port radius `PLUME_DIFFUSOR_RADIUS` and
centre spacing `PLUME_DIFFUSOR_DISTANCE` (metres). The ports share Q0
equally and follow one representative trajectory. At contact (2b reaches
the spacing) combine into a single jet preserving total volume, scalar and
momentum flux. This FVCOM approximation omits individual port positions,
horizontal and downward nozzles, and interaction between separate sources.

### Equations and numerical limits

The Lagrangian model uses the Boussinesq approximation for a water jet.
It follows the entrainment approach of Lee and Cheung (1990) with the
shear formulation of Jirka (2004).
The instantaneous trajectory uses a snapshot of the flow. With n identical
ports, total volume flux Q, velocity v (up positive), speed V, local
horizontal current a augmented by zero vertical velocity, and C = T or S,

    e = elevation in radians, a0 = bearing in radians
    v0 = Q0/(n*pi*r0²) * (cos(e)*sin(a0), cos(e)*cos(a0), sin(e))
    b = sqrt(Q/(n*pi*V))
    dx/dt = v                         ds/dt = V
    dQ/dt = E                         d(Q*C)/dt = E*Cambient
    d(Q*v)/dt = E*a + (0,0,Q*g')
    g' = g*(rho_ambient-rho_plume)/rho_ambient

The constant element length/speed ratio cancels when converting the
Lagrangian element balances to volume fluxes. LAGRANGIAN_RATE takes the maximum
of shear and projected-area entrainment, including expansion and curvature.
The shear law uses alpha_j = 0.057 and alpha_Fr = 0.544.
FVCOM evaluates both densities at layer-centre pressure. Time steps limit
travel relative to radius and cell size and volume increase to 5 percent.
Fluxes use explicit integration with trapezoidal position updates. The
model omits bubbles, droplets, dissolution and ambient vertical advection.

The first neutral crossing following reversal of vertical momentum ends the
near field. This is resolved to a cell, and the plume can rise above its
release layer. Other end points are the free surface, bed, speed below
1e-5 m/s, 50000 steps or the path length limit. The latter is measured in
initial pipe or port diameters. A 0.1 m radius and 350 diameters allow 70 m
along the curved trajectory, potentially far less in vertical rise.
Inspect DBG_SBR output on the owning rank for the termination reason,
global node, layer, distance, discharge and velocity. Vary the length limit
before interpreting a release as a physical intrusion.

### First contact with the bed

For the lagrangian model, contact includes the outer edge of the section.
For flow Q, speed U and N equal jets the radius per jet is
`b = sqrt(Q/(N*pi*U))`. The section is perpendicular to the velocity, so
its downward reach is `b*sqrt(u^2+v^2)/U`. Over a flat bed a horizontal
jet stops when its radius reaches its clearance. A vertical jet has a
horizontal section and stops at centreline contact. Merging changes N to
one and triggers another contact check.

FVCOM retains the centreline check and clips the inclined section against
the nodal control volumes in the triangles incident to the current node.
The bed is stepped at the dual faces. A shallower wet neighbour can stop
the jet even when the centre remains over deeper water. The search uses
the owner's local triangle fan, including halo nodes, without adding an
MPI collective inside the integration loop. Very wide sections can touch
a shoal beyond this fan before it is detected. Profile-only replay has no
triangles and compares the lower edge to the current node's depth alone.

An initial contact reports `bottom` without entrainment. When a trial step
first ends in contact, bisection shortens it before committing displacement,
momentum, entrainment and tracer loads. The outlet uses the resulting centre
and direction. There is no centreline displacement to force it down to the
bed. This change does not model shoreline impact or a wall jet.

### FVCOM coupling and checks

The current is the mean of adjacent element U,V values in the local layer.
The owner integrates within a node and layer. At each change MPI shares
the state, including the remaining horizontal offset and physical depth.
This uses one reduction per segment plus any footprint exchanges. Sources
are processed in sequence. A greedy walk chooses a closer adjacent node
using metric offsets or a local spherical approximation. It can stay at
the boundary of the mesh. There is no shoreline reflection or dry-cell
routing. Use persistently wet domains.

The centre cell sets the trajectory's water properties. Each segment
withdraws entrained water over rings around its centre using the final
cross section Q/V. The actual distributed withdrawals determine the
outlet loads. The source plus those loads return through FLXPLM, TPLM,
SPLM and the existing optional tracer path. The horizontal
momentum changes the trajectory only. There is no explicit reaction force
or terminal jet momentum source in the FVCOM velocity equations.
Overlapping intakes and outlets use the existing net-flux interface.
Exact cancellation with a residual scalar load cannot be represented.

The regression checks calm rise, the analytical neutral-jet dilution,
path limit, port merging, reversed and rotated crossflow, a stratified
turn and return, zero flow, volume and scalar budgets, and serial versus
distributed results with nonuniform ambient properties. Before scientific
use, compare measured or reference rise, displacement and dilution and
test vertical and horizontal grid sensitivity in a site case.

### Terminal section for lagrangian

The release centre is the final node plus the remaining horizontal offset.
The outlet is a circular disc normal to the terminal velocity. The radius
is sqrt(Q / (pi max(speed, 1e-5 m/s))). The combined area represents all
jets even if they are still separate when the near field ends. Individual
port positions are unresolved. For a zero velocity the disc is horizontal.
For a nonzero velocity its vertical half-extent is radius times horizontal
speed divided by speed. A vertical plume therefore releases at one physical
elevation, which can correspond to different layer numbers at different nodes.

Each receiving volume is a prism over the nodal control area. Its horizontal
pieces follow the triangle vertex, edge midpoints and centroid used by
CELL_AREA. The vertical bounds are the local sigma interfaces at EL + Z*D.
Spherical coordinates are projected locally into metres. The solver clips
the disc in its own plane against these faces, then integrates circular arcs
and chords. A horizontal disc on an internal sigma interface goes into the
deeper layer. A disc lying along a shared vertical face splits equally.

A surface or bed overshoot is clamped at the terminal node. Only submerged
overlap contributes. WET_DRY builds also exclude dry receiving nodes. If
the entire disc misses the mesh the last wet column receives its vertical
profile. No coastal reflection or rerouting around land is modelled.

Node owners compute local overlaps and normalize by the global wet area.
The MPI search extends the existing connected rings to cover the section.
Each occupied node-layer pair gets the same fraction of the volume, heat,
salt and optional tracer loads. FLXPLM includes the negative intake as well
as the positive release. MTT retains its single release layer and existing
ring weighting. Both models now sum the small scalar load table in double
precision, accounting for the withdrawals stored in the FVCOM flux array.

No additional namelist entries are needed. The regression includes a
two-owner triangular mesh, unequal water depths, a known circular segment,
an inclined section, a coincident face, a shifted free surface, clipping
at both boundaries, an off-grid section and a coupled volume and tracer test.

## Offline sections in fvtools

Run `make ENABLE_PLUME_CALCULATED=ON plume_replay` in FVCOM_source with
the usual site flags and the same grid type and precision as the simulation.
Use a clean build when changing compile options. Run the executable directly
without mpirun. It uses a single serial submesh even in an MPI build.
`plume_replay --grid` reports which coordinates fvtools should send.

The Python caller prepares one wet, ice-free snapshot and one source on stdin.
With protocol 2 the source line contains node, sigma layer, radius, height,
elevation and bearing, in that order. Use -1 for the unused depth selector.
The next line starts with the actual flow in m³/s. Protocol 1 only supports
legacy sigma sources with a zero velocity vector. Convert velocity sources
to protocol 2 before replaying.
The executable calls UPDATE_PLUMES_CALCULATED with an optional output unit.
Normal time steps omit this argument and write no diagnostic stream.
Each POINT contains the local node, layer, incremental x and y offsets (m),
depth (m), single-jet radius (m), total flow (m³/s) and active jet count.
MTT reports reached layer centres. The Lagrangian model reports the nozzle and
each completed step. END records the actual local outlet node, layer and
termination criterion. The Python reader maps nodes back to global IDs.
END describes the trajectory centre only. The replay protocol supplies adjacency
without triangle connectivity, so its diagnostic run uses the central
column for the terminal vertical distribution. Use the full FVCOM mesh
for the spatial release weights.
This interface diagnoses the trajectory. No computed fluxes feed back
into the result files.
