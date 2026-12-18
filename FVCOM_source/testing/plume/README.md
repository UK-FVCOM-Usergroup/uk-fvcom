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

## Distributed calculation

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

## Interpretation

The vertical solver retains the original MTT entrainment coefficient (0.07)
and pipe convention (initial square root of momentum flux equal to flow
divided by radius). Each step spans adjacent layer centres. The plume releases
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
