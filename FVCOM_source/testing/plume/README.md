# Calculated plume regression

Use a clean hydrostatic build with the site's usual compiler, MPI, NetCDF,
METIS and Julian settings. In `FVCOM_source` run

```sh
make ENABLE_PLUME_CALCULATED=ON check-plume
mpirun -n 2 ./plume_regression
```

The second command is for MPI builds. The test supplies its own grid and
forcing and uses the FVCOM equations of state, plume routines and MPI maps.
It does not run a complete hydrodynamic time step. The two-rank test gives
the discharge node to the second rank and returns all nodes to both ranks.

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
