# lisfR 1.0.1

## Bug fix: `raster_to_nc()` coordinate rounding

* The cell size was rounded to 2 decimals and the `lon`/`lat` variables were then
  built by repeated addition, so errors accumulated across the grid. For the SMAP
  9 km grid (3856 columns, step 0.093361 deg) the last longitude was off by about
  13 deg; for the 36 km grid (964 columns) by about 3.3 deg; a 0.125 deg grid was
  written as 0.13. Readers of the coordinate variables (`terra::rast()`, Panoply,
  other software) saw a wrong extent. `nc_to_raster(nc_type = "own")` was not
  affected because it takes the extent from the `MIN_/MAX_` global attributes.
* Now the exact cell size is used, cell centres come from `terra::xFromCol()` /
  `yFromRow()` (or `extent + (i - 0.5) * res` when `x_res`/`y_res` are given), and
  `x_res` / `y_res` can be given independently.
* Precision: `lon`/`lat` are kept to 8 decimals (was 4); `MIN_/MAX_LON/LAT`
  attributes to 8 decimals (was 3); `DX`/`DY` are the exact step (was rounded).
  Grids with exact steps (0.04, 0.25, 0.40 deg ...) are unchanged.
* **Files written by earlier versions with a non-round cell size should be
  regenerated.** Use `setup/audit_nc_outputs.R` to find them.

## Other changes

* `nc_to_raster()`: new `nc_type = "smap_smp"` (SMAP SPL3SMP 36 km) and
  `"smap_smp_e"` (SPL3SMP_E 9 km). HDF5 read with `hdf5r`; WGS84 output with the
  file's own rows/columns, nearest neighbour; layers `sm_am`, `sm_pm`, `sm_com`;
  QC on by default, new argument `qc = FALSE` to mask only the fill value.
  EASE-Grid 2.0 corners are cell edges, exact cell sizes 36032.22 m / 9008.055 m.
* `nc_to_raster()`: new `nc_type = "smops"` (SMOPS 1 km binary).
* `nc_to_raster()`: `nldas3_forcing` and `lis`/`EnKF` handle variables with a
  length-1 third dimension (read as 2D).
* `DESCRIPTION`: `dplyr` added to Imports; `hdf5r` added to Suggests.
* Non-ASCII characters removed from `R/nc_to_raster.R`.
* New tests: `test-smap_reader.R`, and `tests/testthat/test-raster_to_nc.R` (real SMAP grids) with a frozen
  copy of the old function in `helper-raster_to_nc_old.R`.
