# Changelog

## gapindex v3.1.0 (November 2026)

- Added functions for bootstrapping haul data by @MargaretSiple-NOAA in
  \#72
- Extended functionality to connect to Oracle via DBI as well as RODBC
  in \#73
- Integration of GAP_TAXONOMY tables into the get_data() function in
  \#74
- Added warning message in get_connected() to warn user if their
  password will need to be changed soon.
- Added warning message in get_connected() if the user’s account is
  blocked and some resources on how to get their account unblocked.

## gapindex v3.0.3 (September 19, 2025)

- purge temp tables from recycle bin (#63) by @zoyafuso-NOAA in \#67
- Fix subarea aggregations to pull by @zoyafuso-NOAA in \#70

## gapindex v3.0.2 (November 27, 2024)

- Update DESCRIPTION by @zoyafuso-NOAA to properly account for version
  change in \#66. Still only applies to ModSquad folks.

## gapindex v3.0.1 (November 27, 2024)

- Update calc_biomass_stratum.R by @EmilyMarkowitz-NOAA in \#64
- fixing bug that wasn’t sweeping all missing lengths by @zoyafuso-NOAA
  in \#65
- Only affects those using gapindex to produce age CPUE data inputs for
  ModSquad

## gapindex v3.0.0 (October 30, 2024)

- Modified where species_codes are pulled for production by
  @zoyafuso-NOAA in \#56
- Using R package datatable as engine for table manipulations by
  @zoyafuso-NOAA in \#61
- Argument names have been modified to be more consistent across
  functions.
