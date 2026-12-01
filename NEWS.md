# mfdb 7.4-0-999:

## Documentation

* vignettes/import_hydrography_cmems: Rewritten to download data with CopernicusMarine, as RCMEMS is no longer available #80

# mfdb 7.4-0:

## Breaking Changes

* [RPostgres](https://cran.r-project.org/package=RPostgres) & [RSQLite](https://cran.r-project.org/package=RSQLite)
  are now no longer required dependencies.
  Install these separately (or install suggests) if you'd like to access a PostgreSQL database.
