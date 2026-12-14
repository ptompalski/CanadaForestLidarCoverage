# targets example

This branch has a `targets` example in `_targets.R`.

The old sequential update runner has been moved to `R/archive/__RUN_UPDATES.R`.
The current update workflow is defined as staged targets:

- online source checks and downloads
- preprocessing
- combined coverage and multitemporal processing
- maps and tables
- Quarto website rendering

Run the full pipeline without setting a date. It checks online source metadata
on each run and reuses up-to-date work from `_targets/`. National processing
writes to stable paths under `layers/ALS_coverage_layer/working/`. When the
features or attributes change, the pipeline automatically writes a dated
snapshot; the main and multitemporal coverage snapshots are independent.
Multiple changes on the same day update that day's snapshot.

The first run after switching to this workflow rebuilds the working layers.
Later runs do not rerun processing merely because the date changes.

The BC provincial ALS status archive and the GeoNB lidar index ZIP are checked
using HTTP headers. The pipeline downloads either ZIP when the cached copy is
missing or its `ETag`, `Last-Modified`, or `Content-Length` changes. BC
preprocessing uses the newest dated status shapefile inside the archive;
sourcing the BC script directly still uses the newest local shapefile by default.

Useful commands:

```r
source("R/config/packages.R")
pipeline_package_issues() # empty when all required R packages can load

targets::tar_manifest()
targets::tar_make()
targets::tar_read(main_release)
targets::tar_read(overlap_release)
targets::tar_outdated()
```

You can also run `source("R/__RUN_TARGETS.R")`. Set `TARGETS_WORKERS` before
sourcing it to override its single-worker default. `COVERAGE_VERSION` can still
be used when sourcing a processing script directly, but is not a pipeline input.

The pipeline checks the packages listed in `R/config/packages.R` and the Quarto
CLI before starting any targets. `crew` is required only with multiple workers.
After a failure, keep `_targets/` and rerun: completed targets are reused if
their tracked code and inputs are unchanged. Edits to shared setup files such as
`R/config/packages.R` invalidate the stages that track them.

`targets` tracks scripts, inputs, and outputs. A source change may require
reprocessing to discover whether coverage changed. Rewriting an otherwise
identical GeoPackage does not publish a new snapshot or trigger dependent maps.

To clean the local `targets` cache:

```r
targets::tar_destroy()
```
