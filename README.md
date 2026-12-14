# ALS data coverage in Canadian forests

This repository is used to track the current status of airborne laser scanning (ALS) data coverage across Canada's forested landscapes.

The maps and summaries focus on ALS data that are relevant to forestry. ALS acquisitions outside Canada's forested ecozones, for example in urban areas, or data acquired for research projects are generally not included.

The most recent maps, tables, update log, and data source notes are available on the project website:

<https://ptompalski.github.io/CanadaForestLidarCoverage/>

## Most recent coverage map

![Most recent ALS coverage map](img/map1_ALS_coverage.png)

## Notes

This repository accompanies White et al. (2025), *Enhanced forest inventories in Canada: implementation, status, and research needs*. It is intended to keep the maps and statistics presented in the paper up to date.

Information about the source data and ALS data availability by jurisdiction is provided on the website.

The multitemporal build uses `layers/source_layers/ON/FMU_RomeoMaletteForest_EPSG3978.zip` as a local source input. The supplied forest management unit boundary is a proxy for the 2007 Hearst ALS footprint, not a flight boundary.
