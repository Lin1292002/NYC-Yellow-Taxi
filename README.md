# Overlaps Between High-Volume Yellow Taxi Routes and Bus Lanes in Manhattan

This project identifies where estimated high-volume yellow taxi routes
overlap with existing bus lanes in Manhattan, to support transportation
planning by NYC DOT and the MTA.

## What the code does
- Processes 2025 yellow taxi trip records with DuckDB
- Maps origin-destination patterns as desire lines (weekday and weekend)
- Builds a directed street network from LION and estimates shortest paths
- Flags the top 15% of street segments by volume density (trips per foot)
- Compares segments with and without bus lanes (two-proportion z-test,
  Mann-Whitney U test)

## Data
- [TLC Trip Record Data](https://www.nyc.gov/site/tlc/about/tlc-trip-record-data.page) (2025 yellow taxi)
- [LION](https://www.nyc.gov/content/planning/pages/resources/datasets/lion), version 26D
- [Bus Lanes - Local Streets](https://data.cityofnewyork.us/Transportation/Bus-Lanes-Local-Streets/ycrg-ses3), updated April 6, 2026

## Requirements
R with: duckdb, DBI, dplyr, tidyr, purrr, sf, stplanr, sfnetworks,
ggplot2, patchwork

## How to run
1. Download the LION lane data into `[data folder]`.
2. Run `data.R`, then `eda.R` and `network_allocation`.

## Limitations
Routes are estimated shortest paths, not observed GPS routes. Bus lane
usage and travel time savings were not measured.

## AI Assistant: 
- Claude (Anthropic)
