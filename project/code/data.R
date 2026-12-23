# Author: Lin Wang
# AI Assistant: Claude
# Last Modified: 12/19/26
# Download NYC Yellow Taxi 2025 data; aggregate total pickups & dropoffs per taxi zone per 15-minute interval.

# install.packages(c("duckdb", "DBI"))

# library
library(duckdb)
library(DBI)

# ---- 1. Connect to a persistent DuckDB file
con <- dbConnect(duckdb(), "nyc_taxi_2025.duckdb")
dbExecute(con, "INSTALL httpfs;")
dbExecute(con, "INSTALL spatial;")

dbExecute(con, "LOAD httpfs;")
dbExecute(con, "LOAD spatial;")

# ---- 2. Taxi zones (shapefile)
zone_zip <- "https://d37ci6vzurychx.cloudfront.net/misc/taxi_zones.zip"
if (!file.exists("taxi_zones.zip")) {
  download.file(zone_zip, "taxi_zones.zip", mode = "wb")
}
unzip("taxi_zones.zip", exdir = "taxi_zones_shp")
shp_path <- list.files("taxi_zones_shp", pattern = "\\.shp$",
                       full.names = TRUE, recursive = TRUE)[1]

# Load into DuckDB (geometry is in EPSG:2263, US feet).
# Each row is one zone ID and one polygon.
# zone_id is VARCHAR so it joins directly to trips.pu_zone / trips.do_zone.
dbExecute(con, sprintf("
  CREATE OR REPLACE TABLE taxi_zones AS
  SELECT
    OBJECTID,
    LocationID::VARCHAR AS zone_id,
    zone                AS zone_name,
    borough,
    geom
  FROM ST_Read('%s')
", shp_path))

# ---- 3. Load only the columns we need into a local table (one-time)
base_url  <- "https://d37ci6vzurychx.cloudfront.net/trip-data"
urls      <- sprintf("%s/yellow_tripdata_%s.parquet", base_url, sprintf("2025-%02d", 1:12))
file_list <- paste0("'", urls, "'", collapse = ", ")

# Note: LocationID 264 = "Unknown"; LocationID 265 = "Outside of NYC".
# Trips with either end in 264/265 are removed.
# Trips with 1 <= duration <= 180 min are kept to exclude invalid trips.
# Trips in ALL boroughs are kept (airports and outer boroughs included).
dbExecute(con, sprintf("
  CREATE OR REPLACE TABLE trips AS
  SELECT
    tpep_pickup_datetime  AS pickup_ts,
    tpep_dropoff_datetime AS dropoff_ts,
    PULocationID::VARCHAR AS pu_zone,
    DOLocationID::VARCHAR AS do_zone,
    date_diff('second', tpep_pickup_datetime, tpep_dropoff_datetime) / 60.0 AS trip_duration_min
  FROM read_parquet([%s], union_by_name = true)
  WHERE tpep_pickup_datetime IS NOT NULL
    AND tpep_dropoff_datetime IS NOT NULL
    AND PULocationID IS NOT NULL
    AND DOLocationID IS NOT NULL
    AND PULocationID NOT IN (264, 265)
    AND DOLocationID NOT IN (264, 265)
    AND tpep_pickup_datetime >= TIMESTAMP '2025-01-01'
    AND tpep_pickup_datetime <  TIMESTAMP '2026-01-01'
    AND date_diff('second', tpep_pickup_datetime, tpep_dropoff_datetime) / 60.0 BETWEEN 1 AND 180
", file_list))

print(dbGetQuery(con, "SELECT COUNT(*) AS trips_loaded FROM trips"))

# --- 4. Aggregate pickup and dropoff in selected 1-hour intervals
dbExecute(con, "
  CREATE OR REPLACE TABLE od_hourly AS
  SELECT pu_zone, do_zone,
         CASE WHEN isodow(pickup_ts) <= 5 THEN 'weekday' ELSE 'weekend' END AS day_type,
         hour(pickup_ts) AS hr,
         COUNT(*) AS trips,
  FROM trips
  GROUP BY ALL")

# ---- 5. Export 
# Trips table
dbExecute(con, "
  COPY (
    SELECT *
    FROM trips
  ) TO 'trips.parquet' (FORMAT PARQUET)")

# OD_hourly table
dbExecute(con, "
  COPY (
    SELECT *
    FROM od_hourly
  ) TO 'od_hourly.parquet' (FORMAT PARQUET)")

# Taxi zones table
dbExecute(con, "
  COPY (
    SELECT zone_id, zone_name, borough
    FROM taxi_zones
    WHERE zone_id NOT IN ('264', '265')
    ORDER BY zone_id::INTEGER
  ) TO 'taxi_zones.parquet' (FORMAT PARQUET)")


# ---- 8. Preview in R + sanity checks
dbGetQuery(con, "SHOW TABLES")
dbGetQuery(con, "SELECT* FROM taxi_zones LIMIT 5")
dbGetQuery(con, "SELECT* FROM trips LIMIT 5")
dbGetQuery(con, "SELECT* FROM od_hourly LIMIT 5")
# dbGetQuery(con, "SELECT* FROM time_windows LIMIT 5")

# Count records
dbGetQuery(con, "SELECT COUNT(*) FROM taxi_zones")
dbGetQuery(con, "SELECT COUNT(*) FROM trips")
dbGetQuery(con, "SELECT COUNT(*) FROM od_hourly") 

# Check total trips in trips and od_hourly tables match
dbGetQuery(con, "SELECT (SELECT SUM(trips) FROM od_hourly) AS od_total,
                        (SELECT COUNT(*) FROM trips) AS trips_total")

dbDisconnect(con, shutdown = TRUE)
