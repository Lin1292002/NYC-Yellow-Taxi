# Author: Lin Wang
# AI Assistant: Claude
# Last Modified: 12/20/26
# EDA: OD matrix, desire lines

# install.packages(c("sf", "stplanr", "patchwork", "ggplot2"))

library(duckdb)
library(dplyr)
library(sf)
library(stplanr)
library(patchwork)
library(ggplot2)

options(scipen = 999)

# ---- 0. Config
n_days <- c(weekday = 261, weekend = 104) # number of days in weekday and weekend

# Fontsize and labels
fontsize <- theme(
  text = element_text(size = 14),
  plot.title = element_text(size = 26),
  legend.title = element_text(size = 16),
  legend.text = element_text(size = 14),
  legend.key.height = unit(1, "cm"),
  legend.key.width = unit(0.6, "cm")
)

# ---- 1. Taxi zones
# Connect to a persistent DuckDB file
con <- dbConnect(duckdb(), "nyc_taxi_2025.duckdb")

z <- dbGetQuery(con, "
  SELECT zone_id, zone_name, borough, ST_AsWKB(geom) AS geometry
  FROM taxi_zones") |>
  mutate(geometry = st_as_sfc(structure(geometry, class = "WKB"), crs = 2263)) |>
  st_as_sf(sf_column_name = "geometry") |>
  st_cast("MULTIPOLYGON") |>
  mutate(cent   = st_centroid(geometry),
         cent_x = st_coordinates(cent)[, "X"],
         cent_y = st_coordinates(cent)[, "Y"])

ggplot(z |> filter(borough =='Manhattan')) +
  geom_sf(fill = NA, color = "grey1") +
  geom_sf_text(aes(label = zone_id), size = 3.5, fontface = "bold") +
  theme_void()

# ---- 2. Trip share by borough and trip duration
# Trip share by borough pair (useful for the report and for choosing desire-line filters)
pairs <- dbGetQuery(con, "
  WITH z AS (
    SELECT zone_id,
           CASE zone_id WHEN '132' THEN 'JFK'
                        WHEN '138' THEN 'LaGuardia'
                        ELSE borough END AS area
    FROM taxi_zones
  )
  SELECT LEAST(pz.area, dz.area) || ' - ' || GREATEST(pz.area, dz.area) AS pair,
         COUNT(*) AS trips
  FROM trips t
  JOIN z pz ON t.pu_zone = pz.zone_id
  JOIN z dz ON t.do_zone = dz.zone_id
  GROUP BY pair
  ORDER BY trips
")
pairs$trips <- as.numeric(pairs$trips)   # COUNT(*) returns integer64

png("fig.png", width = 4200, height = 2600, res = 300)
par(mar = c(13, 5, 4, 1))
bp <- barplot(pairs$trips / 1e6, names.arg = pairs$pair, horiz = FALSE, las = 2,
              col = "steelblue", ylim = c(0, max(pairs$trips) / 1e6 * 1.3),
              ylab = "Trips (millions)",
              main = "2025 Yellow Taxi Trips by Borough and Airport",
              cex.names = 1, cex.lab = 1.1, cex.main = 1.2,
              space = 0.5)
text(bp, pairs$trips / 1e6 + max(pairs$trips) / 1e6 * 0.015,
     labels = format(pairs$trips, big.mark = ",", trim = TRUE, scientific = FALSE),
     srt = 90, adj = c(0, 0.5), cex = 1, xpd = TRUE)
dev.off()

# trip duration in Manhattan
duration <- dbGetQuery(con, "
  SELECT t.trip_duration_min
  FROM trips t
  JOIN taxi_zones pz ON t.pu_zone::INTEGER = pz.zone_id::INTEGER
  JOIN taxi_zones dz ON t.do_zone::INTEGER = dz.zone_id::INTEGER
  WHERE pz.borough = 'Manhattan'
    AND dz.borough = 'Manhattan'")

hist(duration$trip_duration_min, 
     main = "Distribution of Taxi Trip Duration, Manhattan", 
     xlab = "Trip Duration (minutes)", 
     col = "steelblue", 
     xlim = c(0, 60))
summary(duration$trip_duration_min)

### ---- 3. Inter- vs intra-zonal flows
flow_type <- dbGetQuery(con, "
  SELECT
    CASE WHEN t.pu_zone = t.do_zone THEN 'Intra-zonal' ELSE 'Inter-zonal' END AS flow_type,
    COUNT(*) AS trips
  FROM trips t
  JOIN taxi_zones pz ON CAST(t.pu_zone AS VARCHAR) = pz.zone_id
  JOIN taxi_zones dz ON CAST(t.do_zone AS VARCHAR) = dz.zone_id
  WHERE pz.borough = 'Manhattan'
    AND dz.borough = 'Manhattan'
  GROUP BY flow_type
")

flow_type$pct <- round(100 * flow_type$trips / sum(flow_type$trips), 1)
flow_type
# sum(flow_type$trips)
# pairs$trips[pairs$pair == "Manhattan - Manhattan"]

# ---- 4. Origin - destination (OD) matrix
# Define time windows for OD:
# AM rush (7-10)
# Midday (11-14)
# PM rush (16-19)
# Night (21-24)

dbExecute(con, "
  CREATE OR REPLACE TABLE time_windows AS
  SELECT * FROM (
    SELECT hr,
           CASE WHEN hr BETWEEN 7  AND 9  THEN 'AM rush'
                WHEN hr BETWEEN 11 AND 13 THEN 'Midday'
                WHEN hr BETWEEN 16 AND 18 THEN 'PM rush'
                WHEN hr BETWEEN 21 AND 23 THEN 'Night'
           END AS time_window
    FROM range(0, 24) t(hr)
  ) WHERE time_window IS NOT NULL")

# get_od(): returns inter-zonal OD pair counts from od_hourly, summed within each
# time window defined in time_windows.
#   day   : "weekday", "weekend", or "both" (both keeps day_type as a column)
#   scope : "both"   = pickup AND dropoff in Manhattan (default)
#           "either" = pickup OR dropoff in Manhattan
#           "all"    = no borough filter
# The first value of each argument is its default (match.arg() picks it).
get_od <- function(con, day = c("weekday", "weekend", "both"), scope = c("both", "either", "all")) {
  day   <- match.arg(day)
  scope <- match.arg(scope)
  day_filter <- switch(day,
                       weekday = "o.day_type = 'weekday'",
                       weekend = "o.day_type = 'weekend'",
                       both    = "TRUE")
  scope_filter <- switch(scope,
                         both   = "p.borough = 'Manhattan' AND d.borough = 'Manhattan'",
                         either = "(p.borough = 'Manhattan' OR d.borough = 'Manhattan')",
                         all    = "TRUE")
  
  # Sum hourly trips into windows. Drop intra-zonal OD;pickup and dropoff not equal (<>)
  dbGetQuery(con, sprintf("
    SELECT o.pu_zone, o.do_zone, o.day_type, w.time_window, SUM(o.trips) AS trips
    FROM od_hourly o
    JOIN time_windows w USING (hr)
    JOIN taxi_zones p ON o.pu_zone = p.zone_id
    JOIN taxi_zones d ON o.do_zone = d.zone_id
    WHERE %s AND o.pu_zone <> o.do_zone AND %s
    GROUP BY ALL", day_filter, scope_filter))
}

# Weekday and weekend, Manhattan-to-Manhattan
print(n_days)
od_all <- get_od(con, day = "both", scope = "both")

# Weekday, Manhattan-to-Manhattan
od_wd  <- get_od(con, day = "weekday", scope = "both") |> mutate(trips = trips/n_days[1])
od_wd_am <-  od_wd |> filter(time_window == "AM rush") 
od_wd_mid <-  od_wd |> filter(time_window == "Midday") 
od_wd_pm <-  od_wd |> filter(time_window == "PM rush") 
od_wd_night <-  od_wd |> filter(time_window == "Night") 

# Weekend, Manhattan-to-Manhattan
od_we  <- get_od(con, day = "weekend", scope = "both")|> mutate(trips = trips/n_days[2])
od_we_am <-  od_we |> filter(time_window == "AM rush") 
od_we_mid <-  od_we |> filter(time_window == "Midday") 
od_we_pm <-  od_we |> filter(time_window == "PM rush") 
od_we_night <-  od_we |> filter(time_window == "Night") 

dbDisconnect(con, shutdown = TRUE)

### ---- 5. Average trips per day by time window: weekday vs weekend
# 2025 has 261 weekdays and 104 weekend days (holidays not adjusted)
od_summary <- od_all |>
  group_by(day_type, time_window) |>
  summarise(total_trips = sum(trips), .groups = "drop") |>
  mutate(
    avg_per_day = total_trips / n_days[day_type],
    time_window = factor(time_window,
                         levels = c("AM rush", "Midday", "PM rush", "Night"),
                         labels = c("7AM - 10AM", "11AM - 2PM", "4PM - 7PM", "9PM - 12AM")),
    day_type    = factor(day_type, levels = c("weekday", "weekend"),
                         labels = paste0(c("Weekday", "Weekend"), " (", n_days, " days)"))
  )

fig1 <- ggplot(od_summary, aes(x = time_window, y = avg_per_day, fill = day_type)) +
  geom_col(width = 0.7) +
  facet_wrap(~ day_type) +
  labs(
    title = "2025 Yellow Taxi Trips within Manhattan by Time Window",
    x = "Time window",
    y = "Average trips per day"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.title = element_blank()
  ) + fontsize

fig1

### ---- 6. Desire lines
# stplanr: https://docs.ropensci.org/stplanr/articles/stplanr-od.html
# Create desire lines using an OD matrix (long format) and plot
od_plot <- function(od_long, z, color_breaks = NULL, top_n = Inf, min_trips_threshold = 10) {
  # 1. Convert OD to desire lines (endpoints are the zone centroids)
  od_undirected <- od_oneway(od_long)  # sums A->B and B->A into one row per pair
  desire_lines <- od2line(flow = od_undirected, zones = z, zone_code = "zone_id")
  
  # 2. Drop intra-zonal pairs (no line) and weak flows, keep the strongest, draw biggest last
  top_flows <- desire_lines |>
    mutate(trips = as.numeric(trips)) |>
    filter(pu_zone != do_zone, trips >= min_trips_threshold) |>
    slice_max(trips, n = top_n) |>
    arrange(trips)
  
  # 3. Colour and width scales: defaults if no breaks, otherwise the specified breaks
  #    (values above the last break take the top colour/width and are labelled e.g. "800+")
  if (is.null(color_breaks)) {
    top_flows$trips_w <- top_flows$trips
    colour_scale    <- scale_colour_viridis_c(direction = -1, name = "Trips", n.breaks = 6)
    linewidth_scale <- scale_linewidth(range = c(0.45, 1.5), guide = "none")
  } else {
    lims <- range(color_breaks)
    top_flows$trips_w <- scales::oob_squish(top_flows$trips, lims)   # cap width values at the range
    colour_scale <- scale_colour_viridis_c(
      direction = -1, name = "Trips",
      breaks = color_breaks,
      labels = c(
        paste0("< ", min(color_breaks)),
        as.character(color_breaks[-c(1, length(color_breaks))]),
        paste0("≥ ", max(color_breaks))
      ),
      limits = lims,
      oob    = scales::squish
    )
    linewidth_scale <- scale_linewidth(range = c(0.45, 1.5), guide = "none", limits = lims)
  }
  
  # 4. Plot
  ggplot() +
    geom_sf(data = z, fill = "grey95", colour = "grey80", linewidth = 0.2) +
    geom_sf(data = top_flows, aes(colour = trips, linewidth = trips_w), lineend = "round") +
    # geom_sf_text(data = z, aes(label = zone_id), size = 3.5, fontface = "bold", fun.geometry = sf::st_centroid) +  # uncomment to get zone_id labels
    colour_scale +
    linewidth_scale +
    theme_void()
}

# Taxi zones in Manhattan
zm <- z |> filter(borough == "Manhattan")

# Fig 2: weekday vs weekend, all hours (Manhattan-to-Manhattan), not showing OD with average trips < min_trips_threshold (10)
p1_all <- od_plot(od_wd, zm, color_breaks = c(100, 200, 300, 400, 500, 600)) + labs(title = "Weekday") + fontsize
p2_all <- od_plot(od_we, zm, color_breaks = c(100, 200, 300, 400, 500, 600)) + labs(title = "Weekend") + fontsize

fig2 <- (p1_all + p2_all) +
  # plot_annotation(
  #   title = "2025 Average Daily Yellow Taxi OD Trips, Manhattan (All Hours)",
  #   theme = theme(plot.title = element_text(size = 30, hjust = 0.5))
  # ) &
  theme(plot.title = element_text(hjust = 0.5))
fig2

# Fig 3: weekday and weekend by time window, not showing OD with average trips < min_trips_threshold (10)
# common_breaks <- c(50, 100, 150, 200, 250, 300)
common_breaks <- c(20, 70, 120, 170, 220, 270)
# Weekday
p1_wd <- od_plot(od_wd_am,    zm, color_breaks = common_breaks) + labs(title = "7AM - 10AM")
p2_wd <- od_plot(od_wd_mid,   zm, color_breaks = common_breaks) + labs(title = "11AM - 2PM")
p3_wd <- od_plot(od_wd_pm,    zm, color_breaks = common_breaks) + labs(title = "4PM - 7PM")
p4_wd <- od_plot(od_wd_night, zm, color_breaks = common_breaks) + labs(title = "9PM - 12AM")

# Weekend
p1_we <- od_plot(od_we_am,    zm, color_breaks = common_breaks) + labs(title = "7AM - 10AM")
p2_we <- od_plot(od_we_mid,   zm, color_breaks = common_breaks) + labs(title = "11AM - 2PM")
p3_we <- od_plot(od_we_pm,    zm, color_breaks = common_breaks) + labs(title = "4PM - 7PM")
p4_we <- od_plot(od_we_night, zm, color_breaks = common_breaks) + labs(title = "9PM - 12AM")

# Row labels
lab_wd <- ggplot() + annotate("text", x = 0, y = 0, label = "Weekday", size = 5, angle = 90) + theme_void()
lab_we <- ggplot() + annotate("text", x = 0, y = 0, label = "Weekend", size = 5, angle = 90) + theme_void()

fig3 <- (lab_wd + p1_wd + p2_wd + p3_wd + p4_wd +
           lab_we + p1_we + p2_we + p3_we + p4_we) +
  plot_layout(ncol = 5, nrow = 2, widths = c(0.08, 1, 1, 1, 1)) +
  # plot_annotation(
  #   title = "2025 Average Daily Yellow Taxi OD Trips, Manhattan",
  #   theme = theme(plot.title = element_text(hjust = 0.5))
  # ) &
  theme(plot.title = element_text(hjust = 0.5))

fig3

# Export figures
# ggsave("fig2.pdf", plot = fig2, width = 12, height = 8, device = cairo_pdf)
# ggsave("fig3.pdf", plot = fig3, width = 12, height = 8, device = cairo_pdf)
# ggsave("fig2.png", plot = fig2, width = 12, height = 8, dpi = 300)
# ggsave("fig3.png", plot = fig3, width = 12, height = 8, dpi = 300)
