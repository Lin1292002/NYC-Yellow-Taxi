# Author: Lin Wang
# AI Assistant: Claude
# Last Modified: 12/20/26
# Network allocation and Compare the optimized taxi routes to existing bus lanes in Manhattan

library(sf)
library(sfnetworks) # https://luukvdmeer.github.io/sfnetworks/
library(dplyr)
library(tidyr)
library(purrr)
library(duckdb)
library(ggplot2)
library(patchwork)

options(scipen = 999)

# ---- 0. Config
exclude_zones  <- c("103", "104", "105")                    # taxi zones with no road access
lion_gdb       <- file.path(getwd(), 'data', 'lion', 'lion.gdb')
bus_lane       <- file.path(getwd(), "data", "Bus_Lanes_-_Local_Streets_20261216.csv")
db_file        <- "nyc_taxi_2025.duckdb"              
out_dir        <- file.path(getwd(), 'data', "output")
net_file       <- file.path(out_dir, "network.gpkg")        # delete to rebuild the network
vd_threshold   <- 0.85                                      # quantile threshold of street volume density. Use to identify high-volume segment. 0.85 -> top 15% of used segments
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Fontsize and labels
fontsize <- theme(
  text = element_text(size = 14),
  plot.title = element_text(size = 26),
  legend.title = element_text(size = 16),
  legend.text = element_text(size = 14),
  legend.key.height = unit(1, "cm"),
  legend.key.width = unit(0.6, "cm")
)

# ---- 1. Data
# Taxi data
# Connect to a persistent DuckDB file
con <- dbConnect(duckdb(), db_file)

z <- dbGetQuery(con, "
  SELECT zone_id, zone_name, borough, ST_AsWKB(geom) AS geometry
  FROM taxi_zones") |>
  mutate(geometry = st_as_sfc(structure(geometry, class = "WKB"), crs = 2263)) |>
  st_as_sf(sf_column_name = "geometry") |>
  st_cast("MULTIPOLYGON") |>
  mutate(cent   = st_centroid(geometry),
         cent_x = st_coordinates(cent)[, "X"],
         cent_y = st_coordinates(cent)[, "Y"]) |>
  filter(!zone_id %in% exclude_zones)

# OD matrix. Pickup and dropoff in Manhattan only; inter-zonal trips (all-hours)
od <-  dbGetQuery(con, "
  SELECT
    pu_zone,
    do_zone,
    COUNT(*) AS trips
  FROM trips
  WHERE pu_zone IN (SELECT zone_id FROM taxi_zones WHERE borough = 'Manhattan')
    AND do_zone IN (SELECT zone_id FROM taxi_zones WHERE borough = 'Manhattan')
    AND pu_zone <> do_zone          -- exclude intra-zonal trips
  GROUP BY pu_zone, do_zone
  ORDER BY trips DESC")|>
  filter(!pu_zone %in% exclude_zones, !do_zone %in% exclude_zones)

dbDisconnect(con, shutdown = TRUE)

# ---- 2. Street network (citywide, built once)
# Build the network only if the saved file doesn't exist
if (!file.exists(net_file)) {
  # LION has curved segments: have GDAL convert them to plain lines while copying the layer
  lion_tmp <- file.path(out_dir, "lion_linear.gpkg")
  gdal_utils("vectortranslate", lion_gdb, lion_tmp,
             options = c("-overwrite", "-nlt", "CONVERT_TO_LINEAR", "-nln", "lion", "lion"))
  lion <- st_read(lion_tmp, layer = "lion", quiet = TRUE)
  unlink(lion_tmp)
  nodes <- st_read(lion_gdb, layer = "node", quiet = TRUE) |>
    st_zm() |>
    mutate(NODEID = as.character(NODEID)) |>
    select(NODEID)
  
  # Drivable roadbed segments (T two-way, W one-way with, A one-way against)
  # Street = street name; LBoro/RBoro = borough on each side (1 = Manhattan)
  seg <- lion |>
    filter(FeatureTyp == "0", RB_Layer %in% c("R", "B"), TrafDir %in% c("T", "W", "A")) |>
    distinct(SegmentID, .keep_all = TRUE) |>
    st_zm() |> st_cast("LINESTRING") |>
    transmute(SegmentID, TrafDir, Street, LBoro, RBoro,
              from = as.character(as.integer(NodeIDFrom)),
              to = as.character(as.integer(NodeIDTo)))
  
  # Directed edges: W as is, A reversed, T both ways
  edges <- bind_rows(
    filter(seg, TrafDir %in% c("W", "T")),
    seg |> filter(TrafDir %in% c("A", "T")) |> mutate(.f = to, to = from, from = .f) |> select(-.f)
  )
  
  # Keep the largest strongly connected core so every node can reach every other
  memb <- igraph::components(
    igraph::graph_from_data_frame(st_drop_geometry(edges)[, c("from", "to")]),
    mode = "strong")$membership
  core <- names(memb)[memb == as.integer(names(which.max(table(memb))))]
  edges <- filter(edges, from %in% core, to %in% core)
  edges$weight  <- as.numeric(units::set_units(st_length(edges), "ft"))   # route by length
  edges$edge_id <- seq_len(nrow(edges))
  
  st_write(filter(nodes, NODEID %in% core), net_file, layer = "nodes",
           delete_dsn = TRUE, quiet = TRUE)
  st_write(edges, net_file, layer = "edges", quiet = TRUE)
}

net <- sfnetwork(st_read(net_file, layer = "nodes", quiet = TRUE),
                 st_read(net_file, layer = "edges", quiet = TRUE),
                 directed = TRUE, node_key = "NODEID", force = TRUE)

V <- st_as_sf(net, "nodes")
E <- st_as_sf(net, "edges")

# ---- 3. Route each pair once (one origin at a time) 
# Zones: snap a representative point to the nearest node 
zn <- setNames(st_nearest_feature(st_point_on_surface(st_geometry(z)), V), z$zone_id)   # zone id -> network vertex
od <- od |> mutate(o = zn[as.character(pu_zone)], d = zn[as.character(do_zone)])        # assign vertex id to OD

routes <- od |>
  group_split(o) |>
  map(\(x) {
    p <- st_network_paths(net, from = x$o[1], to = x$d, weights = "weight")
    tibble(pu_zone = x$pu_zone, do_zone = x$do_zone, edge_id = p$edge_paths)
  }) |>
  bind_rows() |>
  unnest(edge_id)

# ---- 4. Trips per edge
flow <- od |>
  inner_join(routes, by = c("pu_zone", "do_zone")) |>
  group_by(edge_id) |>
  summarise(flow = sum(trips))
edges_flow <- E |>
  left_join(flow, by = "edge_id") |>
  mutate(flow = coalesce(flow, 0),
         volume_density = flow/weight) # trips/street segment length (ft)

# st_write(edges_flow, file.path(out_dir, "edge_flows.gpkg"), delete_dsn = TRUE, quiet = TRUE)
# st_write(edges_flow, file.path(out_dir, "edge_flows.shp"), delete_dsn = TRUE, quiet = TRUE)

# ---- 5. Trips by SegmentID.
# Each two-way street (TrafDir "T") is stored as two directed edges
seg_flow <- edges_flow |>
  st_drop_geometry() |>
  filter(flow > 0) |>
  group_by(SegmentID) |>
  summarise(flow = sum(flow), weight = first(weight), .groups = "drop") |>
  mutate(volume_density = flow / weight)       # total trips per ft

seg_sf <- edges_flow |>
  distinct(SegmentID, .keep_all = TRUE) |>   # one geometry per segment
  select(SegmentID) |>
  inner_join(seg_flow, by = "SegmentID")      # inner join keeps only flow > 0 segments

# ---- 6. Figures
# Taxi zone centroids 
zm <- z |> filter(borough == "Manhattan")
ggplot(zm) +
  geom_sf(fill = NA, color = "grey1") +
  geom_sf(data = zm$cent, color = "red") +
  theme_void()

fig1 <- ggplot(arrange(seg_sf, flow)) +
  geom_sf(aes(colour = flow, linewidth = flow)) +
  scale_colour_viridis_c(option = "plasma", direction = -1, name = "Trips") +
  scale_linewidth(range = c(0.2, 2), guide = "none") +
  theme_void() + labs(title = "(B)") + fontsize

fig2 <- ggplot(arrange(seg_sf, volume_density)) +
  geom_sf(aes(colour = volume_density, linewidth = volume_density)) +
  scale_colour_viridis_c(option = "plasma", direction = -1, name = "log(Volume Density)") +
  scale_linewidth(range = c(0.2, 1.5), guide = "none") +
  theme_void() + fontsize

top_density <- quantile(seg_sf$volume_density, vd_threshold, na.rm = TRUE)   
fig3 <- ggplot(seg_sf) +
  geom_sf(colour = "grey85", linewidth = 0.15) +
  geom_sf(data = filter(seg_sf, volume_density >= top_density),
          aes(linewidth = volume_density), colour = "red") +
  scale_linewidth(range = c(1, 2.5), guide = "none") +
  theme_void() + fontsize

fig1
fig2
fig3

# ---- 7. Taxi to bus lane comparison
# Uses seg_flow, seg_sf, top_density and fig1 from sections 5 and 6
bus <- read.csv(bus_lane)   # citywide, so routes outside Manhattan can match

# Pad bus lane segment IDs with zeros to match LION (37547 -> "0037547")
bus_ids <- bus |>
  mutate(SegmentID = sprintf("%07d", SegmentID)) |>
  distinct(SegmentID)

# bus = 1 if the segment has a bus lane, else 0
flag_bus <- function(df) mutate(df, bus = as.integer(SegmentID %in% bus_ids$SegmentID))
edges_flow <- flag_bus(edges_flow)
seg_flow   <- flag_bus(seg_flow)
seg_sf     <- flag_bus(seg_sf)

# Flag high-volume segments (top 15% of volume density, all used segments)
seg_flow <- seg_flow |>
  mutate(high_density = as.integer(volume_density >= top_density))

# st_write(seg_sf, file.path("seg_sf/seg_sf.shp"), delete_dsn = TRUE, quiet = TRUE)

# Manhattan copy for the summaries (routes and maps are unchanged)
man_ids <- edges_flow$SegmentID[which(edges_flow$LBoro == 1 | edges_flow$RBoro == 1)]
seg_man <- filter(seg_flow, SegmentID %in% man_ids)

# Match check: Manhattan bus lane IDs found among the used segments
man_bus_ids <- unique(sprintf("%07d", bus$SegmentID[bus$Boro == "MAN"]))
cat("Manhattan bus lane segments:", length(man_bus_ids),
    "| matched to used segments:", sum(man_bus_ids %in% seg_flow$SegmentID), "\n")
unmatched <- setdiff(man_bus_ids, seg_flow$SegmentID)   # inspect a few of these

# 1. Do high-volume segments in Manhattan have bus lanes?
print(seg_man |>
        group_by(high_density) |>
        summarise(segments       = n(),
                  with_bus_lane  = sum(bus),
                  pct_bus_lane   = round(100 * mean(bus), 1),
                  street_miles   = round(sum(weight) / 5280, 1),   # 5280 ft = 1 mile
                  bus_lane_miles = round(sum(weight[bus == 1]) / 5280, 1)))

# 2. Taxi volume on Manhattan segments with and without bus lanes
print(seg_man |>
        group_by(bus) |>
        summarise(segments       = n(),
                  median_flow    = median(flow),
                  median_density = median(volume_density),
                  mean_density   = mean(volume_density)))

# 3. High-volume Manhattan segments without a bus lane, with street names
no_lane_high <- seg_sf |>
  filter(SegmentID %in% man_ids, volume_density >= top_density, bus == 0) |>
  left_join(distinct(st_drop_geometry(edges_flow), SegmentID, Street),
            by = "SegmentID") |>
  arrange(desc(volume_density))

# 4. Maps
# (A) Manhattan bus lanes
bus_sf <- bus |>
  filter(Boro == "MAN") |>
  st_as_sf(wkt = "the_geom", crs = 4326) |>   # text geometry to sf
  st_transform(st_crs(edges_flow))            # match the network's CRS

fig4 <- ggplot() +
  geom_sf(data = seg_sf, colour = "grey85", linewidth = 0.15) +
  geom_sf(data = bus_sf, colour = "blue", linewidth = 0.6) +
  theme_void() + labs(title = "(A)") + fontsize

# (C) High-volume segments, coloured by bus lane status
fig5 <- ggplot() +
  geom_sf(data = seg_sf, colour = "grey85", linewidth = 0.15) +
  geom_sf(data = filter(seg_sf, volume_density >= top_density),
          aes(colour = factor(bus, levels = c(1, 0),
                              labels = c("Bus lane", "No bus lane"))),
          linewidth = 0.8) +
  scale_colour_manual(values = c("Bus lane" = "blue", "No bus lane" = "red"),
                      name = NULL) +
  theme_void() + labs(title = "(C)") + fontsize

# Combined figure; panel (B) is total trips (fig1)
fig6 <- (fig4 + fig1 + fig5) +
  plot_layout(ncol = 3, nrow = 1) &
  theme(plot.title = element_text(hjust = 0.5))
fig6

# ---- 8. Statistical tests
# One row per Manhattan SegmentID with taxi trips
# Caveat: adjacent segments share routes and bus lanes, so observations are not
# independent. Interpret the p-values with caution.

# (a) Two-proportion z-test: share with a bus lane, high-volume vs. other (non-high volume)
# H0: the two proportions are equal
tab <- table(
  group = factor(seg_man$high_density, levels = c(1, 0),
                 labels = c("High-volume", "Other")),
  bus   = factor(seg_man$bus, levels = c(1, 0),
                 labels = c("Bus lane", "No bus lane")))
print(addmargins(tab))                      # counts
print(round(100 * prop.table(tab, 1), 1))   # row percentages

pt <- prop.test(tab[, "Bus lane"], rowSums(tab),
                correct = FALSE, alternative = "two.sided")
est    <- unname(pt$estimate)
z_stat <- sign(est[1] - est[2]) * sqrt(unname(pt$statistic))
print(pt)
cat("z =", round(z_stat, 3), "\n")
cat("Difference (percentage points):", round(100 * (est[1] - est[2]), 1), "\n")

# (b) Mann-Whitney U: volume density, bus lane vs. no bus lane (Manhattan segments)
# H0: the two groups have the same distribution
x <- seg_man$volume_density[seg_man$bus == 1]
y <- seg_man$volume_density[seg_man$bus == 0]

print(seg_man |>
        group_by(bus) |>
        summarise(n      = n(),
                  median = median(volume_density),
                  q1     = quantile(volume_density, 0.25),
                  q3     = quantile(volume_density, 0.75),
                  mean   = mean(volume_density)))
print(wilcox.test(x, y, alternative = "two.sided", exact = FALSE))  # W is the U statistic

# Histogram on a log10 axis; each group is scaled separately
fig7 <- seg_man |>
  mutate(grp = factor(bus, levels = c(1, 0),
                      labels = c("Bus lane", "No bus lane"))) |>
  ggplot(aes(x = volume_density, fill = grp)) +
  geom_histogram(aes(y = after_stat(density)), bins = 40,
                 alpha = 0.5, position = "identity") +
  scale_x_log10() +
  scale_fill_manual(values = c("Bus lane" = "blue", "No bus lane" = "grey50"),
                    name = NULL) +
  labs(x = "Trips per ft (log10 scale)", y = "Density (within group)") +
  theme_classic() + fontsize
fig7
