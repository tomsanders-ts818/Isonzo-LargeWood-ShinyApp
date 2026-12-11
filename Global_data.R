#################################################################
##          Practical 6 for GEOM184 - Open Source GIS          ##
##                         05/11/2026                          ##
##                     Creating a ShinyApp                     ##
##                          Global.R                           ##
##        code by Diego Panici (d.panici@exeter.ac.uk)         ##
##          adapted by Tom Sanders for the River Isonzo        ##
#################################################################

# Load packages (also loaded here because Shiny runs Global.R before app.R on the server)
library(shiny)
library(leaflet)
library(sf)
library(raster)
library(ggplot2)
library(ggiraph)
library(RColorBrewer)
library(terra)
library(leafem)
library(dbscan)

# G1 Load large wood, river, and bridge data ----
# Load my files from the data folder
lw_points <- st_read("data/LW_Isonzo.shp")
river <- st_read("data/RiverIsonzo_32633.shp")
bridges <- st_read("data/BridgesIsonzo_32633.shp")

#Convert vectors to CRS 4326
lw_points <- st_transform(lw_points, crs = 4326)
river <- st_transform(river, crs = 4326)
bridges <- st_transform(bridges, crs = 4326)

# Colours shared with the report figures
river_col <- "#1E90FF"
noise_col <- "#bdbdbd"

# Load clusters (DBSCAN, eps = 250 m, minPts = 5, from QGIS practical 2)
clusters <- st_read("data/LW_dbscan_250m_min5.shp")

# Task 3: re-project the cluster vector
clusters <- st_transform(clusters, crs = 4326)
# Draw order: noise underneath, then clustered wood as Single, Jam, Blockage (most significant on top)
clusters <- clusters[order(!is.na(clusters$CLUSTER_ID),
                           match(clusters$LW_Type, c("Single", "Jam", "Blockage"))), ]

# Changed: cluster colours as in Figure 2 of the report: the Paired ramp re-ordered in steps of 5
# (or the next prime step that does not divide the number of clusters), so neighbouring clusters contrast
cluster_pal <- function(n) {
  base <- colorRampPalette(brewer.pal(12, "Paired"))(n)
  steps <- c(5, 7, 11, 13, 17, 19, 23)
  k <- steps[n %% steps != 0][1]
  base[(k * (0:(n - 1))) %% n + 1]
}

# Dynamically generate colours based on number of unique clusters
# Changed: noise points (no cluster) excluded from the count and shown in grey
num_clusters <- length(unique(na.omit(clusters$CLUSTER_ID)))
cluster_cols <- cluster_pal(num_clusters)
pal_clusters <- colorFactor(palette = cluster_cols,
                            domain = sort(unique(na.omit(clusters$CLUSTER_ID))),
                            na.color = noise_col)

# Legend swatch showing all cluster colours (one colour per cluster)
cluster_swatch <- paste0("linear-gradient(to right, ", paste(cluster_cols, collapse = ", "), ")")

# Task 5: add upstream large wood and terrain metrics (practical 3) to bridges
bridges_up <- st_read("data/P3_bridges_upstream.gpkg")
bridges$LW_upstream <- bridges_up$LW_upstream[match(bridges$id, bridges_up$id)]
bridges$tree_ratio <- bridges_up$tree_ratio[match(bridges$id, bridges_up$id)]
bridges$mean_slope <- bridges_up$mean_slope[match(bridges$id, bridges_up$id)]

# Risk class stability: % of 810 alternative scorings giving the same class (Table 1 of the report)
stability <- c("Ponte di Piuma" = 83, "Ponte Pedonale" = 42, "Ponte ferroviario sull'Isonzo" = 64,
               "SR56 Ponte VIII Agosto" = 78, "SR117 Ponte sull'Isonzo" = 89,
               "A34 Villesse-Gorizia" = 89, "Via Isonzo" = 81, "SR305" = 67,
               "Cormons-Redipuglia" = 78, "A4 Torino-Trieste" = 71, "Ponte Ferroviario 1" = 93,
               "Ponte Ferroviario 2" = 89, "SS14" = 82, "SP19" = 76)
bridges$Stable <- unname(stability[bridges$Name])

# Risk colours (same on map and plots): High red, Medium orange, Low yellow
risk_cols <- c("High" = "#d7191c", "Medium" = "#fd8d3c", "Low" = "#ffd92f")
pal_risk <- colorFactor(palette = unname(risk_cols), levels = names(risk_cols))

# Bridge symbols: squares coloured by risk (different shape from large wood circles)
bridge_svg <- function(col) {
  svg <- paste0("<svg xmlns='http://www.w3.org/2000/svg' width='18' height='18'>",
                "<rect x='1.5' y='1.5' width='15' height='15' fill='", col,
                "' stroke='black' stroke-width='2'/></svg>")
  paste0("data:image/svg+xml;charset=utf-8,", URLencode(svg, reserved = TRUE))
}

# One square icon per risk level, used to draw High risk bridges on top
bridge_icons <- lapply(risk_cols, function(col) makeIcon(iconUrl = bridge_svg(col),
                                                         iconWidth = 18, iconHeight = 18,
                                                         iconAnchorX = 9, iconAnchorY = 9))

# Bridge pop up text
# Changed: class stability from the sensitivity test added
bridges$popup <- paste("<b>Bridge:</b>", bridges$Name,
                       "<br><b>Risk:</b>", bridges$Risk, paste0("(score ", bridges$Risk_score, ")"),
                       "<br><b>Class stable in:</b>", paste0(bridges$Stable, "% of 810 sensitivity runs"),
                       "<br><b>Blockages recorded:</b>", bridges$Block_n,
                       "<br><b>LW within 1 km upstream:</b>", bridges$Up1000,
                       "<br><b>Jams within 1 km upstream:</b>", bridges$JamUp1000,
                       "<br><b>LW in 2 km upstream zone:</b>", bridges$LW_upstream,
                       "<br><b>Upstream tree cover:</b>", round(bridges$tree_ratio * 100, 1), "%",
                       "<br><b>Upstream mean slope:</b>", round(bridges$mean_slope, 1), "degrees")

# Task 6: load nearest distance lines (large wood to nearest bridge, QGIS practical 2)
nearest_lines <- st_read("data/LW_to_nearest_bridge.shp")
nearest_lines <- st_transform(nearest_lines, crs = 4326)

# Load heatmap (KDE, radius 250 m, clipped to channel and floodplain, QGIS practical 2)
# Changed: pre-projected to web map projection (EPSG:3857, ~10 m) with values below 1 removed,
# so the online server does not run out of memory
heatmap <- rast("data/heatmap_3857.tif")
# Changed: YlOrRd so the highest density is the darkest colour on a light basemap
pal_heatmap <- colorNumeric(palette = "YlOrRd", domain = na.omit(values(heatmap)),
                            na.color = "transparent")

# Task 7: load slope (10 m, from DTM in practical 3)
# Changed: pre-projected to web map projection (EPSG:3857, ~10 m) to reduce memory use online
slope <- rast("data/slope_3857.tif")
# Colour scale capped at 98th percentile so the flat valley floor shows detail
slope_q98 <- quantile(values(slope), 0.98, na.rm = TRUE)
slope <- clamp(slope, upper = slope_q98, values = TRUE)
pal_slope <- colorNumeric(palette = "viridis", domain = c(0, slope_q98),
                          na.color = "transparent")

# Task 9: load large wood catchers (retention structures)
catchers <- st_read("data/LW_retention_structures.shp")
# Catcher midpoints, used as symbols visible at all zoom levels
catchers_pts <- st_centroid(catchers)
catchers <- st_transform(catchers, crs = 4326)
catchers_pts <- st_transform(catchers_pts, crs = 4326)

# Extra layers: river reaches (setting and morphology)
reaches <- st_read("data/Reaches_Isonzo.shp")
reaches <- st_transform(reaches, crs = 4326)
# Clearer label for single-thread reaches in legend and pop ups
reaches$Morph[reaches$Morph == "SingleThr"] <- "Single-thread"
pal_morph <- colorFactor(palette = c("#d95f02", "#1b9e77"), domain = reaches$Morph)

# Extra layers: analysis extent (channel and floodplain used to clip the heatmap)
extent_buffer <- st_read("data/River_buffer_reach_based_v2.shp")
extent_buffer <- st_transform(extent_buffer, crs = 4326)

# Extra layers: 2 km upstream zones of each bridge (practical 3)
upstream_zones <- st_read("data/P3_upstream_zones.gpkg")
upstream_zones <- st_transform(upstream_zones, crs = 4326)
# Draw order: zones of higher risk bridges on top where zones overlap
zone_risk <- bridges$Risk[match(upstream_zones$Name, bridges$Name)]
upstream_zones <- upstream_zones[order(match(zone_risk, c("Low", "Medium", "High"))), ]

# Chainage of catchers (m downstream from upstream end, same as Chain_m for LW and bridges)
river_m <- st_transform(river, crs = 32633)
catchers_pts$Chain_m <- as.numeric(st_line_project(st_geometry(river_m),
                                                   st_geometry(st_transform(catchers_pts, crs = 32633))))

# Report layers built along the river centreline (Figures 2-4) ----
river_line <- st_geometry(river_m)[1]
river_len <- as.numeric(st_length(river_line))
# Section of river between two chainages (m), as a line
reach_line <- function(from_m, to_m) {
  st_cast(st_line_sample(river_line, sample = seq(from_m, to_m, length.out = 60) / river_len),
          "LINESTRING")
}
make_reaches <- function(df) {
  geom <- do.call(c, lapply(seq_len(nrow(df)), function(i) reach_line(df$From_m[i], df$To_m[i])))
  st_transform(st_sf(df, geometry = geom), crs = 4326)
}

# Gi* hot-spot reaches (250 m segments, PA_hotspots_Gi_250m): p < 0.05, and FDR q < 0.05
gi_p_df <- data.frame(From_m = c(2750, 19250, 24750, 26500, 27500, 30250, 33500),
                      To_m   = c(3250, 20000, 25000, 27250, 28250, 30500, 34250))
gi_fdr_df <- data.frame(From_m = c(2750, 26750, 27750, 33500),
                        To_m   = c(3000, 27250, 28250, 34000))
gi_p <- make_reaches(gi_p_df)
gi_fdr <- make_reaches(gi_fdr_df)
gi_p$popup <- paste0("<b>Gi* hot spot (p &lt; 0.05)</b><br>", gi_p$From_m / 1000, "-", gi_p$To_m / 1000, " km")
gi_fdr$popup <- paste0("<b>Gi* hot spot (FDR q &lt; 0.05)</b><br>", gi_fdr$From_m / 1000, "-", gi_fdr$To_m / 1000, " km")

# Clearance stretches: from each catcher downstream to the last Medium/High bridge it protects
last_bridge <- c("Ponte di Piuma", "SR305", "SS14", "SP19")
access_m <- c(64, 133, 259, 543)   # access route from nearest paved road (PA_catcher_access)
clear_df <- data.frame(id = sort(catchers_pts$id))
clear_df$Bridge <- last_bridge[clear_df$id]
clear_df$From_m <- catchers_pts$Chain_m[match(clear_df$id, catchers_pts$id)]
clear_df$To_m <- bridges$Chain_m[match(clear_df$Bridge, bridges$Name)]
# Wood stored in each stretch (same rule as PA_clearance_stretches.R: up to 20 m below the bridge)
clear_df$Clear_LW <- sapply(seq_len(nrow(clear_df)), function(i)
  sum(lw_points$Chain_m > clear_df$From_m[i] & lw_points$Chain_m < clear_df$To_m[i] + 20))
clear_df$Clear_jams <- sapply(seq_len(nrow(clear_df)), function(i)
  sum(lw_points$Chain_m > clear_df$From_m[i] & lw_points$Chain_m < clear_df$To_m[i] + 20 &
        lw_points$LW_Type == "Jam"))
clearance <- make_reaches(clear_df)
clearance$popup <- paste0("<b>Clearance stretch, catcher ", clearance$id, "</b>",
                          "<br><b>Runs to:</b> ", clearance$Bridge,
                          "<br><b>Length:</b> ", round(clearance$To_m - clearance$From_m), " m",
                          "<br><b>Wood to clear:</b> ", clearance$Clear_LW, " pieces (",
                          clearance$Clear_jams, " jams)")

# Catcher pop up text (same on the line and the pin)
# Changed: short wording matching the final report and the digitised access routes (PA_catcher_access)
catcher_protects <- c("Ponte di Piuma (Medium)",
                      "Via Isonzo and SR305 (Medium)",
                      "Ponte Ferroviario 1 & 2 (High), SS14 (Medium)",
                      "SP19 (Medium)")
catcher_why <- c("narrow section in a gap with little wood, just above the Piuma hot spot",
                 "narrow section at the entry to the second urban reach, above Via Isonzo (recorded blockages)",
                 "rare narrow single-thread section above the railway hot spots",
                 "narrow, confined reach above SP19, most wood within 1 km of any bridge")
catcher_access <- c("paved road to east bank through trees",
                    "main road to east bank across one open field",
                    "tarmac road to rural settlement, then east-bank dirt track",
                    "straight farm track from road to east bank")
catcher_popup <- function(d) {
  i <- match(d$id, clear_df$id)
  paste0("<b>Catcher ", d$id, "</b>",
         "<br><b>Protects:</b> ", catcher_protects[d$id],
         "<br><b>Why here:</b> ", catcher_why[d$id],
         "<br><b>Access:</b> ", catcher_access[d$id], ", ", access_m[d$id], " m",
         "<br><b>Span:</b> ", round(d$Span_m), " m",
         "<br><b>Clearance:</b> ", round(clear_df$To_m[i] - clear_df$From_m[i]), " m to ",
         clear_df$Bridge[i], ", ", clear_df$Clear_LW[i], " pieces (", clear_df$Clear_jams[i], " jams)")
}
catchers$popup <- catcher_popup(catchers)
catchers_pts$popup <- catcher_popup(catchers_pts)

# Large wood by type, as in Figure 1 (circle, triangle, diamond in purples)
type_cols <- c("Blockage" = "#5a0a78", "Jam" = "#b83ce0", "Single" = "#f0a8ff")
lw_type_svg <- function(type) {
  shape <- switch(type,
                  "Single"   = "<circle cx='8' cy='8' r='4.5' fill='#f0a8ff' stroke='black' stroke-width='1'/>",
                  "Jam"      = "<polygon points='8,2 14,13.5 2,13.5' fill='#b83ce0' stroke='black' stroke-width='1'/>",
                  "Blockage" = "<polygon points='8,1 15,8 8,15 1,8' fill='#5a0a78' stroke='white' stroke-width='1.2'/>")
  svg <- paste0("<svg xmlns='http://www.w3.org/2000/svg' width='16' height='16'>", shape, "</svg>")
  paste0("data:image/svg+xml;charset=utf-8,", URLencode(svg, reserved = TRUE))
}
lw_type_icons <- lapply(c(Single = "Single", Jam = "Jam", Blockage = "Blockage"), function(t)
  makeIcon(iconUrl = lw_type_svg(t), iconWidth = 16, iconHeight = 16, iconAnchorX = 8, iconAnchorY = 8))
lw_points$popup <- paste0("<b>Type:</b> ", lw_points$LW_Type,
                          "<br><b>Geomorphic unit:</b> ", lw_points$GeomUnit,
                          "<br><b>Distance downstream:</b> ", round(lw_points$Chain_m / 1000, 2), " km")

# Plots tab: data for interactive charts ----
# Colours used in all plots
marker_cols <- c("High risk bridge" = "#d7191c", "Medium risk bridge" = "#fd8d3c",
                 "Low risk bridge" = "#ffd92f", "Catcher" = "limegreen")

# Plot 1: large wood along the river (per 250 m, by type, same segments as Gi*), with bridges and catchers
lw_df <- st_drop_geometry(lw_points)
lw_df$LW_Type <- factor(lw_df$LW_Type, levels = c("Blockage", "Jam", "Single"))  # Single at the bottom
lw_df$seg <- floor(lw_df$Chain_m / 250) * 0.25
lw_seg <- as.data.frame(table(seg = lw_df$seg, LW_Type = lw_df$LW_Type))
lw_seg$seg <- as.numeric(as.character(lw_seg$seg))
lw_seg <- lw_seg[lw_seg$Freq > 0, ]

markers <- rbind(
  data.frame(Name = bridges$Name, Chain_m = bridges$Chain_m,
             Marker = paste(bridges$Risk, "risk bridge")),
  data.frame(Name = paste("Catcher", catchers_pts$id), Chain_m = catchers_pts$Chain_m,
             Marker = "Catcher"))
markers$Marker <- factor(markers$Marker, levels = names(marker_cols))

p_chainage <- ggplot() +
  # Gi* hot spots (FDR q < 0.05) shaded, as in Figure 3
  geom_rect(data = gi_fdr_df, aes(xmin = From_m / 1000, xmax = To_m / 1000, ymin = -Inf, ymax = Inf),
            fill = "grey45", alpha = 0.25) +
  geom_col_interactive(data = lw_seg,
                       aes(x = seg + 0.125, y = Freq, fill = LW_Type,
                           tooltip = paste0(seg, "-", seg + 0.25, " km: ", Freq, " ", LW_Type),
                           data_id = seg),
                       width = 0.25, colour = "white", linewidth = 0.1) +
  # Bridges as thin dashed lines, catchers as thicker solid lines
  geom_vline_interactive(data = markers[markers$Marker != "Catcher", ],
                         aes(xintercept = Chain_m / 1000, colour = Marker,
                             tooltip = paste0(Name, " (", round(Chain_m / 1000, 1), " km)"),
                             data_id = Name),
                         linewidth = 0.6, linetype = "dashed") +
  geom_vline_interactive(data = markers[markers$Marker == "Catcher", ],
                         aes(xintercept = Chain_m / 1000, colour = Marker,
                             tooltip = paste0(Name, " (", round(Chain_m / 1000, 1), " km)"),
                             data_id = Name),
                         linewidth = 1.4, linetype = "solid") +
  scale_fill_manual(values = type_cols, name = "Large wood type") +
  scale_colour_manual(values = marker_cols, name = NULL, drop = FALSE) +
  guides(colour = guide_legend(override.aes = list(linetype = c("dashed", "dashed", "dashed", "solid"),
                                                   linewidth = c(0.6, 0.6, 0.6, 1.4)))) +
  scale_x_continuous(breaks = seq(0, 45, 5), expand = c(0.01, 0)) +
  labs(x = "Distance downstream from upstream end of reach (km)", y = "Large wood pieces per 250 m",
       title = "Large wood along the River Isonzo",
       subtitle = "Grey shading: Gi* hot spots (FDR q < 0.05)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# Plot 2: large wood upstream of each bridge, coloured by risk
br_df <- st_drop_geometry(bridges)
br_df$Risk <- factor(br_df$Risk, levels = c("High", "Medium", "Low"))
br_df$Name <- factor(br_df$Name, levels = br_df$Name[order(br_df$Chain_m, decreasing = TRUE)])

p_bridges <- ggplot(br_df) +
  geom_col_interactive(aes(x = Name, y = Up1000, fill = Risk,
                           tooltip = paste0("<b>", Name, "</b>",
                                            "<br>Risk: ", Risk, " (score ", Risk_score, ")",
                                            "<br>Class stable in: ", Stable, "% of 810 runs",
                                            "<br>LW within 1 km upstream: ", Up1000,
                                            "<br>Jams within 1 km upstream: ", JamUp1000,
                                            "<br>LW in 2 km upstream zone: ", LW_upstream,
                                            "<br>Blockages recorded: ", Block_n),
                           data_id = Name),
                       colour = "grey30", linewidth = 0.2) +
  coord_flip() +
  scale_fill_manual(values = risk_cols, name = "Risk") +
  labs(x = NULL, y = "Large wood within 1 km upstream",
       title = "Large wood upstream of each bridge",
       subtitle = "Bridges listed from upstream (top) to downstream") +
  theme_minimal(base_size = 12)

# Plot 3: large wood type by geomorphic unit
gu_df <- as.data.frame(table(GeomUnit = lw_df$GeomUnit, LW_Type = lw_df$LW_Type))
gu_levels <- c("Channel", "Bank", "Bar", "Island")
gu_df$GeomUnit <- factor(gu_df$GeomUnit,
                         levels = c(intersect(gu_levels, unique(lw_df$GeomUnit)),
                                    setdiff(unique(lw_df$GeomUnit), gu_levels)))
gu_df <- gu_df[gu_df$Freq > 0, ]

p_geomunit <- ggplot(gu_df) +
  geom_col_interactive(aes(x = GeomUnit, y = Freq, fill = LW_Type,
                           tooltip = paste0(Freq, " ", LW_Type, " on ", GeomUnit),
                           data_id = paste(GeomUnit, LW_Type))) +
  scale_fill_manual(values = type_cols, name = "Large wood type") +
  labs(x = "Geomorphic unit", y = "Large wood pieces",
       title = "Where large wood sits in the channel") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom")


# DBSCAN sliders: large wood coordinates in metres (EPSG:32633) so eps is in metres
lw_xy <- st_coordinates(st_transform(clusters, crs = 32633))

# River extent used to set the opening view of the map
river_bb <- st_bbox(river)