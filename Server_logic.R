#################################################################
##          Practical 6 for GEOM184 - Open Source GIS          ##
##                         05/11/2026                          ##
##                     Creating a ShinyApp                     ##
##                          Server.R                           ##
##        code by Diego Panici (d.panici@exeter.ac.uk)         ##
##          adapted by Tom Sanders for the River Isonzo        ##
#################################################################

# S1 Render leaflet map ----
# Leaflet map output
# Changed: bridges removed from here and added with pop ups below (Task 4)
output$map <- renderLeaflet({
  # Changed: map opens fitted to the river extent (any screen size), with space for the clustering panel
  leaflet() %>%
    fitBounds(river_bb[["xmin"]], river_bb[["ymin"]], river_bb[["xmax"]], river_bb[["ymax"]],
              options = list(paddingTopLeft = c(300, 40), paddingBottomRight = c(210, 110))) %>%
    # Changed: satellite imagery shown by default (imagery used to identify large wood and place catchers)
    addProviderTiles (providers$Esri.WorldImagery, group = "Satellite") %>%
    addProviderTiles (providers$OpenStreetMap, group = "Street map") %>%
    # Task 7: slope raster
    addRasterImage(slope, colors = pal_slope, opacity = 0.6, project = FALSE,
                   maxBytes = 8 * 1024 * 1024, group = "Slope") %>%
    # Changed: rasters already in web map projection (project = FALSE)
    addRasterImage(heatmap, colors = pal_heatmap, opacity = 0.7, project = FALSE,
                   layerId = "LW density (KDE)", group = "Heatmap") %>%
    # Section 2.5: image query removed, embeds every raster cell in the page and exceeds server memory
    # Extra layers: analysis extent and upstream zones
    addPolygons(data = extent_buffer, color = "#333333", weight = 1.5,
                dashArray = "6", fillColor = "#808080", fillOpacity = 0.3,
                label = "Analysis extent (channel and floodplain)",
                group = "Analysis extent") %>%
    addPolygons(data = upstream_zones, color = "#6a3d9a", weight = 1.5,
                fillColor = "#6a3d9a", fillOpacity = 0.15,
                popup = ~paste("<b>2 km upstream zone of:</b>", Name,
                               "<br><b>Large wood in zone:</b>", lw_count,
                               "<br><b>Tree cover:</b>", round(tree_ratio * 100, 1), "%"),
                group = "Upstream zones (2 km)") %>%
    # Changed: river in the same blue as the report figures
    addPolylines(data = river, color = river_col,
                 weight = 2, opacity = 0.9, group = "River") %>%
    # Extra layers: reaches coloured by morphology
    addPolylines(data = reaches, color = ~pal_morph(Morph),
                 weight = 5, opacity = 0.9,
                 popup = ~paste("<b>Setting:</b>", Setting,
                                "<br><b>Morphology:</b>", Morph,
                                "<br><b>Length:</b>", round(Len_km, 1), "km"),
                 group = "Reaches") %>%
    # Gi* hot-spot reaches as in Figure 2: white casing, grey p < 0.05, black FDR q < 0.05 on top
    addPolylines(data = gi_p, color = "white", weight = 11, opacity = 1,
                 group = "Gi* hot-spot reaches") %>%
    addPolylines(data = gi_p, color = "#8c8c8c", weight = 7, opacity = 1,
                 popup = ~popup, group = "Gi* hot-spot reaches") %>%
    addPolylines(data = gi_fdr, color = "black", weight = 7, opacity = 1,
                 popup = ~popup, group = "Gi* hot-spot reaches") %>%
    # Clearance stretches (catcher to last protected bridge) as in Figures 3 and 4
    addPolylines(data = clearance, color = "#32CD32", weight = 14, opacity = 0.45,
                 popup = ~popup, group = "Clearance stretches") %>%
    # Task 6: nearest distance between large wood and bridges
    addPolylines(data = nearest_lines, color = "black",
                 weight = 1, opacity = 0.8,
                 popup = ~paste("<b>Large wood id:</b>", id,
                                "<br><b>Nearest bridge:</b>", HubName,
                                "<br><b>Distance:</b>", round(HubDist), "m"),
                 group = "Nearest distance") %>%
    # Task 9: large wood catchers (black outline under green line)
    addPolylines(data = catchers, color = "black",
                 weight = 11, opacity = 1, group = "LW catchers") %>%
    addPolylines(data = catchers, color = "limegreen",
                 weight = 7, opacity = 1,
                 label = ~paste("Catcher", id),
                 popup = ~popup,
                 group = "LW catchers") %>%
    # Large wood by type as in Figure 1 (off when the app opens)
    addMarkers(data = lw_points[lw_points$LW_Type == "Single", ], icon = lw_type_icons[["Single"]],
               popup = ~popup, group = "Large wood (by type)",
               options = markerOptions(zIndexOffset = 100)) %>%
    addMarkers(data = lw_points[lw_points$LW_Type == "Jam", ], icon = lw_type_icons[["Jam"]],
               popup = ~popup, group = "Large wood (by type)",
               options = markerOptions(zIndexOffset = 200)) %>%
    addMarkers(data = lw_points[lw_points$LW_Type == "Blockage", ], icon = lw_type_icons[["Blockage"]],
               popup = ~popup, group = "Large wood (by type)",
               options = markerOptions(zIndexOffset = 300)) %>%
    # Legends (each one shown only when its layer is ticked)
    # Changed: right-hand side used for most legends (layer list collapsed), so nothing overlaps
    addLegend(position = "bottomleft", pal = pal_risk,
              values = factor(bridges$Risk, levels = c("High", "Medium", "Low")),
              title = "Bridge risk", opacity = 0.9, group = "Bridges") %>%
    addLegend(position = "bottomright", colors = c("limegreen", "#a3e9a3"),
              labels = c("Proposed catcher", "Clearance stretch (to last protected bridge)"),
              title = "Mitigation", opacity = 1, group = "LW catchers") %>%
    addLegend(position = "bottomright", colors = c("black", "#8c8c8c"),
              labels = c("FDR q < 0.05", "p < 0.05 only"),
              title = "Gi* hot spots (250 m)", opacity = 1, group = "Gi* hot-spot reaches") %>%
    addLegend(position = "bottomright", colors = c(cluster_swatch, noise_col),
              labels = c("In a DBSCAN cluster (one colour per cluster)", "Noise (not in a cluster)"),
              title = "Large wood", opacity = 0.9, group = "Large wood (DBSCAN clusters)") %>%
    addLegend(position = "bottomright", colors = unname(type_cols),
              labels = c("Blockage (diamond)", "Jam (triangle)", "Single (circle)"),
              title = "Large wood type", opacity = 1, group = "Large wood (by type)") %>%
    addLegend(position = "bottomright", pal = pal_heatmap,
              values = range(values(heatmap), na.rm = TRUE),
              title = "LW density (KDE, r = 250 m)", opacity = 0.7, group = "Heatmap") %>%
    addLegend(position = "bottomright", pal = pal_slope, values = c(0, slope_q98),
              title = "Slope (degrees)", opacity = 0.6, group = "Slope") %>%
    addLegend(position = "bottomleft", pal = pal_morph, values = reaches$Morph,
              title = "Reach morphology", opacity = 0.9, group = "Reaches") %>%
    addLegend(position = "bottomleft", colors = "#6a3d9a",
              labels = "2 km upstream zone of a bridge", opacity = 0.5, group = "Upstream zones (2 km)") %>%
    addLegend(position = "bottomleft", colors = "#808080",
              labels = "Channel and floodplain (heatmap extent)", opacity = 0.8, group = "Analysis extent") %>%
    # Task 8: layer control, including slope, satellite basemap and extra layers
    # Changed: collapsed to an icon (opens on hover) so it doesn't cover the legends
    addLayersControl(
      baseGroups = c("Satellite", "Street map"),
      overlayGroups = c("River", "Bridges", "Large wood (DBSCAN clusters)", "Large wood (by type)",
                        "Heatmap", "Gi* hot-spot reaches", "LW catchers", "Clearance stretches",
                        "Nearest distance", "Slope", "Reaches", "Upstream zones (2 km)", "Analysis extent"),
      options = layersControlOptions(collapsed = TRUE)
    ) %>%
    # Slope, nearest distance, wood by type and extra layers switched off when the app opens
    hideGroup(c("Large wood (by type)", "Slope", "Nearest distance", "Reaches",
                "Upstream zones (2 km)", "Analysis extent"))
})

# DBSCAN clustering set by the user (section 2.1, advanced option) ----
# Re-runs DBSCAN whenever the sliders change (same method as practical code: dbscan(coords, eps, minPts))
lw_db <- reactive({
  # Changed: at the report settings the QGIS clusters are shown (same numbers and colours as Figure 2)
  if (input$eps == 250 && input$minpts == 5) return(clusters)
  cl <- dbscan(lw_xy, eps = input$eps, minPts = input$minpts)$cluster
  out <- clusters
  out$CLUSTER_ID <- ifelse(cl == 0, NA, cl)
  sizes <- table(cl[cl > 0])
  out$CLUSTER_SI <- ifelse(cl == 0, NA, as.integer(sizes[as.character(cl)]))
  # Draw order: noise underneath, then clustered wood as Single, Jam, Blockage
  out[order(!is.na(out$CLUSTER_ID), match(out$LW_Type, c("Single", "Jam", "Blockage"))), ]
})

# Summary of clusters for the current settings
output$cluster_summary <- renderUI({
  d <- lw_db()
  n <- length(unique(na.omit(d$CLUSTER_ID)))
  HTML(paste0("<b>", n, "</b> clusters; <b>", sum(is.na(d$CLUSTER_ID)), "</b> of ", nrow(d),
              " pieces not in a cluster"))
})

# Reset sliders to the values used in the report
observeEvent(input$reset_db, {
  updateSliderInput(session, "eps", value = 250)
  updateSliderInput(session, "minpts", value = 5)
})

# Add popups for large wood points
# Changed: popup fields match my attributes, clusters update with the sliders,
# clearGroup used so only large wood is redrawn
observe({
  d <- lw_db()
  ids <- sort(unique(na.omit(d$CLUSTER_ID)))
  fill_cols <- rep(noise_col, nrow(d))
  if (length(ids) > 0) {
    # Changed: same re-ordered palette as Figure 2
    in_cl <- !is.na(d$CLUSTER_ID)
    fill_cols[in_cl] <- cluster_pal(length(ids))[match(d$CLUSTER_ID[in_cl], ids)]
  }
  leafletProxy("map") %>%
    clearGroup("Large wood (DBSCAN clusters)") %>%
    # Clustered large wood full size, noise smaller and faded
    addCircleMarkers(data = d,
                     fillColor = fill_cols,
                     color = "black",
                     weight = ifelse(is.na(d$CLUSTER_ID), 0.5, 1),
                     radius = ifelse(is.na(d$CLUSTER_ID), 3.5, 5),
                     stroke = TRUE,
                     fillOpacity = ifelse(is.na(d$CLUSTER_ID), 0.5, 0.8),
                     popup = ~paste("<b>Type:</b>", LW_Type,
                                    "<br><b>Geomorphic unit:</b>", GeomUnit,
                                    "<br><b>Cluster ID:</b>", ifelse(is.na(CLUSTER_ID), "Noise (not in a cluster)", CLUSTER_ID),
                                    "<br><b>Points in cluster:</b>", ifelse(is.na(CLUSTER_SI), "-", CLUSTER_SI)),
                     group = "Large wood (DBSCAN clusters)")
})

# Bridges and catchers (drawn once)
observe({
  leafletProxy("map") %>%
    # Task 4 and 5: bridges with pop ups, as squares coloured by risk
    # Drawn Low, then Medium, then High so higher risk bridges sit on top
    addMarkers(data = bridges[bridges$Risk == "Low", ], icon = bridge_icons[["Low"]],
               label = ~Name, popup = ~popup, group = "Bridges",
               options = markerOptions(zIndexOffset = 1000)) %>%
    addMarkers(data = bridges[bridges$Risk == "Medium", ], icon = bridge_icons[["Medium"]],
               label = ~Name, popup = ~popup, group = "Bridges",
               options = markerOptions(zIndexOffset = 2000)) %>%
    addMarkers(data = bridges[bridges$Risk == "High", ], icon = bridge_icons[["High"]],
               label = ~Name, popup = ~popup, group = "Bridges",
               options = markerOptions(zIndexOffset = 3000)) %>%
    # Task 9: catcher symbols visible at all zoom levels (pin with funnel icon), on top of everything
    addAwesomeMarkers(data = catchers_pts,
                      icon = awesomeIcons(icon = "filter", library = "fa",
                                          markerColor = "green", iconColor = "white"),
                      label = ~paste("Catcher", id),
                      popup = ~popup,
                      options = markerOptions(zIndexOffset = 4000),
                      group = "LW catchers")
})

# Plots tab: render interactive charts ----
plot_options <- list(opts_hover(css = "stroke:black;stroke-width:1.5px;"),
                     opts_hover_inv(css = "opacity:0.35;"),
                     opts_tooltip(css = "background:white;color:black;padding:6px;border:1px solid grey;border-radius:4px;font-size:12px;"),
                     opts_toolbar(saveaspng = TRUE))

output$plot_chainage <- renderGirafe({
  girafe(ggobj = p_chainage, width_svg = 12, height_svg = 4.5, options = plot_options)
})
output$plot_bridges <- renderGirafe({
  girafe(ggobj = p_bridges, width_svg = 7, height_svg = 5.5, options = plot_options)
})
output$plot_geomunit <- renderGirafe({
  girafe(ggobj = p_geomunit, width_svg = 5, height_svg = 5.5, options = plot_options)
})