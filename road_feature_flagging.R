# ---- Header ----

# This script is designed to generate a list of
# Census Block Groups that adhere to specific geographical limits
# 
# For example - the primary purpose of this is to identify 
#               in Alabama, I-10 and list all CBG's to the North 
#               and to the south. 
#               
#               
# The FEMA flood zones are a secondary function as they will be
# an external list of regions to map onto a state map, then 
# cooberate with the Census Block Groups. 


# Author - Robert Hudson


# ---- Package Loading -----

# temp - paste custom package system.

library(tigris)
library(sf)
library(dplyr)
library(leaflet)
library(openxlsx2)
library(tidyr)
library(stats)
library(htmlwidgets)
library(rmapshaper)
library(ggplot2)

# ---- Function ----

flag_geo_shape_road <- function(road,
                              state,
                              full_state,
                              axis,
                              flag_side,
                              year,
                              xlsx_filename,
                              main_name,
                              set_wd = TRUE) {
  
  # ---- set working directory ----
  # self contained to user machine
  if (set_wd) {
    current_path <- rstudioapi::getActiveDocumentContext()$path
    setwd(dirname(current_path))
  }
  
  # ---- shapefiles ----
  state_shape <- filter_state(states(cb = TRUE, class = "sf"), full_state)
  county_shape <- counties(full_state, cb = TRUE )
  zips_all <- zctas(cb = TRUE, year = year)
  cbgs <- block_groups(state = state, cb = TRUE, year = year)
  
  roads_shapes <- primary_secondary_roads(state = state)
  specific_road_shape <- roads_shapes %>%
    filter(FULLNAME == road)
  
  # Road checks
  if (nrow(specific_road_shape) == 0)
    stop("No road matched == ", road,". Check spelling/spacing against unique(roads_shapes$FULLNAME).")
  
  
  
  # ---->> lats/ longs for all ----
  
  #companring lat/long between polygons files
  coords_function <- function(x) st_transform(x, 4326)
  
  state_shape <- coords_function(state_shape)
  county_shape <- coords_function(county_shape)
  cbgs_shape <- coords_function(cbgs)
  
  # filter by zipcodees that intersect the shape file. no state level filter on Zips
  zips_all <- st_make_valid(coords_function(zips_all))# convert to same format
  zips_shapes <- zips_all[st_intersects(zips_all, st_union(state_shape), sparse = FALSE)[, 1], ]
  
  
  road_shape <- coords_function(specific_road_shape) %>%
    st_union() %>%
    st_line_merge()
  
  
  # ---- Road Interpolations ----
  # pull road coords as lats/lon
  road_xy_coords <- st_coordinates(st_geometry(road_shape))[, c("X", "Y"), drop = FALSE]
  road_xy_coords <- road_xy_coords[complete.cases(road_xy_coords), , drop = FALSE]
  
  #knowing polygon centroids, find the road coordinate on the Lat/Long axis AT SAME POINT
  #   NS - Indep. is Long (x coord) | finding Latitude (y coord comp)
  #   EW - Indpe. is Lat (ycoord) | comping to the Longitude(x cord)
  
  
  # setting the coords pull by axis
  if (axis == "NS"){
    indep_road <- road_xy_coords[, "X"]
    comp_road <- road_xy_coords[, "Y"]
    indep_col  <- "X"           
    comp_col  <- "Y"
    
  } else { # event of EW
    indep_road <- road_xy_coords[, "Y"]
    comp_road <- road_xy_coords[, "X"]
    indep_col  <- "Y"
    comp_col  <- "X"
  }
  
  ord <- order(indep_road)
  sorted_indep_axis <- indep_road[ord]
  sorted_comp_axis <- comp_road[ord]
  
  # interpolates along the road coords. 
  #any bend revisiting the same axis - ties handle
  # IE curve into horeshoe shape touches same LAT 2x
  road_loc <- function(indep_vals) {
    approx(x = sorted_indep_axis, y = sorted_comp_axis, xout = indep_vals, ties = mean, rule = 2)$y
  }
  
  # testing with side keep
  # LAT higher or LONG higher
  # keep_is_greater <- keep_side %in% c("N","E")
  
  # ---- Classify region ----
  # if on side we want to flag, flag
  # classify ambiguous as review
  
  classify <- function(x) {
    
    centroid <- st_coordinates(st_centroid(st_geometry(x)))
    centroid <- centroid[, c("X", "Y"), drop = FALSE]   # dropping extra cols
    
    
    indep_vals <- centroid[, indep_col]
    comp_vals  <- centroid[, comp_col]
    road_vals  <- road_loc(indep_vals)
    
    # assiging cardinal direction around the road
    greater_val <- comp_vals > road_vals
    
    # same logic - if on Lat axis, higher lat = North. thus ifelse lower is south
    # if on Long - higher long = East, else west
    side <- if (axis == "NS") {
      ifelse(greater_val, "N", "S")
    } else{
      ifelse(greater_val, "E", "W")
    }
    
    # flagging for review if ambiguous
    # also id regions to flag for whatever purpose
    #in our event, flag CBG's to have a form attach. 
    status <- ifelse(is.na(side), "review", ifelse(side == flag_side, "Flag", "not_flagged"))
    data.frame(side = side, status = status, stringsAsFactors = FALSE)
    
  }
  
  
  county_class <- classify(county_shape)
  zips_class <- classify(zips_shapes)
  cbgs_class <- classify(cbgs_shape)
  
  # flag counties with the feature for review
  # too big to trust centroidal. 
  county_hits <- st_intersects(county_shape, st_geometry(road_shape), sparse = FALSE)[, 1]
  county_class$status[county_hits] <- "review"
  county_class$intersects_feature <- county_hits
  
  # combine with the  shape file for mapping
  county_shape$side <- county_class$side
  county_shape$status <- county_class$status
  county_shape$road_intersects <- county_hits
  
  zips_shapes$side <- zips_class$side
  zips_shapes$status <- zips_class$status
  
  cbgs_shape$side <- cbgs_class$side
  cbgs_shape$status <- cbgs_class$status
  
  # ---- Output generation -----
  # Cleaning
  
  zips_shapes <- zips_shapes %>%
    select(-c("AFFGEOID20","NAME20", "LSAD20", "ALAND20", "AWATER20"))
  
  cbgs_shape <- cbgs_shape %>%
    select(-c("TRACTCE", "AFFGEOID","NAME", "ALAND", "LSAD", "AWATER"))
  
  # ---->> xls output cols ----
  
  
  # prep exporting
  county_output <- county_shape %>%
    st_drop_geometry() %>%
    as.data.frame() %>%
    select(c("STUSPS", "STATE_NAME", "NAME","NAMELSAD", "road_intersects", "status"))
  
  zips_output <- zips_shapes %>%
    st_drop_geometry() %>%
    as.data.frame() %>%
    mutate("State" = state) %>%
    select(c("State", "ZCTA5CE20", "GEOID20", "side", "status"))
  
  cbgs_output <- cbgs_shape %>%
    st_drop_geometry() %>%
    as.data.frame() %>%
    mutate("State" = state) %>%
    select(c("State", "GEOID", "side", "status"))
  
  status_rows <- function(label, data) {
    data.frame(
      geography = rep(label, nrow(data)),
      status = data[["status"]],
      stringsAsFactors = FALSE
    )
  }
  
  # ---- Excel output ----
  # generating usable mapping file
  # so you can create list of what you need to list with respect to final mapping
  
  wb  <- wb_workbook()
  # header style
  header_style <- create_cell_style(textDecoration = "bold", fgFill = "#D9E1F2", border = "bottom", fontName = "Arial")
  
  # ---->> help function for worksheet generation ----
  add_sheet <- function(wb, name, data) {
    wb$add_worksheet(name)
    
    wb$add_data(sheet = name, x= data, col_names = TRUE, headerStyle = header_style)
    wb$freeze_pane(sheet = name, firstRow = TRUE)
    
    wb$set_col_widths(sheet = name, cols = seq_len(ncol(data)), widths = "auto")
  }
  
  
  summary_output <- bind_rows(
    status_rows("Counties", county_output),
    status_rows("ZCTAs", zips_output),
    status_rows("BlockGroups", cbgs_output)
  ) %>%
    count(geography, status, name = "n") %>%
    pivot_wider(
      names_from = status,
      values_from = n,
      values_fill = 0
    )
  
  add_sheet(wb, "Summary", as.data.frame(summary_output))
  add_sheet(wb, "Counties",county_output)
  add_sheet(wb, "ZCTAs",zips_output)
  add_sheet(wb, "CBGs", cbgs_output)
  
  wb$save(xlsx_filename, overwrite = TRUE)
  message("Wrote ", xlsx_filename)
  
  
  # ---- Map file ----
  # notes:
  #  - Road and State always on
  #  - Toggle CBG, County, and Zips
  # have id for reviews if needed
  
  # failsafe color to not selected
  fill_shape_color <- function(status) {
    case_when(
      status == "Flag" ~ "#1a9850",
      status == "review" ~ "#fdae61",
      status == "not_flagged" ~ "#bdbdbd",
      TRUE ~ "#bdbdbd"
    )
  }
  
  # set hover id
  col_id <- function(data, col_name){
    
    id <- col_name[col_name %in% names(data)][1]
    if (is.na(id)) {
      rep("",nrow(data))
    } else {
      st_drop_geometry(data)[[id]]
    }
  }
  
  county_id <- col_id(county_shape, "NAME")
  zip_id <- col_id(zips_shapes, c("ZCTA5CE20", "GEOID20"))
  cbg_id <- col_id(cbgs_shape, "GEOID")
  
  # cbg_map <- ms_simplify(cbgs_shape, keep = 0.8, keep_shapes = TRUE)
  # zips_map <- ms_simplify(zips_shapes, keep = 0.8, keep_shapes = TRUE)
  
  map <- leaflet() %>%
    addProviderTiles(providers$CartoDB.Positron) %>%
    # state and road - always triggered
    addPolylines(data = road_shape, color = "#d73027", weight = 4, group = "Feature", label = road) %>%
    addPolygons(data = state_shape, fill = FALSE, color = "#000000", weight = 2, group = "State border") %>%
    
    
    # add hover labels for these - triggered layers
    # County Layer
    addPolygons(data = county_shape, fillColor = fill_shape_color(county_shape$status),fillOpacity = 0.45, color = "#444", weight = 0.6,
                group = "Counties", 
                # long label - hovering | county level
                label = paste0("County: ", county_id, " | side: ", county_shape$side, " | ", county_shape$status)) %>%
    
    # Zips Layer
    addPolygons(data = zips_shapes, fillColor = fill_shape_color(zips_shapes$status), fillOpacity = 0.45, color = "#444", weight = 0.4,
                group = "Zip Codes",
                # hover label | Zips
                label = paste0("ZIP: ", zip_id, " | side: ", zips_shapes$side, " | ", zips_shapes$status)) %>%
    
    # CBG Layer
    addPolygons(data = cbgs_shape, fillColor = fill_shape_color(cbgs_shape$status),
                fillOpacity = 0.45, color = "#444", weight = 0.3,
                group = "Census Block Groups",
                # hover label | cbgs
                label = paste0("CBG: ", cbg_id, " | side: ", cbgs_shape$side, " | ", cbgs_shape$status)) %>%
    
    # layer control
    addLayersControl(
      overlayGroups = c("Feature", "State border", "Counties", "Zip Codes", "Census Block Groups"),
      options = layersControlOptions(collapsed = FALSE)
    ) %>%
    hideGroup(c("Zip Codes", "Census Block Groups")) %>%   # start with counties
    addLegend(position = "bottomright",
              colors = c("#1a9850", "#fdae61", "#bdbdbd"),
              labels = c("Flag", "review", "not flagged"),
              title  = main_name)
  
  map_name_total <- paste0(state, "_",road,"_", flag_side, "_flagged.html")
  
  map
  
  # huge map? - get rid of zips?
  saveWidget(map, map_name_total, selfcontained = TRUE)
  
  
  # ---- Testing ----
  
  # init testing
  # layer_1_state <- state_shape
  # layer_2_counties <- county_shape
  # layer_3_roads <- specific_road_shape
  # 
  # 
  # state_final_map <- ggplot() +
  #   geom_sf(data = layer_1_state, fill = "lightblue", color = "black") + # top layer always state
  #   geom_sf(data = layer_2_counties, color = "darkblue", linewidth = 0.5) + # second layer (counties)
  #   geom_sf(data = layer_3_roads, color = "red", linewidth = 1)+
  #   theme_minimal() +
  #   labs(title = main_name)
  # 
  # state_final_map
  
  #plot(st_geometry(specific_road_shape), col = "red", lwd = 2, main = main_name)
  
  # ---- return ----
  invisible(list(
    state_shape    = state_shape,
    county_shape   = county_shape,
    zips_shapes    = zips_shapes,
    cbgs_shape     = cbgs_shape,
    road_shape     = road_shape,
    county_output  = county_output,
    zips_output    = zips_output,
    cbgs_output    = cbgs_output,
    summary_output = summary_output,
    map            = map,
    state_final_map = state_final_map
  ))
}


