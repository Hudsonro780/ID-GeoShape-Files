# ---- Header ----

# Crosswalk generator between two TIGER/Line geographies within a single state.
#
# Purpose - build a source -> target crosswalk (e.g. ZCTA -> block group,
#           block group -> county) where boundaries do NOT cleanly nest.
#           Primary method is areal (area-of-overlap) allocation, with
#           documented fallbacks so no source unit is dropped silently.
#
# level_1 = source (typically the more granular unit)
# level_2 = target (the destination unit)
#
# Author - Robert Hudson
# Editor 1 -
# Editor 2 -

# ---- Package Loading -----

library(tigris)
library(sf)
library(dplyr)
library(tidyr)
library(openxlsx2)

# ---- Function ----

build_geo_crosswalk <- function(
    state,
    full_state,
    level_1, # more granular geography 
    level_2, #other geography (higher level) Cant be smaller than lvl 1
    year = 2020, # Done change pls. can break if not a census data year for bg
    min_overlap = 0.000001, # tolerance. lower overlap is irrelevabnt
    xlsx_filename = NULL, #auto no file
    set_wd = TRUE
    ) {
  
  # ---- set working directory ----
  # self contained to user machine
  if (set_wd) {
    current_path <- rstudioapi::getActiveDocumentContext()$path
    setwd(dirname(current_path))
  }
  
  # ---- geography lookup ----
  # can get more additions for more options
  
  # maps level name to its tigris loading function and its cols
  
  geo_loaders <- list(
    zcta = list(
      load = function() zctas(cb = TRUE, year = year),
      id   = c("ZCTA5CE20", "ZCTA5CE10", "GEOID20", "GEOID10", "GEOID"),
      name   = c("ZCTA5CE20", "ZCTA5CE10")
    ),
    # cbgs are bg
    bg = list(  
      load = function() block_groups(state = state, cb = TRUE, year = year),
      id   = c("GEOID"),
      name   = c("NAMELSAD", "NAME")
    ),
    #tracks lower than bg
    tract = list(
      load = function() tracts(state = state, cb = TRUE, year = year),
      id   = c("GEOID"),
      name   = c("NAMELSAD", "NAME")
    ),
    county = list(
      load = function() counties(full_state, cb = TRUE, year = year),
      id   = c("GEOID"),
      name   = c("NAMELSAD", "NAME")
    ),
    place = list(
      load = function() places(state = state, cb = TRUE, year = year),
      id   = c("GEOID"),
      name   = c("NAMELSAD", "NAME")
    )
  )
  
  # ---- >> geo level input valid ----
  # validation for user inputs in function of geo level
  # can be in names(geo_loaders)
  level_1 <- tolower(level_1)
  level_2 <- tolower(level_2)
  
  # failsafe exit if names not viable
  if (!level_1 %in% names(geo_loaders))
    stop("level_1 == '", level_1, "' not recognized. Options: ", paste(names(geo_loaders), collapse = ", "))
  
  if (!level_2 %in% names(geo_loaders))
    stop("level_2 == '", level_2, "' not recognized. Options: ", paste(names(geo_loaders), collapse = ", "))
  
  # failsafe if levels same - no need
  if (level_1 == level_2)
    stop("level_1 and level_2 are the same geography ('", level_1, "').")
  
  
  # ---- Transform Data ----
  
  # NAD 83 - 5070 is equal area. overlapping calcs possible
  # filter Zips from the National level to those in the state shapefile
  coords_function <- function(x) st_transform(x, 5070)
  
  all_states <- states(cb = TRUE, class = "sf") # all state shape files
  state_shape <- filter_state(all_states, full_state) # filter to single state selected input
  
  #repairing shape geo that could break, combo to single shape
  state_shape <- st_make_valid(coords_function(state_shape))
  state_union <- st_union(state_shape)
  
  load_level <- function(key) {
    # looking up level in the defined list. pulls the listed cols.
    load_setup  <- geo_loaders[[key]]
    shape   <- st_make_valid(coords_function(load_setup$load())) #load_setup$load is the config in the geo_loaders list for the input level for tigris loading
    # pull proper shape file and coord system/clean
    
    # nessecary for non state specific levels
    hits  <- st_intersects(shape, state_union, sparse = FALSE)[, 1] # intersecting shapes, filter loaded list to state level
    shape   <- shape[hits, ]
    
    # resolve the select first naming convention column
    # see the config for list with each shape
    
    # lots of diff types?
    # add more?
    id_col <- load_setup$id[load_setup$id %in% names(shape)][1]
    name_col <- load_setup$name[load_setup$name %in% names(shape)][1] #user name
    
    shape$geography_id   <- as.character(st_drop_geometry(shape)[[id_col]]) # takign name version, string conv
    shape$geography_shape_name <- if (is.na(name_col)){
      shape$geography_id
    } else {
      as.character(st_drop_geometry(shape)[[name_col]])
    }
    shape[, c("geography_id", "geography_shape_name")] 
  }
  
  # function call for input layers
  layer_1 <- load_level(level_1)
  layer_2 <- load_level(level_2)
  
  # ---- Area Intersection ----
  # overlay the shape files between the layers. 
  # area overlap measured and normalize. highest weight is the mapping.
  
  intersection_shapes <- suppressWarnings(st_intersection(layer_1, layer_2))
  
  # if borders and empty shape intersection/overlap area
  #drop
  intersection_shapes <- intersection_shapes[!st_is_empty(intersection_shapes), ]
  
  if (nrow(intersection_shapes) > 0) {
    
    intersection_shapes$overlap_area <- as.numeric(st_area(intersection_shapes)) #area
    
    area_map <- intersection_shapes %>%
      st_drop_geometry() %>%
      filter(overlap_area > 0) %>% # filter 
      group_by(geography_id) %>%
      mutate(area_overlap_weight = overlap_area / sum(overlap_area)) %>% # overlap weighting
      ungroup() %>%
      filter(area_overlap_weight >= min_overlap) %>% # tolerance acceptance
      group_by(geography_id) %>%
      mutate(area_overlap_weight = area_overlap_weight / sum(area_overlap_weight)) %>% # renorm after
      ungroup() %>%
      #final rename to clean
      transmute(
        layer_1_id    = geography_id, # layer 1
        layer_1_name  = geography_shape_name,
        layer_2_id    = geography_id.1, # sf functions dup cols have .1 as identify
        layer_2_name  = geography_shape_name.1, # layer 2
        overlap_area = overlap_area,
        weight       = area_overlap_weight,
        method       = "area"
      )
    # no overalaps fallback
  } else {
    area_map <- tibble(
      layer_1_id = character(), 
      layer_1_name = character(),
      layer_2_id = character(), 
      layer_2_name = character(),
      overlap_area = numeric(), 
      weight = numeric(),
      method = character()
    )
  }
  
  
  # ---- Failsafe 1 _ Centroid ----
  # when no area overlap found/calced. use centroid position.
  # Checking centroid location ,putting into target with other layer
  
  matched_ids <- unique(areal$layer_1_id)
  missed <- layer_1[!layer_1$geography_id %in% matched_ids, ]
  
  centroid_rows <- NULL
  nearest_rows  <- NULL
  
  if (nrow(missed) > 0) {
    message(nrow(missed), " shape files had no data on the overlap. Centroid to Centroid.")
    
    centroid_point <- st_centroid(st_geometry(missed)) # pulling the centroid point from geo file
    centroid_in_shape <- st_within(centroid_point, layer_2, sparse = TRUE) # test centorid to polygon. 
    
    # filter for locatiosn where centroid was in a shape.
    centroid_hits <- lengths(centroid_in_shape) > 0
    
    # only build for when centroid math is once
    # and centroid is in a shape tirggerd
    if (any(centroid_hits)) {
      index <- which(centroid_hits)
      centroid_rows <- tibble(
        layer_1_id = missed$geography_id[index],
        layer_1_name = missed$geography_shape_name[index],
        layer_2_id= layer_2$geography_id[vapply(centroid_in_shape[index], `[`, integer(1), 1)],
        layer_2_name = layer_2$geography_shape_name[vapply(centroid_in_shape[index], `[`, integer(1), 1)],
        overlap_area = NA_real_,
        weight = 1,
        method = "centroid"
      )
    }
    
    # ---- Failsafe 2 _ Nearest Similar ----
    # if centroid is indicisive for failsafe 2
    # use the nearest equivalent centroid. 
    if (any(!centroid_hits)) {
      index_2 <- which(!centroid_hits)
      
      message(length(index_2), " using nearest similar and equivalent map.")
      
      nearest_shape <- st_nearest_feature(cent[index_2], layer_2)
      
      nearest_rows <- tibble(
        layer_1_id    = missed$geography_id[index_2],
        layer_1_name  = missed$geography_shape_name[index_2],
        layer_2_id    = layer_2$geography_id[nearest_shape],
        layer_2_name  = layer_2$geography_shape_name[nearest_shape],
        overlap_area = NA_real_,
        weight       = 1,
        method       = "nearest"
      )
    }
  }
  
  # ---- combine ----
  crosswalk <- bind_rows(areal, centroid_rows, nearest_rows) %>%
    arrange(layer_1_id, desc(weight))
  

  # ---- summary ----
  # tracking the methods used on each layer shape file
  # IE centroid, area, etc.
  method_summary <- crosswalk %>%
    distinct(layer_1_id, method) %>%
    count(method, name = "n_source_units") %>%
    pivot_wider(
      names_from = method, 
      values_from = n_source_units,
      values_fill = 0
    )
  
  # ---- excel output creation ----
  # filename input is trigger
  if (!is.null(xlsx_filename)) {
    
    wb <- wb_workbook()
    
    header_style <- create_cell_style(
      textDecoration = "bold",
      fgFill = "#D9E1F2",
      border = "bottom", 
      fontName = "Arial"
    )
    
    add_sheet <- function(wb, name, data) {
      wb$add_worksheet(name)
      wb$add_data(sheet = name, x = data, col_names = TRUE, headerStyle = header_style)
      wb$freeze_pane(sheet = name, firstRow = TRUE)
      wb$set_col_widths(sheet = name, cols = seq_len(ncol(data)), widths = "auto")
    }
    
    add_sheet(wb, "Crosswalk", as.data.frame(crosswalk))
    add_sheet(wb, "MethodSummary", as.data.frame(method_summary))
    
    wb$save(xlsx_filename, overwrite = TRUE)
  }
  
  # ---- funtion return ----
  invisible(list(
    crosswalk = crosswalk,       
    method_summary = method_summary,  
    checks = wsum,            
    source_shape = layer_1,
    target_shape = layer_2,
    state_shape = state_shape,
    params = list(
      state = state, 
      full_state = full_state,
      level_1 = level_1, 
      level_2 = level_2,
      year = year
    )
    
  ))
}


