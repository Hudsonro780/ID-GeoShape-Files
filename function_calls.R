# ---- Header ----
#
# Script to show the relevant functions and their calls
# Used for:
# - road_feature_flagging.R
# - Geo_shapefile_Crosswalks.R
#
# ---- Sourcing ----

source("road_feature_flagging.R")
source("Geo_Shapefile_Crosswalks.R")



# ---- Function Calls ----

# ---- >> Road Feature ----

result <- flag_geo_shape_road(
  road          = "", # use the relevant road name here.
  state         = "", #state abbreviation
  full_state    = "", #state full name
  axis          = "", # Axis used: NS or EW (NS for lat, long with EW)
  flag_side     = "", # side you want flagged (N,S,W,E)
  year          = 2020,# DONT CHANGE - tigris has specific years
  xlsx_filename = "", # output excel file name (end with .xlsx or it breaks)
  main_name     = "" # map name for labels use (State | Road | Flagged Dir) as template
)



# ---- >> Geo Crosswalk Creation ----

#current options for:
# levels:
#   - zcta
#   - bg
#   - tract
#   - county
#   - place

# ZCTA -> block group (the messy non-nesting case)
# Doing Zip codes to CBGs. not clean. Zips are national level
# not clean nesting. 
# multiple weighting scenarios
zcta_to_bg <- build_geo_crosswalk(
  state         = "WY", # state abbr
  full_state    = "Wyoming", #state full
  level_1       = "bg", # Geolayer 1 (granular)
  level_2       = "zcta", # geolayer 2 - larger
  year          = 2020,
  weight_basis  = "area",
  xlsx_filename = "WY_cbg_zip_crosswalk.xlsx" # excel file name (end with)
)

# Taking CBG within counties
# should be a clean mapping. both are state limited
bg_to_county <- build_geo_crosswalk(
  state      = "RI",
  full_state = "Rhode Island",
  level_1    = "bg",
  level_2    = "county",
  year       = 2020,
  weight_basis  = "area",
  xlsx_filename = "RI_cbg_county_crosswalk.xlsx"
)


