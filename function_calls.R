# ---- Header ----
#
# Script to show the relevant functions and their calls
# Used for:
# - road_feature_flagging.R
# - Geographical Crosswalk File
#
# ---- Sourcing ----

source("road_feature_flagging.R")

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