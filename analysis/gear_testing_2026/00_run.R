library(trawlmetrics)
library(akgfmaps)
library(sratio)
library(ggplot2)
library(ggthemes)
library(ggrepel)
library(ggpp)
library(ggnewscale)
library(patchwork)
library(shadowtext)
library(readxl)
library(here)
library(cowplot)
library(mgcv)
library(lubridate)
library(dplyr)
library(tidyr)
library(scales)
library(xml2)
library(glmmTMB)
library(DBI)
library(RSQLite)
library(car)

source(here::here("00_functions.R"))

# Initial data retrieval and wrangling
source(here::here("01_bcs_calibration.R"))
source(here::here("02_bcs_haul_heights.R"))
source(here::here("03_extract_scs_btd.R"))
source(here::here("04_get_catch_data.R")) # Requires AFSC connection
source(here::here("05_combine_datasets.R"))

# Only used at sea
source(here::here("06_bcs_height_one_file.R")) 
source(here::here("07_scala_markers.R"))
source(here::here("08_review_door_trial_blocks.R"))
source(here::here("30_scope_table_review.R"))

source(here::here("09_make_video_db.R")) # Incomplete-- for upcoming meetings

# Gear analysis for tech memo
source(here::here("10_map_tows.R"))
source(here::here("11_haul_plots.R"))
source(here::here("12_door_size_trials.R"))
source(here::here("13_door_angle_trials.R"))
source(here::here("14_bridle_trials.R"))
source(here::here("15_bail_trials.R"))
source(here::here("16_door_pitch_roll.R"))
source(here::here("20_bcs_trials.R"))

# Catch comparison analysis for tech memo
source(here::here("21_lgcp.R"))
source(here::here("50_catch_analysis.R"))

# Addutional files for tech memo
source(here::here("40_compare_geometry.R"))
source(here::here("60_flume_tank_vs_field.R"))
source(here::here("90_cross_depth_thresholds.R"))
source(here::here("91_gear_depth_vs_spread.R"))

