trawl_data_by_haul <- readRDS(here::here("data", "trawl_data_by_haul.rds"))

bridle_acc <- 
  data.frame(
    BRIDLE_HALF_BOBBIN = c(FALSE, FALSE, TRUE, FALSE), 
    SWIVELS = c(TRUE, FALSE, FALSE, FALSE), 
    BRIDLE_CHAIN_AHEAD_OF_DELTA_PLATE = c(TRUE, FALSE, FALSE, TRUE),
    BRIDLE_ACCESSORIES = c("Chain+swivel", "None", "Half-bobbin", "Chain")
  )


n_haul <- 
  dplyr::filter(trawl_data_by_haul, GEAR_ON_BOTTOM == "Yes") |>
  dplyr::inner_join(bridle_acc) |>
  dplyr::select(HAUL, TOTAL_BRIDLE_LENGTH_FT, BRIDLE_OPTION, BRIDLE_ACCESSORIES, BRIDLE_CHAIN_WEIGHT, DOOR_BAIL_POSITION, CODEND, DOOR_SIZE_M2, DOOR_SETTINGS) |>
  unique() |>
  dplyr::group_by(
    `Door size (m2)` = DOOR_SIZE_M2,
    `Bridle design` = BRIDLE_OPTION, 
    `Bridle acc.` = BRIDLE_ACCESSORIES, 
    `Bridle length (ft)` = TOTAL_BRIDLE_LENGTH_FT, 
    `Added weight (kg)` =  BRIDLE_CHAIN_WEIGHT,
    `Bail pos.` = DOOR_BAIL_POSITION, 
    `Towing points` = DOOR_SETTINGS,
    CODEND, 
  ) |>
  dplyr::summarise(n_haul = dplyr::n(), .groups = "drop")


n_trt <- 
  dplyr::filter(trawl_data_by_haul, GEAR_ON_BOTTOM == "Yes") |>
  dplyr::inner_join(bridle_acc) |>
  dplyr::select(HAUL, TOTAL_BRIDLE_LENGTH_FT, BRIDLE_OPTION, BRIDLE_ACCESSORIES, BRIDLE_CHAIN_WEIGHT, DOOR_BAIL_POSITION, CODEND, DOOR_SIZE_M2, DOOR_SETTINGS) |>
  dplyr::group_by(
    `Door size (m2)` = DOOR_SIZE_M2,
    `Bridle design` = BRIDLE_OPTION, 
    `Bridle acc.` = BRIDLE_ACCESSORIES, 
    `Bridle length (ft)` = TOTAL_BRIDLE_LENGTH_FT, 
    `Added weight (kg)` =  BRIDLE_CHAIN_WEIGHT,
    `Bail pos.` = DOOR_BAIL_POSITION, 
    `Towing points` = DOOR_SETTINGS,
    CODEND, 
  ) |>
  dplyr::summarise(n_trt = dplyr::n(), .groups = "drop")

treatment_summary_table <- 
  dplyr::full_join(n_haul, n_trt) |>
  dplyr::mutate(
    n = paste0(n_haul,"/", n_trt)
  ) |>
  dplyr::select(-n_haul, -n_trt) |>
  tidyr::pivot_wider(values_from = "n", names_from = "CODEND", values_fill = "-", names_prefix = "N_")


write.csv(treatment_summary_table, file = here::here("plots", "n_rigging_treatments.csv"), row.names = FALSE)

 
