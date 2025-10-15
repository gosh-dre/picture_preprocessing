# Load the example RDVs

#' Example RDV filepaths for testing etc.
#' @export
config_yaml <- system.file("inst", "config", "config.yaml", package = "picture_preprocessing")

n_max <- 10000
df_pde <- dummyData::dmv_caboodle_patient_demographics
df_dia <- dummyData::dmv_caboodle_patient_diagnoses
df_med_admins <- dummyData::dmv_caboodle_patient_medication_admins
df_med_orders <- dummyData::dmv_caboodle_patient_medication_orders

# safe.as.POSIXct <- function(x) lubridate::as_datetime(x, tz = "")
# df_dia <- df_dia %>%
#   dplyr::mutate(dplyr::across(dplyr::ends_with("_datetime"), safe.as.POSIXct))
