# config_yaml <- file.path("tests", "TestData", "config.yaml")
config_yaml <- system.file("config", "config.yaml", package = "preprocessing")

print(config_yaml)
config <- config::get(config = "test", file = config_yaml)
setter("config", config)
version <- 1
setter("version", version)

df_pde <- dummyData::dmv_caboodle_patient_demographics
df_dia <- dummyData::dmv_caboodle_patient_diagnoses
df_med_admins <- dummyData::dmv_caboodle_patient_medication_admins
df_med_orders <- dummyData::dmv_caboodle_patient_medication_orders

test_that("diagnosis patient merge", {
  set.seed(42)

  df_dia <- df_dia %>%
        dplyr::mutate(across(c(project_id, diag_local_code, start_datetime),sample)) %>%
    dplyr::filter(project_id %in% c("DM-000001","DM-000002"))


  df_out <- df_dia %>%
    head(n = 1000) %>%
    dplyr::select(project_id, diag_local_code, start_datetime) %>%
    find_to_merge_all()


  # Testing that the grouping is correct
  lst <- c()
  for (pid in unique(df_out$project_id)) {

    df_pid <- df_out %>%
      dplyr::filter(project_id == pid)

    df_pid_std <- unique(df_pid$start_datetime)

    for (dlc in unique(df_pid$diag_local_code)) {

      df_dlc <- df_pid %>%
        dplyr::filter(diag_local_code == dlc)

      if (nrow(df_dlc) <= 1) next

      testthat::expect_s3_class(df_dlc$end_datetime[[1]], "POSIXct")


      for (idx in 2:nrow(df_dlc)) {
        n_since_prev <- sum(df_pid_std > df_dlc$start_datetime[[idx-1]] & df_pid_std < df_dlc$start_datetime[[idx]])
        lst <- c(n_since_prev, lst)
      }
    }
  }
  lst_frnt <- head(lst,10)
  lst_tail <- tail(lst,10)

  testthat::expect_equal(lst_frnt, c(7,37,15, 4,21,75,60,10,53,24))
  testthat::expect_equal(lst_tail, c(3,15,11,20,19,2,13,232,163,67))

})


test_that("load_rdvs", {
  full_data_dir <- file.path(config$root_path, "TestData", "DataExtraction", "CSVs")
  print("CONFIG")
  print(config)
  print("config root path")
  print(config$root_path)
  test_rdvs <- load_rdvs(full_data_dir)
  rdv_list <- sort(c("filename", "group",
                "type"))
  testthat::expect_equal(length(test_rdvs), 3)
  testthat::expect_equal(sort(names(test_rdvs)), rdv_list)
})

skip(message = "Not working have added a ticket to fix")
test_that("preprocess_rdvs", {

  df_pde <- head(df_pde, 20)
  df_dia <- head(df_dia, 20)
  df_med_admins <- head(df_med_admins, 20)
  df_med_orders <- head(df_med_orders, 20)


  filename <- list(df_pde,
               df_dia,
               df_med_admins,
               df_med_orders)
  type <- list("patient_demographics",
               "patient_diagnoses",
               "medication_admins",
               "medication_orders")
  df <- data.frame(
    filename = c(df_pde,
                 df_dia,
                 df_med_admins,
                 df_med_orders),
    type = c("patient_demographics",
             "patient_diagnoses",
             "medication_admins",
             "medication_orders"),
    group = "testdata",
    source = "caboodle"
    )

  rdvs <- preprocess_rdvs(df, config$external_data_dir, test="test")
  expected_names <- c("patient_locations", "patient_demographics",
                      "patient_diagnoses", "patient_diagnoses_merged",
                      "medication_admins", "medication_orders")

  testthat::expect_equal(length(rdvs$patient_diagnoses), 19)
  testthat::expect_equal(names(rdvs),expected_names)

})

test_that("add_dia_icd10_hierarchy", {


  df_dia <- df_dia %>%
    head(n = 100) %>%
    dplyr::select(project_id, diag_local_code, start_datetime)


  df_dia_icd_10 <- df_dia %>%
    # Tag each diagnosis with ICD-10 chapter/section/etc
    add_dia_icd10_hierarchy(config$external_data_dir)

  testthat::expect_equal(head(df_dia_icd_10$icd10_category_code,10),
                          c("N18", "D63", "Q64", "Z49", "Z95", "Z88",
                              "N04", "Z88", "N04", "N18"))


})

test_that("test check_dummy correct", {
  dummy_label <- "Dummy"
  output <- check_dummy(dummy_label)
  testthat::expect_equal(output, TRUE)
})

test_that("test check_dummy correct", {
  dummy_label <- "Test"
  output <- check_dummy(dummy_label)
  testthat::expect_equal(output, FALSE)
})
