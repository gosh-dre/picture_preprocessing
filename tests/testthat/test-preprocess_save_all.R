version <- 1
setter("version", version)
config_yaml <- system.file("config", "config.yaml", package = "preprocessing")
config <- config::get(config = "test", file = config_yaml)
setter("config", config)

test_that("check_folders_have_rdvs correct input", {
  config <- getter("config")
  path <- file.path(config$root_path)
  folders <- get_folders(path)
  output_lst <- check_folders_have_rdvs(path, folders)
  print("output_lst")
  print(output_lst)
  testthat::expect_equal(unlist(output_lst[["checked_folders"]][1]), "TestData")
  testthat::expect_equal(unlist(output_lst[["rdvs_with_info"]][1]), "TestData")
})

test_that("check_folders_have_rdvs no input", {
  path <- file.path(config$root_path, "Empty")
  folders <- get_folders(path)
  output_lst <- check_folders_have_rdvs(path, folders)
  expected <- list('checked_folders'=list(),'rdvs_with_info'=list())
  print(output_lst)
  testthat::expect_equal(output_lst[["checked_folders"]], expected[["checked_folders"]])
})

test_that("check make_path gives correct filepaths", {
  root_path <- "/test"
  folder <- "dataset"
  version <- getter("version")
  full_path <- make_paths(root_path, folder)
  expected_output <- list(
    rdv_folder="/test/dataset",
    data_dir="/test/dataset/DataExtraction",
    real_data="/test/dataset/DataExtraction/CSVs",
    prepros_real_data="/test/dataset/DataExtraction/PreprocessedCSV",
    dummy_data="/test/dataset/DataExtraction/DummyCSVs",
    prepros_dummy_data="/test/dataset/DataExtraction/DummyPreprocessedCSV"
  )
  testthat::expect_equal(full_path, expected_output)
})

test_that("check make_path no folder", {
  root_path <- "/test"
  folder <- NULL
  full_path <- make_paths(root_path, folder)
  expected_output <- list(
    rdv_folder=character(0),
    data_dir=character(0),
    real_data=character(0),
    prepros_real_data=character(0),
    dummy_data=character(0),
    prepros_dummy_data=character(0)
  )
  testthat::expect_equal(full_path, expected_output)
})

test_that("check make_path no root_path", {
  root_path <- NULL
  folder <- "dataset"
  full_path <- make_paths(root_path, folder)
  expected_output <- list(
    rdv_folder=character(0),
    data_dir=character(0),
    real_data=character(0),
    prepros_real_data=character(0),
    dummy_data=character(0),
    prepros_dummy_data=character(0)
  )
  testthat::expect_equal(full_path, expected_output)
})
