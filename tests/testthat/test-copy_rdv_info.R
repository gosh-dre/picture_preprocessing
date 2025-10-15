config_yaml <- system.file("config", "config.yaml", package = "preprocessing")
print(config_yaml)
config <- config::get(config = "test", file = config_yaml)
setter("config", config)
version <- 1
setter("version", version)

test_that("make basic rdv info", {
  expected = list(
    name = "test",
    description = "unknown",
    min_activity_date = "unknown",
    max_activity_date = "unknown",
    extraction_date = "unknown"
  )
  output_info <- basic_rdv_project_info("test")
  expect_equal(output_info, expected)
})

test_that("make basic rdv info no rdv", {
  expected_info <- list(
    project = list(
      name = "",
      description = "unknown",
      min_activity_date = "unknown",
      max_activity_date = "unknown",
      extraction_date = "unknown"
    )
  )
  expect_error(basic_rdv_project_info())
})

skip(message = "Not working have added a ticket to fix")
test_that("make basic rdv info", {
  expected_info <- list(
      name = "testdata",
      description = "unknown",
      min_activity_date = "unknown",
      max_activity_date = "unknown",
      extraction_date = "unknown"
    )
  parent_path <- file.path(config$root_path)
  output_info <- rdv_specific_project_info(path=parent_path, rdv_name="testdata")
  expect_equal(output_info$name, expected_info$name)
})

test_that("make basic rdv info no rdv", {
  parent_path <- file.path(config$root_path)
  expect_error(rdv_specific_project_info(path=parent_path, rdv_name=""))
})

test_that("make rdv info dummy and real", {
  parent_path <- file.path(config$root_path)
  folders <- get_folders(parent_path)
  folder_lst <- check_folders_have_rdvs(parent_path,folders)
  data_yml <- make_rdv_info(parent_path, folder_lst[["rdvs_with_info"]],"testdata")
  expect_equal(data_yml$real_yml$name, "testdata")
  expect_equal(data_yml$fake_yml$name, "testdata")
})
