#' Loops through all subfolders and preprocesses all csv files (from preprocess.R)
#' These are then converted into parquet files (csv_to_parquet.R). Uses parent folder
#' from config file.
#'
#' Note two key variables used across scripts are defined here:
#' version int; version number of the rdvs to be processed
#' folders list; list of folder names to process
#'
#' @param conf_to_load string; denotes what config to load from the config yaml file
#' @param method_call string; specifies what function is run either preprocessing,
#' converting csv to parquet or both
#' @param processed_csvs string; remove processed csvs or keep
#'
#' @family process_csvs_and_parquet
#' @export
run_rdv <- function(method_call="all", type="", conf="default", processed_csvs=""){
  print(processed_csvs)
  Sys.setenv(R_CONFIG_ACTIVE = conf)
  config <- config::get()
  if(tolower(type)=="test"){
    path <- file.path(config$test_root_path)
    external_data_dir <- config$external_data_dir
  }
  else{
    path <- file.path(config$root_path)
    external_data_dir <- config$external_data_dir

    log_folder <- file.path(getwd(),"log")
    if (!dir.exists(log_folder)) {
      dir.create(log_folder)
    }
    log_file <- file.path(log_folder,"logfile.log")
    logger::log_formatter(logger::formatter_glue_or_sprintf)
    logger::log_warnings()
    logger::log_threshold("TRACE")
    logger::log_layout(logger::layout_json())
    logger::log_appender(logger::appender_file(log_file))

  }
  config <- config::get(config = conf_to_load, file = config_yaml)
  setter("config", config)
  file_paths_made <- FALSE
  setter("file_paths_made", file_paths_made)
  path <- file.path(config$root_path)
  external_data_dir <- config$external_data_dir

  log_folder <- file.path(getwd(),"log")
  if (!dir.exists(log_folder)) {
    dir.create(log_folder)
  }
  log_file <- file.path(log_folder,"logfile.log")
  logger::log_formatter(logger::formatter_glue_or_sprintf)
  logger::log_warnings()
  logger::log_threshold("TRACE")
  logger::log_layout(logger::layout_json())
  logger::log_appender(logger::appender_file(log_file))

  # setting variables needed across multiple functions once
  folders <- config$folders
  version <- config$version
  setter("version", version)
  table_source <- table_source()
  setter("table_source", table_source)

  if(length(folders) == 0){
    folders <- get_folders(path)
  }
  folders_lsts <- check_folders_have_rdvs(path, folders)

  if (tolower(method_call) == "info"){
    get_rdv_info(folders_lsts, path, method_call)
  }
  else if (tolower(method_call) == "preprocess"){
    process_csvs(path, folders_lsts, external_data_dir)
  } else if (tolower(method_call) == "parquet"){
    convert_to_parquet(path, folders_lsts, processed_csvs)
  } else {
    process_csvs_and_parquet(path, folders_lsts, external_data_dir, processed_csvs)
  }
  # make it so this can be run on its own
}

#' Loops through all subfolders and preprocesses all csv files and removes
#' pii based on list of columns
#'
#' @param path string; path where RDV datasets are stored
#' @param folders_lsts list; lit of folders that contain RDVs
#' @param external_data_dir string; path where external data is stored
#'
#' @examplesIf interactive()
#' process_csvs("/test", checked_folders, config$external_data_dir)
#'
#' @family process_csvs_and_parquet
#' @noRd
process_csvs <- function(path, folders_lsts, external_data_dir){
  config <- getter("config")
  if(config$pii_cols == "xml"){
    process_csvs_with_xml(path, folders_lsts, external_data_dir)
  }
  else{
    process_csvs_pii_list(path, folders_lsts, external_data_dir)
  }
}

#' Loops through all subfolders and preprocesses all csv files and removes
#' pii based on list of columns
#'
#' @param path string; path where RDV datasets are stored
#' @param folders_lsts list; lit of folders that contain RDVs
#' @param external_data_dir string; path where external data is stored
#'
#' @examplesIf interactive()
#' process_csvs("/test", checked_folders, config$external_data_dir)
#'
#' @family process_csvs_and_parquet
#' @noRd
process_csvs_pii_list <- function(path, folders_lsts, external_data_dir){
  config <- getter("config") # why is this needed here?
  for(i in folders_lsts[["checked_folders"]]){
    make_paths(path, i)
    path_list <- getter("path_list")
    rdv_files <- load_rdvs(path_list$real_data)
    rdvs <- preprocess_rdvs(rdv_files, external_data_dir)
    rdvs <- dump_id_list(rdvs, config$pii_cols)
    save_rdvs_csv(rdvs, "PreprocessedCSV", i)

    dummy_files <- load_rdvs(path_list$dummy_data)
    dummy_rdvs <- preprocess_rdvs(dummy_files, external_data_dir)
    save_rdvs_csv(dummy_rdvs, "DummyPreprocessedCSV", i)
  }
}

#' Loops through all subfolders and preprocesses all csv files and removes
#' pii based on column definitions in dataset rdv xml files.
#'
#' @param path string; path where RDV datasets are stored
#' @param folders_lsts list; lit of folders that contain RDVs
#' @param external_data_dir string; path where external data is stored
#'
#' @examplesIf interactive()
#' process_csvs("/test", checked_folders, config$external_data_dir)
#'
#' @family process_csvs_and_parquet
#' @noRd
process_csvs_with_xml <- function(path, folders_lsts, external_data_dir){
  config <- getter("config")
  for(i in folders_lsts[["checked_folders"]]){
    make_paths(path, i)
    path_list <- getter("path_list")
    rdv_files <- load_rdvs(path_list$real_data)
    rdv_xml <- gsub(".csv", ".xml", rdv_files$filename)
    pii_lst <- get_all_pii(rdv_xml)
    rdvs <- preprocess_rdvs(rdv_files, external_data_dir)
    rdvs <- dump_id_xml(rdvs, pii_lst)
    save_rdvs_csv(rdvs, path_list$data_dir, path_list$prepros_real_data)

    dummy_files <- load_rdvs(path_list$dummy_data)
    dummy_rdvs <- preprocess_rdvs(dummy_files, external_data_dir)
    save_rdvs_csv(dummy_rdvs, path_list$data_dir, path_list$prepros_dummy_data)
  }
}

#' Loops through all preprocessed folders and converst CSV files into parquet.
#'
#' @param path string; path where RDV datasets are stored
#' @param folders_lsts list; lit of folders that contain RDVs
#' @param processed_csvs string; string determining how processed csv folders will be handled
#'
#' @examplesIf interactive()
#' convert_to_parquet("/test", checked_folders)
#'
#' @family process_csvs_and_parquet
#' @noRd
convert_to_parquet <- function(path, folders_lsts, processed_csvs){
  if((getter("file_paths_made") == FALSE)){
    get_filepaths_for_parquet(path, folders_lsts)
  }
  path_list <- getter("path_list")
  version <- getter("version")
  mk_parquet_folders(path, folders_lsts[["checked_folders"]])
  for(i in folders_lsts[["checked_folders"]]){
    csv_to_parquet(path_list$prepros_real_data, file.path(path_list$rdv_folder, "Parquet"))
    csv_to_parquet(path_list$prepros_dummy_data, file.path(path_list$rdv_folder, "DummyParquet"))
    if(processed_csvs=="remove"){
      removed_processed_csvs(path_list)
    }
  }
}

#' Loops through all preprocessed folders and makes the file paths.
#'
#' @param path string; path where RDV datasets are stored
#' @param folders_lsts list; lit of folders that contain RDVs
#'
#' @examplesIf interactive()
#' convert_to_parquet("/test", checked_folders)
#'
#' @family process_csvs_and_parquet
#' @noRd
get_filepaths_for_parquet <- function(path, folders_lsts){
  for(i in folders_lsts[["checked_folders"]]){
    make_paths(path, i)
  }
}

#' Runs process_csvs_ ad convert_to_parquet to take raw  CSV RDVs into processed parquet RDVs
#'
#' @param path string; path where RDV datasets are stored
#' @param folders_lsts list; lit of folders that contain RDVs
#' @param external_data_dir string; path where external data is stored
#' @param processed_csvs string; string determining how processed csv folders will be handled
#'
#' @family process_csvs_and_parquet
#' @noRd
process_csvs_and_parquet <- function(path, folders_lsts, external_data_dir, processed_csvs){
  process_csvs(path, folders_lsts, external_data_dir)
  convert_to_parquet(path, folders_lsts, processed_csvs)
}

#' Make a list of the top level child folders
#'
#' @param root_path rootpath; root path where RDV datasets are stored
#'
#' @return folders list; list of child folders/files one level down
#'
#' @examplesIf interactive()
#' get_folders("/test")
#'
#' @family process_csvs_and_parquet
#' @noRd
get_folders <- function(root_path){
  folders <- list.files(root_path, recursive = FALSE)
  folders
}

#' Loops through a list of folders and sees if "DataExtraction" is in each folder.
#' If it is the folder is added to an output list of folders that contain RDVs
#'
#' @param path string; file path of RDV dataset to process
#' @param folder_list list; list of folders with RDV files in CSV format
#'
#' @return output_lst list; list of 1 list is folders with DataExtraction the other
#'                          list of folders with DataProfile
#'
#' @examplesIf interactive()
#' check_folders_have_rdvs("/test", folders)
#'
#' @family process_csvs_and_parquet
#' @noRd
check_folders_have_rdvs <- function(path, folder_lst) {
  checked_folders <- list()
  rdvs_with_info <- list()
  for(i in folder_lst){
    checked_folders <- c(checked_folders,
                         check_files(i, file.path(path, i)))
    rdvs_with_info <- c(rdvs_with_info,
                        check_child_folder_names(i, file.path(path, i, "DataExtraction"),
                                                 "DataProfile"))
  }
  checked_folders <- unique(checked_folders)
  rdvs_with_info <- unique(rdvs_with_info)
  output_lst = list(checked_folders=checked_folders, rdvs_with_info=rdvs_with_info)
  output_lst
}

#' Check if csvs are in child folders
#'
#' @param rdv_name string; RDV datase name
#' @param path string; root folder path
#'
#' @return output string; RDV name (if target_folder has been found)
#'
#' @family process_csvs_and_parquet
#' @noRd
check_files <- function(rdv_name, path){
  output <- NULL
  rdv_file <- paste0("^", rdv_name, ".*\\.csv$")
  file_list <- list.files(path,  recursive = TRUE)
  if(length(file_list) > 3){
    output <- rdv_name
  }
  output
}

#' Check if a child folder is in a parent folder
#'
#' @param rdv_name string; RDV datase name
#' @param path string; root folder path
#' @param target_folder string; child folder of interest
#'
#' @return output string; RDV name (if target_folder has been found)
#'
#' @examplesIf interactive()
#' check_child_folder_names("test, /test", "DataProfile")
#'
#' @family process_csvs_and_parquet
#' @noRd
check_child_folder_names <- function(rdv_name, path, target_folder) {
  output <- NULL
  subfolders <- list.files(path, recursive = FALSE)
  subfolder_name <- subfolders[length(subfolders)]
  if(target_folder %in% subfolders){
    output <- rdv_name
  }
  output
}

#' Make all paths needed
#'
#' @param path string; file path of RDV dataset to process
#' @param folder string; the name of the rdv dataset
#'
#' @return path_list list; list of filepaths used in the preprocess
#' and parquet functions.
#'
#' @examplesIf interactive()
#' make_paths("/test", "TestData")
#'
#' @family process_csvs_and_parquet
#' @noRd
make_paths <- function(path, folder){
  # details specified in yaml, load the yam, get version that matches version and build the
  # complete path list
  version <- getter("version")
  if(version==2){
    version_info_name <- "two"
  }else{
    version_info_name <- "one"
  }

  version_yaml <- system.file("config", "version_details.yaml", package = "preprocessing")
  version_info <- yaml::read_yaml(version_yaml)
  rdv_folder <- file.path(path, folder)
  data_dir <- file.path(rdv_folder, unlist(unname(version_info[version_info_name][[1]][1])))
  real_data <- file.path(data_dir, unlist(unname(version_info[version_info_name][[1]][2])))
  prepros_real_data <- file.path(data_dir, unlist(unname(version_info[version_info_name][[1]][3])))
  dummy_data <- file.path(data_dir, unlist(unname(version_info[version_info_name][[1]][4])))
  prepros_dummy_data <- file.path(data_dir, unlist(unname(version_info[version_info_name][[1]][5])))
  path_list <- list(rdv_folder=rdv_folder, data_dir=data_dir,
                    real_data=real_data, prepros_real_data=prepros_real_data,
                    dummy_data=dummy_data, prepros_dummy_data=prepros_dummy_data)
  file_paths_made <- TRUE
  setter("file_paths_made", file_paths_made)
  setter("path_list", path_list)
  path_list <- getter("path_list")
}

#' Makes subfolders to save parquet files both real and dummy data
#'
#' @param path string; root folder path
#' @param folders_lsts list; list of folders with RDV files in CSV format
#'
#' @examplesIf interactive()
#' mk_parquet_folders("/test", folder_list)
#'
#' @family process_csvs_and_parquet
#' @noRd
mk_parquet_folders <- function(path, folders_lsts) {
  for (i in folders_lsts){
    if (!(file.exists(file.path(path, i, "Parquet")))){
      dir.create(file.path(path, i, "Parquet"))
    }
    if (!(dir.create(file.path(path, i, "DummyParquet")))){
      dir.create(file.path(path, i, "DummyParquet"))
    }
  }
}

#' Removes prepossessed CSVs and Dummy CSVs as only used to make preprossessed
#' parquet files.
#'
#'
#' @family process_csvs_and_parquet
#' @noRd
removed_processed_csvs <- function(){
  path_list <- getter("path_list")
  if (file.exists(path_list$prepros_real_data)){
    unlink(path_list$prepros_real_data, recursive = TRUE)
  }
  if (file.exists(path_list$prepros_dummy_data)){
    unlink(path_list$prepros_dummy_data, recursive = TRUE)
  }
}
