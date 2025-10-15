#' Main function to loop through RDV datasets and calls function to make summary information that
#' is then saved in yaml file.
#'
#' @param folders_lsts string; list of folders with valid RDVs and another list with DataProfile
#' @param path string; rdv dataset path
#' @param method_call string; preprocess method that has been called
#'
#' @examplesIf interactive()
#' get_rdv_info(folders,"/test","info")
#'
#' @family copy_rdv_info
#' @export
get_rdv_info <- function(folders_lsts, path, method_call){
  for(i in folders_lsts[["checked_folders"]]){
    logger::log_info('Saving {i} to rdv_info')
    path_list <- make_paths(path, i)
    data_yml <- make_rdv_info(path, folders_lsts[["rdvs_with_info"]],i)
    if (tolower(method_call)=="preprocess"){
      save_rdv_info(file.path(path_list$prepros_real_data),data_yml$real_yml)
      save_rdv_info(file.path(path_list$prepros_dummy_data),data_yml$fake_yml)
    }
    else{
      save_rdv_info(file.path(path_list$rdv_folder, "Parquet"),data_yml$real_yml)
      save_rdv_info(file.path(path_list$rdv_folder, "DummyParquet"),data_yml$fake_yml)
    }
  }
}

#' Makes a dummy summary file
#
#' @param rdv_name string; rdv dataset name
#'
#' @return project list; list of summary information
#'
#' @examplesIf interactive()
#' run(,"all")
#'
#' @family copy_rdv_info
#' @noRd
basic_rdv_project_info <- function(rdv_name){
  project = list(
    name = rdv_name,
    description = "unknown",
    min_activity_date = "unknown",
    max_activity_date = "unknown",
    extraction_date = "unknown"
  )
  project
}


#' Load DataProfile information yaml and returns summary information
#
#' @param path string; denotes if this is a test run (used by unit tests) or production run
#' @param rdv_name string; RDV dataset name
#'
#' @return project_info list; filst of summary info of a project from yaml made when
#' rdv dataset made
#'
#' @examplesIf interactive()
#' rdv_specific_project_info("/test","test")
#'
#' @family copy_rdv_info
#' @noRd
rdv_specific_project_info <- function(path, rdv_name){
  file <- paste(tolower(rdv_name),"_rdv_visualisation.yaml",sep="")
  data_file_path <- file.path(path, rdv_name, "DataExtraction/DataProfile", file)
  project_info <- yaml::read_yaml(data_file_path)
  project_info <- project_info$project
  project_info
}

#' Loops through all subfolders and preprocesses all csv files (from preprocess.R)
#' These are then converted into parquet files (csv_to_parquet.R). Uses parent folder
#' from config file.
#'
#' Note this uses summary information from the rdv visualisation yaml in rdvs_with_info
#' if there is no information a dummy yaml will be named (see basic_rdv_project_info)
#' that just has the rdv name in it.
#'
#' @param path string; denotes if this is a test run (used by unit tests) or production run
#' @param rdvs_with_info list; list of RDV datasets that have DataProfile folder
#' @param i string; RDV dataset name
#'
#' @return yml_project_lst list; a list of a rdv dataset summary info for real and dummy data
#'
#' @examplesIf interactive()
#' make_rdv_info("/test",folders['rdvs_with_info'], "test")
#'
#' @family copy_rdv_info
#' @noRd
make_rdv_info <- function(path, rdvs_with_info, i){
  fake_yml <- basic_rdv_project_info(i)
  if (i %in% rdvs_with_info){
    logger::log_info('Saving {i} to RDV info')
    real_yml <- rdv_specific_project_info(path,i)
  }
  else{
    logger::log_info('Making dummy rdv info for {i}')
    real_yml <- fake_yml
  }
  yml_project_lst <- list(real_yml=real_yml,fake_yml=fake_yml)
  yml_project_lst
}

#' Checks if a project has real of dummy data and if they do saves summary RDV information to a yaml file .
#'
#' @param path string; rdv dataset path
#' @param rdv_info list; RDV summary information
#'
#' @examplesIf interactive()
#' get_rdv_info(folders,"/test","info")
#'
#' @family copy_rdv_info
#' @noRd
save_rdv_info <- function(path, rdv_info){
  check_files  <- list.files(path)
  if(length(check_files)>0){
    info_file <- file.path(path,"rdv_info.yaml")
    if(!(file.exists(info_file))){
      file.create(info_file)
    }
    yaml::write_yaml(rdv_info,info_file)
  }
}
