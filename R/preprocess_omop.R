#' Main function used to get OMOP data and turn into parquet files ready for PICTURE
#
#' @param conf str; main config type to load
#' converting csv to parquet or both
#'
#' @examplesIf interactive()
#' run(,"all")
#'
#' @family omop
#' @export
omop_to_parquet <- function(conf="default"){
  Sys.setenv(R_CONFIG_ACTIVE = conf)
  config_yaml <- system.file("config", "config.yaml", package = "preprocessing")
  config <- config::get(config = conf, file = config_yaml)
  external_data_dir <- config$external_data_dir


  cdmSchema <- ""
  writeSchema <- ""
  prefix <- ""

  for(i in config$omop){
    file <- system.file("config", i, package = "preprocessing")
    omop_config <- yaml::yaml.load_file(file)
    concept_ids <- omop_config$project$concept_ids
    start_date <- omop_config$project$start_date
    end_date <- omop_config$project$end_date
    cdm <- connect_to_omop(cdmSchema, writeSchema, prefix)
    cohort <- make_cohort(concept_ids, start_date, end_date, cdm)
    patients <- cohort_to_patient_list(cohort)
    rdvs <- omop_to_rdv(omop_config, cdm, patients, external_data_dir)
    rdvs <- post_process_rdvs_cols(rdvs, omop_config)
    save_to_parquet(rdvs, omop_config)
  }
}

#' Connect to the OMOP database and returns OMOP tables
#
#' @param cdmSchema str;
#' @param writeSchema str;
#' @param prefix str;
#'
#' @return cdm cdm_reference; List of OMOP tables
#'
#' @family omop
#' @noRd
connect_to_omop <- function(cdmSchema, writeSchema, prefix){
  logger::log_info('Connecting to OMOP db')
  con <- DBI::dbConnect(odbc::odbc(),
                        Driver   = "",
                        Server   = "",
                        Database = "",
                        TrustServerCertificate="",
                        Authentication = "")
  cdm <- CDMConnector::cdmFromCon(con = con,
                                  cdmSchema = cdmSchema,
                                  writeSchema = c(schema = writeSchema,
                                                  prefix = prefix))
  cdm
}

#' Make an OMOP cohort based on cohorts in OMOP config file
#
#' @param concept list; list of OMOP concepts to search for
#' @param start_date str; Cohort start date
#' @param end_date str; Cohort end date
#' @param  cdm cdm_reference; List of OMOP tables
#'
#' @return cohort; omop cohort table
#'
#' @family omop
#' @noRd
make_cohort <- function(concept, start_date, end_date, cdm){
  logger::log_info('Making a cohort')
  cohort <- CohortConstructor::conceptCohort(cdm = cdm,
                                             conceptSet = list(cohort = c(concept)),
                                             name = "cohort") %>%
    CohortConstructor::requireInDateRange(
      dateRange = as.Date(c(start_date,end_date))
    )
  cohort
}

#' Make an OMOP cohort based on cohorts in OMOP config file
#
#' @param cohort cdm_reference; table of OMOP cohort
#'
#' @return person_list list; list of patients found in the OMOP cohort
#'
#' @family omop
#' @noRd
cohort_to_patient_list <- function(cohort){
  logger::log_info('Making patient list')
  print("making patient list")
  cohort_df <- cohort %>%
    dplyr::collect()
  person_list <- cohort_df$subject_id
  person_list
}

#' Make a demographics dataframe based on patient list and with columns formatted for PICTURE
#
#' @param cdm cdm_reference; table of OMOP concepts
#' @param person_list list; list of patients in OMOP cohort
#'
#' @return demo dataframe; demographics dataframe
#'
#' @family omop
#' @noRd
get_demographics <- function(cdm, person_list){
  logger::log_info('Get demographics')
  print("get demographics")
  demo <- cdm$person%>%
    dplyr::left_join(cdm$concept %>%
                       dplyr::select("concept_id", "concept_name"),
                     by = c("gender_concept_id" = "concept_id")) %>%
    dplyr::left_join(cdm$concept %>%
                       dplyr::select("concept_id", "concept_name"),
                     by = c("race_concept_id" = "concept_id")) %>%
    dplyr::left_join(cdm$concept %>%
                       dplyr::select("concept_id", "concept_name"),
                     by = c("ethnicity_concept_id" = "concept_id")) %>%
    dplyr::left_join(cdm$concept %>%
                       dplyr::select("concept_id", "concept_name"),
                     by = c("race_source_concept_id" = "concept_id")) %>%
    dplyr::filter(person_id %in% person_list) %>%
    dplyr::left_join(cdm$death %>%
                       dplyr::select("person_id", "death_date"),
              by = c("person_id" = "person_id")) %>%
    dplyr::rename(sex_name = concept_name.x,
           ethnicity_name = concept_name.y,
           birth_date = birth_datetime,
           ethnicity_nat_code = race_source_concept_id) %>%
    dplyr::mutate(deceased_flag = case_when(
      is.na(death_date) ~ NA_character_,
      TRUE ~ "deceased"
    )) %>%
    dplyr::collect()
  demo <- demo %>%
    dplyr::mutate(birth_date = safe.as.POSIXct(birth_date))
  demo
}

#' Make an condition table based on cohorts in OMOP config file and the ICD10 codes added
#
#' @param cdm cdm_reference; table of OMOP concepts
#' @param person_list list; list of patients in OMOP cohort
#' @param external_data_dir str; path to the external data directory
#'
#' @return cond dataframe; condition dataframe
#'
#' @family omop
#' @noRd
get_condition <- function(cdm, person_list, external_data_dir){
  logger::log_info('Getting condition (diagnosis)')
  print("getting condition (diagnosis)")
  cond <- omop_domain_to_df(cdm, "condition_occurrence", "condition_concept_id", person_list)
  # changed column name so it works with existing pre-processing functions.
  # changing back to make it clear this is omop not rdv
  colnames(cond)[colnames(cond) == 'condition_source_value'] <- 'diag_local_code'
  cond <- cond %>%
    # Tag each diagnosis with ICD-10 chapter/section/etc
    add_dia_icd10_hierarchy(external_data_dir)
  colnames(cond)[colnames(cond) == 'diag_local_code'] <- 'condition_source_value'
  cond
}

#' Makes dataframes from cdm and patient list
#
#' @param cdm cdm_reference; table of OMOP concepts
#' @param config list; omop config
#' @param person_list list; list of patients in OMOP cohort
#' @param external_data_dir str; path to the external data directory
#'
#' @return rdvs list; list of rdv dataframes
#'
#' @family omop
#' @noRd
omop_to_rdv <- function(config, cdm, person_list, external_data_dir){
  rdvs <- list()
  for(i in names(config$project$table)){
    switch(i,
           patients = rdvs[["patients"]] <- get_demographics(cdm, person_list),
           condition_occurrence = rdvs[["condition_occurrence"]] <- get_condition(cdm, person_list, external_data_dir),
           procedure_occurrence = rdvs[["procedure_occurrence"]] <- omop_domain_to_df(cdm, "procedure_occurrence", "procedure_concept_id", person_list))
  }
  rdvs
}

#' Generic function to turn query an omop table and convert to dataframe
#
#' @param cdm cdm_reference; table of OMOP concepts
#' @param domain_name str; name of OMOP table to extract
#' @param cohort_id_name str; cohort name to use to merge concept table onto
#' @param person_list list; list of patients in OMOP cohort
#'
#' @return df dataframe; processed dataframe
#'
#' @family omop
#' @noRd
omop_domain_to_df <- function(cdm, domain_name, cohort_id_name, person_list){
  print(paste0("getting ", domain_name))
  df <- cdm[[domain_name]] %>%
    dplyr::filter(person_id %in% person_list) %>%
    merge(cdm$concept, by.x = cohort_id_name, by.y = "concept_id") %>%
    dplyr::collect()
  df
}

#' Convert OMOP measurement table to a dataframe that includes measurement_concept_id
#' and unit_concept_id
#
#' @param cdm cdm_reference; table of OMOP concepts
#' @param person_list list; list of patients in OMOP cohort
#'
#' @return df dataframe; diagnosis dataframe
#'
#' @family omop
#' @noRd
omop_measurement_to_df <- function(cdm, person_list){
  print("getting measurement")
  df <- cdm$measurement %>%
    dplyr::filter(person_id %in% person_list) %>%
    merge(cdm$concept, by.x = "measurement_concept_id", by.y = "concept_id") %>%
    merge(cdm$concept, by.x = "unit_concept_id", by.y = "concept_id") %>%
    dolyr::rename(measurement = concept_name.x, unit = concept_name.y) %>%
    dplyr::collect()
  df
}

#' Post process rdvs to make them work in PICTURE
#
#' @param rdvs cdm_reference; table of OMOP concepts
#' @param omop_config list; list of OMOP config variables
#'
#' @return rdvs list; list of rdv dataframes
#'
#' @family omop
#' @noRd
post_process_rdvs_cols <- function(rdvs, omop_config){
  print("post processing columns")
  for(i in names(omop_config$project$table)){
    rdvs[[i]] <- filter_df(rdvs[[i]], omop_config$project$table[[i]])
    rdvs[[i]] <- rename_date_cols(rdvs[[i]], omop_config$project$table[[i]])
    rdvs[[i]] <- dplyr::rename(rdvs[[i]], project_id = person_id)
    rdvs[[i]] <- dplyr::as_tibble(rdvs[[i]])
  }
  rdvs
}

#' Filter rdv to columns specified in the OMOP config file
#
#' @param cdm cdm_reference; table of OMOP concepts
#' @param person_list list; list of patients in OMOP cohort
#' @param external_data_dir str; path to the external data directory
#'
#' @return demo dataframe; diagnosis dataframe
#'
#' @family omop
#' @noRd
filter_df <- function(df, columns){
  df <- df %>% dplyr::select(
    columns
  )
}

#' Rename date columsn to PCITURE format
#'
#' @param df dataframe; rdv dataframe of interest
#' @param cols list; list of patients in OMOP cohort
#'
#' @return df dataframe; rdv dataframe of interest
#'
#' @family omop
#' @noRd
rename_date_cols <- function(df, cols){
  print("renaming date column")
  new_cols <- rename_date_cols_list(cols)
  col_rename_lst <- setNames(cols, new_cols)
  df <- df %>% dplyr::rename(col_rename_lst)
  df
}

#' Takes a list of date columsn and changes the names to PICTURE date columns names
#'
#' @param cols list; table of OMOP concepts
#'
#' @return demo dataframe; diagnosis dataframe
#'
#' @family omop
#' @noRd
rename_date_cols_list <- function(cols){
  position <- grep('_start_date', cols)
  cols[position] <- "start_datetime"
  position <- grep('_end_date', cols)
  cols[position] <- "end_datetime"
  cols
}

#' Save RDVs to parquet with PICTURE filename
#
#' @param rdvs cdm_reference; table of OMOP concepts
#' @param omop_config list; list of OMOP config variables
#'
#' @family omop
#' @noRd
save_to_parquet <- function(rdvs, omop_config){
  output_folder <- omop_config$project$output_folder
  rdv_folder_name <- omop_config$project$name
  output_path = file.path(output_folder, rdv_folder_name)
  dir.create(output_path)
  for(i in names(rdvs)){
    name <- paste(i, ".parquet", sep="")
    name <- paste(rdv_folder_name, "omop", name, sep = "_")
    arrow::write_parquet(rdvs[[i]], file.path(output_path, name))
    name <- paste(i, ".csv", sep="")
    name <- paste(rdv_folder_name, "omop", name, sep = "_")
    readr::write_csv(rdvs[[i]], file.path(output_path, name))
    print(paste0("Saved ",name))
  }
}
