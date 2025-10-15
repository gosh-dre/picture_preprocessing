
# t <- function(){system.file("configs", "rdv_code_lookup.csv", package = "preprocessing")}

table_source <-function(){
  version <- getter("version")
  if(version == 1){
    table_source = c("")
  }
  else {
    table_source = c("data")
  }
  table_source
}

# table_sources <- c("caboodle")
# df_rdv_lookup <- readr::read_csv(fn_rdv_lookup, show_col_types = FALSE)



#' Function to load all RDVs for a given speciality
#'
#' @param full_path string; folder path
#'
#' @return rdvs list; list of dataframes of rdvs that have been preprocessed
#'
#' @examplesIf interactive()
#' load_rdvs("/test/DataExtraction/CSVs", "/test/DataExtraction/external", n_max = 1000)
#'
#' @family preprocess
#' @export
load_rdvs <- function(full_path) {
  config <- getter("config")
  version <- getter("version")
  fn_rdv_lookup <- config$rdv_code_lookup

  df_rdv_lookup <- readr::read_csv(fn_rdv_lookup, show_col_types = FALSE)
  setter("df_rdv_lookup", df_rdv_lookup)

  # Get table of all available RDVs in data directory
  all_rdvs <- get_rdvs_in(full_path, version)
  setter("df_rdv_lookup", "")


  selected_rdvs <- unique(all_rdvs$type)


  speciality <- unique(all_rdvs$group)

  # Get available RDVs for the selected speciality
  selected_rdvs <- all_rdvs %>%
    dplyr::filter(
      type %in% selected_rdvs,
      group %in% speciality
    )
  return(selected_rdvs)
}

#' Function to load all RDVs for a given speciality
#'
#' @param data_dir string; input folder path where RDV CSV files are stored
#' @param external_data_dir string; input path where external data types stored
#' @param n_max intiger; rows to use
#' @param test string; indicates if this is a test run
#'
#' @return rdvs list; list of dataframes of rdvs that have been preprocessed
#'
#' @examplesIf interactive()
#' load_rdvs("/test/DataExtraction/CSVs", "/test/DataExtraction/external", n_max = 1000)
#'
#' @family preprocess
#' @export
preprocess_rdvs <- function(selected_rdvs, external_data_dir, n_max = Inf, test=""){
  n <- nrow(selected_rdvs)

  # Nothing to do if none selected
  if (n == 0) return( list() )

  # Load those RDVs in a named list
  rdvs = list()
  df_orders = NULL
  for (idx in seq(n)) {
    logger::log_info('Preprocessing {selected_rdvs[idx,]$filename}')

    # Get RDV details
    rdv <- selected_rdvs[idx,]

    # Load data
    df_name <- paste0(rdv$type)
    if(test == "test"){
      df <- rdv$filename
    }else{
      df <- readr::read_csv(rdv$filename, n_max = n_max)
    }

    # Cast all the datetimes as actual datetimes rather than just dates
    df <- df %>%
      dplyr::mutate(dplyr::across(dplyr::ends_with("_datetime"), safe.as.POSIXct))

    # RDV specific wrangling
    if (all(df_name == "patient_diagnoses")) {
      logger::log_info('Wrangling diagnoses')

      # DIAGNOSES
      # Diagnosis RDV formatting
      df_dia <- df %>%
        # Tag each diagnosis with ICD-10 chapter/section/etc
        add_dia_icd10_hierarchy(external_data_dir)
      df_merged <- df %>%
        # Group concurrent diagnoses into single events with a duration
        dia_concatenate_datetimes() %>%
        # Tag each diagnosis with ICD-10 chapter/section/etc
        add_dia_icd10_hierarchy(external_data_dir)
      rdvs["patient_diagnoses"] <- list(df_dia)
      rdvs["patient_diagnoses_merged"] <- list(df_merged)

    }
    else if (all(df_name == "patient_medication_orders")) {
      logger::log_info('Wrangling medication orders')
      # MEDICATIONS
      df_orders <- df %>%
        dplyr::distinct(project_id,
                        medication_order_id,
                        drug_code,
                        drug_gpi,
                        drug_simple_generic_name,
                        drug_therapeutic_class_name,
                        drug_pharmaceutical_class_name,
                        drug_pharmaceutical_subclass_name)
      #rdvs["df_med_orders"] <- list(df)
    }
    else if (all(df_name == "patient_locations")) {
      logger::log_info('Wrangling locations')
      # read IMD file
      df_imd <- read.csv(paste0(external_data_dir, "/Index_Multiple_Deprivation_LSOA/IMD2019_Index_of_Multiple_Deprivation.csv"))
      df_postcode_districts_travel_dist <- read.csv(paste0(external_data_dir, "/PostcodeCoordinates/df_postcode_districts_travel_dist.csv"))
      df <- df %>%
        dplyr::filter(address_type == "Permanent") %>%
        dplyr::left_join(df_imd, by = c(`LSOA Code` = "LSOA.code..2011.")) %>%
        dplyr::left_join(df_postcode_districts_travel_dist, by = c("postcode" = "pcd_district")) %>%
        # remove thousands separator
        dplyr::mutate(
          imd_rank = as.numeric(
            gsub(",", "", `Index.of.Multiple.Deprivation..IMD..Rank`)
          ),
          imd_decile = `Index.of.Multiple.Deprivation..IMD..Decile`
        )
      rdvs["patient_locations"] <- list(df)
    } else {
      # ALL OTHER RDVs
      rdvs[df_name] <- list(df)
    }

  }

  # Fix meds - this code need reviewing and tidying ???
  # change to patient medications admins
  if (!is.null(df_orders) && nrow(df_orders) > 0 && "patient_medication_admins" %in% names(rdvs)) {
    logger::log_info('Wrangling medication admin')
    rdvs["patient_medication_admins"] <- list(as.data.frame(unname(rdvs["patient_medication_admins"])) %>%
                                                dplyr::left_join(df_orders, by = c("project_id",
                                                                                   "drug_code",
                                                                                   "medication_order_id")))
  } else {
    rdvs["patient_medication_orders"] <- NULL
  }

  rdvs
  print("rdvs")
  print(rdvs)

}

#' Remove columns with known pii (when using costom pii column list)
#'
#' @param rdvs list; list of rdvs as tibbles
#' @param drop_cols_list list; list of column names to remove
#'
#' @examplesIf interactive()
#' check_dummy("/test/DataExtraction/CSVs")
#'
#' @return output_rdvs list; rdvs with PII removed
#'
#' @family preprocess
#' @export
dump_id_list <- function(rdvs, drop_cols_list){
  output_rdvs <- list()
  for(i in names(rdvs)){
    del_cols <- intersect(drop_cols_list, names(rdvs[[i]]))
    output_rdvs[i] <- list(rdvs[[i]] %>% dplyr::select(-dplyr::one_of(del_cols)))
  }
  return(output_rdvs)
}

#' Remove columns with known pii (as defined in RDV dataset xml files)
#'
#' @param rdvs list; list of rdvs as tibbles
#' @param drop_cols_list list; list of column names to remove
#'
#' @examplesIf interactive()
#' check_dummy("/test/DataExtraction/CSVs")
#'
#' @return output_rdvs list; rdvs with PII removed
#'
#' @family preprocess
#' @export
dump_id_xml <- function(rdvs, drop_cols_list){
  output_rdvs <- list()
  names <- names(rdvs)
  for(i in 1:length(rdvs)){
    if(length(drop_cols_list[[names[i]]]) == 1){
      del_cols <- list()
    }
    else{
      del_cols <- intersect(drop_cols_list[[names[i]]], colnames(rdvs[[names[i]]]))
    }
    del_cols <- unlist(del_cols, use.names=FALSE)
    output_rdvs[names[i]] <- list((rdvs[[names[i]]]) %>% dplyr::select(-dplyr::one_of(del_cols)))

  }
  return(output_rdvs)
}

#' Function to extract all the valid-looking RDV CSVs in a directory
#'
#' @param directory string; input directory where RDV CSV files are stored
#' @param version string; version of rdvs
#'
#' @examplesIf interactive()
#' get_rdvs_in("/test/DataExtraction/CSVs")
#'
#' @family preprocess
#' @noRd
get_rdvs_in <- function(directory, version) {
  f_mat = ""
  re <- rdv_regex()
  f_mat <- stringr::str_match(list.files(directory, full.names = TRUE), re)
  colnames(f_mat) <- c("filename","type")
  rdvs_in <- tidyr::as_tibble(f_mat) %>%
    tidyr::drop_na() %>%
    dplyr::filter(!grepl("_group",filename)) %>%
    dplyr::mutate(group = "patient")
  rdvs_in
}

#' Function to find correct rdv files
#'
#'
#' @examplesIf interactive()
#' rdv_regex()
#'
#' @family preprocess
#' @noRd
rdv_regex <- function(){
  df_rdv_lookup <- getter("df_rdv_lookup")
  df_rdv_lookup$rdv_type <- sub("patient_", "", df_rdv_lookup$rdv_type)
  re <- "^.*/*"
  re <- paste0(re, "(", paste0(df_rdv_lookup$rdv_type, collapse = "|"), ")")
  re <- paste0(re, ".csv")
  return(re)
}

#' Add ICD10 data from external data
#'
#' @param x string; date string format
#'
#' @examplesIf interactive()
#' safe.as.POSIXct("01/01/1990")
#'
#' @family preprocess
#' @noRd
safe.as.POSIXct <- function(x) {
  lubridate::as_datetime(x, tz = "")}

#' Merge seperate following diagnosis events into a single continuous event
#'
#' @param lbl list; list of events
#' @param dt string; date string format
#'
#'
#' @family preprocess
#' @noRd
find_to_merge_pat <- function(lbl, dt) {

  n <- length(dt)
  result <- dt

  for (idx1 in 1:n) {

    # If already dropped, skip this one
    if (is.na(result[idx1])) next

    # Find if we can group subsequent dts
    dt_last <- dt[idx1]
    nsteps <- 0
    idx2 <- idx1 + 1
    while (idx2 <= n) {

      # If we have stepped to a new day, increment no and exit if necessary
      if (dt[idx2] != dt_last) {
        nsteps <- nsteps + 1
        if (nsteps > 1) break
        dt_last <- dt[idx2]
      }

      # If we find the same diagnoses, collapse it
      if (lbl[idx2] == lbl[idx1]) {
        nsteps <- 0
        result[idx1] <- dt[idx2]
        result[idx2] <- NA
      }

      # Increment loop
      idx2 <- idx2 + 1
    }
  }
  result
}

#' Merge separate following diagnosis events into a single continuous event
#'
#' @param df dataframe; dataframe to process
#'
#' @examplesIf interactive()
#' find_to_merge_all(df_dia)
#'
#' @family preprocess
#' @noRd
find_to_merge_all <- function(df) {

  df %>%
    dplyr::arrange(project_id, start_datetime) %>%
    dplyr::group_by(project_id) %>%
    dplyr::mutate(end_datetime = find_to_merge_pat(diag_local_code, as.numeric(start_datetime))) %>%
    dplyr::mutate(end_datetime = safe.as.POSIXct(end_datetime)) %>%
    dplyr::filter(!is.na(end_datetime)) %>%
    dplyr::ungroup()

}

#' Group datatimes
#'
#' @param df_dia dataframe; diagnosis dataframe
#' @param .elim_billing boolean; use boolean
#'
#' @examplesIf interactive()
#' dia_concatenate_datetimes(df_dia)
#'
#' @family preprocess
#' @noRd
dia_concatenate_datetimes <- function(df_dia, .elim_billing = FALSE) {

  # Generate a lookup table of ICD 10 codes to names
  df_name_lookup <- df_dia %>%
    dplyr::select(diag_local_code, diag_name) %>%
    dplyr::distinct(diag_local_code, .keep_all = T)

  name_lookup <- df_name_lookup$diag_name
  names(name_lookup) <- df_name_lookup$diag_local_code

  # Apply concat function and re-add names
  df_dia %>%
    tidyr::drop_na(diag_local_code) %>%
    dplyr::filter(!.elim_billing | epic_diagnosis_source_code != "Billing") %>%
    dplyr::select(project_id, dplyr::ends_with("_datetime"), diag_local_code) %>%
    find_to_merge_all() %>%
    dplyr::mutate(diag_name = name_lookup[diag_local_code])

}


#' Save RDV dataframes to csv
#'
#' @param rdvs list; list of rdv dataframes
#' @param data_dir string; data path to save rdvs in
#' @param department_name string; rdv type
#'
#' @family preprocess
#' @export
save_rdvs_csv <- function(rdvs, folder, department_name) {
  path_list <- getter("path_list")
  data_dir <- path_list$data_dir
  table_source <- getter("table_source")

  if (!(file.exists(file.path(data_dir, folder)))){
    dir.create(file.path(data_dir, folder))
  }
  for(i in names(rdvs)){
    logger::log_info('Saving {i}')
    name <- paste(i, ".csv", sep="")
    name <- paste(department_name, table_source, name, sep = "_")
    name <- gsub("__", "_", name)
    path <- file.path(data_dir, folder, name)
    readr::write_csv(rdvs[[i]], path)
    logger::log_info('Saved {name} {file.info({path})$size} bytes')
  }
}

#' Test if folder has dummy data in
#'
#' @param path string; data path to save rdvs in
#'
#' @examplesIf interactive()
#' check_dummy("/test/DataExtraction/CSVs")
#'
#' @return rdvs list;
#'
#' @family preprocess
#' @noRd
check_dummy <- function(path) {
  if(stringr::str_detect(path, "Dummy")){
    is_dummy <- TRUE
  }
  else{
    is_dummy <- FALSE
  }
  is_dummy
}


#' Get specific RDV filename out of the full filename
#'
#' @param filename string; full filename including extension
#'
#' @examplesIf interactive()
#' mk_parquet_folders("/test", folder_list)
#'
#' @family process_csvs_and_parquet
#' @noRd
get_name <- function(filename){
  rdv_name <- basename(filename)
  name <- stringr::str_split(rdv_name, "caboodle_")
  name <- name[[1]][2]
  name <- gsub(".xml", "", name)
  name
}

#' Get all columns that are labelled as drop or pseudonymized in the xml.
#'
#' @param xml_file string; xml filename
#' @param pii_cols list; list of folders with RDV files in CSV format
#'
#' @examplesIf interactive()
#' mk_parquet_folders("/test", folder_list)
#'
#' @family process_csvs_and_parquet
#' @noRd
pii_in_rdv <- function(xml_file, pii_cols){
  tryCatch(xml_data <- xmlToList(xml_file),
           error=function(e) {
           })
  rdv_pii_cols <- c()
  for(i in xml_data$Columns){
    if(("pseudonymize" %in% i["Deidentify"]) || ("drop" %in% i["Deidentify"])){
      rdv_pii_cols <- c(rdv_pii_cols, i[["Name"]])
    }
  }
  rdv_pii_cols
}

#' Makes subfolders to save parquet files both real and dummy data
#'
#' @param df_lst list; list of folders with RDV files in CSV format
#'
#' @examplesIf interactive()
#' mk_parquet_folders("/test", folder_list)
#'
#' @family process_csvs_and_parquet
#' @noRd
get_all_pii <- function(df_lst){
  all_rdvs_pii_lst <- list()
  for(i in df_lst){
    name <- get_name(i)
    df_pii_cols <- pii_in_rdv(i,pii_cols)
    all_rdvs_pii_lst[[name]] <- c(df_pii_cols)
  }
  all_rdvs_pii_lst
}
