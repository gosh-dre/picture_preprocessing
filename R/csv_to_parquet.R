#' Converts RDV CSVs into parquet files in seperate folders
#'
#' @param input_folder string; input folder path where RDV CSV files are stored
#' @param output_folder string; output folder to save paarquet files to
#'
#' @examplesIf interactive()
#' csv_to_parquet("/test/DataExtraction/CSVs", "/test/Parquet")
#'
#' @family csv_to_parquet
#' @export
csv_to_parquet <- function(input_folder, output_folder) {
  for (i in list.files(path = input_folder, pattern = ".csv")) {
    logger::log_info('Saving {i} to Parquet')
    df <- readr::read_csv(file.path(input_folder, i))
    name <- gsub('.csv', '.parquet', basename(i))
    output_file_path <- file.path(output_folder, name)
    arrow::write_parquet(df, output_file_path)
  }
}
