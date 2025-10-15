# getter and setter function to hold variable needed across functions.
# Used to store key variables needed across classes so they dont need to be saved as
# global variables in each R script. Key variables are:
#
# version int; version number
# folders list; list of folder names to process
# df_rdv_lookup dataframe; dataframe of all rdv types that can be processed
# table_scource list; list of table names that can be processed
# path_list list; list of filepaths that are need to preprocess and save rdvs

.options <- new.env(parent = emptyenv())

#' Get stored variable based on keyname
#'
#' @param k string; variable key to retrieve
#'
#' @family get_set
#' @noRd
getter <- function(k) {
  .options[[k]]
}

#' Store variable based on key name
#'
#' @param k string; variable key name
#' @param v ; variable to store can be any type
#'
#' @family get_set
#' @noRd
setter <- function(k, v) {
  .options[[k]] <- v

}
