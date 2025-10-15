#' Add ICD10 category codes to the diagnosis dataframe
#'
#' @param df_dia dataframe; input diagnosis dataframe
#' @param external_data_dir string; input path where external data types stored
#'
#' @examplesIf interactive()
#' add_dia_icd10_hierarchy("/test/DataExtraction/CSVs", "/test/DataExtraction/external")
#'
#' @family preprocess
#' @noRd
add_dia_icd10_hierarchy <- function(df_dia, external_data_dir) {

  icd10_lookup <- build_icd10_lookup(external_data_dir)

  df_out <- df_dia %>%
    dplyr::mutate(
      icd10_category_code = stringr::str_sub(diag_local_code, 1, 3)
    ) %>%
    dplyr::left_join(icd10_lookup, by = "icd10_category_code")

  df_out
}

#' Load ICD10 data from external data
#'
#' @param external_data_dir string; input path where external data types stored
#'
#' @examplesIf interactive()
#' build_icd10_lookup("/test/DataExtraction/external")
#'
#' @family preprocess
#' @noRd
build_icd10_lookup <- function(external_data_dir) {

  # ICD-10 XML to Lookup table

  xml_file <- file.path(external_data_dir, "icd10cm_tabular_2019.xml")
  icd10cm <- XML::xmlTreeParse(xml_file)
  icd10_tbl <- icd10cm$doc$children$ICD10CM.tabular
  chapters <- which(names(icd10_tbl) == "chapter")
  df_lookup <- tibble::tibble()

  for (idx in chapters) {

    icd10_ch <- icd10_tbl[[idx]]
    chapter_name <- XML::xmlValue(icd10_ch[["desc"]])
    sections <- which(names(icd10_ch) == "section")

    for (idxs in sections) {

      icd10_sec <- icd10_ch[[idxs]]
      icd10_diag <- icd10_sec[which(names(icd10_sec) == "diag")]

      # Skip if this is a high-level section (i.e. has no direct diag children)
      if (length(icd10_diag) == 0) next

      diag_3ch <- sapply(icd10_diag, function(x)XML::xmlValue(x[["name"]]))
      category_names <- sapply(icd10_diag, function(x)XML::xmlValue(x[["desc"]]))

      section_name <- XML::xmlValue(icd10_sec[["desc"]])

      # Add table for this chapter
      df_lookup <- dplyr::bind_rows(df_lookup, tibble::tibble(
        icd10_category_code = diag_3ch,
        icd10_chapter = chapter_name,
        icd10_section = section_name,
        icd10_category = paste0(category_names, " (", diag_3ch, ")")
      ))
    }
  }

  ordered_chr2factor <- function(x) {
    x_uniq <- unique(x)
    factor(x, levels = x_uniq)
  }

  # Convert all columns to ordered factors
  df_lookup %>%
    dplyr::mutate(dplyr::across(!icd10_category_code, ordered_chr2factor))
}
