#' Prepare data frame of questionnaire metadata
#'
#' @param dir Character. Directory where `document.json` exists.
#'
#' @return Data frame of questionnaire metadata.
#'
#' @importFrom fs dir_ls
#' @importFrom susometa parse_questionnaire
prepare_metadata <- function(dir) {

  # get path to `document.json`
  qnr_json_path <- fs::dir_ls(path = dir, glob = "*.json")

  # parse as a data frame of questionnaire metadata
  qnr_df <- susometa::parse_questionnaire(path = qnr_json_path)

  return(qnr_df)

}

#' Get the names of computed variables in the questionnaire
#'
#' @param json_path Character. Path to Survey Solutions JSON file.
#'
#' @return Character vector of the names of computed variables.
#'
#' @importFrom susometa get_variables
#' @importFrom dplyr pull
#' @importFrom rlang .data
get_computed_variable_names <- function(json_path) {

  names_computed_variables <-  json_path |>
    susometa::get_variables() |>
    dplyr::pull(.data$varname)

  return(names_computed_variables)

}

#' Create data frame mapping questions to sections
#'
#' @param json_path Character. Path to Survey Solutions JSON file.
#'
#' @return Data frame mapping questions to sections
#'
#' @importFrom susometa get_questions_by_section
#' @importFrom tidytable select
create_questions_by_section <- function(json_path) {

  variables_by_section <- json_path |>
    susometa::get_questions_by_section() |>
    tidytable::select(section = title, variable = varname) |>
    data.table::data.table()

  return(variables_by_section)

}

#' Create a data frame of sections
#'
#' @param variables_by_section_df Data frame
#'
#' @return Data frame of distinct sections
#'
#' @importFrom dplyr distinct mutate row_number
#' @importFrom rlang .data
create_distinct_sections_df <- function(variables_by_section_df) {

  distinct_sections_df <- variables_by_section_df |>
    dplyr::distinct(.data$section) |>
    dplyr::mutate(order_num = dplyr::row_number())

  return(distinct_sections_df)

}
