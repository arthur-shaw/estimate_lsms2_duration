#' Compute statistics
#'
#' @param df Data frame
#'
#' @importFrom tidytable summarise n
compute_stats <- function(
  df
) {

  stats <- df |>
    tidytable::summarise(
      med = median(x = elapsed_min, na.rm = TRUE),
      mean = mean(x = elapsed_min, na.rm = TRUE),
      sd = sd(x = elapsed_min, na.rm = TRUE),
      min = min(elapsed_min, na.rm = TRUE),
      max = max(elapsed_min, na.rm = TRUE),
      n_obs = tidytable::n()
    )

  return(stats)

}

compute_total_interview_duration <- function(
  events_df,
  group_name,
  group_txt
) {

  duration_df <- events_df |>
    # compute total interview duration
    tidytable::group_by(interview__id) |>
    tidytable::summarise(
      elapsed_min = sum(elapsed_min, na.rm = TRUE)
    ) |>
    tidytable::ungroup() |>
    # compute statistics
    compute_stats_overall(
      group_name = group_name,
      group_txt = group_txt
    )

  return(duration_df)

}

#' Compute common statistics by grouping variable
#'
#' @param df Data frame
#' @param by_var Character vector
#'
#' @return Data frame
#'
#' @importFrom tidytable group_by summarise n ungroup
compute_stats_grouped <- function(
  df,
  by_var
) {

  stats_by <- df |>
    tidytable::group_by({{by_var}}) |>
    compute_stats() |>
    tidytable::ungroup()

  return(stats_by)

}

#' Compute statistics overall
#'
#' @param df Data frame
#' @param group_name Bare variable name of group column to create.
#' @param group_txt Character. Text to populate the group description.
#'
#' @importFrom dplyr mutate
compute_stats_overall <- function(
  df,
  group_name,
  group_txt
) {

  stats_overall <- df |>
    compute_stats() |>
    dplyr::mutate(
      {{group_name}} := group_txt,
      .before = 1
    )

  return(stats_overall)

}

compute_stats_by_section <- function(
  events_df,
  sections_df
) {

  duration_overall_by_interview <- events_df |>
    # compute total by interview-questionnaire
    tidytable::group_by(interview__id) |>
    tidytable::summarise(
      elapsed_min = sum(elapsed_min, na.rm = TRUE)
    ) |>
    tidytable::ungroup() |>
    # compute statistics by questionnaire
    compute_stats_overall(
      group_name = section,
      group_txt = "Total interview duration"
    )

  duration_overall_by_section <- events_df |>
    # remove empty section
    tidytable::filter(!is.na(section)) |>
    # compute total by interview-section
    tidytable::group_by(interview__id, section) |>
    tidytable::summarise(
      elapsed_min = sum(elapsed_min, na.rm = TRUE)
    ) |>
    tidytable::ungroup() |>
    # compute statistics by questionnaire
    compute_stats_grouped(by_var = section) |>
    # order sections
    dplyr::left_join(sections_df, by = "section") |>
    dplyr::arrange(order_num) |>
    dplyr::select(-order_num)

  duration_overall <- dplyr::bind_rows(
    duration_overall_by_interview,
    duration_overall_by_section
  )

  return(duration_overall)

}

compute_stats_by_section_group <- function(
  events_df,
  sections,
  group_name,
  ...,
  default = "Other"
) {

  rules <- rlang::list2(...)

  duration_by_section_group <- events_df |>
    # remove events without a section
    tidytable::filter(!is.na(section)) |>
    # filter down to sections of interest
    tidytable::filter(section %in% sections) |>
    # construct section groups from rules
    tidytable::mutate(
      "{group_name}" := tidytable::case_when(
        !!!rules,
        .default = default
      )
    ) |>
    # compute total by interview-group
    tidytable::group_by(
      interview__id,
      tidyselect::all_of(group_name)
    ) |>
    tidytable::summarise(
      elapsed_min = sum(elapsed_min, na.rm = TRUE)
    ) |>
    tidytable::ungroup() |>
    # compute statistics by section group
    compute_stats_grouped(by_var = group_name)

}

# ag_sections <- c(
#   # crop
#   "AG1: PARCEL ROSTER",
#   "AG2: PLOT ROSTER",
#   "AG2: PLOT ROSTER (CONTINUED)",
#   "AG3: CROP PRODUCTION",
#   "AG4: CROP DISPOSITION",
#   "AG5: SEED USE & ACQUISITION",
#   "AG6: CROP INPUTS",
#   "AG7: CROP LABOR - HOUSEHOLD",
#   "AG8: CROP LABOR - EXTERNAL",
#   "AG9: CROP FARMING PRACTICES",
#   # livestock
#   "AG10: LIVESTOCK OWNERSHIP",
#   "AG11: LIVESTOCK COSTS",
#   "AG12: LIVESTOCK PRODUCTS",
#   "AG13: LIVESTOCK LABOR",
#   "AG14: LIVESTOCK MARKET AND MANAGEMENT PRACTICES"
#   # other
#   "AG15: AGRICULTURE EQUIPMENT & ASSETS",
#   "AG16: OTHER PRODUCTION COSTS"
# )

# ag_group_stats <- compute_stats_by_section_group(
#   events_df = paradata_w_sections,
#   sections = ag_sections,
#   group_name = "qnr",
#   # map sections to section groups
#   grepl(x = section, pattern = "^AG[1-9]{1}:") ~ "Crop",
#   grepl(x = section, pattern = "^AG1[0-4]:") ~ "Livestock",
#   grepl(x = section, pattern = "^AG1[56]:") ~ "Equipment and other costs"
# )

# consumption_sections <- c(
#   # food
#   "SECTION 7: FOOD AWAY FROM HOME",
#   "SECTION 8: FOOD CONSUMPTION",
#   # non-food
#   "SECTION 9A: NON-FOOD EXPENDITURES (7 DAY)",
#   "SECTION 9B: NON-FOOD EXPENDITURES (30 DAY)",
#   "SECTION 9C: NON-FOOD EXPENDITURES (6 MONTH)",
#   "SECTION 9D: NON-FOOD EXPENDITURES (12 MONTH)"
# )

# conso_group_stats <- compute_stats_by_section_group(
#   events_df = paradata_w_sections,
#   sections = consumption_sections,
#   group_name = "conso_section",
#   # map sections to section groups
#   grepl(x = section, pattern = "[78]: FOOD") ~ "Food",
#   grepl(x = section, pattern = "NON-FOOD EXP") ~ "Non-food"
# )


#' Compute duration by row
#'
#' @param duration_w_section_df Data table of event durations with section
#' @param sections Character vector. Names of target section(s).
#'
#' @return Data frame
#'
#' @importFrom tidytable Ilter mutate group_by summarise ungroup
compute_duration_by_row_for_sections <- function(
  duration_w_section_df,
  sections
) {

  duration_by_row <- duration_w_section_df |>
    # filter to person-level sections
    tidytable::filter(section %in% sections) |>
    # remove questions not administered about items
    tidytable::filter(!is.na(row)) |>
    # transform rows of nested rosters so that they are counted
    # as rows of their parent roster
    tidytable::mutate(
      row = gsub(
        x = row,
        pattern = ",.+$",
        replacement = ""
      )
    ) |>
    # compute total by row
    tidytable::group_by(interview__id, section, row) |>
    tidytable::summarise(
      elapsed_min = sum(elapsed_min, na.rm = TRUE)
    ) |>
    tidytable::ungroup() |>
    # compute statistics by section
    compute_stats_grouped(by_var = section)

}