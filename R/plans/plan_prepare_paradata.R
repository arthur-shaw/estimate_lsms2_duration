targets_prepare_paradata <- list(
  # identify completed interviews
  targets::tar_target(
    name = ids_completed_interviews,
    command = fs::path(dirs$micro, "Cover Page with Rur_Urb.dta") |>
      haven::read_dta() |>
      dplyr::filter(interview_result == 1) |>
      dplyr::pull(interview__id) |>
      stringr::str_to_lower()
  ),
  # read raw paradata, compute durations, and combine
  targets::tar_target(
    name = paradata_w_durations,
    command = prepare_paradata(
      dir = dirs$para$raw,
      recurse = TRUE,
      completed_interview_ids = ids_completed_interviews,
      names_computed_variables = names_computed_vars
    )
  ),
  targets::tar_target(
    name = paradata_w_sections,
    command = add_sections_to_events(
      event_duration_df = paradata_w_durations,
      variables_by_section_df = variables_by_section
    )
  )
)
