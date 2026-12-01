targets_prepare_paradata <- list(
  # read raw paradata, compute durations, and combine
  targets::tar_target(
    name = paradata_w_durations,
    command = prepare_paradata(
      dir = dirs$para$raw,
      recurse = TRUE,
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
