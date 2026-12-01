targets_prepare_metadata <- list(
  # get computed variables
  targets::tar_target(
    name = names_computed_vars,
    command = get_computed_variable_names(
      json_path = fs::path(dirs$meta, "document.json")
    )
  ),
  # create a data frame mapping questions and variables to sections
  targets::tar_target(
    name = variables_by_section,
    command = create_questions_by_section(
      json_path = fs::path(dirs$meta, "document.json")
    )
  ),
  # create a data frame of sections in order of appearance
  targets::tar_target(
    name = distinct_sections_df,
    command = create_distinct_sections_df(variables_by_section)
  )
)
