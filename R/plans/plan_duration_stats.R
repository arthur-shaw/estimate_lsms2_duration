targets_duration_stats <- list(

  # ============================================================================
  # overall
  # ============================================================================
  targets::tar_target(
    name = duration_total_interview,
    command = compute_total_interview_duration(
      events_df = paradata_w_sections,
      group_name = "qnr",
      group_txt = "Total interview duration"
    )
  ),
  targets::tar_target(
    name = duration_by_qnr,
    command = compute_stats_by_section_group(
      events_df = paradata_w_sections,
      sections = dplyr::pull(distinct_sections_df, section),
      group_name = "qnr",
      # identify agriculture questionnaire and rest as household
      grepl(x = section, pattern = "^AG[0-9]") ~ "Agriculture",
      default = "Household"
    )
  ),
  
  # ============================================================================
  # super-section
  # ============================================================================

  # ----------------------------------------------------------------------------
  # agriculture
  # ----------------------------------------------------------------------------

  targets::tar_target(
    name = ag_sections,
    command = c(
      # crop
      "AG1: PARCEL ROSTER",
      "AG2: PLOT ROSTER",
      "AG2: PLOT ROSTER (CONTINUED)",
      "AG3: CROP PRODUCTION",
      "AG4: CROP DISPOSITION",
      "AG5: SEED USE & ACQUISITION",
      "AG6: CROP INPUTS",
      "AG7: CROP LABOR - HOUSEHOLD",
      "AG8: CROP LABOR - EXTERNAL",
      "AG9: CROP FARMING PRACTICES",
      # livestock
      "AG10: LIVESTOCK OWNERSHIP",
      "AG11: LIVESTOCK COSTS",
      "AG12: LIVESTOCK PRODUCTS",
      "AG13: LIVESTOCK LABOR",
      "AG14: LIVESTOCK MARKET AND MANAGEMENT PRACTICES",
      # other
      "AG15: AGRICULTURE EQUIPMENT & ASSETS",
      "AG16: OTHER PRODUCTION COSTS"
    )
  ),
  targets::tar_target(
    name = duration_ag_overall,
    command = paradata_w_sections |>
      tidytable::filter(section %in% ag_sections) |>
      compute_total_interview_duration(
        group_name = "ag_group",
        group_txt = "Total agriculture"
      )
  ),
  targets::tar_target(
    name = duration_by_ag_group,
    command = compute_stats_by_section_group(
      events_df = paradata_w_sections,
      sections = ag_sections,
      group_name = "ag_group",
      # map sections to section groups
      grepl(x = section, pattern = "^AG[1-9]{1}:") ~ "Crop",
      grepl(x = section, pattern = "^AG1[0-4]:") ~ "Livestock",
      grepl(x = section, pattern = "^AG1[56]:") ~ "Equipment and other costs"
    )
  ),

  # ----------------------------------------------------------------------------
  # consumption
  # ----------------------------------------------------------------------------

  targets::tar_target(
    name = conso_sections,
    command = c(
      # food
      "SECTION 7: FOOD AWAY FROM HOME",
      "SECTION 8: FOOD CONSUMPTION",
      # non-food
      "SECTION 9A: NON-FOOD EXPENDITURES (7 DAY)",
      "SECTION 9B: NON-FOOD EXPENDITURES (30 DAY)",
      "SECTION 9C: NON-FOOD EXPENDITURES (6 MONTH)",
      "SECTION 9D: NON-FOOD EXPENDITURES (12 MONTH)"
    )
  ),
  targets::tar_target(
    name = duration_conso_overall,
    command = paradata_w_sections |>
      tidytable::filter(section %in% conso_sections) |>
      compute_total_interview_duration(
        group_name = "conso_group",
        group_txt = "Total consumption"
      )
  ),
  targets::tar_target(
    name = duration_by_conso_group,
    command = compute_stats_by_section_group(
      events_df = paradata_w_sections,
      sections = conso_sections,
      group_name = "conso_section",
      # map sections to section groups
      grepl(x = section, pattern = "[78]: FOOD") ~ "Food",
      grepl(x = section, pattern = "NON-FOOD EXP") ~ "Non-food"
    )
  ),

  # ============================================================================
  # by section
  # ============================================================================

  targets::tar_target(
    name = duration_by_section,
    command = compute_stats_by_section(
      events_df = paradata_w_sections,
      sections_df = distinct_sections_df
    )
  ),

  # ============================================================================
  # person level
  # ============================================================================

  targets::tar_target(
    name = person_lvl_sections,
    command = c(
      "SECTION 1: HOUSEHOLD ROSTER",
      "SECTION 1: HOUSEHOLD ROSTER (CONTINUED)",
      "SECTION 2: EDUCATION",
      "HH2B. CHILDCARE",
      "HH2C. EARLY CHILDHOOD DEVELOPMENT",
      "SECTION 3A-3C: HEALTH",
      "SECTION 3D: FAMILY PLANNING - PREGNANCY",
      "SECTION 3E: CHILD ANTHROPOMETRY",
      "SECTION 4: LABOR",
      "SECTION 5: DIGITAL TECH",
      "SECTION 6: FINANCIAL SERVICES",
      "SECTION 7: FOOD AWAY FROM HOME"
    )
  ),
  targets::tar_target(
    name = duration_by_person,
    command = compute_duration_by_row_for_sections(
      duration_w_section_df = paradata_w_sections,
      sections = person_lvl_sections
    )
  ),

  # ============================================================================
  # agriculture breakdown
  # ============================================================================

  # ----------------------------------------------------------------------------
  # parcel
  # ----------------------------------------------------------------------------

  targets::tar_target(
    name = duration_by_parcel,
    command = compute_duration_by_row_for_sections(
      duration_w_section_df = paradata_w_sections,
      sections = "AG1: PARCEL ROSTER"
    )
  ),

  # ----------------------------------------------------------------------------
  # plot
  # ----------------------------------------------------------------------------

  targets::tar_target(
    name = plot_lvl_sections,
    command = c(
      "AG2: PLOT ROSTER",
      "AG2: PLOT ROSTER (CONTINUED)",
      "AG7: CROP LABOR - HOUSEHOLD",
      "AG8: CROP LABOR - EXTERNAL"
    )
  ),
  targets::tar_target(
    name = duration_by_plot,
    command = compute_duration_by_row_for_sections(
      duration_w_section_df = paradata_w_sections,
      sections = plot_lvl_sections
    )
  ),

  # ----------------------------------------------------------------------------
  # crop
  # ----------------------------------------------------------------------------

  targets::tar_target(
    name = crop_lvl_sections,
    command = c(
      "AG3: CROP PRODUCTION",
      "AG4: CROP DISPOSITION",
      "AG5: SEED USE & ACQUISITION"
    )
  ),
  targets::tar_target(
    name = duration_by_crop,
    command = compute_duration_by_row_for_sections(
      duration_w_section_df = paradata_w_sections,
      sections = crop_lvl_sections
    )
  ),

  # ----------------------------------------------------------------------------
  # input
  # ----------------------------------------------------------------------------

  targets::tar_target(
    name = duration_by_input,
    command = compute_duration_by_row_for_sections(
      duration_w_section_df = paradata_w_sections,
      sections = "AG6: CROP INPUTS"
    )
  )

)