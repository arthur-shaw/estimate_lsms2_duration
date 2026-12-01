targets_render_report <- list(
  # render the quarto report
  tarchetypes::tar_quarto(
    name = report,
    path = "inst/lsms2_duration_report.qmd"
  ),
  # move rendered file from `inst/` to the project root
  targets::tar_target(
    name = move_report,
    command = {
      # get the path of the HTML file produced by `report`
      html_path <- report[grepl("\\.html$", report)]
      # error informatively if no such path exists
      stopifnot("Expected exactly one HTML output" = length(html_path) == 1L)
      # 
      fs::file_move(
        path = html_path,
        new_path = here::here("lsms2_duration_report.html")
      )
    }
  )
)
