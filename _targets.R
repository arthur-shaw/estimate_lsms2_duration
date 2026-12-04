# Load packages required to define the pipeline:
library(targets)
library(tarchetypes)

# ==============================================================================
# packages
# ==============================================================================

targets::tar_option_set(
  packages = c(
    "here",
    "fs",
    "susometa",
    "susopara",
    "tidytable",
    "data.table",
    "dplyr",
    "quarto",
    "reactable"
  )
)

# ==============================================================================
# paths
# ==============================================================================

# ------------------------------------------------------------------------------
# compose
# ------------------------------------------------------------------------------

data_dir <- here::here("data")
paradata_dir <- fs::path(data_dir, "01_paradata")
metadata_dir <- fs::path(data_dir, "02_metadata")
microdata_dir <- fs::path(data_dir, "03_microdata")
r_script_dir <- here::here("R")

# ------------------------------------------------------------------------------
# collect
# ------------------------------------------------------------------------------

dirs <- list(
  para = list(
    raw = fs::path(paradata_dir, "01_raw"),
    combined = fs::path(paradata_dir, "02_combined")
  ),
  meta = metadata_dir,
  micro = microdata_dir,
  r = r_script_dir,
  inst = here::here("inst")
)

# ==============================================================================
# functions
# ==============================================================================

# collect paths of plans
paths_plans <- fs::path(dirs$r, "plans") |>
  fs::dir_ls(type = "file", glob = "*.R")

# load functions and plans
targets::tar_source()
targets::tar_source(paths_plans)

# ==============================================================================
# targets
# ==============================================================================

# compose list of targets
list(
  targets_prepare_metadata,
  targets_prepare_paradata,
  targets_duration_stats,
  targets_render_report
)
