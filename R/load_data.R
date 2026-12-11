# Shared data-loading functions.
# Source from any qmd with: source(here::here("R/load_data.R"))

# Read fMRI timeseries data
load_timeseries <- function(dir = here::here("data/data_clean")) {
  filelist <- list.files(dir, pattern = "\\.tsv$", full.names = TRUE)

  loaddata <- function(file) {
    read_tsv(file, show_col_types = FALSE) |>
      janitor::clean_names(replace = c("#" = "roi_")) |>
      mutate(
        patient = str_remove(basename(file), "_rois_dosenbach160\\.1D\\.tsv$"),
        timepoint = row_number()
      )
  }

  map(filelist, loaddata) |> list_rbind()
}


# Read the phenotype file.
load_phenotype <- function(path = here::here("data/phenotypic_CMU.csv")) {
  read_csv(path, na = c("", "NA", "-9999"), show_col_types = FALSE) |>
    janitor::clean_names() |>
    mutate(
      dx_group = factor(
        case_match(dx_group, 1 ~ "case", 2 ~ "control"),
        levels = c("control", "case")
      )
    )
}

# Read the Dosenbach 160 ROI labels.
load_labels <- function(path = here::here("data/dos160_labels.csv")) {
  read_csv(
    path,
    skip = 1,
    col_names = c("roi", "label"),
    show_col_types = FALSE
  )
}
