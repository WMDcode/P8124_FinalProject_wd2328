# Shared data-loading functions.
# This script loads and cleans raw data files.

# Read fMRI timeseries data
load_fmri <- function(dir = here::here("data/data_clean")) {
  filelist <- list.files(dir, pattern = "\\.tsv$", full.names = TRUE)

  loaddata <- function(file) {
    read_tsv(file, show_col_types = FALSE) |>
      janitor::clean_names(replace = c("#" = "roi_")) |>
      mutate(
        patient = str_replace(
          basename(file),
          "^CMU_[ab]_0*(\\d+)_rois_dosenbach160.1D.tsv$",
          "\\1"
        ),
        timepoint = row_number()
      )
  }

  map(filelist, loaddata) |> list_rbind()
}


# Read the phenotype file.
load_phenotype <- function(path = here::here("data/phenotypic_CMU.csv")) {
  read_csv(
    path,
    na = c("", "NA", "-9999"),
    col_types = cols(SUB_ID = col_character()),
    show_col_types = FALSE
  ) |>
    janitor::clean_names() |>
    janitor::remove_empty("cols") |>
    janitor::remove_constant(na.rm = TRUE) |>
    mutate(
      dx_group = factor(
        recode_values(dx_group, 1 ~ "case", 2 ~ "control"),
        levels = c("control", "case")
      ),
      sex = factor(
        recode_values(sex, 1 ~ "male", 2 ~ "female"),
        levels = c("male", "female")
      ),
      handedness_category = factor(
        handedness_category,
        levels = c("R", "L", "Ambi")
      ),
      current_med_status = current_med_status == 1
    ) |>
    rename(
      patient = sub_id
    ) |>
    select(-dsm_iv_tr)
}

# Read the Dosenbach 160 ROI labels.
load_labels <- function(path = here::here("data/dos160_labels.csv")) {
  read_csv(
    path,
    skip = 1,
    col_names = c("roi", "label"),
    show_col_types = FALSE
  ) |>
    mutate(
      roi = str_c("roi_", as.character(roi))
    )
}
