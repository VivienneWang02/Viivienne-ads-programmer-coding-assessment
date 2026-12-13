
# Install R packages required for the assessment.
# Run from the repository root: Rscript install_packages.R

packages <- c(
  "dplyr",
  "tidyr",
  "stringr",
  "rlang",
  "sdtm.oak",
  "admiral",
  "pharmaverseraw",
  "pharmaversesdtm",
  "pharmaverseadam",
  "gtsummary",
  "gt",
  "ggplot2",
  "scales"
)

# Identify missing packages.
missing_packages <- setdiff(
  packages,
  rownames(installed.packages())
)

# Install only missing packages.
if (length(missing_packages) > 0) {
  install.packages(
    missing_packages,
    repos = "https://cloud.r-project.org"
  )
} else {
  message("All required R packages are already installed.")
}

# Confirm that all required packages are available.
stopifnot(
  all(vapply(
    packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  ))
)

message("Package dependency check passed.")
