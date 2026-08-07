packages <- c(
  "readxl",
  "dplyr",
  "tidyr",
  "readr",
  "lmerTest",
  "plm",
  "lmtest",
  "clubSandwich",
  "lme4",
  "stargazer",
  "dplyr",
  "ggplot2",
  "tibble",
  "pbkrtest",
  "gt",
  "flextable",
  "modelsummary",
  "pbkrtest",
  "slider",
  "zoo",
  "lattice"
  
)

# Install packages that are not already installed
missing_packages <- packages[!(packages %in% installed.packages()[, "Package"])]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

# Load all packages
invisible(lapply(packages, library, character.only = TRUE))