# Run this once in RStudio to install all required packages
pkgs <- c("shiny", "ggplot2", "dplyr", "purrr", "tibble", "viridisLite")
install.packages(pkgs[!pkgs %in% rownames(installed.packages())])
