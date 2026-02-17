# R/00_setup.R
#if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")

#renv::init(bare = TRUE)

pkgs <- c(
  "tidyverse",   # data + ggplot
  "haven",       # read_xpt
  "survey",      # NHANES survey design + svyglm
  "srvyr",       # dplyr-friendly survey workflows (optional)
  "broom",       # tidy model output
  "modelr",      # prediction grids
  "here",        # stable paths
  "patchwork",    # combine plots (optional)
  "purrr", 
  "here"
)

install.packages(setdiff(pkgs, rownames(installed.packages())))
#renv::snapshot()
