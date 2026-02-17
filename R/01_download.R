# R/01_download.R
library(tidyverse)
library(here)
library(purrr)

dir.create(here("data/raw"), recursive = TRUE, showWarnings = FALSE)

files <- data.frame(
  name = c(
    "P_DEMO",
    "P_DR1TOT",
    "P_BPXO",
    "DEMO_L",
    "DR1TOT_L",
    "BPXO_L"
  ),
  url = c(
    "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2017/DataFiles/P_DEMO.xpt",
    "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2017/DataFiles/P_DR1TOT.xpt",
    "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2017/DataFiles/P_BPXO.xpt",
    "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2021/DataFiles/DEMO_L.xpt",
    "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2021/DataFiles/DR1TOT_L.xpt",
    "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2021/DataFiles/BPXO_L.xpt"
  ),
  stringsAsFactors = FALSE
)

download_one <- function(name, url) {
  dest <- here("data/raw", paste0(name, ".xpt"))
  if (file.exists(dest)) {
    message("Skip (exists): ", dest)
    return(invisible(TRUE))
  }
  message("Downloading: ", name)
  download.file(url, destfile = dest, mode = "wb", quiet = FALSE)
  TRUE
}

pwalk(files, download_one)
