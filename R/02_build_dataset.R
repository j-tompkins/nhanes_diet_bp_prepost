# R/02_build_dataset.R
library(tidyverse)
library(haven)
library(here)

read_xpt_safe <- function(name) {
  path <- here("data/raw", paste0(name, ".xpt"))
  if (!file.exists(path)) stop("Missing: ", path, " (run R/01_download.R)")
  read_xpt(path)
}

zscore <- function(x) as.numeric(scale(x))

build_period <- function(demo_name, diet_name, bp_name, period_label) {
  
  demo <- read_xpt_safe(demo_name)
  diet <- read_xpt_safe(diet_name)
  bp   <- read_xpt_safe(bp_name)
  
  # Minimal demographics + survey design
  demo_keep <- c("SEQN","RIDAGEYR","RIAGENDR","RIDRETH1","SDMVPSU","SDMVSTRA","WTMEC2YR")
  demo <- demo %>% select(any_of(demo_keep))
  
  # Dietary totals (Day 1) – variable names are usually stable in DR1TOT
  diet_keep <- c("SEQN","DR1TKCAL","DR1TFIBE","DR1TSFAT","DR1TSODI","WTDRD1","WTDRD1PP")
  diet <- diet %>% select(any_of(diet_keep))
  
  # Blood pressure systolic readings (oscillometric file)
  bp_keep <- c("SEQN","BPXOSY1","BPXOSY2","BPXOSY3")
  bp <- bp %>% select(any_of(bp_keep))
  
  df <- demo %>%
    inner_join(diet, by = "SEQN") %>%
    inner_join(bp, by = "SEQN") %>%
    filter(RIDAGEYR >= 20) %>%
    mutate(
      sbp_mean = rowMeans(select(., any_of(c("BPXOSY1","BPXOSY2","BPXOSY3"))), na.rm = TRUE),
      period = period_label
    )
  
  # Guardrails: ensure required diet vars exist
  required <- c("DR1TKCAL","DR1TFIBE","DR1TSFAT","DR1TSODI")
  missing <- setdiff(required, names(df))
  if (length(missing) > 0) {
    stop("Missing dietary variables in ", diet_name, ": ", paste(missing, collapse=", "),
         "\nInspect names(diet) and update diet_keep accordingly.")
  }
  
  # Density measures per 1000 kcal (aligns with diet quality scoring logic)
  df <- df %>%
    mutate(
      fiber_per_1000kcal  = DR1TFIBE / (DR1TKCAL / 1000),
      satfat_per_1000kcal = DR1TSFAT / (DR1TKCAL / 1000),
      sodium_per_1000kcal = DR1TSODI / (DR1TKCAL / 1000)
    ) %>%
    mutate(
      dqi = zscore(fiber_per_1000kcal) - zscore(satfat_per_1000kcal) - zscore(sodium_per_1000kcal)
    )
  
  # Choose dietary day-1 weight if available; otherwise fall back to MEC weight
  weight_candidates <- c("WTDRD1PP", "WTDRD1", "WTMEC2YR")
  weight_name <- weight_candidates[weight_candidates %in% names(df)][1]
  
  if (is.na(weight_name)) {
    stop("No usable weight found. Expected one of: WTDRD1PP, WTDRD1, WTMEC2YR")
  }
  
  df <- df %>%
    mutate(w = .data[[weight_name]])
  
  df
}

pre  <- build_period("P_DEMO",  "P_DR1TOT",  "P_BPXO",  "pre")
post <- build_period("DEMO_L",  "DR1TOT_L",  "BPXO_L",  "post")

all <- bind_rows(pre, post) %>%
  filter(!is.na(sbp_mean), !is.na(dqi), !is.na(w),
         !is.na(SDMVPSU), !is.na(SDMVSTRA)) %>%
  mutate(
    period_post = if_else(period == "post", 1L, 0L),
    sex = case_when(
      RIAGENDR == 1 ~ "Male",
      RIAGENDR == 2 ~ "Female",
      TRUE ~ NA_character_
    ) %>% factor(),
    race_eth = factor(RIDRETH1)
  )

write_csv(all, here("data/processed/nhanes_diet_bp_prepost.csv"))
message("Saved data/processed/nhanes_diet_bp_prepost.csv  n=", nrow(all))
