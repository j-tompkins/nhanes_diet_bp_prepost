# R/03_analysis.R
library(tidyverse)
library(survey)
library(broom)
library(here)

df <- read_csv(here("data/processed/nhanes_diet_bp_prepost.csv"), show_col_types = FALSE)

df <- df %>%
  mutate(
    sex = factor(sex),
    race_eth = factor(race_eth)
  ) %>%
  droplevels()

# Survey design object
options(survey.lonely.psu = "adjust")  # helps avoid failures in sparse strata

des <- svydesign(
  ids = ~SDMVPSU,
  strata = ~SDMVSTRA,
  weights = ~w,
  nest = TRUE,
  data = df
)

cat("period_post levels:\n"); print(table(df$period_post, useNA = "ifany"))
cat("\nsex levels:\n"); print(table(df$sex, useNA = "ifany"))
cat("\nrace_eth levels:\n"); print(table(df$race_eth, useNA = "ifany"))


# Model: SBP ~ DQI * post + age + sex (+ race)
fit <- svyglm(
  sbp_mean ~ dqi * period_post + RIDAGEYR + sex + race_eth,
  design = des
)

# Save tidy results
tidy_fit <- tidy(fit, conf.int = TRUE) %>%
  mutate(term = as.character(term))

dir.create(here("reports/tables"), recursive = TRUE, showWarnings = FALSE)
write_csv(tidy_fit, here("reports/tables/model_results.csv"))

# Key effects for interpretation
# pre slope = coef(dqi)
# post slope = coef(dqi) + coef(dqi:period_post)
coefs <- coef(fit)
pre_slope  <- unname(coefs["dqi"])
delta      <- unname(coefs["dqi:period_post"])
post_slope <- pre_slope + delta

write_lines(
  c(
    paste0("Pre-pandemic DQI slope (mmHg per 1 SD DQI): ", round(pre_slope, 3)),
    paste0("Change in slope post-pandemic (interaction): ", round(delta, 3)),
    paste0("Post-pandemic DQI slope: ", round(post_slope, 3))
  ),
  here("reports/tables/key_effects.txt")
)

print(summary(fit))
message("Saved reports/tables/model_results.csv and key_effects.txt")