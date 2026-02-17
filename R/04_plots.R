# R/04_plots.R
library(tidyverse)
library(survey)
library(here)

df <- read_csv(here("data/processed/nhanes_diet_bp_prepost.csv"), show_col_types = FALSE)

dir.create(here("reports/figures"), recursive = TRUE, showWarnings = FALSE)

# Simple histograms (unweighted, portfolio-friendly quick look)
p1 <- ggplot(df, aes(x = sbp_mean, fill = period)) +
  geom_histogram(bins = 40, alpha = 0.6, position = "identity") +
  labs(x = "Mean systolic blood pressure (mmHg)", y = "Count", title = "SBP distribution by period")

ggsave(here("reports/figures/01_sbp_hist_by_period.png"), p1, width = 8, height = 5, dpi = 200)

p2 <- ggplot(df, aes(x = dqi, fill = period)) +
  geom_histogram(bins = 40, alpha = 0.6, position = "identity") +
  labs(x = "Diet Quality Index (standardized)", y = "Count", title = "DQI distribution by period")

ggsave(here("reports/figures/02_dqi_hist_by_period.png"), p2, width = 8, height = 5, dpi = 200)

# Survey-weighted predicted lines from the main model
options(survey.lonely.psu = "adjust")
des <- svydesign(ids=~SDMVPSU, strata=~SDMVSTRA, weights=~w, nest=TRUE, data=df)
fit <- svyglm(sbp_mean ~ dqi * period_post + RIDAGEYR + sex + race_eth, design=des)

# Prediction grid: hold covariates at typical values
grid <- expand_grid(
  dqi = seq(quantile(df$dqi, 0.02, na.rm=TRUE), quantile(df$dqi, 0.98, na.rm=TRUE), length.out = 60),
  period_post = c(0, 1),
  RIDAGEYR = median(df$RIDAGEYR, na.rm=TRUE),
  sex = df$sex %>% as.character() %>% (\(x) x[!is.na(x)][1])() %>% factor(levels=levels(df$sex)),
  race_eth = df$race_eth %>% as.character() %>% (\(x) x[!is.na(x)][1])() %>% factor(levels=levels(df$race_eth))
) %>%
  mutate(period = if_else(period_post == 1, "post", "pre"))

pred <- predict(fit, newdata = grid, se.fit = TRUE)
grid$sbp_hat <- as.numeric(pred$fit)
grid$sbp_lo  <- grid$sbp_hat - 1.96 * as.numeric(pred$se.fit)
grid$sbp_hi  <- grid$sbp_hat + 1.96 * as.numeric(pred$se.fit)

p3 <- ggplot(grid, aes(x = dqi, y = sbp_hat, color = period)) +
  geom_line(linewidth = 1) +
  geom_ribbon(aes(ymin = sbp_lo, ymax = sbp_hi, fill = period), alpha = 0.15, color = NA) +
  labs(
    x = "Diet Quality Index (standardized)",
    y = "Predicted mean SBP (mmHg)",
    title = "Diet quality–SBP association pre vs post pandemic (survey-weighted model)"
  )

ggsave(here("reports/figures/03_predicted_sbp_vs_dqi_pre_post.png"), p3, width = 8, height = 5, dpi = 200)

message("Saved figures in reports/figures/")