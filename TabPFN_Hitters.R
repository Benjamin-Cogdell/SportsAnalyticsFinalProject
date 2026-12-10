Sys.unsetenv("LD_PRELOAD")

library(tidymodels)
library(tidyverse)
library(tabpfn)
library(tictoc)
# ---- Load data ----
bat_train   <- readRDS("bat_train.rds")
bat_test    <- readRDS("bat_test.rds")
bat_folds   <- readRDS("bat_folds.rds")

mlb_metrics <- metric_set(roc_auc, pr_auc, brier_class)

## Columns that aren't predictors
id_cols <- c("playerid", "year", "teamName", "LeagueAbbr", "lastname", "firstname",
             "ht", "borndate", "Place", "hsname", "hsplace", "posit", "class")

ctrl <- control_tab_pfn()

## TabPFN wants raw data (no scaling or dummies), so just fix types and Inf values
## Factor levels come from all of bat_train so every fold codes categories the same way
char_cols <- names(select(bat_train, where(is.character)))

fix_types <- function(df) {
  df |>
    mutate(
      across(all_of(char_cols), ~ factor(.x, levels = sort(unique(bat_train[[cur_column()]])))),
      across(where(is.logical), as.integer),
      across(where(is.numeric), ~ if_else(is.finite(.x), .x, NA_real_))
    )
}

## Fit TabPFN on the analysis set of one split and predict its assessment set
## Extra arguments (e.g., balance_probabilities) are passed on to tab_pfn()
tabpfn_resample <- function(split, ...) {
  fit <- tab_pfn(made_mlb ~ ., data = analysis(split) |> fix_types() |> select(-any_of(id_cols)),
                 control = ctrl, ...)
  augment(fit, assessment(split) |> fix_types())
}

tic("TabPFN hitters, 10-fold CV")
pfn_cv <- bat_folds |>
  mutate(.preds = map(splits, tabpfn_resample))
toc()

## Out-of-fold predictions, one row per training set hitter-season
pfn_oof <- pfn_cv |>
  select(id, .preds) |>
  unnest(.preds)

## Re-sampled estimates: compute the metrics per fold, then average (like collect_metrics())
pfn_cv_metrics <- pfn_oof |>
  group_by(id) |>
  mlb_metrics(truth = made_mlb, .pred_yes) |>
  group_by(.metric) |>
  summarize(mean = mean(.estimate), std_err = sd(.estimate) / sqrt(n()), n = n())

print(pfn_cv_metrics)
saveRDS(pfn_oof, "hit_tabpfn_oof.rds")
saveRDS(pfn_cv_metrics, "hit_tabpfn_cv_metrics.rds")

## Test set: fit on all of bat_train, predict bat_test
tic("TabPFN hitters, test set")
hit_pfn_fit  <- tab_pfn(made_mlb ~ ., data = bat_train |> fix_types() |> select(-any_of(id_cols)),
                        control = ctrl)
hit_pfn_test <- augment(hit_pfn_fit, bat_test |> fix_types())
toc()

hit_pfn_test |> mlb_metrics(truth = made_mlb, .pred_yes) |> print()
saveRDS(hit_pfn_test, "hit_tabpfn_test_preds.rds")