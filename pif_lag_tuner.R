# *************************************************************************************************************************
# PIF (Paid In Full) Forecast - Lag Tuner
# *************************************************************************************************************************

# this script searches lag combinations for the pif forecast drivers and selects the combination with the best
# out-of-sample performance. candidate lags come from the ccf lag screener peaks file. scoring is rolling-origin
# expanding window, wape on pif_rate over steps 1-3, realized regressor path.
#
# Stephen Gardner, smg263@georgetown.edu

# *************************************************************************************************************************
# configuration - import packages, create working directories, set-up environment connections
# *************************************************************************************************************************

# clear out the environment to start
rm(list = ls())
options(scipen = 999)

# load libraries
library(tidyverse)
library(lubridate)
library(glue)
library(fpp3)

# set the working directory
work_dir <- "~/pif_forecast/data/forecast"
if (!dir.exists(work_dir)) {dir.create(work_dir, recursive = TRUE)}
setwd(work_dir)

cat(glue("working directory set to {work_dir}"))

# *************************************************************************************************************************
# 1. set-up: define window splits & variable selection
# *************************************************************************************************************************

# configure the forecast vintage, one MUST remain COMMENTED OUT; retro is for out-of-cycle runs or oos performance testing
# tuning stops at the vintage date so the lag search never sees data past the forecast origin
vintage_desc <- c(
  "retro"
  # "latest"
)

# select starting date for the retro vintage...
retro_date <- ymd("2025-10-01")
# ...latest will default date to the month prior to the current month the code is being run
vintage_date <- if (vintage_desc == "retro") {retro_date} else {ymd(floor_date(Sys.Date(), "month") %m-% months(1))}
vintage_label <- format(vintage_date, "%b%Y")

# create the lag list forecast vars - starting lags, the tuner searches around these
pif_lags <- list(wac_spread = 1,
                 fred_pmms = 1,
                 fred_pmms_12wk_delta = 2,
                 prior_refi_share = 0,
                 seasoned_12m_share = 0,
                 fmac_hpi_growth = 0)

# every candidate driver - current spec plus variables to test for inclusion
candidate_vars <- list(wac_spread = 1,
                       fred_pmms = 1,
                       fred_pmms_12wk_delta = 2,
                       prior_refi_share = 0,
                       seasoned_12m_share = 0,
                       fmac_hpi_growth = 0,
                       fred_pmms_12wk_volatility = 0,
                       current_share = 0,
                       itm_share = 0)

# choose the start of the training window (earliest series start is Q4 2013...prior is unreliable)
pif_window <- "2013 Oct"
window_start <- ymd(paste(pif_window, "01"))

# tuning set-up: forecast steps scored, first rolling origin, max search passes
fcast_steps <- 3
first_origin <- ymd("2020-01-01")
max_passes <- 3

# *************************************************************************************************************************
# 2. bring in the forecast data and the screener peaks
# *************************************************************************************************************************

pif_data <- read_csv("~/pif_forecast/data/pif_fcast_vars_data.csv") %>%
            mutate(date = mdy(month)) %>%
            filter(date >= window_start, date <= vintage_date) %>%
            arrange(date)

# candidate lags per driver from the ccf screener - starting lag always included in the candidate set
lag_peaks <- read_csv(glue("./corr_pif_fcast_vars_peaks_{vintage_label}.csv"))

candidate_lags <- list()
for (i in names(candidate_vars))
  {candidate_lags[[i]] <- sort(unique(c(candidate_vars[[i]], lag_peaks$lag[lag_peaks$variable == i])))}

# *************************************************************************************************************************
# 3. build the model frame for a given lag combination
# *************************************************************************************************************************

build_frame <- function(lag_list)
  {pif_vars <- pif_data
   for (i in names(lag_list)) {pif_vars <- pif_vars %>% mutate("{i}_lag{lag_list[[i]]}" := lag(.data[[i]], lag_list[[i]]))}
   pif_dummy_vars <- pif_vars
   for (n in 1:3) {pif_dummy_vars <- pif_dummy_vars %>% mutate("quarter_{n}" := as.integer(quarter(date) == n))}
   pif_dummy_vars %>%
     mutate(date = yearmonth(date)) %>%
     tsibble(index = date) %>%
     select(date, pif_rate, contains("_lag"), contains("quarter_"))
  }

# *************************************************************************************************************************
# 4. score a lag combination out-of-sample
# *************************************************************************************************************************
# rolling origin, expanding window. each origin fits through the origin month and forecasts steps 1-3
# on the realized regressor path. returns wape across all origins and steps.

score_lags <- function(lag_list)
  {pif_frame <- build_frame(lag_list)
   pif_lag_vars <- glue("{names(lag_list)}_lag{unlist(lag_list)}")
   ssnl_dummy_vars <- grep("^quarter_", names(pif_frame), value = TRUE)
   ar1_dl <- glue("log(pif_rate) ~ pdq(1,0,0) + PDQ(0,0,0) + {glue_collapse(c(pif_lag_vars, ssnl_dummy_vars), '+')}")
   origin_dates <- seq.Date(first_origin, vintage_date %m-% months(fcast_steps), by = "month")
   score_list <- list()
   for (o in origin_dates)
     {origin_ym <- yearmonth(o)
      train_data <- pif_frame %>% filter_index(. ~ origin_ym) %>% drop_na()
      test_data <- pif_frame %>% filter_index(origin_ym + 1 ~ origin_ym + fcast_steps)
      if (nrow(test_data) < fcast_steps) next
      fit <- train_data %>% model(ar1_dl = ARIMA(as.formula(ar1_dl)))
      fcst <- fit %>% forecast(new_data = test_data)
      score_list[[as.character(o)]] <- fcst %>%
                                       as_tibble() %>%
                                       select(date, .mean) %>%
                                       left_join(pif_frame %>% as_tibble() %>% select(date, pif_rate), by = "date") %>%
                                       mutate(origin = o, steps_ahead = row_number())
     }
   score_data <- bind_rows(score_list)
   sum(abs(score_data$pif_rate - score_data$.mean)) / sum(score_data$pif_rate)
  }

# *************************************************************************************************************************
# 5. run the search
# *************************************************************************************************************************
# coordinate search with inclusion moves - hold all else fixed, move one driver at a time: change its lag,
# drop it from the spec, or add a candidate driver not currently in. keep the move only if wape improves.
# repeat passes until a full pass makes no improvement or max_passes is hit. every tried combination is
# logged with its parameter count so the best combo at each n can be compared after the search.

current_lags <- pif_lags
current_wape <- score_lags(current_lags)
cat(glue("starting lags wape: {round(current_wape, 4)}"), "\n", sep = "")

search_log <- list()
search_log[[1]] <- tibble(pass = 0, variable = "starting_lags", move = "start", n_params = length(current_lags),
                          wape = current_wape, accepted = TRUE,
                          combo = glue_collapse(glue("{names(current_lags)}_lag{unlist(current_lags)}"), ", "))

for (pass in 1:max_passes)
  {improved <- FALSE
   for (i in names(candidate_vars))
     {trial_sets <- list()
      if (i %in% names(current_lags))
        {if (length(current_lags) > 1) trial_sets$drop <- current_lags[names(current_lags) != i]
         for (candidate in candidate_lags[[i]])
           {if (candidate == current_lags[[i]]) next
            trial_lags <- current_lags
            trial_lags[[i]] <- candidate
            trial_sets[[glue("lag{candidate}")]] <- trial_lags}
        } else
        {for (candidate in candidate_lags[[i]])
           {trial_lags <- current_lags
            trial_lags[[i]] <- candidate
            trial_sets[[glue("add_lag{candidate}")]] <- trial_lags}
        }
      for (move in names(trial_sets))
        {trial_wape <- score_lags(trial_sets[[move]])
         accepted <- trial_wape < current_wape
         search_log[[length(search_log) + 1]] <- tibble(pass = pass, variable = i, move = move,
                                                        n_params = length(trial_sets[[move]]),
                                                        wape = trial_wape, accepted = accepted,
                                                        combo = glue_collapse(glue("{names(trial_sets[[move]])}_lag{unlist(trial_sets[[move]])}"), ", "))
         cat(glue("pass {pass} | {i} {move} | n {length(trial_sets[[move]])} | wape {round(trial_wape, 4)} | accepted {accepted}"), "\n", sep = "")
         if (accepted)
           {current_lags <- trial_sets[[move]]
            current_wape <- trial_wape
            improved <- TRUE
            break}
        }
     }
   if (!improved) break
  }

# *************************************************************************************************************************
# 6. bind and export
# *************************************************************************************************************************

# chosen lags - this is the file the forecast pipeline will read directly in v2
chosen_lags <- tibble(variable = names(current_lags),
                      lag = unlist(current_lags),
                      wape = current_wape,
                      vintage = vintage_label)

write_csv(chosen_lags, glue("./chosen_pif_lags_{vintage_label}.csv"))
print(glue("Chosen lags written to ./chosen_pif_lags_{vintage_label}.csv"))

# full search log so every tried combination and its score is on disk
search_log_data <- bind_rows(search_log)
write_csv(search_log_data, glue("./pif_lag_search_log_{vintage_label}.csv"))

# best combination at each parameter count - the comparison table for how many drivers the spec should carry
best_by_n <- search_log_data %>%
             group_by(n_params) %>%
             slice_min(wape, n = 1, with_ties = FALSE) %>%
             ungroup() %>%
             arrange(n_params) %>%
             select(n_params, wape, combo)
write_csv(best_by_n, glue("./pif_best_combo_by_n_{vintage_label}.csv"))
print(best_by_n)
print(glue("Search log written to ./pif_lag_search_log_{vintage_label}.csv"))

print(chosen_lags)
