# *************************************************************************************************************************
# PIF (Paid In Full) Forecast - Stepwise Selection
# *************************************************************************************************************************

# this script ranks the periphery pif forecast drivers by out-of-sample contribution on top of an unchangeable
# base set. the base four - business_days, wac_spread, fred_pmms, fmac_hpi_growth - are in the model no matter
# what, bc the forecast has to be explained: calendar, incentive, rate level, equity. each round tries adding
# every remaining periphery candidate at each of its screener candidate lags and keeps the addition with the best
# steps 1-3 wape across lock-in rolling origins. entry order is the significance ranking. selection stops when
# no remaining candidate improves wape by more than the improvement threshold.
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
work_dir <- "~/pif_forecast/data/assess"
if (!dir.exists(work_dir)) {dir.create(work_dir, recursive = TRUE)}
setwd(work_dir)

cat(glue("working directory set to {work_dir}"))

# *************************************************************************************************************************
# 1. set-up: define window splits & variable selection
# *************************************************************************************************************************

# configure the forecast vintage, one MUST remain COMMENTED OUT; retro is for out-of-cycle runs or oos performance testing
# selection stops at the vintage date so the search never sees data past the forecast origin
vintage_desc <- c(
  "retro"
  # "latest"
)

# select starting date for the retro vintage...
retro_date <- ymd("2026-05-01")
# ...latest will default date to the month prior to the current month the code is being run
vintage_date <- if (vintage_desc == "retro") {retro_date} else {ymd(floor_date(Sys.Date(), "month") %m-% months(1))}
vintage_label <- format(vintage_date, "%b%Y")

# the unchangeable base set - in the model no matter what stepwise says, starting lags from the legal tuned spec
base_lags <- list(business_days = 0,
                  wac_spread = 1,
                  fred_pmms = 2,
                  fmac_hpi_growth = 1)

# periphery candidates competing for the remaining seats - starting lag is the screener rank-1 lag
# shock versions are era dummy interactions built in data configuration - plain and shocked compete for seats
# base shock terms test slope change alone, periphery shock terms enter paired with their plain version
candidate_vars <- list(seasoned_12m_share = 1,
                       wala_months = 1,
                       fred_pmms_12wk_delta = 1,
                       fred_pmms_12wk_volatility = 1,
                       prior_refi_share = 1,
                       current_share = 1,
                       wac_spread_shock = 1,
                       fred_pmms_shock = 1,
                       fmac_hpi_growth_shock = 1,
                       seasoned_12m_share_shock = 1,
                       wala_months_shock = 1,
                       fred_pmms_12wk_delta_shock = 1,
                       fred_pmms_12wk_volatility_shock = 1,
                       prior_refi_share_shock = 1,
                       current_share_shock = 1)

# choose the start of the training window (earliest series start is Q4 2013...prior is unreliable)
pif_window <- "2013 Oct"
window_start <- ymd(paste(pif_window, "01"))

# selection set-up: forecast steps scored, first rolling origin, minimum wape improvement to enter
# first origin is lock-in start so selection grades on the current era only, training still reaches back to 2013
fcast_steps <- 3
first_origin <- ymd("2022-07-01")
min_improvement <- 0.001

# *************************************************************************************************************************
# 2. bring in the forecast data and the screener peaks
# *************************************************************************************************************************

pif_data <- read_csv("~/pif_forecast/data/pif_fcast_vars_data.csv") %>%
            mutate(date = mdy(date)) %>%
            filter(date >= window_start, date <= vintage_date) %>%
            arrange(date)

# candidate lags per driver from the ccf screener - starting lag always included in the candidate set
lag_peaks <- read_csv(glue("./corr_pif_fcast_vars_peaks_{vintage_label}.csv"))

candidate_lags <- list()
for (i in names(candidate_vars))
  {# shock peaks are a differencing artifact - the dummy switch spike dominates ccf - so shock terms
   # inherit candidate lags from their plain version, same variable with era-specific slope
   peak_var <- str_remove(i, "_shock$")
   candidate_lags[[i]] <- sort(unique(c(candidate_vars[[i]], lag_peaks$lag[lag_peaks$variable == peak_var])))}

# lag floor - no driver affects payoff same month, 30-45 days to close and post
# business_days is in the base pinned at lag 0, calendar known in advance, so every periphery candidate floors at 1
for (i in names(candidate_lags))
  {candidate_lags[[i]] <- candidate_lags[[i]][candidate_lags[[i]] >= 1]}

print(candidate_lags)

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
   for (o in as.list(origin_dates))
     {origin_label <- format(o, "%Y %b")
      test_start <- format(o %m+% months(1), "%Y %b")
      test_end <- format(o %m+% months(fcast_steps), "%Y %b")
      train_data <- pif_frame %>% filter_index(. ~ origin_label) %>% drop_na()
      test_data <- pif_frame %>% filter_index(test_start ~ test_end)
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
# 5. run stepwise selection
# *************************************************************************************************************************
# start from the base four. each round, every remaining periphery candidate is tried at every candidate lag;
# the single best addition enters if it improves wape by more than min_improvement. entry order and
# marginal wape gain per driver is the significance ranking.

current_lags <- base_lags
current_wape <- score_lags(current_lags)
cat(glue("base four wape: {round(current_wape, 4)}"), "\n", sep = "")

selection_log <- list()
selection_log[[1]] <- tibble(round = 0, variable = "base_four", lag = NA_integer_,
                             wape = current_wape, marginal_gain = NA_real_, entered = TRUE)

for (round in 1:length(candidate_vars))
  {remaining_vars <- setdiff(names(candidate_vars), names(current_lags))
   if (length(remaining_vars) == 0) break
   best_var <- NULL
   best_lag <- NA_integer_
   best_wape <- Inf
   best_trial <- NULL
   for (i in remaining_vars)
     {for (candidate in candidate_lags[[i]])
        {trial_lags <- current_lags
         trial_lags[[i]] <- candidate
         # periphery shock terms enter paired with plain version so pre-lock-in slope is not forced to zero
         plain_var <- str_remove(i, "_shock$")
         if (str_detect(i, "_shock$") & !plain_var %in% names(trial_lags)) {trial_lags[[plain_var]] <- candidate}
         trial_wape <- score_lags(trial_lags)
         cat(glue("round {round} | try {i} lag {candidate} | wape {round(trial_wape, 4)}"), "\n", sep = "")
         if (trial_wape < best_wape)
           {best_var <- i
            best_lag <- candidate
            best_wape <- trial_wape
            best_trial <- trial_lags}
        }
     }
   marginal_gain <- current_wape - best_wape
   entered <- marginal_gain > min_improvement
   selection_log[[length(selection_log) + 1]] <- tibble(round = round, variable = best_var, lag = best_lag,
                                                        wape = best_wape, marginal_gain = marginal_gain,
                                                        entered = entered)
   cat(glue("round {round} | best addition {best_var} lag {best_lag} | wape {round(best_wape, 4)} | gain {round(marginal_gain, 4)} | entered {entered}"), "\n", sep = "")
   if (!entered) break
   current_lags <- best_trial
   current_wape <- best_wape
  }

# *************************************************************************************************************************
# 6. bind and export
# *************************************************************************************************************************

# selected drivers in entry order - base four first, then periphery in significance order
selected_lags <- tibble(entry_order = seq_along(current_lags),
                        variable = names(current_lags),
                        lag = unlist(current_lags),
                        wape = current_wape,
                        vintage = vintage_label)

write_csv(selected_lags, glue("./stepwise_selected_pif_lags_{vintage_label}.csv"))
print(glue("Selected lags written to ./stepwise_selected_pif_lags_{vintage_label}.csv"))

# full selection log so every round, best addition, and marginal gain is on disk
write_csv(bind_rows(selection_log), glue("./pif_stepwise_selection_log_{vintage_label}.csv"))
print(glue("Selection log written to ./pif_stepwise_selection_log_{vintage_label}.csv"))

print(selected_lags)
