# *************************************************************************************************************************
# PIF (Paid In Full) Forecast - CCF Lag Screener
# *************************************************************************************************************************

# this script screens cross-correlations (on first differences) between log(pif_rate) and the forecast drivers
# over a pre-defined lag grid. the strongest correlations on the grid define the lag search space for the tuner.
# mapped from MOF_CCF_Lag_Screener.R - single national series here, so no fundamental/metro loops.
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

# set the working directory
work_dir <- "~/pif_forecast/data/forecast"
if (!dir.exists(work_dir)) {dir.create(work_dir, recursive = TRUE)}
setwd(work_dir)

cat(glue("working directory set to {work_dir}"))

# *************************************************************************************************************************
# 1. set-up: define window splits & variable selection
# *************************************************************************************************************************

# configure the forecast vintage, one MUST remain COMMENTED OUT; retro is for out-of-cycle runs or oos performance testing
# screening stops at the vintage date so the lag search never sees data past the forecast origin
vintage_desc <- c(
  "retro"
  # "latest"
)

# select starting date for the retro vintage...
retro_date <- ymd("2025-10-01")
# ...latest will default date to the month prior to the current month the code is being run
vintage_date <- if (vintage_desc == "retro") {retro_date} else {ymd(floor_date(Sys.Date(), "month") %m-% months(1))}
vintage_label <- format(vintage_date, "%b%Y")

# create the lag list forecast vars - same list as the forecast model, values are placeholders until the tuner runs
pif_lags <- list(wac_spread = 0,
                 fred_pmms = 0,
                 fred_pmms_12wk_delta = 0,
                 prior_refi_share = 0,
                 seasoned_12m_share = 0,
                 fmac_hpi_growth = 0,
                 fred_pmms_12wk_volatility = 0,
                 current_share = 0,
                 itm_share = 0)

# choose the start of the training window (earliest series start is Q4 2013...prior is unreliable)
pif_window <- "2013 Oct"
window_start <- ymd(paste(pif_window, "01"))

# create a lag grid - monthly lags, 0 through 12
lag_list <- c(0:12)
corr_list <- list()

# *************************************************************************************************************************
# 2. bring in the forecast data
# *************************************************************************************************************************

pif_data <- read_csv("~/pif_forecast/data/pif_fcast_vars_data.csv") %>%
            mutate(date = mdy(month)) %>%
            filter(date >= window_start, date <= vintage_date) %>%
            arrange(date)

# *************************************************************************************************************************
# 3. run correlation loop
# *************************************************************************************************************************
# ccf on first differences, log(pif_rate) against each driver - positive lag means the driver leads payoffs

for (x in names(pif_lags))
  {if (!x %in% names(pif_data)) next
# drop incomplete rows for this driver
   comparison_data <- pif_data %>%
                      select(date, pif_rate, all_of(x)) %>%
                      drop_na(pif_rate, all_of(x)) %>%
                      arrange(date)

   if (nrow(comparison_data) < 30) next
   ccf_matrix <- ccf(diff(log(comparison_data$pif_rate)),
                     diff(comparison_data[[x]]),
                     lag.max = max(lag_list),
                     plot = FALSE,
                     na.action = na.omit)

   corr_list[[x]] <- tibble(variable = x,
                            lag = as.vector(ccf_matrix$lag),
                            correlation = as.vector(ccf_matrix$acf)) %>%
                     mutate(lag = glue("Lag {lag}")) %>%
                     filter(lag %in% glue("Lag {lag_list}")) %>%
                     pivot_wider(names_from = lag, values_from = correlation)
  } # end x in names(pif_lags)

# *************************************************************************************************************************
# 4. bind and export
# *************************************************************************************************************************

# bind the per-driver results into one data frame
corr_pif_fcast_vars <- bind_rows(corr_list) %>%
                       select(variable, everything())

write_csv(corr_pif_fcast_vars, glue("./corr_pif_fcast_vars_{vintage_label}.csv"))
print(glue("Correlation table written to ./corr_pif_fcast_vars_{vintage_label}.csv"))

# pull the top 3 |correlation| lags per driver - these peaks are the tuner's search space, and this table is the
# same one a person would use to hand-pick lags, so the process on disk matches the manual process
lag_peaks <- corr_pif_fcast_vars %>%
             pivot_longer(cols = starts_with("Lag"),
                          names_to = "lag", values_to = "correlation") %>%
             mutate(lag = as.integer(str_remove(lag, "Lag ")),
                    abs_corr = abs(correlation)) %>%
             group_by(variable) %>%
             arrange(desc(abs_corr), .by_group = TRUE) %>%
             slice_head(n = 3) %>%
             mutate(peak_rank = row_number()) %>%
             ungroup() %>%
             select(variable, peak_rank, lag, correlation)

write_csv(lag_peaks, glue("./corr_pif_fcast_vars_peaks_{vintage_label}.csv"))
print(glue("Peak lags written to ./corr_pif_fcast_vars_peaks_{vintage_label}.csv"))

# store the peaks in a list, one entry per driver, so they can be pulled straight into other code blocks
peak_list <- list()
for (i in seq_len(nrow(lag_peaks)))
  {
  peak_list[[lag_peaks$variable[i]]] <- c(peak_list[[lag_peaks$variable[i]]], lag_peaks$lag[i])
}
