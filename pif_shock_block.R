# *************************************************************************************************************************
# PIF shock block - paste after the monthly list aggregation in 01_data_configuration_v2.r
# *************************************************************************************************************************

# era shock dummies - lock-in starts jul 2022, relationships differ by era so drivers get shocked versions
# smoothed version phases the shock in over the first lock-in year, same pattern as covid_shock in the office code
pif_fcast_vars_data <- pif_fcast_vars_data %>%
                       mutate(date = mdy(date),
                              business_days = map_int(date, ~ sum(!weekdays(seq.Date(.x, .x %m+% months(1) - days(1), by = "day")) %in% c("Saturday", "Sunday"))),
                              lockin_shock = if_else(date >= ymd("2022-07-01"), 1, 0),
                              lockin_shock_smoothed = case_when(date < ymd("2022-07-01") ~ 0.0,
                                                                date < ymd("2022-10-01") ~ 0.25,
                                                                date < ymd("2023-01-01") ~ 0.50,
                                                                date < ymd("2023-04-01") ~ 0.75,
                                                                TRUE ~ 1),
                              across(c(wac_spread, fred_pmms, fred_pmms_12wk_delta, fred_pmms_12wk_volatility,
                                       prior_refi_share, seasoned_12m_share, wala_months, fmac_hpi_growth,
                                       current_share),
                                     .fns = list(shock = ~ .x * lockin_shock),
                                     .names = "{.col}_{.fn}"))
