# pif burnout variables - incentive_max_prior gap rolled up from loan level
# integration into 01_data_configuration_v2.r, run whole script from top:
# 1. fred download section: set pmms cosd back to 2000-01-01 so loans originated before
#    oct 2013 get their real best-prior window. training window stays oct 2013.
# 2. paste section a right after the fred download loop closes.
# 3. paste section b inside the period loop, after the existing pmms join and
#    before group_by/summarise.
# 4. add the two section c lines to the existing summarise.
# column names assumed from the build: activity_month, origination_date, note_rate,
# current_upb, fred_pmms - all rates decimal.
#-------------------------------------------------------------------------------------------
# section a - burnout lookup: lowest pmms from eligibility month through month before activity month
#-------------------------------------------------------------------------------------------
pmms_monthly <- fred_data$pmms %>%
  transmute(month = floor_date(month, "month"),
            pmms_rate = fred_pmms) %>%
  arrange(month)
burnout_lookup_list <- list()
for (i in 2:nrow(pmms_monthly))
  {
  prior_pmms <- pmms_monthly$pmms_rate[1:(i - 1)]
  burnout_lookup_list[[i]] <- tibble(activity_month = pmms_monthly$month[i],
                                     eligible_month = pmms_monthly$month[1:(i - 1)],
                                     pmms_min_prior = rev(cummin(rev(prior_pmms))))
  }
burnout_lookup <- bind_rows(burnout_lookup_list)
#-------------------------------------------------------------------------------------------
# section b - loan-level burnout mutate, inside period loop after pmms join
#-------------------------------------------------------------------------------------------
#    mutate(eligible_month = floor_date(origination_date, "month") %m+% months(12),
#           eligible_month = pmax(eligible_month, min(pmms_monthly$month))) %>%
#    left_join(burnout_lookup, by = c("activity_month", "eligible_month")) %>%
#    mutate(incentive_current = note_rate - fred_pmms,
#           incentive_max_prior = note_rate - pmms_min_prior,
#           burnout_gap = coalesce(pmax(incentive_max_prior - incentive_current, 0), 0),
#           burned_out_flag = if_else(coalesce(incentive_max_prior, 0) >= .005 & burnout_gap >= .005, 1, 0)) %>%
#-------------------------------------------------------------------------------------------
# section c - two lines for the existing summarise
#-------------------------------------------------------------------------------------------
#              burnout_gap_wgtavg = weighted.mean(burnout_gap, current_upb, na.rm = TRUE),
#              burned_out_share = sum(if_else(burned_out_flag == 1, current_upb, 0), na.rm = TRUE) / sum(current_upb, na.rm = TRUE),
