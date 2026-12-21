# All period tests and school-change tests in one flat table.
library(dplyr)
library(tidyr)
out <- Sys.getenv('MMR_DATA', 'processed_data')  # scenario runs (script 08) set another folder
county_periods <- read.csv(file.path(out, 'county_period_measures.csv'),
  na.strings = c('', 'NA'), fileEncoding = 'UTF-8') %>% filter(included_county)
metrics <- c('gap', 'weighted_sd', 'mad', 'sd')
periods <- c('Pre', 'Pandemic', 'Post')
paired <- list()
overall <- list()
for (metric in metrics) {
  wide <- county_periods %>% select(county, period, all_of(metric)) %>%
    pivot_wider(names_from = period, values_from = all_of(metric)) %>%
    filter(if_all(all_of(periods), is.finite))
  values <- as.matrix(wide[, periods])
  test <- friedman.test(values)
  overall[[metric]] <- data.frame(analysis = 'period_changes', method = 'Friedman', metric,
    comparison = 'All periods', n_counties = nrow(values), statistic = unname(test$statistic), p = test$p.value)
  for (pair in list(c('Pre', 'Pandemic'), c('Pre', 'Post'), c('Pandemic', 'Post'))) {
    change <- values[, pair[2]] - values[, pair[1]]
    # Paired Wilcoxon signed-rank test; estimate and 95% CI are Hodges-Lehmann (pseudo-median of the change).
    test <- suppressWarnings(wilcox.test(change, exact = FALSE, correct = TRUE, conf.int = TRUE))
    paired[[length(paired) + 1]] <- data.frame(analysis = 'period_changes',
      method = 'Paired Wilcoxon with Hodges-Lehmann CI', metric, comparison = paste(pair[2], '-', pair[1]),
      n_counties = length(change), estimate = unname(test$estimate), low = test$conf.int[1],
      high = test$conf.int[2], p = test$p.value)
  }
}
paired <- bind_rows(paired) %>% group_by(metric) %>% mutate(p_holm = p.adjust(p, 'holm')) %>% ungroup()
# Each metric is its own analysis: Friedman p is not adjusted across metrics;
# the pairwise Wilcoxon p-values are Holm-adjusted within each metric (3 comparisons).
overall <- bind_rows(overall)
results <- list(overall, paired)

# School-level decline from the pre-pandemic baseline, tested per group (H0: decline = 0).
cohort <- read.csv(file.path(out, 'school_changes.csv'), colClasses = c(id = 'character'),
  na.strings = c('', 'NA'), fileEncoding = 'UTF-8')
rows <- list()
for (group in c('<90%', '90-<95%', '95-<97%', '>=97%')) {
  schools <- cohort[cohort$baseline_group == group, ]
  for (change in c('pandemic_decline', 'post_decline')) {
    # Wilcoxon signed-rank test with a Hodges-Lehmann estimate and 95% interval.
    test <- suppressWarnings(wilcox.test(schools[[change]], mu = 0, exact = FALSE, correct = TRUE, conf.int = TRUE))
    rows[[length(rows) + 1]] <- data.frame(analysis = 'baseline_coverage',
      method = 'Wilcoxon signed-rank with Hodges-Lehmann CI', metric = 'coverage_decline', group,
      comparison = if (change == 'pandemic_decline') 'Pandemic vs Pre' else 'Post vs Pre',
      n_schools = nrow(schools), n_counties = n_distinct(schools$county, na.rm = TRUE),
      median = median(schools[[change]]), estimate = unname(test$estimate),
      low = test$conf.int[1], high = test$conf.int[2], p = test$p.value)
  }
}
# Holm correction across the 8 group x follow-up tests.
results[[length(results) + 1]] <- bind_rows(rows) %>% mutate(p_holm = p.adjust(p, 'holm'))
results <- bind_rows(results) %>% select(analysis, method, metric, group, comparison,
  n_counties, n_schools, median, estimate, low, high, statistic, p, p_holm)
write.csv(results, file.path(out, 'statistical_results.csv'), row.names = FALSE,
  na = '', fileEncoding = 'UTF-8')
cat('Saved all tests and confidence intervals in statistical_results.csv.\n')
