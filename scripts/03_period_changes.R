# County-period measures (mean of annual values) and county-average coverage category.
library(dplyr)

out <- Sys.getenv('MMR_DATA', 'processed_data')

county <- read.csv(
  file.path(out, 'county_year_measures.csv'),
  na.strings = c('', 'NA'),
  fileEncoding = 'UTF-8'
  )

county$period <- factor(
  county$period, levels = c('Pre', 'Pandemic', 'Post'))

metrics <- c('gap', 'weighted_sd', 'mad', 'sd', 'average')
  county_years <- county %>% 
  group_by(county) %>% 
  summarise(n_years = n_distinct(year), 
  .groups = 'drop'
  )
  
periods <- county %>% 
  group_by(county, period) %>%
  summarise(
    across(all_of(metrics), ~ mean(.x[is.finite(.x)])),
    .groups = 'drop') %>%
  mutate(
    included_county = county %in% county_years$county[county_years$n_years == 12],
    coverage_class = as.integer(cut(average, c(-Inf, 95, 97, Inf), 
    right = FALSE)))


write.csv(periods, file.path(out, 'county_period_measures.csv'), row.names = FALSE,
  na = '', fileEncoding = 'UTF-8')
cat('Saved county-period measures.\n')
