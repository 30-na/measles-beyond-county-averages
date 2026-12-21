# Matched-school changes from the pre-pandemic period (Figure 1C).
# Schools: >= 3 pre-pandemic years and all 3 pandemic and all 3 post-pandemic years with valid coverage.
library(dplyr)
library(tidyr)

out <- Sys.getenv('MMR_DATA', 'processed_data')  

school <- read.csv(file.path(out, 'school_year_data.csv'),
  colClasses = c(id = 'character'),
  na.strings = c('', 'NA'), fileEncoding = 'UTF-8')
  
school$period <- factor(school$period, levels = c('Pre', 'Pandemic', 'Post'))
school_counties <- school %>% distinct(id, county)
school_periods <- school %>% 
  filter(valid_coverage) %>%
  group_by(id, period) %>%
  summarise(coverage = mean(coverage), years = n_distinct(year), .groups = 'drop')
  cohort <- school_periods %>% pivot_wider(names_from = period, values_from = c(coverage, years)) %>%
    filter(years_Pre >= 3, years_Pandemic == 3, years_Post == 3) %>%
    left_join(school_counties, by = 'id', relationship = 'many-to-one') %>%
    mutate(baseline_group = cut(coverage_Pre, c(-Inf, 90, 95, 97, Inf), right = FALSE,
      labels = c('<90%', '90-<95%', '95-<97%', '>=97%')),
      pandemic_decline = coverage_Pre - coverage_Pandemic,
      post_decline = coverage_Pre - coverage_Post)

write.csv(cohort, file.path(out, 'school_changes.csv'), row.names = FALSE,
  na = '', fileEncoding = 'UTF-8')
cat('Saved matched-school changes.\n')
