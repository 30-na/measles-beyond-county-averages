# County-year measures and statewide student percentages.
library(dplyr)

out <- Sys.getenv('MMR_DATA', 'processed_data')  

school <- read.csv(file.path(out, 'school_year_data.csv'),
  colClasses = c(id = 'character'),
  na.strings = c('', 'NA'), fileEncoding = 'UTF-8')

school$period <- factor(school$period, levels = c('Pre', 'Pandemic', 'Post'))

included <- school %>% filter(exclusion == 'Included')

county <- included %>% 
group_by(county, year, period) %>% 
summarise(
  n_schools = n(),
  total_enrollment = sum(enrollment[valid_enrollment]),
  average = sum(enrollment[valid_enrollment] * coverage[valid_enrollment]) / total_enrollment,
  gap = median(coverage) - as.numeric(quantile(coverage, .10, type = 7)),
  weighted_sd = sqrt(sum(enrollment[valid_enrollment] *
    (coverage[valid_enrollment] - average)^2) / total_enrollment),
  mad = mad(coverage, constant = 1), sd = sd(coverage),
  .groups = 'drop') %>%
  # Disparity needs at least two schools: leave all four measures missing otherwise.
  mutate(across(c(gap, weighted_sd, mad, sd), ~ ifelse(n_schools > 1, .x, NA_real_)))

write.csv(county, file.path(out, 'county_year_measures.csv'), row.names = FALSE,
  na = '', fileEncoding = 'UTF-8')

# County assignment is not required for the statewide student percentages.
students <- school %>% 
filter(valid_coverage, valid_enrollment) %>%
group_by(year) %>%
  summarise(below95 = 100 * sum(enrollment[coverage < 95]) / sum(enrollment),
    between95_97 = 100 * sum(enrollment[coverage >= 95 & coverage < 97]) / sum(enrollment),
    atleast97 = 100 * sum(enrollment[coverage >= 97]) / sum(enrollment), .groups = 'drop') %>% arrange(year)
write.csv(students, file.path(out, 'student_percentages.csv'), row.names = FALSE,
  na = '', fileEncoding = 'UTF-8')
cat('Saved county-year measures and student percentages.\n')
