# One summary figure per inequality metric: figures/<metric>_summary_figure.png
# A = map, B = county inequality by period, C = school declines,
# D = students by coverage category, E = distribution of students by school coverage.
library(dplyr)
library(tidyr)
library(ggplot2)
library(sf)
library(cowplot)

data_dir <- Sys.getenv('MMR_DATA', 'processed_data')  # script 08 sets these two for its scenarios
fig_suffix <- Sys.getenv('MMR_SUFFIX', '')
dir.create('figures', showWarnings = FALSE)

# Settings
periods <- c('Pre', 'Pandemic', 'Post')
period_short <- c(Pre = 'Pre-pandemic', Pandemic = 'Pandemic', Post = 'Post-pandemic')
period_names <- c(Pre = 'Pre-pandemic\n2014-15 to 2019-20',
  Pandemic = 'Pandemic\n2020-21 to 2022-23', Post = 'Post-pandemic\n2023-24 to 2025-26')
period_colors <- c(Pre = '#2A9D8F', Pandemic = '#E9A23B', Post = '#8C510A')
short_names <- c(gap = 'Median - P10 gap', weighted_sd = 'Weighted SD', mad = 'MAD', sd = 'SD')
map_colors <- c('1_1' = '#F7D6C4', '2_1' = '#D7C9E2', '3_1' = '#8DC7E2',
  '1_2' = '#F2A271', '2_2' = '#AD8CC4', '3_2' = '#438CC2',
  '1_3' = '#BB302D', '2_3' = '#7950A6', '3_3' = '#145A91')
ink <- '#1F2933'
format_p <- function(p) ifelse(p < .001, 'p < 0.001', paste('p =', sprintf('%.3f', p)))
style <- theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank(), legend.position = 'bottom',
  text = element_text(size = 12.5, color = ink), axis.text = element_text(size = 11.5, color = '#3E4C59'),
  axis.title = element_text(size = 12.5), legend.text = element_text(size = 11.5), legend.title = element_text(size = 10.5),
  plot.title = element_text(face = 'bold', size = 13.5, color = ink, margin = margin(b = 8)),
  plot.title.position = 'panel', plot.margin = margin(8, 12, 8, 8))

# Data
shapes <- st_read('raw_data/il_counties.gpkg', quiet = TRUE)
county_periods <- read.csv(file.path(data_dir, 'county_period_measures.csv'))
county_periods$period <- factor(county_periods$period, levels = periods)
stats <- read.csv(file.path(data_dir, 'statistical_results.csv'))
cohort <- read.csv(file.path(data_dir, 'school_changes.csv'))
cohort$baseline_group <- factor(cohort$baseline_group, levels = c('<90%', '90-<95%', '95-<97%', '>=97%'))

# Panel A: county-average coverage x inequality group (30th/70th pre-pandemic percentiles, fixed across periods)
make_panel_a <- function(m) {
  cuts <- quantile(county_periods[[m]][county_periods$period == 'Pre'], c(.3, .7), na.rm = TRUE)
  data <- county_periods %>% mutate(class = as.integer(cut(.data[[m]], c(-Inf, cuts, Inf), right = FALSE)),
    code = ifelse(is.na(class) | is.na(coverage_class), NA, paste(coverage_class, class, sep = '_')))
  maps <- bind_rows(lapply(periods, function(per) shapes %>%
    left_join(data %>% filter(period == per) %>% select(county, code), by = 'county') %>%
    mutate(period = factor(per, levels = periods))))
  key <- expand.grid(coverage = 1:3, inequality = 1:3) %>% mutate(code = paste(coverage, inequality, sep = '_'))
  legend <- ggplot(key, aes(coverage, inequality, fill = code)) +
    geom_tile(color = 'white', linewidth = .5) + scale_fill_manual(values = map_colors, guide = 'none') +
    scale_x_continuous(breaks = 1:3, labels = c('Low\n<95%', 'Medium\n95-<97%', 'High\n>=97%'),
      position = 'top', expand = c(0, 0)) +
    scale_y_continuous(breaks = 1:3, labels = c('Low\nBottom 30%', 'Medium\nMiddle 40%', 'High\nTop 30%'),
      expand = c(0, 0)) +
    coord_fixed() + labs(x = 'County-average coverage', y = 'School-to-school inequality') +
    theme_minimal(base_size = 10) + theme(panel.grid = element_blank(),
      axis.text = element_text(size = 9, color = ink),
      axis.text.x.top = element_text(size = 8.5, color = ink, lineheight = .9),
      axis.title = element_text(size = 10.5, face = 'bold', color = ink),
      axis.title.x = element_text(margin = margin(b = 10)), plot.margin = margin(14, 8, 14, 16))
  map <- ggplot(maps) + geom_sf(aes(fill = code), color = 'white', linewidth = .13) +
    facet_wrap(~period, nrow = 1, labeller = as_labeller(period_names)) +
    scale_fill_manual(values = map_colors, guide = 'none', na.value = '#D1D5DB') + theme_void(base_size = 12) +
    theme(strip.text = element_text(size = 9, color = ink, lineheight = 1.05), plot.margin = margin(10, 22, 8, 8))
  plot_grid(legend, map, nrow = 1, rel_widths = c(.42, 1))
}

# Panel B: county inequality by period; brackets show Holm-adjusted paired Wilcoxon p (script 05)
make_panel_b <- function(m) {
  data <- county_periods %>% filter(included_county) %>% mutate(metric = m, value = .data[[m]])
  top <- max(data$value, na.rm = TRUE)
  friedman_p <- stats$p[stats$method == 'Friedman' & stats$metric == m]
  brackets <- stats %>% filter(analysis == 'period_changes', method != 'Friedman', metric == m) %>%
    mutate(x = c('Pandemic - Pre' = 1, 'Post - Pre' = 1, 'Post - Pandemic' = 2)[comparison],
      xend = c('Pandemic - Pre' = 2, 'Post - Pre' = 3, 'Post - Pandemic' = 3)[comparison],
      level = c('Pandemic - Pre' = 1, 'Post - Pandemic' = 2, 'Post - Pre' = 3)[comparison],
      y = top * (1 + .09 * level), tick = top * .02)
  ggplot(data, aes(period, value, fill = period)) +
    geom_violin(aes(color = period), alpha = .25, linewidth = .6, scale = 'width', width = .85) +
    geom_boxplot(width = .14, outlier.shape = NA, fill = 'white', alpha = .9, linewidth = .5) +
    geom_point(position = position_jitter(width = .08, height = 0, seed = 18), alpha = .35, size = .7) +
    geom_segment(data = brackets, aes(x = x, xend = xend, y = y, yend = y), inherit.aes = FALSE, linewidth = .3, colour = '#6B7785') +
    geom_segment(data = brackets, aes(x = x, xend = x, y = y, yend = y - tick), inherit.aes = FALSE, linewidth = .3, colour = '#6B7785') +
    geom_segment(data = brackets, aes(x = xend, xend = xend, y = y, yend = y - tick), inherit.aes = FALSE, linewidth = .3, colour = '#6B7785') +
    geom_text(data = brackets, aes(x = (x + xend) / 2, y = y, label = format_p(p_holm)), vjust = -.4,
      size = 3.6, colour = '#3E4C59', inherit.aes = FALSE) +
    facet_wrap(~metric) +
    scale_fill_manual(values = period_colors, guide = 'none') +
    scale_color_manual(values = period_colors, guide = 'none') +
    scale_x_discrete(labels = period_short) +
    scale_y_continuous(expand = expansion(mult = c(.03, .08))) +
    labs(title = paste0(short_names[m], ' by period (Friedman ', format_p(friedman_p), ')'),
      x = NULL, y = paste0(short_names[m], ' (pp)')) +
    style + theme(strip.text = element_blank(), panel.grid.major.x = element_blank())
}

# Panel C: school decline from pre-pandemic level by baseline group (* = Holm-adjusted p < 0.05, script 05)
changes <- cohort %>% pivot_longer(c(pandemic_decline, post_decline), names_to = 'followup', values_to = 'decline') %>%
  mutate(followup = factor(followup, labels = c('Pandemic vs Pre', 'Post vs Pre')))
markers <- stats %>% filter(analysis == 'baseline_coverage') %>%
  mutate(followup = factor(comparison, levels = c('Pandemic vs Pre', 'Post vs Pre')),
    marker = ifelse(p_holm < .05, '*', 'ns'), y = max(changes$decline) * 1.2)
counts <- table(cohort$baseline_group)
panel_c <- ggplot(changes, aes(baseline_group, decline, fill = followup)) +
  geom_hline(yintercept = 0, lty = 2, color = 'grey40') +
  geom_boxplot(outlier.alpha = .15, outlier.size = .6, alpha = .85) +
  geom_text(data = markers, aes(x = group, y = y, label = marker, group = followup),
    position = position_dodge(.75), size = 4.5, inherit.aes = FALSE) +
  scale_x_discrete(labels = function(g) paste0(g, '\n(n = ', trimws(format(counts[g], big.mark = ',')), ')')) +
  scale_fill_manual(values = unname(period_colors[c('Pandemic', 'Post')])) +
  labs(title = 'School decline by pre-pandemic coverage', x = 'Pre-pandemic school coverage',
    y = 'Decline from baseline (pp)', fill = NULL) +
  style

# Panel D: % of Illinois students in schools of each coverage category, by year
shares <- read.csv(file.path(data_dir, 'student_percentages.csv')) %>%
  pivot_longer(c(below95, between95_97, atleast97), names_to = 'category', values_to = 'pct') %>%
  mutate(category = factor(category, levels = c('atleast97', 'between95_97', 'below95'),
    labels = c('>=97%', '95-<97%', '<95%')))
panel_d <- ggplot(shares, aes(year, pct, fill = category)) +
  geom_col(width = .75, color = 'black', linewidth = .35) +
  geom_text(aes(label = sprintf('%.1f', pct)), position = position_stack(vjust = .5), size = 2.9, color = 'white') +
  geom_vline(xintercept = c(6.5, 9.5), linetype = 2, color = 'grey30') +
  annotate('text', x = c(3.5, 8, 11), y = 104, label = c('Pre-pandemic', 'Pandemic', 'Post-pandemic'),
    fontface = 'bold', size = 2.9, color = '#172536') +
  scale_fill_manual(values = c('>=97%' = '#145A91', '95-<97%' = '#7950A6', '<95%' = '#BB302D'), name = 'School coverage') +
  scale_y_continuous(breaks = seq(0, 100, 25), expand = c(0, 0)) +
  coord_cartesian(ylim = c(0, 108)) +
  labs(title = 'Students by school coverage category', x = 'School year', y = 'Students (%)') +
  style + theme(axis.text.x = element_text(size = 9.5, angle = 45, hjust = 1), legend.text = element_text(size = 10.5))

# Panel E: student-weighted density of school coverage; each year has equal weight within its period
schools <- read.csv(file.path(data_dir, 'school_year_data.csv')) %>%
  filter(exclusion == 'Included', county %in% county_periods$county[county_periods$included_county]) %>%
  mutate(period = factor(period, levels = periods)) %>%
  group_by(year) %>% mutate(w = ifelse(valid_enrollment, enrollment, 0) / sum(enrollment[valid_enrollment])) %>%
  group_by(period) %>% mutate(w = w / sum(w)) %>% ungroup()
panel_e <- ggplot(schools, aes(coverage, after_stat(density * 100), weight = w, fill = period, color = period)) +
  geom_density(bounds = c(0, 100), adjust = 4, alpha = .18, linewidth = 1.2) +
  scale_x_continuous(breaks = seq(70, 100, 5), expand = c(0, 0)) +
  coord_cartesian(xlim = c(70, 100)) +
  scale_fill_manual(values = period_colors, labels = period_short, name = NULL) +
  scale_color_manual(values = period_colors, labels = period_short, name = NULL) +
  labs(title = 'Distribution of students by school coverage', x = 'School measles coverage (%)', y = 'Students (%)') +
  style + theme(legend.position = c(.03, .97), legend.justification = c(0, 1), legend.direction = 'vertical',
    legend.background = element_rect(fill = 'white', color = NA))

# Combine and save (scenario runs of script 08 save only the SD figure)
for (m in if (nzchar(fig_suffix)) 'sd' else names(short_names)) {
  figure <- plot_grid(make_panel_a(m),
    plot_grid(make_panel_b(m), panel_c, nrow = 1, labels = c('B', 'C'), label_size = 18, label_colour = ink),
    plot_grid(panel_d, panel_e, nrow = 1, rel_widths = c(1.15, 1), labels = c('D', 'E'), label_size = 18, label_colour = ink),
    ncol = 1, labels = c('A', '', ''), label_size = 18, label_colour = ink, rel_heights = c(.85, 1.05, 1.05))
  ggsave(file.path('figures', paste0(m, '_summary_figure', fig_suffix, '.png')), figure,
    width = 11, height = 13.1, dpi = 300, bg = 'white')
}
