# Beyond County Averages

**Widening inequality in school-level measles vaccination coverage in Illinois**

This repository contains the data and R code for a study of measles vaccination coverage in Illinois schools from 2014–15 through 2025–26. The study looks at how much coverage varies between schools in the same county, where a single county average can hide substantial gaps.

## What we found

- Gaps in measles vaccination coverage between schools in the same county widened during the COVID-19 pandemic and grew further afterward.
- The share of Illinois students attending schools with coverage below 95% rose from **5.2%** in 2014–15 to **16.3%** in 2025–26.
- Over the same period, the share attending schools with coverage of at least 97% fell from **85.9%** to **63.4%**.

## Data and code

- **Analytical dataset** — Compiled school-level data used in the study.
- **Data dictionary** — Definitions of the variables in the dataset.
- **R code** — Scripts for reproducing the statistical analyses. The study used R 4.3.2.

The source data come from annual school immunization surveys and enrollment records published by the [Illinois State Board of Education](https://www.isbe.net/Pages/Data-Analysis-Reports.aspx). The analysis includes schools from all 102 Illinois counties.

## Source data

The source files are not stored in this repository. Download them into `raw_data/` before running the scripts.

**School immunization data:** ISBE [Data Analysis Reports](https://www.isbe.net/Pages/Data-Analysis-Reports.aspx). Open **Student Health Data**, select the school year, and download **Immunization School Survey Results: Complete Submission**. The 2014-15 file is under the expandable **1998-2015** section.

| School year | File in `raw_data/` |
|---|---|
| 2014-15 | `Immunization-14-15.xlsx` |
| 2015-16 | `Immunization-15-16.xlsx` |
| 2016-17 | `Immunization-16-17.xlsx` |
| 2017-18 | `Immunization-17-18.xlsx` |
| 2018-19 | `Immunization-18-19.xlsx` |
| 2019-20 | `Immunization-19-20.xlsx` |
| 2020-21 | `Immunization_20-21.xlsx` |
| 2021-22 | `Immunization-2022.xlsx` |
| 2022-23 | `Immunization-2023.xlsx` |
| 2023-24 | `2024-Immunization-Comp-Report.xlsx` |
| 2024-25 | `2025-Immunization-Comp-Report.xlsx` |
| 2025-26 | `2026-Immunization-Comp-Report.xlsx` |

**County boundaries:** U.S. Census Bureau [Cartographic Boundary Files](https://www.census.gov/geographies/mapping-files/time-series/geo/cartographic-boundary.html), 2020 counties at 1:500,000 (`cb_2020_us_county_500k`), Illinois only, saved as `raw_data/il_counties.gpkg` with a `county` name column.

## Running the analysis

Run the six scripts in order from the project folder. Required R packages: `readxl`, `dplyr`, `tidyr`, `sf`, `ggplot2`, `cowplot`.

```r
for (file in sort(list.files("scripts", pattern = "^0[1-6]_.*\\.R$", full.names = TRUE))) source(file)
```

| Script | What it does | Output |
|---|---|---|
| `01_prepare_school_data.R` | Reads and cleans the ISBE files; one row per school per year | `processed_data/school_year_data.csv` |
| `02_county_coverage_and_student_burden.R` | County-year coverage and inequality measures; statewide % of students by school coverage | `county_year_measures.csv`, `student_percentages.csv` |
| `03_period_changes.R` | Averages county measures within each period; county coverage category | `county_period_measures.csv` |
| `04_school_changes.R` | Matched schools and their change from pre-pandemic coverage | `school_changes.csv` |
| `05_statistical_tests.R` | Friedman tests, paired Wilcoxon tests and Hodges-Lehmann estimates (Holm-adjusted) | `statistical_results.csv` |
| `06_generate_figures.R` | Figure 1 (SD) and Figures S1-S3 (weighted SD, median-P10 gap, MAD) | `figures/*_summary_figure.png` |

Periods: pre-pandemic 2014-15 to 2019-20; pandemic 2020-21 to 2022-23; post-pandemic 2023-24 to 2025-26.

## Data dictionary: `processed_data/school_year_data.csv`

The analytical dataset (58,210 school-year records) is included in this repository. The other tables in `processed_data/` are rebuilt by scripts 02-05.

| Column | Description |
|---|---|
| `year` | School year, e.g. `2014-15` |
| `year_start` | First calendar year of the school year, e.g. `2014` |
| `period` | `Pre` (2014-15 to 2019-20), `Pandemic` (2020-21 to 2022-23) or `Post` (2023-24 to 2025-26) |
| `id` | 15-digit ISBE school identifier (RCDTS code); a leading 0 was added to 14-digit IDs |
| `district` | School district name, as reported |
| `school_name` | School name, as reported |
| `county` | County, from digits 3-5 of `id`; missing if the code is not a valid Illinois county |
| `enrollment` | Enrolled students (PreK-12). Missing when reported as `<10`, except 458 Chicago records in 2021-22, rebuilt as protected / reported % |
| `protected` | Students reported as protected against measles; missing when reported as `<10` |
| `coverage` | Measles coverage (%): the reported % in all years except 2014-15 and 2020-21, where it is 100 x protected / enrollment |
| `valid_coverage` | `TRUE` if coverage is between 0 and 100 |
| `valid_enrollment` | `TRUE` if enrollment is greater than 0 |
| `exclusion` | `Included`, `County unavailable` (241 records) or `Coverage unavailable/outside 0-100` (89 records) |

Records whose `id` appeared more than once in the same school year were removed. County analyses use the 57,880 `Included` records; enrollment-weighted measures also require `valid_enrollment` (290 included records lack it).

## Suggested citation

Ndeffo-Mbah ML, Mokhtar S. *Beyond County Averages: Widening Inequality in School-Level Measles Vaccination Coverage in Illinois.* [Data and analysis code](https://github.com/30-na/measles-beyond-county-averages).

## Funding

This study was supported by a seed grant from Texas A&M AgriLife Research.
