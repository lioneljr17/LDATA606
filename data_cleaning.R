# data_cleaning.R
# Stage 1: build the state x career-field dataset and the national majors summary.
# Run from the project root:  Rscript data_cleaning.R
# Outputs (project root): project_data.csv, major_summary.csv, validation_summary.txt
# Inputs  (relative):     oesm25st/oesm25st/state_M2025_dl.xlsx, occupation_mapping.csv, data/all-ages.csv

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(janitor)
})

bls_path     <- "oesm25st/oesm25st/state_M2025_dl.xlsx"
mapping_path <- "occupation_mapping.csv"
majors_path  <- "data/all-ages.csv"

fields     <- c("Technology", "Engineering", "Healthcare", "Finance", "Education")
territories <- c("Guam", "Puerto Rico", "Virgin Islands")

# Collect validation text as we go
val <- character()
add <- function(...) val <<- c(val, paste0(...))
add_block <- function(x) val <<- c(val, capture.output(print(x, n = Inf, width = 200)))

# ---------------------------------------------------------------------------
# 1. BLS OEWS state data
# ---------------------------------------------------------------------------
bls_raw <- read_excel(bls_path, sheet = "state_M2025_dl", col_types = "text") |>
  clean_names()

bls_detailed <- bls_raw |> filter(o_group == "detailed")

add("VALIDATION SUMMARY - data_cleaning.R")
add("====================================")
add("")
add("1. BLS INPUT")
add("  Raw rows: ", nrow(bls_raw), "; detailed rows (o_group == 'detailed'): ", nrow(bls_detailed))
add("  Distinct areas (raw): ", n_distinct(bls_raw$area_title))

# Suppression codes, counted on all detailed rows (before any scope filter)
count_codes <- function(x) {
  tibble(
    n_double_star = sum(x == "**", na.rm = TRUE),   # data not available / suppressed
    n_star        = sum(x == "*",  na.rm = TRUE),   # wage estimate not available
    n_hash        = sum(x == "#",  na.rm = TRUE),   # wage >= top-code cap
    n_na_in_file  = sum(is.na(x))
  )
}
num_cols <- c("tot_emp", "jobs_1000", "loc_quotient", "a_mean", "a_median")
supp_all <- map_dfr(num_cols, \(v) bind_cols(variable = v, count_codes(bls_detailed[[v]])))
add("")
add("2. SUPPRESSION CODES (all detailed rows, before scope filters)")
add("  '**' = suppressed/unavailable, '*' = wage unavailable, '#' = wage at/above top-code cap (reported separately)")
add_block(supp_all)

# Explicit conversion: any non-numeric code -> NA. '#' flagged separately.
to_num <- function(x) suppressWarnings(as.numeric(if_else(x %in% c("*", "**", "#"), NA_character_, x)))

bls <- bls_detailed |>
  mutate(
    area_title        = str_trim(area_title),
    a_median_topcoded = a_median == "#",
    a_mean_topcoded   = a_mean   == "#",
    across(all_of(num_cols), to_num)
  )

# Check: every NA after conversion is explained by a known code or an NA in the file
unexplained <- map_int(num_cols, \(v) sum(is.na(bls[[v]])) -
                         (supp_all$n_double_star[supp_all$variable == v] +
                            supp_all$n_star[supp_all$variable == v] +
                            supp_all$n_hash[supp_all$variable == v] +
                            supp_all$n_na_in_file[supp_all$variable == v]))
add("")
add("  Unexplained NAs after numeric conversion (should be 0): ",
    paste(num_cols, unexplained, sep = "=", collapse = ", "))

# ---------------------------------------------------------------------------
# 2. Territories: report, then exclude
# ---------------------------------------------------------------------------
areas_all <- sort(unique(bls$area_title))
terr_present <- intersect(territories, areas_all)
add("")
add("3. AREA SCOPE")
add("  Territories present in file and EXCLUDED: ", paste(terr_present, collapse = ", "))
add("  Detailed rows dropped for territories: ", sum(bls$area_title %in% territories))
bls <- bls |> filter(!area_title %in% territories)
n_areas <- n_distinct(bls$area_title)
add("  Areas kept (50 states + DC expected = 51): ", n_areas)
add("  DC present: ", "District of Columbia" %in% bls$area_title)

# ---------------------------------------------------------------------------
# 3. Apply approved occupation mapping
# ---------------------------------------------------------------------------
mapping <- read_csv(mapping_path, col_types = cols(.default = "c")) |>
  filter(career_field != "Excluded") |>
  select(occ_code, occ_title_map = occ_title, career_field)

stopifnot(all(mapping$career_field %in% fields), !anyDuplicated(mapping$occ_code))

add("")
add("4. OCCUPATION MAPPING (approved; career_field != 'Excluded')")
add("  Occupations mapped per field (mapping file):")
add_block(count(mapping, career_field, name = "n_occ_codes") |> arrange(match(career_field, fields)))
missing_in_bls <- setdiff(mapping$occ_code, bls$occ_code)
add("  Mapped codes not found in BLS detailed rows: ", length(missing_in_bls),
    if (length(missing_in_bls)) paste0(" (", paste(missing_in_bls, collapse = ", "), ")") else "")

bls_m <- bls |>
  inner_join(mapping, by = "occ_code")
add("  Detailed state rows after mapping + territory exclusion: ", nrow(bls_m))
add("  Duplicate area x occ_code rows (should be 0): ", sum(duplicated(bls_m[c("area_title", "occ_code")])))

# Suppression counts within the analysis scope
supp_scope <- map_dfr(num_cols, \(v) tibble(
  variable   = v,
  n_rows     = nrow(bls_m),
  n_missing  = sum(is.na(bls_m[[v]]))
))
add("")
add("5. MISSING VALUES WITHIN ANALYSIS SCOPE (mapped occupations, 51 areas), after conversion")
add_block(supp_scope)
add("  Top-coded '#' A_MEDIAN rows in scope: ", sum(bls_m$a_median_topcoded, na.rm = TRUE),
    "; '#' A_MEAN rows in scope: ", sum(bls_m$a_mean_topcoded, na.rm = TRUE))
add("  '#' wages are treated as NA in the weighted mean (true value is >= cap, so wages for those")
add("  occupations are excluded rather than understated). They are counted in the missing-wage share.")
topc <- bls_m |> filter(a_median_topcoded) |> count(career_field, name = "n_topcoded_a_median")
add("  Top-coded A_MEDIAN rows by field:")
add_block(topc)

# ---------------------------------------------------------------------------
# 4. Aggregate state x field
# ---------------------------------------------------------------------------
wmean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  if (!any(ok) || sum(w[ok]) == 0) NA_real_ else sum(x[ok] * w[ok]) / sum(w[ok])
}

project_data <- bls_m |>
  group_by(state = area_title, career_field) |>
  summarise(
    total_employment      = sum(tot_emp, na.rm = TRUE),
    jobs_per_1000         = sum(jobs_1000, na.rm = TRUE),
    avg_salary            = wmean(a_median, tot_emp),     # employment-weighted mean of annual median wage
    location_quotient     = wmean(loc_quotient, tot_emp), # employment-weighted mean of LQ
    n_occupations         = n(),
    n_occupations_with_wage = sum(!is.na(a_median)),
    n_occupations_topcoded  = sum(a_median_topcoded, na.rm = TRUE),
    n_occupations_emp_suppressed = sum(is.na(tot_emp)),
    share_emp_missing_wage = {
      e <- sum(tot_emp, na.rm = TRUE)
      if (e == 0) NA_real_ else sum(tot_emp[is.na(a_median)], na.rm = TRUE) / e
    },
    .groups = "drop"
  ) |>
  mutate(career_field = factor(career_field, levels = fields)) |>
  arrange(state, career_field)

# ---------------------------------------------------------------------------
# 5. Majors (national)
# ---------------------------------------------------------------------------
# Read raw lines without modifying the file. Two rows have unquoted commas in `major`;
# a regex anchors on the 4 leading/ trailing fixed fields and quotes the middle part.
lines <- read_lines(majors_path)
header <- lines[1]
body   <- lines[-1]
pat <- "^(\\d+),(.*),([^,]+),(\\d+),(\\d+),(\\d+),(\\d+),([0-9.eE+-]+),([0-9.eE+-]+),([0-9.eE+-]+),([0-9.eE+-]+)$"
m <- str_match(body, pat)
stopifnot(!anyNA(m[, 1]))
fixed <- sprintf("%s,\"%s\",%s,%s,%s,%s,%s,%s,%s,%s,%s",
                 m[, 2], str_replace_all(m[, 3], "\"", ""), m[, 4], m[, 5], m[, 6], m[, 7],
                 m[, 8], m[, 9], m[, 10], m[, 11], m[, 12])
n_fixed <- sum(str_count(body, ",") != 10)

majors <- read_csv(I(c(header, fixed)), show_col_types = FALSE) |>
  clean_names() |>
  mutate(across(where(is.character), \(x) str_to_lower(str_trim(x))))

major_map <- c("computers & mathematics" = "Technology", "engineering" = "Engineering",
               "health" = "Healthcare", "business" = "Finance", "education" = "Education")

majors_m <- majors |>
  mutate(career_field = unname(major_map[major_category])) |>
  filter(!is.na(career_field))

major_summary <- majors_m |>
  group_by(career_field) |>
  summarise(
    n_majors = n(),
    total_employed = sum(employed),
    # employment-weighted (weights = `employed`)
    major_median_earnings_wtd    = sum(median * employed) / sum(employed),
    major_unemployment_rate_wtd  = sum(unemployment_rate * employed) / sum(employed),
    # simple (unweighted) means for reference
    major_median_earnings_mean   = mean(median),
    major_unemployment_rate_mean = mean(unemployment_rate),
    .groups = "drop"
  ) |>
  mutate(career_field = factor(career_field, levels = fields)) |>
  arrange(career_field)

# ---------------------------------------------------------------------------
# 6. Join national columns, compute opportunity score
# ---------------------------------------------------------------------------
z <- function(x) as.numeric(scale(x))

project_data <- project_data |>
  left_join(
    major_summary |>
      transmute(career_field,
                major_n_majors = n_majors,
                major_median_earnings = major_median_earnings_wtd,
                major_unemployment_rate = major_unemployment_rate_wtd),
    by = "career_field"
  ) |>
  mutate(opportunity_score = z(avg_salary) + z(jobs_per_1000) + z(location_quotient)) |>
  select(state, career_field, total_employment, jobs_per_1000, avg_salary, location_quotient,
         n_occupations, n_occupations_with_wage, n_occupations_topcoded,
         n_occupations_emp_suppressed, share_emp_missing_wage,
         major_n_majors, major_median_earnings, major_unemployment_rate,
         opportunity_score)

# ---------------------------------------------------------------------------
# 7. Validation (continued)
# ---------------------------------------------------------------------------
add("")
add("6. MAJORS FILE")
add("  Data rows read: ", nrow(majors), "; rows with unquoted commas repaired in memory (raw file untouched): ", n_fixed)
add("  Repaired major codes: ", paste(majors$major_code[match(m[str_count(body, ",") != 10, 2], as.character(majors$major_code))], collapse = ", "))
add("  Column types numeric (total, employed, median, unemployment_rate, p25th, p75th): ",
    all(map_lgl(majors[c("total", "employed", "median", "unemployment_rate", "p25th", "p75th")], is.numeric)))
add("  NA cells in majors: ", sum(is.na(majors)))
add("  Majors per field (81 expected overall):")
add_block(count(majors_m, career_field, name = "n_majors") |> arrange(match(career_field, fields)))
add("  Total mapped majors: ", nrow(majors_m), "; excluded majors: ", nrow(majors) - nrow(majors_m))
add("  Weighting: employment-weighted (weights = `employed`) means of median earnings and")
add("  unemployment_rate are used in major_* columns; simple means are in major_summary.csv for reference.")

add("")
add("7. KEYS, COVERAGE, DUPLICATES")
dups <- project_data |> count(state, career_field) |> filter(n > 1)
add("  Duplicate state x field keys: ", nrow(dups))
add("  Rows: ", nrow(project_data), " (expected ", n_areas * length(fields), " = ", n_areas, " areas x ", length(fields), " fields; plan expects 255)")
add("  Distinct states/areas: ", n_distinct(project_data$state))
add("  Rows per field:")
add_block(count(project_data, career_field, name = "n_states") |> arrange(career_field))
combos <- expand_grid(state = sort(unique(bls$area_title)), career_field = factor(fields, levels = fields))
add("  Missing state x field combinations: ", nrow(anti_join(combos, project_data, by = c("state", "career_field"))))

add("")
add("8. MISSINGNESS PER COLUMN (project_data.csv)")
miss <- tibble(column = names(project_data),
               n_missing = map_int(project_data, \(x) sum(is.na(x))),
               pct_missing = round(100 * n_missing / nrow(project_data), 2))
add_block(miss)

add("")
add("9. RANGE CHECKS (project_data.csv)")
rng <- project_data |>
  summarise(across(c(total_employment, jobs_per_1000, avg_salary, location_quotient,
                     share_emp_missing_wage, opportunity_score),
                   list(min = \(x) min(x, na.rm = TRUE), median = \(x) median(x, na.rm = TRUE),
                        max = \(x) max(x, na.rm = TRUE)))) |>
  pivot_longer(everything(), names_to = c("variable", "stat"), names_pattern = "(.*)_(min|median|max)") |>
  pivot_wider(names_from = stat, values_from = value)
add_block(rng)
add("  avg_salary outside [20,000, 300,000]: ", sum(project_data$avg_salary < 2e4 | project_data$avg_salary > 3e5, na.rm = TRUE))
add("  location_quotient <= 0: ", sum(project_data$location_quotient <= 0, na.rm = TRUE),
    "; > 10: ", sum(project_data$location_quotient > 10, na.rm = TRUE))
add("  jobs_per_1000 <= 0: ", sum(project_data$jobs_per_1000 <= 0, na.rm = TRUE))
add("  share_emp_missing_wage outside [0,1]: ", sum(project_data$share_emp_missing_wage < 0 | project_data$share_emp_missing_wage > 1, na.rm = TRUE))
add("  Rows with any '#' top-coded occupation wage: ", sum(project_data$n_occupations_topcoded > 0))
add("  Rows with share_emp_missing_wage > 0.25: ", sum(project_data$share_emp_missing_wage > 0.25, na.rm = TRUE))
add("  Opportunity score mean (should be ~0): ", round(mean(project_data$opportunity_score, na.rm = TRUE), 6))

add("")
add("10. NOTES")
add("  - Territories (Guam, Puerto Rico, Virgin Islands) excluded; scope is 50 states + DC.")
add("  - Suppressed TOT_EMP/JOBS_1000/LOC_QUOTIENT ('**') are NA; sums use na.rm = TRUE, so employment and")
add("    jobs_per_1000 are lower bounds where occupations are suppressed (see n_occupations_emp_suppressed).")
add("  - '*' and '#' wages are NA. '#' means the wage is at/above the top-code cap; those occupations are")
add("    excluded from avg_salary (which may understate wages) and counted in n_occupations_topcoded.")
add("  - avg_salary = employment-weighted mean of annual MEDIAN wage across mapped occupations (weights = TOT_EMP")
add("    among occupations with non-missing wage); location_quotient weighted the same way over non-missing LQ.")
add("  - opportunity_score = z(avg_salary) + z(jobs_per_1000) + z(location_quotient), z over all rows; unemployment excluded.")
add("  - major_* columns are NATIONAL by field (identical for every state within a field); not state-level observations.")
add("  - Business -> Finance mapping is broad (general business, management, marketing, etc.).")

# ---------------------------------------------------------------------------
# 8. Write outputs
# ---------------------------------------------------------------------------
write_csv(project_data, "project_data.csv")
write_csv(major_summary, "major_summary.csv")
writeLines(val, "validation_summary.txt")
# Major-level clean file (81 mapped majors, national) for Stage 2 EDA scatterplot
write_csv(majors_m |>
            select(major_code, major, major_category, career_field, total, employed,
                   unemployment_rate, median, p25th, p75th) |>
            mutate(career_field = factor(career_field, levels = fields)) |>
            arrange(career_field, major_code),
          "majors_clean.csv")

cat("Wrote project_data.csv (", nrow(project_data), " rows), major_summary.csv (",
    nrow(major_summary), " rows), validation_summary.txt, majors_clean.csv (",
    nrow(majors_m), " rows)\n", sep = "")
