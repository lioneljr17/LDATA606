# DATA 606 Final Project – Implementation Plan (Stages 1–5)

## Top-Level Overview

**Goal:** Turn the draft in [`606proposal.Rmd`](606proposal.Rmd) into a validated, reproducible analysis and a rendered HTML report (`DATA606_Final_Project.Rmd` + HTML), following [`DATA606_Final_Project_Plan.pdf`](DATA606_Final_Project_Plan.pdf). The slides (Stage 6) are out of scope; the user will make them.

**Confirmed design decisions**
1. Five career fields only: Technology, Engineering, Healthcare, Finance, Education. "Science" and "Other" are dropped from both datasets.
2. BLS occupations are mapped by SOC code (`OCC_CODE`), not keywords. The mapping is saved as a table. The user reviews the occupation list per field before any analysis is run.
3. Reproducibility: relative paths only. The majors CSV is saved locally next to the BLS file (`oesm25st/oesm25st/state_M2025_dl.xlsx`).
4. State × field aggregation: employment is summed. Median annual wage and location quotient are employment-weighted means. Jobs per 1,000 is summed.
5. Opportunity score uses only standardized salary, jobs per 1,000 and location quotient. Unemployment is left out, because national major unemployment is the same for every state within a field.
6. ANOVA compares state-level wages across fields. National major unemployment is analyzed in a separate section and is not treated as a state-level observation.
7. The study is observational. Results are associations, and employment counts are not vacancies.

**Known problems in the current draft (evidence from the Rmd)**
- A sixth "Science" field and an "Other" category are kept ([`606proposal.Rmd`](606proposal.Rmd) lines 54–55, 135).
- The BLS keyword regex is loose. "Data", "Security", "Medical" and "Education" match unrelated jobs, and Technology is checked before Engineering (lines 95–133).
- The opportunity score subtracts unemployment (line 216).
- Aggregation uses unweighted means, with no duplicate, missingness or coverage checks (lines 157–176).
- The BLS path is hard-coded to `~/Downloads` (line 26).
- The proposal claims about 250–350 cases. The real count will be about 5 fields × the number of areas in the file. `AREA_TITLE` may include DC, Puerto Rico, Guam and the Virgin Islands.

**BLS file facts (verified)**
- Sheet `state_M2025_dl`, 37,408 data rows, 32 columns.
- Columns include `AREA_TITLE`, `PRIM_STATE`, `OCC_CODE`, `OCC_TITLE`, `O_GROUP`, `TOT_EMP`, `JOBS_1000`, `LOC_QUOTIENT`, `A_MEAN`, `A_MEDIAN`.
- Row 2 is "All Occupations" (`O_GROUP` = total). Row 3 is a "major" group, so `O_GROUP == "detailed"` is the right filter.
- Suppressed values (e.g. `*`, `#`) are not yet checked.

```
Sub-task order: 1 → 2 → 3 → 4 → 5 → 6 → 7
```

---

## Sub-Task 1 – Setup and Data Acquisition
**Intent:** Make the inputs local and reproducible before any cleaning.
**Expected Outcomes:** Majors CSV saved in the project folder. Project paths are relative. The R packages needed are confirmed installed.
**Todo List:**
1. Check that R and Rscript are available. Check that tidyverse, readxl, janitor, car, broom, knitr, rmarkdown, ggplot2 and (optionally) corrplot or pheatmap-equivalents (ggplot `geom_tile` is sufficient) are installed. Install any that are missing.
2. Download the majors CSV from the URL in the Rmd and save it as `data/all-ages.csv`. Optionally copy or reference the BLS xlsx under `data/` or keep its current relative path.
3. Confirm the CSV columns (`Major`, `Major_category`, `Median`, `Unemployment_rate`, `P25th`, `P75th`, and so on).
**Relevant Context:** [`606proposal.Rmd`](606proposal.Rmd) lines 22–26; `oesm25st/oesm25st/state_M2025_dl.xlsx`.
**Status:** `[x] done`

**Completion Notes (for Sub-Task 2 and 3):**
- **Rscript path:** `R`/`Rscript` are not on the agent shell's PATH. Use `/usr/local/bin/Rscript` (symlink to `/Library/Frameworks/R.framework/Resources/bin/Rscript`). R version 4.5.3 (2026-03-11).
- **Packages (all installed):** tidyverse 2.0.0, readxl 1.4.5, janitor 2.2.1, car 3.1.5 (installed in this sub-task, with its dependencies), broom 1.0.12, knitr 1.51, rmarkdown 2.30, ggplot2 4.0.2. `geom_tile` is used for heatmaps, so no corrplot/pheatmap is needed.
- **Majors CSV:** saved to `data/all-ages.csv` (173 data rows, 11 columns, no NAs). Column names are lowercase, not capitalized as the plan text assumed: `major_code, major, major_category, total, employed, employed_full_time_year_round, unemployed, unemployment_rate, median, p25th, p75th`. Use `janitor::clean_names()` or these exact names. `major` and `major_category` values are lowercase.
- **Majors CSV parsing problem (must handle in Sub-Task 3):** two rows contain unquoted commas inside `major`, so `read_csv` splits them into 13 fields and misparses `total`/`employed`/`p75th` as character:
  - line 115: `5102, "nuclear, industrial radiology, and biological technologies"`, category `physical sciences`
  - line 138: `5701, "electrical, mechanical, and precision technologies and production"`, category `industrial arts & consumer services`
  - Both are outside the five target fields, so they will be dropped, but the file must still be read correctly (for example, fix the two lines, or read with `col_types` and filter the malformed rows). The raw file was left unmodified.
- **Majors categories:** as read by `read_csv` there are 18 distinct values, but two ("industrial radiology" and "mechanical") are artifacts of the 2 malformed rows. The true count is 16 categories: engineering 29, education 16, humanities & liberal arts 15, biology & life science 14, business 13, health 12, computers & mathematics 11, agriculture & natural resources 10, physical sciences 10, psychology & social work 9, social science 9, arts 8, industrial arts & consumer services 7, law & public policy 5, communications & journalism 4, interdisciplinary 1 (173 majors in total). The five mapped categories (engineering, education, business, health, computers & mathematics) hold 29 + 16 + 13 + 12 + 11 = 81 majors.
- **BLS file:** readable via the relative path `oesm25st/oesm25st/state_M2025_dl.xlsx`, with the project root as working directory. Sheets: `state_M2025_dl`, `Field Descriptions`, `UpdateTime`, `Filler`. Reading sheet 1 gives 37,408 rows × 32 columns, which matches the plan. `O_GROUP` counts: detailed 36,168, major 1,186, total 54. The 32 columns are `AREA, AREA_TITLE, AREA_TYPE, PRIM_STATE, NAICS, NAICS_TITLE, I_GROUP, OWN_CODE, OCC_CODE, OCC_TITLE, O_GROUP, TOT_EMP, EMP_PRSE, JOBS_1000, LOC_QUOTIENT, PCT_TOTAL, PCT_RPT, H_MEAN, A_MEAN, MEAN_PRSE, H_PCT10..H_PCT90, A_PCT10..A_PCT90, ANNUAL, HOURLY`.
- **Areas:** 54 distinct `AREA_TITLE` = 50 states + District of Columbia + Guam + Puerto Rico + Virgin Islands. Expected scope per the plan is 51 areas × 5 fields = 255 rows. The territories (Guam, Puerto Rico, Virgin Islands) need excluding in Sub-Task 3.
- **Suppressed values (now checked):** `TOT_EMP`, `JOBS_1000`, `LOC_QUOTIENT`, `A_MEAN` and `A_MEDIAN` all import as **character** because of suppression codes. Among the 36,168 detailed rows (829 distinct `OCC_CODE`): `TOT_EMP`, `JOBS_1000`, `LOC_QUOTIENT` have 1,318 `**` each. `A_MEAN` and `A_MEDIAN` have 716 each (`*` = 624, `#` = 92). `#` normally means the wage is at or above the top-coded cap. These need explicit conversion to numeric, with the counts reported, in Sub-Task 3. No files were modified apart from creating `data/all-ages.csv` and this plan.

## Sub-Task 2 – Occupation-to-Field Mapping and User Review (checkpoint)
**Intent:** Replace the keyword regex with SOC-code mapping and let the user validate it.
**Expected Outcomes:** `occupation_mapping.csv`, a table of detailed occupations with SOC code, title and assigned field, plus a printed list by field for the user to approve. Work stops here until the user approves.
**Todo List:**
1. Read the BLS sheet (detailed rows only). List the distinct `OCC_CODE` and `OCC_TITLE` values.
2. Propose the SOC mapping:
   - Technology = 15-12xx (computer occupations)
   - Engineering = 17-2xxx (engineers)
   - Healthcare = 29-xxxx (healthcare practitioners and technical)
   - Finance = 13-2xxx (financial specialists)
   - Education = 25-xxxx (educational instruction)
3. Flag edge cases for the user to decide, such as 15-2xxx data scientists and mathematical occupations, 29-2xxx technologists, 25-9xxx education support, 13-1xxx business operations, and 17-3xxx drafters.
4. Write `occupation_mapping.csv` and show the occupation list per field. Ask the user to approve or change it.
5. Map majors with the same five fields: Computers & Mathematics → Technology, Engineering → Engineering, Health → Healthcare, Business → Finance, Education → Education. Exclude everything else, and note the limits of Business → Finance.
**Relevant Context:** [`606proposal.Rmd`](606proposal.Rmd) lines 47–57 and 92–137 (existing logic to replace).
**Status:** `[x] done` (user approved)

**User decisions (applied to `occupation_mapping.csv`):**
- Included: 15-2xxx → Technology (5: Mathematicians, Operations Research Analysts, Statisticians, Data Scientists, Math Science All Other); 15-2011 Actuaries → Finance; 11-3031 Financial Managers → Finance; 11-9033 Education Administrators, Postsecondary → Education.
- Excluded: 13-1xxx, 17-3xxx, 31-xxxx, 29-2xxx, 29-1131 Veterinarians, 25-3xxx, 25-4xxx, 25-9xxx.
- Kept: the five flagged Finance rows (13-2020, 13-2031, 13-2081, 13-2082, 13-2099).
- Final counts: Technology 20, Engineering 18, Healthcare 48, Finance 16, Education 50 (152 mapped, 86 excluded).
- `occupation_mapping.csv` columns are now `occ_code, occ_title, career_field, base_field, decision, review_flag, note`. Use rows where `career_field != "Excluded"`; join on `occ_code`. Occupations not in the file are unmapped and dropped.
- Majors mapping is as proposed (computers & mathematics → Technology, engineering → Engineering, health → Healthcare, business → Finance, education → Education; lowercase `major_category`). Note the Business → Finance limitation in the report.
- The Production Notes below describe the original proposal; the decisions above supersede them.
**Production Notes (for Sub-Task 3):**
- **Output:** `occupation_mapping.csv` in the project root, 238 rows, columns `occ_code, occ_title, career_field, review_flag, note`. It holds the 181 base-rule occupations plus 57 flagged occupations that the base rule leaves `Unmapped` (`review_flag = TRUE`). The other 591 of the 829 detailed occupations are not in the file and are dropped. Built from the BLS sheet with `O_GROUP == "detailed"`: 829 distinct `OCC_CODE`, one title each.
- **Base-rule counts (829 codes):** Technology 15 (15-12xx), Engineering 18 (17-2xxx), Healthcare 70 (29-xxxx), Finance 14 (13-2xxx), Education 64 (25-xxxx), Unmapped 648.
- **Flag semantics:** the base rule is applied as written. Flagged rows inside the base rule keep their field and the user may exclude them (Healthcare 22: 29-2xxx 21 + 29-1131; Education 15: 25-3xxx, 25-4xxx, 25-9xxx; Finance 5: 13-2020, 13-2031, 13-2081, 13-2082, 13-2099). Flagged rows outside the base rule have `career_field = "Unmapped"` and the `note` gives the proposed field (15-2xxx 6, 31-xxxx 17, 13-1xxx 18, 17-3xxx 14, 11-3031 and 11-9033 2). In Sub-Task 3, use only the approved mapping: `Unmapped` rows stay dropped unless the user approves them, and excluded flags must be removed. Update `career_field` in the CSV after approval; `review_flag` can stay as documentation.
- **Majors mapping (81 of 173):** computers & mathematics → Technology (11), engineering → Engineering (29), health → Healthcare (12), business → Finance (13), education → Education (16). The other 11 categories (92 majors) are excluded. Filter on the lowercase `major_category` values. The two malformed rows (5102, 5701) fall outside the five categories and are dropped either way, but the file still needs correct parsing.
- **Limits of Business → Finance:** the 13 business majors include general business, management, marketing, HR, hospitality and logistics, so the field is broader than finance. Only accounting, finance, actuarial science and business economics are clearly financial. Also, `architecture` and `materials science` sit under the `engineering` category, and `communication technologies` under `computers & mathematics`. The mapping is category-based; note these in the report.
- Sub-Task 3 must not start until the user approves.



## Sub-Task 3 – Stage 1: `data_cleaning.R`, `project_data.csv`, Validation Summary
**Intent:** Produce one clean state × career-field dataset, keeping national and state measures separate.
**Expected Outcomes:** `data_cleaning.R` runs top to bottom with relative paths. It writes `project_data.csv` (state × field), `major_summary.csv` (national, by field) and a validation summary.
**Todo List:**
1. Import both datasets. Inspect types, `NA` counts and suppressed codes (`*`, `**`, `#`). Handle them explicitly and count how many rows are affected.
2. Apply the approved mapping. Drop unmapped occupations.
3. Decide the area scope: 50 states plus DC. Report separately whether territories (PR, GU, VI) are present and exclude or keep them. The default is to exclude them and say so.
4. Aggregate to state × field:
   - sum `TOT_EMP`
   - sum `JOBS_1000`
   - take an employment-weighted mean of `A_MEDIAN` and `LOC_QUOTIENT`
   - record the number of contributing occupations and the share of employment with a missing wage
5. Summarize majors by field: mean or median of median earnings, unemployment rate, and the major count. Weight by the majors' `Total` or `Employed` if the data support it, and state which one is used.
6. Join the national summary to the state data by field. Keep the national columns clearly labeled.
7. Validation summary:
   - duplicate state × field keys
   - missingness per column
   - row count and coverage (expected areas × 5)
   - range checks on wages and location quotients
   - the SOC mapping counts per field
8. Compute the opportunity score as the sum of `scale()` of weighted salary, jobs per 1,000 and location quotient, and add it to the output. (It can also be computed in Sub-Task 6; decide when writing the script.)
**Relevant Context:** [`606proposal.Rmd`](606proposal.Rmd) lines 11–225.
**Status:** `[x] done`

**Completion Notes (for Sub-Task 4 onward):**
- **Files (project root):** `data_cleaning.R`, `project_data.csv`, `major_summary.csv`, `validation_summary.txt`. Run with `/usr/local/bin/Rscript data_cleaning.R` from the project root; it ran cleanly twice with relative paths only.
- **`project_data.csv` (255 rows = 51 areas × 5 fields, no duplicate keys, no missing cells), columns:** `state, career_field, total_employment, jobs_per_1000, avg_salary, location_quotient, n_occupations, n_occupations_with_wage, n_occupations_topcoded, n_occupations_emp_suppressed, share_emp_missing_wage, major_n_majors, major_median_earnings, major_unemployment_rate, opportunity_score`. `avg_salary` = employment-weighted mean of annual median wage; `location_quotient` = employment-weighted mean; `total_employment` and `jobs_per_1000` are sums. `major_*` columns are national by field (the same for every state in a field) and employment-weighted by `employed`. `career_field` is written as text (convert to a factor with the order Technology, Engineering, Healthcare, Finance, Education when reading).
- **`major_summary.csv` (5 rows), columns:** `career_field, n_majors, total_employed, major_median_earnings_wtd, major_unemployment_rate_wtd, major_median_earnings_mean, major_unemployment_rate_mean`. n_majors: Technology 11, Engineering 29, Healthcare 12, Finance 13, Education 16 (81 total). For major-level analysis in Sub-Task 5, read `data/all-ages.csv` again (it has 2 malformed rows; see the regex repair in `data_cleaning.R`), or write a majors-level file if needed.
- **Opportunity score:** `opportunity_score` = z(avg_salary) + z(jobs_per_1000) + z(location_quotient), z computed over all 255 rows (mean 0, range −3.46 to 10.4). Sub-Task 6 can recompute or reuse it. Unemployment is excluded.
- **Suppression (all 36,168 detailed rows):** `**` = 1,318 each for `TOT_EMP`/`JOBS_1000`/`LOC_QUOTIENT`; `A_MEAN`/`A_MEDIAN` have `*` = 624 and `#` = 92. All NAs after conversion are explained by these codes (0 unexplained). In the analysis scope (6,699 mapped state-occupation rows): 257 missing employment/LQ values, 232 missing wages.
- **Anomalies / caveats:**
  - Top-coded `#` wages (92 rows, all Healthcare, in 37 state × field rows) are set to NA, so they are left out of `avg_salary`. This may slightly understate Healthcare wages; `n_occupations_topcoded` flags the affected rows.
  - Suppressed employment (`**`) means `total_employment` and `jobs_per_1000` are lower bounds in some rows (`n_occupations_emp_suppressed`).
  - Maximum `share_emp_missing_wage` is 0.143 (none above 0.25). `avg_salary` ranges from about 52,990 to 150,655, `location_quotient` from 0.57 to 4.89, and `jobs_per_1000` from 6.1 to 67.4 (all plausible).
  - Majors file: besides the 2 unquoted-comma rows, 10 rows have `p75th` in scientific notation (for example `1.00e+05`). Both cases are handled. The raw CSV is unchanged.
  - 945 territory rows (Guam, Puerto Rico, Virgin Islands) were dropped; all 152 mapped codes exist in the BLS data.
  - The Business → Finance mapping is broad; mention this in the report.

## Sub-Task 4 – Stage 2: Exploratory Data Analysis
**Intent:** Describe salary, unemployment and employment concentration by field.
**Expected Outcomes:** Summary tables and five charts, each with a short interpretation.
**Todo List:**
1. Summary table by field: mean, median, SD, IQR and min/max for salary, jobs per 1,000 and location quotient. A separate table covers national major salary and unemployment by field.
2. Charts:
   - salary histogram
   - boxplots of salary by career field
   - scatterplot of national salary against unemployment (major level, labeled as national)
   - state × career-field heatmap (for example, salary or the opportunity score)
   - comparison bar chart across fields
3. Write 1–3 sentences of interpretation for each. Note the variability and the outliers.
**Relevant Context:** `project_data.csv` and `major_summary.csv` from Sub-Task 3.
**Status:** `[x] done`

**Completion Notes (for Sub-Task 5 and 7):**
- **Run:** `/usr/local/bin/Rscript eda.R` from the project root (relative paths only). It runs cleanly with 0 warnings. Inputs: `project_data.csv`, `major_summary.csv`, `majors_clean.csv`.
- **`data_cleaning.R` change:** it now also writes `majors_clean.csv` (81 mapped majors; columns `major_code, major, major_category, career_field, total, employed, unemployment_rate, median, p25th, p75th`; the 2 malformed rows and the sci-notation `p75th` are already repaired). It was re-run, and `project_data.csv`, `major_summary.csv` and `validation_summary.txt` are byte-identical (md5 checked). Use `majors_clean.csv` for the major-level analysis in Sub-Task 5.
- **Tables (`output/`):** `eda_summary_by_field.csv` (n, mean, median, sd, iqr, min, max for `avg_salary`, `jobs_per_1000`, `location_quotient` by field, n = 51 each) and `eda_national_major_by_field.csv` (national, major-level: weighted and unweighted earnings and unemployment, plus median, SD, min and max by field).
- **Figures (`figures/`, PNG, checked visually):** `fig1_salary_histogram.png`, `fig2_salary_boxplot_by_field.png`, `fig3_national_major_earnings_vs_unemployment.png` (81 majors, labeled national, point size = employed), `fig4_heatmap_state_by_field.png` (avg_salary, `geom_tile`), `fig5_comparison_by_field.png` (3 panels: mean salary, mean jobs per 1,000, national weighted major unemployment).
- **Interpretations:** `output/eda_interpretations.md` (1–3 sentences per table or figure, generated from the data by `eda.R`).
- **Key numbers (state-level, n = 51 per field; mean avg_salary / SD):** Technology $103,197 / $15,690; Engineering $109,501 / $12,161; Healthcare $121,006 / $14,392; Finance $98,116 / $14,908; Education $71,335 / $10,907. All 255 rows: median $100,627, range $52,990 to $150,655 (Healthcare in California is highest; Education in Oklahoma is lowest). 35 values are below $75,000, and 34 of those are Education.
- **Other state-level patterns:** mean jobs per 1,000 is Healthcare 43.0, Education 38.3, Technology 29.7, Finance 23.9, Engineering 11.2. Location quotient is most variable in Engineering (SD 0.84, max 4.89) and Technology (SD 0.60, max 4.50), because a few states are strong outliers. State means (all fields): California $129,243 is highest, Mississippi $79,743 is lowest.
- **Boxplot outliers (1.5 × IQR):** 12 points. They are mostly CA, DC, WA, NY, NJ, MA and CT in Technology, Engineering, Finance and Education, plus Engineering in New Mexico ($150,066). Healthcare has none.
- **National major level (employment-weighted by `employed`):** median earnings and unemployment by field are Technology $70,472 / 5.36%, Engineering $77,783 / 5.27%, Healthcare $61,725 / 3.29%, Finance $60,053 / 5.45%, Education $42,536 / 4.23%. Across the 81 majors, earnings range from $35,300 to $125,000 (petroleum engineering) and unemployment from 0.0% to 10.2% (school student counseling, 1,492 employed). The Pearson correlation of earnings and unemployment is −0.20 (Spearman −0.09), which is weak. The extreme points are small majors.
- **Caveats to carry into the report:** (1) Healthcare `avg_salary` excludes top-coded `#` wages (37 of 51 Healthcare state rows affected), so it may be understated. (2) National major unemployment is identical for every state within a field; do not treat it as a state-level observation. (3) `jobs_per_1000` is a lower bound where occupation employment is suppressed. (4) Salary differences between fields (SD of the five field means about $18,500) are larger than the within-field SDs ($11,000 to $16,000), which motivates the ANOVA in Sub-Task 5. (5) Skewed variables for Sub-Task 5: `location_quotient` (right-skewed with outliers in Engineering and Technology) and `jobs_per_1000` (Technology max 67.4). Consider a log transform and check the influential points.

## Sub-Task 5 – Stage 3: Statistical Analysis
**Intent:** Test whether wages differ across fields and model wage by field and employment concentration.
**Expected Outcomes:** ANOVA and multiple-regression output with diagnostics, and a separate national-majors analysis.
**Todo List:**
1. ANOVA of state-level average median wage by career field:
   - state H0/H1
   - check normality (QQ plot, Shapiro within groups) and equal variance (Levene or Bartlett)
   - report the F statistic and p-value
   - run Tukey HSD post hoc, or Welch/Kruskal–Wallis if the assumptions fail
2. Multiple regression: wage ~ career field + jobs per 1,000 + location quotient.
   - Report coefficients, 95% confidence intervals, p-values and R² / adjusted R².
   - Diagnostics: residuals vs fitted, QQ plot, VIF (jobs per 1,000 and LQ are likely correlated), and influential points.
   - Consider a log transform of jobs per 1,000 if it is skewed, and justify it.
3. National major analysis (separate): compare unemployment and earnings across the five fields at the major level, using ANOVA or Kruskal–Wallis. Do not use these repeated rates as state observations.
4. Write the interpretation. Use association language only, not causal.
**Relevant Context:** the PDF's Stage 3 bullets; `project_data.csv`.
**Status:** `[x] done`

**Completion Notes (for Sub-Task 7):**
- **Script:** `stats_analysis.R` — run with `/usr/local/bin/Rscript stats_analysis.R` from the project root. Runs cleanly (exit 0, one harmless Spearman-ties warning only).
- **Outputs written:**
  - `output/anova_summary.csv`, `output/tukey_hsd.csv`
  - `output/regression_coefficients.csv`, `output/regression_fit.csv`, `output/vif.csv`
  - `output/national_major_tests.csv`, `output/national_tukey_earnings.csv`, `output/national_tukey_unemployment.csv`
  - `output/stats_interpretations.md`
  - `figures/fig6_anova_qq.png`, `figures/fig7_regression_diagnostics.png`, `figures/fig8_national_major_boxplots.png`
- **New package installed:** `sandwich` (robust SEs); `cowplot` was already present (used for fig8 layout).

---

### Part A – One-Way ANOVA: avg_salary ~ career_field (n = 255, 51 states × 5 fields)

**H0:** All five field means are equal. **H1:** At least one differs.

**Assumption checks:**
- Shapiro-Wilk on ANOVA residuals: W = 0.9417, **p < 0.0001** (residuals depart from normality). Within-group S-W: Engineering p = 0.0002, Finance p = 0.0003, Technology p = 0.026, Education p = 0.014, Healthcare p = 0.051. Deviations are driven by high-salary outlier states (CA, DC, WA). With n = 51 per group the CLT mitigates; Welch ANOVA and Kruskal-Wallis serve as robustness checks.
- Levene (center = median): F(4, 250) = 1.408, **p = 0.232** — equal variances not rejected.
- Bartlett: K² = 8.757, df = 4, **p = 0.067** — borderline; Levene is preferred (more robust to non-normality).

**ANOVA result:** F(4, 250) = **92.34**, p < 2e-16, **eta² = 0.5963** (career field accounts for ~60% of variance in avg_salary).

**Primary test justification:** Standard one-way ANOVA is primary (n = 51 per group, Levene not significant). Because S-W residuals are significant, Welch ANOVA is co-primary. Kruskal-Wallis is non-parametric robustness check.

**Robustness checks:** Welch ANOVA F(4.00, 124.36) = 119.59, p ≈ 0; Kruskal-Wallis H(4) = 151.02, p ≈ 0. All three tests agree strongly.

**Tukey HSD (key pairs, all p < 0.001 unless noted):**
- Engineering vs Technology: +$6,304, p = 0.142 (**not significant**)
- Healthcare vs Technology: +$17,810, p < 0.001 ✓
- Finance vs Technology: −$5,080, p = 0.337 (**not significant**)
- Education vs Technology: −$31,861, p < 0.001 ✓
- Healthcare vs Engineering: +$11,506, p < 0.001 ✓
- Finance vs Engineering: −$11,384, p < 0.001 ✓
- Education vs Engineering: −$38,165, p < 0.001 ✓
- Finance vs Healthcare: −$22,890, p < 0.001 ✓
- Education vs Healthcare: −$49,671, p < 0.001 ✓
- Education vs Finance: −$26,781, p < 0.001 ✓

The two non-significant pairs are Engineering vs Technology and Finance vs Technology: these two fields have similar state-level mean salaries (~$103K vs $110K).

**Limitation:** Each state contributes five observations; within-state dependence inflates effective N. A mixed-effects model with random intercept for state is the ideal fix. Noted in the report.

---

### Part B – Multiple Regression: avg_salary ~ career_field + jobs_per_1000 + location_quotient

**Reference level:** Education (lowest mean salary, ~$71K; all other field coefficients read as salary premium above Education).

**Skewness check:** jobs_per_1000 skewness = 0.070 (not skewed); location_quotient skewness = **3.854** (right-skewed, outliers in Engineering/Technology). Log-transform model (Model 2) was therefore fit.

**Model 1 (untransformed):** R² = 0.7178, **Adj-R² = 0.7109**, F(6, 248) = 105.1, p ≈ 3e-65.
**Model 2 (log-transformed):** R² = 0.7262, Adj-R² = 0.7196, F(6, 248) = 109.6, p ≈ 7e-67.

**Final model chosen: Model 1 (untransformed)** — ΔAdj-R² = +0.0086 (< 0.01 threshold). The improvement is negligible; interpretability of untransformed coefficients is preferred. Both models are reported in `output/regression_coefficients.csv`.

**Final model coefficients (reference = Education):**
| Term | Estimate | 95% CI | p |
|---|---|---|---|
| Intercept | $36,582 | [$27,816, $45,348] | < 0.001 |
| Technology | +$38,350 | [$33,403, $43,297] | < 0.001 |
| Engineering | +$54,162 | [$45,109, $63,215] | < 0.001 |
| Healthcare | +$46,869 | [$42,177, $51,561] | < 0.001 |
| Finance | +$37,256 | [$31,506, $43,006] | < 0.001 |
| jobs_per_1000 | +$677/unit | [$414, $939] | < 0.001 |
| location_quotient | +$7,483/unit | [$3,836, $11,129] | < 0.001 |

**Robust SEs (HC3):** All coefficients remain highly significant (p < 0.01). jobs_per_1000 SE rises from 133 to 144; location_quotient SE rises from 1,852 to 2,288 — mild heteroskedasticity confirmed but conclusions unchanged.

**VIF (Model 1):** career_field GVIF^(1/(2×Df)) = 1.26; jobs_per_1000 = 2.42; location_quotient = 1.32. All well below 2.24 (equiv. VIF < 5); multicollinearity not a concern.

**Diagnostics (fig7):** Residuals vs Fitted — mild downward curve at high fitted values (CA/DC cluster). QQ — good through the middle, mild right-heavy upper tail (obs 23, 25, 238 = CA Healthcare, DC Engineering, CA Technology). Scale-Location — slight variance increase at high fitted values, consistent with HC3 robust SE. Cook's D — obs 41 (DC Engineering, D = 0.086) is most influential; all 21 flagged points are real high-salary states, none above D = 0.09.

**Healthcare caveat:** avg_salary excludes top-coded # wages (37 of 51 Healthcare rows affected); the Healthcare coefficient may be slightly understated.

---

### Part C – National Major-Level Analysis (n = 81 majors, majors_clean.csv)

Explicitly NOT using national rates as state observations. Each major appears once.

**Median earnings across fields:**
- ANOVA: F(4, 76) = **22.01**, p < 0.001, **eta² = 0.537** (54% of variance explained by field).
- Welch ANOVA: F(4.00, 30.51) = 39.21, p < 0.001.
- Kruskal-Wallis: H(4) = 52.92, p < 0.001.
- Tukey HSD: Engineering vs all others significant except Technology (p < 0.01); Education significantly lower than all.

**Unemployment rate across fields:**
- ANOVA: F(4, 76) = 1.22, **p = 0.308**, eta² = 0.061 — **not significant**.
- Welch ANOVA: F(4.00, 31.08) = 1.23, p = 0.319 — not significant.
- Kruskal-Wallis: H(4) = 10.21, **p = 0.037** — marginally significant at 0.05 but not at 0.01; driven by Healthcare's lower median unemployment.
- Conclusion: unemployment rates do not differ meaningfully across career fields at the major level.

**Correlation (earnings vs unemployment, 81 majors):** Pearson r = −0.200, p = 0.073; Spearman ρ = −0.094, p = 0.406. Weak, non-significant negative association.

**Weighting caveat:** ANOVA treats each major equally (unweighted). Engineering has 29 majors vs Technology's 11; group power differs. Employment-weighted means in `major_summary.csv` provide a complementary view.

---

### Key numbers for the final report

| Analysis | Key statistic | Value |
|---|---|---|
| State ANOVA | F(4, 250) | 92.34, p < 2e-16, eta² = 0.596 |
| Welch ANOVA (robustness) | F(4.00, 124.36) | 119.59, p ≈ 0 |
| Kruskal-Wallis (robustness) | H(4) | 151.02, p ≈ 0 |
| Tukey non-significant pairs | Engineering vs Technology; Finance vs Technology | p = 0.142, p = 0.337 |
| Regression final model | Adj-R² | 0.7109, F(6,248) = 105.1, p ≈ 3e-65 |
| Transform decision | Model 1 retained | ΔAdj-R² = +0.0086 < 0.01 |
| Engineering premium (vs Education) | +$54,162 | 95% CI [$45,109, $63,215] |
| Healthcare premium (vs Education) | +$46,869 | 95% CI [$42,177, $51,561] |
| National ANOVA earnings | F(4, 76) = 22.01 | p < 0.001, eta² = 0.537 |
| National ANOVA unemployment | F(4, 76) = 1.22 | p = 0.308 — NOT significant |
| Earnings–unemployment correlation | Pearson r = −0.200 | p = 0.073 (not significant) |

## Sub-Task 6 – Stage 4: State-Career Opportunity Analysis
**Intent:** Rank favorable state × field combinations transparently.
**Expected Outcomes:** Ranking tables and a short discussion.
**Todo List:**
1. Within each field, compare states on wage and employment concentration.
2. Opportunity score = z(salary) + z(jobs per 1,000) + z(location quotient), equally weighted. Document the formula. Run a sensitivity check, for example a rank correlation under alternative weights or with min-max scaling.
3. Show the top 10 overall and the top 5 per field. Add a heatmap or dot chart.
4. State the caveats: employment counts are not vacancies, scores are relative, the score is not individual advice, and cost of living is excluded.
**Relevant Context:** `project_data.csv`.
**Status:** `[x] done`

**Completion Notes (for Sub-Task 7):**
- **Script:** `opportunity_analysis.R` — run with `/usr/local/bin/Rscript opportunity_analysis.R` from project root (exit code 0, 0 warnings/errors, relative paths only).
- **Outputs written:**
  - `output/top10_overall.csv` (10 rows): Top 10 state × field combinations nationwide by pooled opportunity score.
  - `output/top5_per_field.csv` (25 rows = 5 fields × 5 states): Top 5 states per field ranked by within-field standardized score, also including pooled score and salary rank.
  - `output/opportunity_sensitivity.csv` (8 rows): Robustness analysis comparing baseline equal weights z-scores against 7 alternative weighting and min-max scaling configurations.
  - `output/state_opportunity_summary.csv` (51 rows = 50 states + DC): State-level mean opportunity score across the 5 fields, mean salary, mean jobs/1k, mean LQ, best field, and worst field.
  - `output/opportunity_interpretations.md`: Complete markdown writeup with evidence-based findings, research question answers, and caveats.
  - `figures/fig9_top10_opportunity.png`: Horizontal bar chart of top 10 state-career combinations.
  - `figures/fig10_opportunity_heatmap.png`: 51 states × 5 fields heatmap ordered by mean state opportunity score.
  - `figures/fig11_per_field_top5.png`: Faceted panel plot showing the top 5 states in each field by within-field standardized score.
- **Key Results:**
  - **Top 10 State-Career Combinations (Pooled Index):**
    1. District of Columbia — Technology (Score: +10.39 | Salary: $134,370 | Jobs/1k: 60.9 | LQ: 4.50)
    2. New Mexico — Engineering (Score: +8.94 | Salary: $150,066 | Jobs/1k: 22.3 | LQ: 4.89)
    3. Washington — Technology (Score: +7.00 | Salary: $142,277 | Jobs/1k: 67.4 | LQ: 2.31)
    4. District of Columbia — Engineering (Score: +5.13 | Salary: $142,120 | Jobs/1k: 11.5 | LQ: 3.54)
    5. Virginia — Technology (Score: +5.04 | Salary: $124,201 | Jobs/1k: 60.3 | LQ: 2.01)
    6. District of Columbia — Finance (Score: +4.80 | Salary: $138,190 | Jobs/1k: 40.3 | LQ: 2.33)
    7. Alaska — Engineering (Score: +4.59 | Salary: $125,967 | Jobs/1k: 12.6 | LQ: 3.60)
    8. Maryland — Technology (Score: +3.93 | Salary: $123,422 | Jobs/1k: 50.3 | LQ: 1.84)
    9. Alaska — Healthcare (Score: +3.59 | Salary: $147,097 | Jobs/1k: 45.2 | LQ: 1.30)
    10. West Virginia — Healthcare (Score: +3.58 | Salary: $112,716 | Jobs/1k: 60.1 | LQ: 1.54)
  - **Top States Overall (Mean Opportunity Score across 5 Fields):**
    - #1 District of Columbia (Mean Score: +4.42 | Mean Salary: $125,022 | Mean Jobs/1k: 35.2 | Mean LQ: 2.65)
    - #2 Massachusetts (Mean Score: +2.01 | Mean Salary: $120,523 | Mean Jobs/1k: 36.3 | Mean LQ: 1.48)
    - #3 Washington (Mean Score: +1.86 | Mean Salary: $124,408 | Mean Jobs/1k: 34.9 | Mean LQ: 1.36)
    - #4 Maryland (Mean Score: +1.64 | Mean Salary: $114,110)
    - #5 New Mexico (Mean Score: +1.42 | Mean Salary: $107,109)
    - Lowest states: #49 Nevada (-1.63), #50 Arkansas (-1.65), #51 Mississippi (-1.75).
  - **Top States Per Field (Within-Field Standardized Score):**
    - Technology: DC (+10.35), WA (+7.72), VA (+5.47), MD (+4.30), CO (+3.85)
    - Engineering: NM (+10.49), DC (+5.20), MI (+4.51), AK (+4.26), CO (+3.41)
    - Healthcare: WV (+4.76), MD (+3.41), AK (+3.17), DE (+3.11), NJ (+2.77)
    - Finance: DC (+10.08), NY (+6.83), DE (+6.21), CT (+4.97), MA (+3.74)
    - Education: MA (+5.29), DC (+5.28), VT (+4.66), CT (+4.25), RI (+3.38)
  - **Sensitivity Analysis Results:**
    - Spearman rank correlations with baseline score across 7 alternative models range from $\rho = 0.9165$ (Min-Max Salary-Heavy) to $\rho = 0.9995$ (Min-Max LQ-Heavy); equal-weights Min-Max $\rho = 0.9912$.
    - Pearson correlations range from $r = 0.9182$ to $r = 0.9994$.
    - Top 10 overlap is 70% to 100% (7/10 to 10/10); Top 25 overlap is 72% to 100% (18/25 to 25/25). Overall rankings are highly correlated across schemes (Spearman 0.92-1.00), but the exact top 10 changes by up to 3 combinations, so treat it as a shortlist. (Report wording corrected in review: the narrative does not name causes such as national laboratories or federal contracting, which the data do not show; source year is May 2025.)
  - **Caveats for Final Report:**
    1. Filled employment is not open vacancies / hiring velocity.
    2. Scores are relative to the 51 analyzed areas and 5 career fields in the study.
    3. Non-prescriptive: descriptive labor market screening index, not individual career advice.
    4. Cost of living / regional price parities and state taxes are omitted (nominal wages).
    5. Healthcare wages omit 92 top-coded (#) occupations across 37 states, slightly understating high-end healthcare wages.
    6. Suppressed employment counts (**) make employment / LQ lower bounds in affected rows.
    7. Purely observational cross-sectional data; no causal claims.

## Sub-Task 7 – Stage 5: Final R Markdown Report and HTML
**Intent:** Assemble everything into the reproducible deliverable.
**Expected Outcomes:** `DATA606_Final_Project.Rmd` renders to HTML without errors. Optionally, a note in the report points to the supporting files.
**Todo List:**
1. Create `DATA606_Final_Project.Rmd` with `html_document` output (toc, code folding optional).
2. Sections: abstract (under 300 words), introduction, research questions, data and methods, variables, descriptive statistics, figures, ANOVA and regression analysis, state-career opportunity results, limitations, conclusion, references (ACS/FiveThirtyEight, BLS OEWS, R packages).
3. The report either sources `data_cleaning.R` or reads `project_data.csv`. It uses relative paths only. Update the proposal's "about 250–350 cases" statement to the actual count.
4. Render the HTML. Check that it has no errors or warnings, that the abstract is under 300 words, and that all charts and tables appear.
5. Final checklist against the PDF's Stage 1–5 deliverables. Leave [`606proposal.Rmd`](606proposal.Rmd) unchanged, or note that it is superseded.
**Relevant Context:** outputs from all earlier sub-tasks.
**Status:** `[x] done`

**Completion Notes:**
- **Files Created:** `DATA606_Final_Project.Rmd` and `DATA606_Final_Project.html` in the project root.
- **Rendering:** Rendered with `rmarkdown::render()` using RStudio's bundled pandoc (set `RSTUDIO_PANDOC=/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64`) and the project root as working/knit directory. Exited cleanly with 0 errors and 0 warnings.
- **Abstract Verification:** Programmatically verified abstract word count: **292 words** after review edits (< 300 words required; the report prints the count).
- **Structure & Sections:**
  1. Abstract (< 300 words)
  2. Introduction
  3. Research Questions (4 questions)
  4. Data and Methods (BLS OEWS May 2025, ACS 2010–2012, SOC mapping 152 codes, majors mapping 81 majors, aggregation & weighting, handling suppressed/top-coded figures, scope 50 states + DC = 255 rows)
  5. Variables (Table defining state-level and national major-level variables)
  6. Descriptive Statistics and Exploratory Data Analysis (Tables 3-4, Figures 1-5 with full interpretations)
  7. Statistical Analysis (Part A: ANOVA + Tukey HSD + Welch/Kruskal-Wallis; Part B: Multiple Regression with VIF, HC3 robust SE, Cook's D, State FE; Part C: National Major Analysis)
  8. State-Career Opportunity Analysis (Formula, why unemployment was excluded, Top 10 overall, Top 5 per field, State rankings, 7 sensitivity models)
  9. Limitations (Vacancies vs employment, 51 areas × 5 fields scope, nominal dollars / cost of living omitted, top-coded Healthcare wages, suppressed employment lower bounds, Business → Finance breadth, clustered observations, observational design, superseded proposal note)
  10. Conclusion
  11. References (BLS, Census/FiveThirtyEight, R Core Team, key R packages)
- **Quality Verification:**
  - Many narrative numbers (abstract, ANOVA/regression text, Tukey, VIF) are typed by hand and were spot-checked against the output CSVs, not generated by inline R. If outputs are re-run, re-check them.
  - Zero causal claims made (association language only).
  - Review corrections applied: removed unsupported claim that non-normality is driven by coastal states; replaced 'microdata' with major-level data; corrected VIF text (career field 6.31 and jobs_per_1000 5.85 exceed 5, adjusted GVIF 1.26 and 2.42); added that Kruskal-Wallis for national unemployment gives p = 0.037 while ANOVA and Welch do not; sensitivity wording says top 10 overlap is 70-100%; removed the mermaid diagram (it does not render offline) in favor of a numbered pipeline.
  - Spot-check of 16 key numbers in rendered HTML against source CSVs passed 100%.
  - All 11 figures embedded and 13+ summary/diagnostic tables rendered cleanly.
- **Checklist against PDF Stages 1–5 Deliverables:**
  - Stage 1 (Data Prep): `data_cleaning.R`, `project_data.csv`, `validation_summary.txt` ✓
  - Stage 2 (EDA): Tables, Figures 1–5, Interpretations ✓
  - Stage 3 (Statistical Analysis): ANOVA, Regression, Diagnostics, National Major Tests, Figures 6–8 ✓
  - Stage 4 (Opportunity Analysis): Composite index, Top 10, Top 5 per field, 7 Sensitivity configurations, Figures 9–11 ✓
  - Stage 5 (Final Report): `DATA606_Final_Project.Rmd`, `DATA606_Final_Project.html` (reproducible, self-contained) ✓
  - Proposal [`606proposal.Rmd`](606proposal.Rmd) preserved unmodified as the initial unvalidated concept (superseded).
  - Stage 6 (Presentation slides) is out of scope for automated delivery (to be created by user).
- **Remaining Gaps:** None for Stages 1–5.

---

## Out of Scope
- Stage 6 slides and speaker notes (the user will do these).
- Causal claims, and cost-of-living or vacancy data.
