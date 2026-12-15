# eda.R
# Stage 2: Exploratory data analysis.
# Run from the project root:  /usr/local/bin/Rscript eda.R
# Inputs  (relative): project_data.csv, major_summary.csv, majors_clean.csv  (all written by data_cleaning.R)
# Outputs (relative): output/eda_summary_by_field.csv, output/eda_national_major_by_field.csv,
#                     output/eda_interpretations.md, figures/fig1..fig5 (PNG)

suppressPackageStartupMessages({
  library(tidyverse)
  library(scales)
})

dir.create("output",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

fields <- c("Technology", "Engineering", "Healthcare", "Finance", "Education")
field_cols <- c(Technology = "#1b9e77", Engineering = "#d95f02", Healthcare = "#7570b3",
                Finance = "#e7298a", Education = "#66a61e")

pd <- read_csv("project_data.csv", show_col_types = FALSE) |>
  mutate(career_field = factor(career_field, levels = fields))
ms <- read_csv("major_summary.csv", show_col_types = FALSE) |>
  mutate(career_field = factor(career_field, levels = fields))
mj <- read_csv("majors_clean.csv", show_col_types = FALSE) |>
  mutate(career_field = factor(career_field, levels = fields))

stopifnot(nrow(pd) == 255, nrow(ms) == 5, nrow(mj) == 81, !anyNA(pd$avg_salary))

theme_set(theme_minimal(base_size = 12) +
            theme(plot.title = element_text(face = "bold"), legend.position = "bottom"))

fmt_usd <- function(x) paste0("$", formatC(round(x), format = "d", big.mark = ","))
fmt_pct <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d), "%")

# ---------------------------------------------------------------------------
# 1. Summary tables
# ---------------------------------------------------------------------------
stat_fns <- list(
  n      = \(x) sum(!is.na(x)),
  mean   = \(x) mean(x, na.rm = TRUE),
  median = \(x) median(x, na.rm = TRUE),
  sd     = \(x) sd(x, na.rm = TRUE),
  iqr    = \(x) IQR(x, na.rm = TRUE),
  min    = \(x) min(x, na.rm = TRUE),
  max    = \(x) max(x, na.rm = TRUE)
)

summ_by_field <- pd |>
  pivot_longer(c(avg_salary, jobs_per_1000, location_quotient),
               names_to = "variable", values_to = "value") |>
  group_by(career_field, variable) |>
  summarise(across(value, stat_fns, .names = "{.fn}"), .groups = "drop") |>
  mutate(variable = factor(variable, levels = c("avg_salary", "jobs_per_1000", "location_quotient"))) |>
  arrange(variable, career_field) |>
  mutate(across(c(mean, median, sd, iqr, min, max), \(x) round(x, 3)))

write_csv(summ_by_field, "output/eda_summary_by_field.csv")

nat_stats <- mj |>
  group_by(career_field) |>
  summarise(
    median_earnings_median = median(median),
    median_earnings_sd     = sd(median),
    median_earnings_min    = min(median),
    median_earnings_max    = max(median),
    unemployment_median    = median(unemployment_rate),
    unemployment_sd        = sd(unemployment_rate),
    unemployment_min       = min(unemployment_rate),
    unemployment_max       = max(unemployment_rate),
    .groups = "drop"
  )

national <- ms |>
  left_join(nat_stats, by = "career_field") |>
  mutate(level = "national, major-level (not state-level)", .before = 1) |>
  mutate(across(where(is.numeric) & !c(n_majors, total_employed), \(x) round(x, 4)))

write_csv(national, "output/eda_national_major_by_field.csv")

cat("\n=== Summary by field (state-level, n = 51 per field) ===\n")
print(summ_by_field, n = Inf, width = 200)
cat("\n=== National major-level table (NOT state-level) ===\n")
print(national, width = 250)

# ---------------------------------------------------------------------------
# 2. Figures
# ---------------------------------------------------------------------------
save_fig <- function(p, name, w, h) {
  ggsave(file.path("figures", name), p, width = w, height = h, dpi = 150, bg = "white")
}

# Fig 1: histogram of avg_salary
med_all <- median(pd$avg_salary)
p1 <- ggplot(pd, aes(avg_salary)) +
  geom_histogram(binwidth = 5000, boundary = 0, fill = "#3b82d4", colour = "white") +
  geom_vline(xintercept = med_all, linetype = "dashed") +
  annotate("text", x = med_all, y = Inf, label = paste0("  median ", fmt_usd(med_all)),
           hjust = 0, vjust = 1.5, size = 3.5) +
  scale_x_continuous(labels = label_dollar(), breaks = seq(40000, 160000, 20000),
                     limits = c(45000, 165000)) +
  labs(title = "Distribution of state-level average salary (all fields)",
       subtitle = "255 state x career-field observations; avg_salary = employment-weighted mean of annual median wage",
       x = "avg_salary (USD per year)", y = "Number of state x field observations")
save_fig(p1, "fig1_salary_histogram.png", 9, 5.5)

# Fig 2: boxplots by field
p2 <- ggplot(pd, aes(career_field, avg_salary, fill = career_field)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.55, width = 0.6) +
  geom_jitter(width = 0.12, size = 1.2, alpha = 0.6, colour = "grey20") +
  scale_fill_manual(values = field_cols, guide = "none") +
  scale_y_continuous(labels = label_dollar()) +
  labs(title = "State-level average salary by career field",
       subtitle = "Each point is one state (50 states + DC). Healthcare excludes top-coded occupation wages (see note).",
       x = NULL, y = "avg_salary (USD per year)",
       caption = "Healthcare: occupations with top-coded ('#') wages are omitted from avg_salary, so Healthcare may be understated.")
save_fig(p2, "fig2_salary_boxplot_by_field.png", 9, 6)

# Fig 3: national major-level scatter
p3 <- ggplot(mj, aes(median, unemployment_rate, colour = career_field, size = employed)) +
  geom_point(alpha = 0.7) +
  scale_colour_manual(values = field_cols, name = "Career field") +
  scale_size_area(max_size = 9, labels = label_comma(), name = "Employed (national)") +
  scale_x_continuous(labels = label_dollar()) +
  scale_y_continuous(labels = label_percent(accuracy = 1)) +
  guides(colour = guide_legend(override.aes = list(size = 4))) +
  labs(title = "NATIONAL, major-level: median earnings vs. unemployment rate",
       subtitle = "Each point is one college major (81 majors, ACS/FiveThirtyEight national data) - not a state",
       x = "Median earnings of the major (USD per year, national)",
       y = "Unemployment rate of the major (national)") +
  theme(legend.position = "right")
save_fig(p3, "fig3_national_major_earnings_vs_unemployment.png", 11, 6.5)

# Fig 4: heatmap state x field of avg_salary
state_order <- pd |> group_by(state) |> summarise(m = mean(avg_salary)) |> arrange(m) |> pull(state)
heat <- pd |> mutate(state = factor(state, levels = state_order))
p4 <- ggplot(heat, aes(career_field, state, fill = avg_salary)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = round(avg_salary / 1000)), size = 2.6,
            colour = ifelse(heat$avg_salary < 105000, "white", "black")) +
  scale_fill_viridis_c(option = "C", labels = label_dollar(), name = "avg_salary") +
  labs(title = "State x career-field heatmap of average salary",
       subtitle = "Labels in $ thousands; states ordered by mean salary across fields (highest at top)",
       x = NULL, y = NULL) +
  theme(panel.grid = element_blank(), legend.key.width = unit(1.5, "cm"))
save_fig(p4, "fig4_heatmap_state_by_field.png", 8, 12)

# Fig 5: comparison across fields (three panels, free y scales)
cmp <- bind_rows(
  pd |> group_by(career_field) |> summarise(value = mean(avg_salary)) |>
    mutate(panel = "A. Mean state avg_salary (USD)", label = fmt_usd(value)),
  pd |> group_by(career_field) |> summarise(value = mean(jobs_per_1000)) |>
    mutate(panel = "B. Mean state jobs per 1,000 jobs", label = formatC(value, format = "f", digits = 1)),
  ms |> transmute(career_field, value = major_unemployment_rate_wtd,
                  panel = "C. NATIONAL major unemployment rate (weighted by employed)",
                  label = fmt_pct(value, 2))
) |> mutate(panel = factor(panel, levels = unique(panel)))

p5 <- ggplot(cmp, aes(career_field, value, fill = career_field)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = label), vjust = -0.4, size = 3.2) +
  facet_wrap(~panel, scales = "free_y", ncol = 3, labeller = label_wrap_gen(30)) +
  scale_fill_manual(values = field_cols, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)), labels = label_comma()) +
  labs(title = "Comparison across career fields",
       subtitle = "Panels A-B are state-level means (n = 51 per field); panel C is national, major-level (not state-level)",
       x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1), axis.text.y = element_blank(), plot.margin = margin(5, 15, 5, 20),
        strip.text = element_text(face = "bold", size = 9))
save_fig(p5, "fig5_comparison_by_field.png", 12, 5.5)

# ---------------------------------------------------------------------------
# 3. Interpretations (numbers pulled from the data)
# ---------------------------------------------------------------------------
sal <- summ_by_field |> filter(variable == "avg_salary")
jb  <- summ_by_field |> filter(variable == "jobs_per_1000")
lq  <- summ_by_field |> filter(variable == "location_quotient")
get <- \(tbl, f, col) tbl[[col]][tbl$career_field == f]

# Fig 1
q <- quantile(pd$avg_salary, c(.25, .75))
f1 <- sprintf(
  "The 255 state x field salaries range from %s to %s (median %s, mean %s, IQR %s to %s). The distribution is broad and roughly centred near $100,000, with a lower cluster of %d values below $75,000 (%d of them Education) and a thinner upper tail; the %d values above $120,000 come from %s.",
  fmt_usd(min(pd$avg_salary)), fmt_usd(max(pd$avg_salary)), fmt_usd(med_all), fmt_usd(mean(pd$avg_salary)),
  fmt_usd(q[1]), fmt_usd(q[2]),
  sum(pd$avg_salary < 75000), sum(pd$avg_salary < 75000 & pd$career_field == "Education"),
  sum(pd$avg_salary > 120000),
  paste(sort(unique(as.character(pd$career_field[pd$avg_salary > 120000]))), collapse = ", "))

# Fig 2 outliers (1.5 x IQR rule)
outl <- pd |> group_by(career_field) |>
  mutate(q1 = quantile(avg_salary, .25), q3 = quantile(avg_salary, .75), i = q3 - q1) |>
  filter(avg_salary > q3 + 1.5 * i | avg_salary < q1 - 1.5 * i) |>
  ungroup() |> select(career_field, state, avg_salary)
outl_txt <- if (nrow(outl)) paste(sprintf("%s in %s (%s)", outl$career_field, outl$state, fmt_usd(outl$avg_salary)), collapse = "; ") else "none"
top_f <- sal$career_field[which.max(sal$median)]; low_f <- sal$career_field[which.min(sal$median)]
widest <- sal$career_field[which.max(sal$iqr)]
n_topcoded_rows <- sum(pd$n_occupations_topcoded[pd$career_field == "Healthcare"] > 0)
f2 <- sprintf(
  "Median state salary is highest for %s (%s) and lowest for %s (%s); the spread (IQR) is widest for %s (%s). Points beyond 1.5 x IQR of their field: %s. Healthcare omits top-coded ('#') occupation wages (%d of 51 Healthcare state rows are affected), so its salary is likely understated.",
  top_f, fmt_usd(max(sal$median)), low_f, fmt_usd(min(sal$median)), widest, fmt_usd(max(sal$iqr)),
  outl_txt, n_topcoded_rows)

# Fig 3
r_all <- cor(mj$median, mj$unemployment_rate)
r_sp  <- cor(mj$median, mj$unemployment_rate, method = "spearman")
hi_u <- mj |> slice_max(unemployment_rate, n = 1)
hi_e <- mj |> slice_max(median, n = 1)
f3 <- sprintf(
  "Across the 81 national majors, median earnings range from %s to %s and unemployment from %s to %s; the Pearson correlation is %.2f (Spearman %.2f), a weak association with wide scatter. Highest earnings: %s (%s, %s, %s employed); highest unemployment: %s (%s, %s, %s employed); the extreme points are small majors. These are national major-level values, not state observations, and the association does not indicate causation.",
  fmt_usd(min(mj$median)), fmt_usd(max(mj$median)), fmt_pct(min(mj$unemployment_rate)), fmt_pct(max(mj$unemployment_rate)),
  r_all, r_sp,
  hi_e$major, as.character(hi_e$career_field), fmt_usd(hi_e$median), comma(hi_e$employed),
  hi_u$major, as.character(hi_u$career_field), fmt_pct(hi_u$unemployment_rate), comma(hi_u$employed))

# Fig 4
top_cell <- pd |> slice_max(avg_salary, n = 1)
low_cell <- pd |> slice_min(avg_salary, n = 1)
st_mean <- pd |> group_by(state) |> summarise(m = mean(avg_salary)) |> arrange(desc(m))
f4 <- sprintf(
  "Field means span %s to %s, while within-field SDs are %s to %s, so differences between fields are larger than typical state-to-state differences within a field. The highest cell is %s in %s (%s) and the lowest is %s in %s (%s). Averaged over the five fields, %s (%s) is highest and %s (%s) lowest; Healthcare cells exclude top-coded wages.",
  fmt_usd(min(sal$mean)), fmt_usd(max(sal$mean)), fmt_usd(min(sal$sd)), fmt_usd(max(sal$sd)),
  as.character(top_cell$career_field), top_cell$state, fmt_usd(top_cell$avg_salary),
  as.character(low_cell$career_field), low_cell$state, fmt_usd(low_cell$avg_salary),
  st_mean$state[1], fmt_usd(st_mean$m[1]), st_mean$state[nrow(st_mean)], fmt_usd(st_mean$m[nrow(st_mean)]))

# Fig 5
ms_u <- ms |> arrange(desc(major_unemployment_rate_wtd))
f5 <- sprintf(
  "Mean state salary ranges from %s (%s) to %s (%s) across fields, and mean jobs per 1,000 from %s (%s) to %s (%s). National employment-weighted major unemployment is highest for %s (%s) and lowest for %s (%s); this is a national major-level figure and is identical across states within a field. The fields are not ranked the same way on all three measures, and Healthcare salary may be understated by top-coding.",
  fmt_usd(min(sal$mean)), as.character(sal$career_field[which.min(sal$mean)]),
  fmt_usd(max(sal$mean)), as.character(sal$career_field[which.max(sal$mean)]),
  formatC(min(jb$mean), format = "f", digits = 1), as.character(jb$career_field[which.min(jb$mean)]),
  formatC(max(jb$mean), format = "f", digits = 1), as.character(jb$career_field[which.max(jb$mean)]),
  as.character(ms_u$career_field[1]), fmt_pct(ms_u$major_unemployment_rate_wtd[1], 2),
  as.character(ms_u$career_field[5]), fmt_pct(ms_u$major_unemployment_rate_wtd[5], 2))

# Tables
t1 <- sprintf(
  "Mean avg_salary by field ranges from %s (%s) to %s (%s), with SDs between %s and %s. Location quotient has the widest relative spread in %s (SD %.2f, max %.2f, mean %.2f), and jobs per 1,000 is most variable in %s (SD %.1f, range %.1f to %.1f). Jobs per 1,000 is the sum of occupation-level jobs per 1,000 and is a lower bound where occupation employment is suppressed.",
  fmt_usd(min(sal$mean)), as.character(sal$career_field[which.min(sal$mean)]),
  fmt_usd(max(sal$mean)), as.character(sal$career_field[which.max(sal$mean)]),
  fmt_usd(min(sal$sd)), fmt_usd(max(sal$sd)),
  as.character(lq$career_field[which.max(lq$sd / lq$mean)]), max(lq$sd[which.max(lq$sd / lq$mean)]),
  lq$max[which.max(lq$sd / lq$mean)], lq$mean[which.max(lq$sd / lq$mean)],
  as.character(jb$career_field[which.max(jb$sd)]), max(jb$sd),
  jb$min[which.max(jb$sd)], jb$max[which.max(jb$sd)])

nrow_txt <- paste(sprintf("%s (n=%d majors, median earnings %s, unemployment %s)",
                          as.character(ms$career_field), ms$n_majors,
                          fmt_usd(ms$major_median_earnings_wtd), fmt_pct(ms$major_unemployment_rate_wtd, 2)),
                  collapse = "; ")
t2 <- sprintf(
  "National, major-level (employment-weighted by employed): %s. Within-field spread is large (e.g. major unemployment ranges %s to %s overall), so field averages hide substantial major-to-major variation. Values are national and not state-specific.",
  nrow_txt, fmt_pct(min(mj$unemployment_rate)), fmt_pct(max(mj$unemployment_rate)))

md <- c(
  "# EDA Interpretations (Stage 2)",
  "",
  "Generated by `eda.R` from `project_data.csv` (255 state x field rows), `major_summary.csv` and `majors_clean.csv` (81 national majors). Observational, descriptive statements only; no causal claims. `avg_salary` is an employment-weighted mean of annual median wages; Healthcare omits top-coded ('#') occupation wages, so it may be understated.",
  "",
  "## Tables",
  "",
  "**Table 1 - `output/eda_summary_by_field.csv` (state-level, n = 51 per field).** ", t1, "",
  "**Table 2 - `output/eda_national_major_by_field.csv` (national, major-level).** ", t2, "",
  "## Figures",
  "",
  "**Fig 1 - `figures/fig1_salary_histogram.png`.** ", f1, "",
  "**Fig 2 - `figures/fig2_salary_boxplot_by_field.png`.** ", f2, "",
  "**Fig 3 - `figures/fig3_national_major_earnings_vs_unemployment.png` (national, major-level).** ", f3, "",
  "**Fig 4 - `figures/fig4_heatmap_state_by_field.png`.** ", f4, "",
  "**Fig 5 - `figures/fig5_comparison_by_field.png`.** ", f5, ""
)
writeLines(md, "output/eda_interpretations.md")

cat("\n=== INTERPRETATIONS ===\n")
cat(paste(md[-(1:2)], collapse = "\n"), "\n")
cat("\nWrote output/eda_summary_by_field.csv, output/eda_national_major_by_field.csv, output/eda_interpretations.md, 5 PNGs in figures/\n")
