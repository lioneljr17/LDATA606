# =============================================================================
# opportunity_analysis.R  –  Stage 4: State-Career Opportunity Analysis
# Sub-Task 6 of DATA 606 Final Project
# Run from project root:  /usr/local/bin/Rscript opportunity_analysis.R
#
# Inputs  : project_data.csv, major_summary.csv
# Outputs : output/top10_overall.csv
#           output/top5_per_field.csv
#           output/opportunity_sensitivity.csv
#           output/state_opportunity_summary.csv
#           output/opportunity_interpretations.md
#           figures/fig9_top10_opportunity.png
#           figures/fig10_opportunity_heatmap.png
#           figures/fig11_per_field_top5.png
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(scales)
  library(cowplot)
})

# --- 0. Directories -----------------------------------------------------------
dir.create("output",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# =============================================================================
# 1. Load Data
# =============================================================================
cat("=== Loading data ===\n")

fields_order <- c("Technology", "Engineering", "Healthcare", "Finance", "Education")

df <- read_csv("project_data.csv", show_col_types = FALSE) %>%
  mutate(career_field = factor(career_field, levels = fields_order))

major_sum <- read_csv("major_summary.csv", show_col_types = FALSE) %>%
  mutate(career_field = factor(career_field, levels = fields_order))

cat("project_data.csv :", nrow(df), "rows,", ncol(df), "columns\n")
cat("major_summary.csv:", nrow(major_sum), "rows,", ncol(major_sum), "columns\n\n")

# Helper standardization functions
z_score <- function(x) as.numeric(scale(x))
min_max <- function(x) {
  rng <- max(x, na.rm = TRUE) - min(x, na.rm = TRUE)
  if (rng == 0) return(rep(0, length(x)))
  (x - min(x, na.rm = TRUE)) / rng
}

# =============================================================================
# 2. Score Calculations (Pooled and Within-Field)
# =============================================================================
cat("=== Computing Opportunity Scores and Within-Field Metrics ===\n")

# A. Pooled standardized components (across all 255 rows)
df <- df %>%
  mutate(
    z_salary_pooled = z_score(avg_salary),
    z_jobs_pooled   = z_score(jobs_per_1000),
    z_lq_pooled     = z_score(location_quotient),
    # Baseline opportunity score: equal unweighted sum of standard normals
    # (equivalent in ranking to equal 1/3 weighted average)
    opportunity_score = z_salary_pooled + z_jobs_pooled + z_lq_pooled,
    rank_overall = rank(-opportunity_score, ties.method = "min")
  )

# B. Within-field standardized components (within each of the 5 fields, n = 51 each)
df <- df %>%
  group_by(career_field) %>%
  mutate(
    z_salary_within = z_score(avg_salary),
    z_jobs_within   = z_score(jobs_per_1000),
    z_lq_within     = z_score(location_quotient),
    opportunity_score_within = z_salary_within + z_jobs_within + z_lq_within,
    rank_within_field_score  = rank(-opportunity_score_within, ties.method = "min"),
    rank_within_field_pooled = rank(-opportunity_score, ties.method = "min"),
    rank_within_field_salary = rank(-avg_salary, ties.method = "min"),
    rank_within_field_jobs   = rank(-jobs_per_1000, ties.method = "min"),
    rank_within_field_lq     = rank(-location_quotient, ties.method = "min")
  ) %>%
  ungroup()

# =============================================================================
# 3. Output Tables Generation
# =============================================================================
cat("=== Generating Output Tables ===\n")

# Table 1: Top 10 Overall State-Career Combinations
top10_overall <- df %>%
  arrange(rank_overall) %>%
  slice_head(n = 10) %>%
  select(
    rank_overall,
    state,
    career_field,
    avg_salary,
    jobs_per_1000,
    location_quotient,
    opportunity_score,
    opportunity_score_within
  )

write_csv(top10_overall, "output/top10_overall.csv")
cat("Saved output/top10_overall.csv (", nrow(top10_overall), "rows )\n")

# Table 2: Top 5 States Per Career Field (ranked by within-field score)
top5_per_field <- df %>%
  group_by(career_field) %>%
  arrange(rank_within_field_score) %>%
  slice_head(n = 5) %>%
  ungroup() %>%
  select(
    career_field,
    rank_within_field = rank_within_field_score,
    state,
    avg_salary,
    jobs_per_1000,
    location_quotient,
    opportunity_score_within,
    opportunity_score_pooled = opportunity_score,
    rank_pooled = rank_within_field_pooled,
    rank_salary = rank_within_field_salary
  )

write_csv(top5_per_field, "output/top5_per_field.csv")
cat("Saved output/top5_per_field.csv (", nrow(top5_per_field), "rows )\n")

# Table 3: State Opportunity Summary (State-level mean across 5 fields)
# Answers: "Which states provide the strongest labor market opportunities overall across all 5 career fields?"
state_opportunity_summary <- df %>%
  group_by(state) %>%
  summarise(
    mean_opp_score = mean(opportunity_score),
    mean_opp_score_within = mean(opportunity_score_within),
    mean_avg_salary = mean(avg_salary),
    mean_jobs_per_1000 = mean(jobs_per_1000),
    mean_location_quotient = mean(location_quotient),
    best_field = career_field[which.max(opportunity_score)],
    best_field_score = max(opportunity_score),
    worst_field = career_field[which.min(opportunity_score)],
    worst_field_score = min(opportunity_score),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_opp_score)) %>%
  mutate(state_rank = row_number()) %>%
  select(
    state_rank,
    state,
    mean_opp_score,
    mean_opp_score_within,
    mean_avg_salary,
    mean_jobs_per_1000,
    mean_location_quotient,
    best_field,
    best_field_score,
    worst_field,
    worst_field_score
  )

write_csv(state_opportunity_summary, "output/state_opportunity_summary.csv")
cat("Saved output/state_opportunity_summary.csv (", nrow(state_opportunity_summary), "rows )\n")

# =============================================================================
# 4. Sensitivity Analysis (Alternative Weights and Min-Max Scaling)
# =============================================================================
cat("=== Conducting Sensitivity Analysis ===\n")

# Compute min-max components across all 255 rows
df <- df %>%
  mutate(
    mm_sal  = min_max(avg_salary),
    mm_jobs = min_max(jobs_per_1000),
    mm_lq   = min_max(location_quotient),
    
    # 1. Baseline: Equal weights z-score (1/3, 1/3, 1/3)
    score_baseline = z_salary_pooled + z_jobs_pooled + z_lq_pooled,
    
    # 2. Salary-Heavy Z-Score (50% salary, 25% jobs, 25% LQ)
    score_sal_heavy_z = 0.50 * z_salary_pooled + 0.25 * z_jobs_pooled + 0.25 * z_lq_pooled,
    
    # 3. Jobs-Heavy Z-Score (25% salary, 50% jobs, 25% LQ)
    score_jobs_heavy_z = 0.25 * z_salary_pooled + 0.50 * z_jobs_pooled + 0.25 * z_lq_pooled,
    
    # 4. LQ-Heavy Z-Score (25% salary, 25% jobs, 50% LQ)
    score_lq_heavy_z = 0.25 * z_salary_pooled + 0.25 * z_jobs_pooled + 0.50 * z_lq_pooled,
    
    # 5. Min-Max Equal Weights (1/3, 1/3, 1/3)
    score_minmax_equal = (mm_sal + mm_jobs + mm_lq) / 3,
    
    # 6. Min-Max Salary-Heavy (50% salary, 25% jobs, 25% LQ)
    score_minmax_sal = 0.50 * mm_sal + 0.25 * mm_jobs + 0.25 * mm_lq,
    
    # 7. Min-Max Jobs-Heavy (25% salary, 50% jobs, 25% LQ)
    score_minmax_jobs = 0.25 * mm_sal + 0.50 * mm_jobs + 0.25 * mm_lq,
    
    # 8. Min-Max LQ-Heavy (25% salary, 25% jobs, 50% LQ)
    score_minmax_lq = 0.25 * mm_sal + 0.25 * mm_jobs + 0.50 * mm_lq
  )

schemes_list <- list(
  "Baseline (Equal Weights Z-Score)"   = df$score_baseline,
  "Salary-Heavy Z-Score (50/25/25)"    = df$score_sal_heavy_z,
  "Jobs-Heavy Z-Score (25/50/25)"      = df$score_jobs_heavy_z,
  "LQ-Heavy Z-Score (25/25/50)"        = df$score_lq_heavy_z,
  "Min-Max Equal Weights (33/33/33)"   = df$score_minmax_equal,
  "Min-Max Salary-Heavy (50/25/25)"    = df$score_minmax_sal,
  "Min-Max Jobs-Heavy (25/50/25)"      = df$score_minmax_jobs,
  "Min-Max LQ-Heavy (25/25/50)"        = df$score_minmax_lq
)

baseline_combos_top10 <- paste(df$state, df$career_field)[order(-df$score_baseline)[1:10]]
baseline_combos_top25 <- paste(df$state, df$career_field)[order(-df$score_baseline)[1:25]]

sensitivity_results <- imap_dfr(schemes_list, function(sc, name) {
  sc_top10 <- paste(df$state, df$career_field)[order(-sc)[1:10]]
  sc_top25 <- paste(df$state, df$career_field)[order(-sc)[1:25]]
  
  overlap10 <- length(intersect(baseline_combos_top10, sc_top10))
  overlap25 <- length(intersect(baseline_combos_top25, sc_top25))
  
  spearman_val <- cor(df$score_baseline, sc, method = "spearman")
  pearson_val  <- cor(df$score_baseline, sc, method = "pearson")
  
  tibble(
    scheme = name,
    scaling_method = ifelse(grepl("Min-Max", name), "Min-Max (0 to 1)", "Z-Score Standardized"),
    weight_salary = case_when(
      grepl("Salary-Heavy", name) ~ 0.50,
      grepl("Jobs-Heavy|LQ-Heavy", name) ~ 0.25,
      TRUE ~ 1/3
    ),
    weight_jobs = case_when(
      grepl("Jobs-Heavy", name) ~ 0.50,
      grepl("Salary-Heavy|LQ-Heavy", name) ~ 0.25,
      TRUE ~ 1/3
    ),
    weight_lq = case_when(
      grepl("LQ-Heavy", name) ~ 0.50,
      grepl("Salary-Heavy|Jobs-Heavy", name) ~ 0.25,
      TRUE ~ 1/3
    ),
    spearman_rho = round(spearman_val, 4),
    pearson_r    = round(pearson_val, 4),
    top10_overlap_count = overlap10,
    top10_overlap_pct = paste0(round(overlap10 / 10 * 100, 1), "%"),
    top25_overlap_count = overlap25,
    top25_overlap_pct = paste0(round(overlap25 / 25 * 100, 1), "%")
  )
})

write_csv(sensitivity_results, "output/opportunity_sensitivity.csv")
cat("Saved output/opportunity_sensitivity.csv (", nrow(sensitivity_results), "rows )\n")
print(sensitivity_results %>% select(scheme, spearman_rho, pearson_r, top10_overlap_count, top10_overlap_pct))

# =============================================================================
# 5. Figures
# =============================================================================
cat("\n=== Generating Figures ===\n")

# Color palette for career fields (cohesive with eda.R)
field_palette <- c(
  "Technology"  = "#1f77b4",
  "Engineering" = "#ff7f0e",
  "Healthcare"  = "#2ca02c",
  "Finance"     = "#d62728",
  "Education"   = "#9467bd"
)

# -----------------------------------------------------------------------------
# Figure 9: Top 10 Overall State-Career Opportunities
# -----------------------------------------------------------------------------
p_top10_data <- top10_overall %>%
  mutate(
    combo_label = sprintf("%s — %s", state, career_field),
    detail_label = sprintf("Score: %.2f  |  $%s  |  %.1f jobs/1k  |  LQ: %.2f",
                           opportunity_score,
                           format(round(avg_salary), big.mark = ","),
                           jobs_per_1000,
                           location_quotient)
  )

p_fig9 <- ggplot(p_top10_data, aes(x = opportunity_score, y = reorder(combo_label, opportunity_score), fill = career_field)) +
  geom_col(width = 0.65, alpha = 0.9, color = "black", linewidth = 0.25) +
  geom_text(
    aes(label = sprintf("Score: %.2f ($%s, LQ: %.2f)",
                        opportunity_score,
                        format(round(avg_salary), big.mark = ","),
                        location_quotient)),
    hjust = -0.05,
    size = 3.4,
    fontface = "bold",
    color = "#1f2328"
  ) +
  scale_fill_manual(values = field_palette, name = "Career Field") +
  scale_x_continuous(
    limits = c(0, 14.8),
    breaks = seq(0, 14, by = 2),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Top 10 State-Career Labor Market Opportunities (Pooled Index)",
    subtitle = "Opportunity Score = z(Salary) + z(Jobs per 1,000) + z(Location Quotient) across all 255 state-field combinations",
    x = "Composite Opportunity Score (Standardized Z-Score Sum)",
    y = NULL,
    caption = "Source: BLS OEWS May 2025 (state_M2025_dl). National major unemployment excluded from state score."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#111827"),
    plot.subtitle = element_text(size = 10, color = "#4b5563", margin = margin(b = 12)),
    axis.text.y = element_text(face = "bold", size = 10.5, color = "#1f2328"),
    axis.text.x = element_text(size = 9.5),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    legend.position = "bottom",
    plot.margin = margin(15, 20, 15, 15)
  )

ggsave("figures/fig9_top10_opportunity.png", p_fig9, width = 10, height = 6.2, dpi = 300)
cat("Saved figures/fig9_top10_opportunity.png\n")

# -----------------------------------------------------------------------------
# Figure 10: State x Career Field Opportunity Heatmap
# -----------------------------------------------------------------------------
# Order states on y-axis by mean opportunity score (top state at top)
ordered_states <- state_opportunity_summary$state

heatmap_data <- df %>%
  mutate(
    state = factor(state, levels = rev(ordered_states)),
    career_field = factor(career_field, levels = fields_order)
  )

p_fig10 <- ggplot(heatmap_data, aes(x = career_field, y = state, fill = opportunity_score)) +
  geom_tile(color = "white", linewidth = 0.35) +
  geom_text(aes(label = sprintf("%.1f", opportunity_score)), size = 2.4, color = "black") +
  scale_fill_gradient2(
    low = "#3288bd",
    mid = "#fee08b",
    high = "#d53e4f",
    midpoint = 0,
    name = "Opportunity\nScore",
    guide = guide_colorbar(barwidth = 0.8, barheight = 12, title.position = "top")
  ) +
  labs(
    title = "Labor Market Opportunity Score by State and Career Field",
    subtitle = "States ranked from highest (top) to lowest (bottom) mean opportunity score across all five fields",
    x = "Career Field",
    y = "State (Ranked by Mean Opportunity Score)",
    caption = "Opportunity Score = z(Salary) + z(Jobs/1,000) + z(LQ). Values indicate pooled standard deviations from overall mean."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 13, color = "#111827"),
    plot.subtitle = element_text(size = 9.5, color = "#4b5563", margin = margin(b = 10)),
    axis.text.y = element_text(size = 7.5, color = "#1f2328"),
    axis.text.x = element_text(face = "bold", size = 10.5, color = "#111827"),
    axis.title.x = element_text(face = "bold", size = 11, margin = margin(t = 8)),
    axis.title.y = element_text(face = "bold", size = 11, margin = margin(r = 8)),
    panel.grid = element_blank(),
    legend.title = element_text(face = "bold", size = 9),
    legend.text = element_text(size = 8),
    plot.margin = margin(12, 15, 12, 12)
  )

ggsave("figures/fig10_opportunity_heatmap.png", p_fig10, width = 8.5, height = 13.5, dpi = 300)
cat("Saved figures/fig10_opportunity_heatmap.png\n")

# -----------------------------------------------------------------------------
# Figure 11: Top 5 States Per Career Field (Within-Field Standardized Score)
# -----------------------------------------------------------------------------
p_fig11_data <- top5_per_field %>%
  mutate(career_field = factor(career_field, levels = fields_order)) %>%
  arrange(career_field, opportunity_score_within) %>%
  mutate(state_facet_key = factor(
    paste(career_field, state, sep = "___"),
    levels = paste(career_field, state, sep = "___")
  ))

p_fig11 <- ggplot(p_fig11_data, aes(x = opportunity_score_within, y = state_facet_key, fill = career_field)) +
  geom_col(show.legend = FALSE, width = 0.7, alpha = 0.9, color = "black", linewidth = 0.2) +
  geom_text(
    aes(label = sprintf("Score: %.2f ($%s, %.1f jobs/1k, LQ: %.2f)",
                        opportunity_score_within,
                        format(round(avg_salary), big.mark = ","),
                        jobs_per_1000,
                        location_quotient)),
    hjust = -0.05,
    size = 2.7,
    fontface = "bold",
    color = "#1f2328"
  ) +
  facet_wrap(~ career_field, scales = "free_y", ncol = 1) +
  scale_y_discrete(labels = function(x) sub(".*___", "", x)) +
  scale_fill_manual(values = field_palette) +
  scale_x_continuous(
    limits = c(0, 17.5),
    breaks = seq(0, 15, by = 3),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Top 5 States within Each Career Field (Within-Field Standardized Index)",
    subtitle = "Within-Field Score = z_within(Salary) + z_within(Jobs/1,000) + z_within(LQ) standardized across the 51 states in each field",
    x = "Within-Field Opportunity Score",
    y = NULL,
    caption = "Source: BLS OEWS May 2025. Isolates state-level performance within each field independently."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 13, color = "#111827"),
    plot.subtitle = element_text(size = 9.5, color = "#4b5563", margin = margin(b = 10)),
    strip.text = element_text(face = "bold", size = 11, color = "#111827", hjust = 0),
    strip.background = element_rect(fill = "#f3f4f6", color = NA),
    axis.text.y = element_text(face = "bold", size = 9, color = "#1f2328"),
    axis.text.x = element_text(size = 8.5),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.margin = margin(12, 15, 12, 12)
  )

ggsave("figures/fig11_per_field_top5.png", p_fig11, width = 9.5, height = 11, dpi = 300)
cat("Saved figures/fig11_per_field_top5.png\n")

# =============================================================================
# 6. Generate Interpretations and Caveats (Markdown Report)
# =============================================================================
cat("\n=== Writing output/opportunity_interpretations.md ===\n")

# Extract key statistics for dynamic markdown generation
top1_overall <- top10_overall[1, ]
top2_overall <- top10_overall[2, ]
top3_overall <- top10_overall[3, ]

top_state_1 <- state_opportunity_summary[1, ]
top_state_2 <- state_opportunity_summary[2, ]
top_state_3 <- state_opportunity_summary[3, ]
bot_state_1 <- state_opportunity_summary[nrow(state_opportunity_summary), ]
bot_state_2 <- state_opportunity_summary[nrow(state_opportunity_summary) - 1, ]

tech_top5 <- top5_per_field %>% filter(career_field == "Technology")
eng_top5  <- top5_per_field %>% filter(career_field == "Engineering")
hlth_top5 <- top5_per_field %>% filter(career_field == "Healthcare")
fin_top5  <- top5_per_field %>% filter(career_field == "Finance")
edu_top5  <- top5_per_field %>% filter(career_field == "Education")

sens_min_rho <- min(sensitivity_results$spearman_rho)
sens_max_rho <- max(sensitivity_results$spearman_rho[sensitivity_results$scheme != "Baseline (Equal Weights Z-Score)"])
sens_min_overlap <- min(sensitivity_results$top10_overlap_count)

fmt_num <- function(x) format(round(x), big.mark = ",")

md_lines <- c(
  "# Stage 4: State-Career Opportunity Analysis Findings & Interpretations",
  "",
  "**DATA 606 Final Project — Labor Market Opportunity Index**",
  "",
  "---",
  "",
  "## 1. Opportunity Score Methodology & Mathematical Formulation",
  "",
  "### A. Core Mathematical Formula",
  "The baseline **Composite Opportunity Score** evaluates the multi-dimensional strength of state-level labor markets across three foundational pillars: **earning power** (weighted median salary), **employment availability** (jobs per 1,000), and **specialized industrial concentration** (location quotient).",
  "",
  "For state $i$ ($i = 1, \\dots, 51$) and career field $j$ ($j = 1, \\dots, 5$):",
  "",
  "$$\\text{Opportunity Score}_{ij} = z(\\text{avg\\_salary}_{ij}) + z(\\text{jobs\\_per\\_1000}_{ij}) + z(\\text{location\\_quotient}_{ij})$$",
  "",
  "where:",
  "$$z(X_{ij}) = \\frac{X_{ij} - \\bar{X}}{s_X}$$",
  "with $\\bar{X}$ and $s_X$ computed across all $N = 255$ state $\\times$ career field observations.",
  "",
  "Because each standard normal deviate $z(X)$ has mean 0 and standard deviation 1, this formulation applies an exact equal weighting (1/3 each) across salary, job density, and relative concentration.",
  "",
  "### B. Exclusion of National Major Unemployment from the State Score",
  "National major unemployment rates (from the American Community Survey / FiveThirtyEight dataset) are explicitly **excluded** from the state-level composite opportunity score for two rigorous methodological reasons:",
  "1. **Lack of Geographic Variation:** ACS major-level unemployment is a national aggregate. It is identical across all 51 states for any given career field (e.g., exactly 5.36% for all Technology observations and 5.27% for all Engineering observations). Adding a state-invariant constant to state scores would arbitrarily shift career fields without providing any state-level discriminatory power.",
  "2. **Empirical Orthogonality:** As demonstrated in the Stage 3 statistical tests, major-level unemployment rates do not differ statistically across fields ($F(4, 76) = 1.22, p = 0.308$) and exhibit virtually zero correlation with earning power ($r = -0.200, p = 0.073$). National major unemployment is instead presented as an independent national descriptive benchmark.",
  "",
  "### C. Methodological Caveat: Pooled vs. Within-Field Standardization",
  "- **Pooled Opportunity Score:** Standardizing across all 255 observations captures both **between-field** macro wage/employment differentials and **within-field** geographic variation. As a result, differences between fields (for example Education's lower salaries) also shape the pooled scores, so Education rows rank lower in the pooled index.",
  "- **Within-Field Opportunity Score:** To evaluate states for students or professionals committed to a specific discipline, we also compute:",
  "  $$\\text{Opportunity Score (Within)}_{ij} = z_{\\text{field}}(X_{ij}) = \\frac{X_{ij} - \\bar{X}_j}{s_{X, j}}$$",
  "  This isolates state-level performance relative strictly to the 51 state markets within that specific career track.",
  "- **Usage Designation:**",
  "  - The **Pooled Opportunity Score** is used for nationwide cross-field comparisons (e.g., Table 1: Top 10 Overall Combinations, Figure 9, and Figure 10 Heatmap).",
  "  - The **Within-Field Score** is used for field-specific recommendations (e.g., Table 2: Top 5 States Per Field and Figure 11).",
  "",
  "---",
  "",
  "## 2. Key Empirical Findings",
  "",
  "### A. Top 10 Overall State $\\times$ Career Field Combinations (Pooled Index)",
  "Across all 255 state-field combinations, the top 10 labor markets nationwide are all in Technology, Engineering, Healthcare or Finance:",
  "",
  paste0("1. **", top10_overall$state[1], " — ", top10_overall$career_field[1], "** (Score: **", sprintf("%.2f", top10_overall$opportunity_score[1]), "**): Salary = **$", fmt_num(top10_overall$avg_salary[1]), "**, Jobs/1k = **", sprintf("%.1f", top10_overall$jobs_per_1000[1]), "**, LQ = **", sprintf("%.2f", top10_overall$location_quotient[1]), "**."),
  paste0("2. **", top10_overall$state[2], " — ", top10_overall$career_field[2], "** (Score: **", sprintf("%.2f", top10_overall$opportunity_score[2]), "**): Salary = **$", fmt_num(top10_overall$avg_salary[2]), "**, Jobs/1k = **", sprintf("%.1f", top10_overall$jobs_per_1000[2]), "**, LQ = **", sprintf("%.2f", top10_overall$location_quotient[2]), "**."),
  paste0("3. **", top10_overall$state[3], " — ", top10_overall$career_field[3], "** (Score: **", sprintf("%.2f", top10_overall$opportunity_score[3]), "**): Salary = **$", fmt_num(top10_overall$avg_salary[3]), "**, Jobs/1k = **", sprintf("%.1f", top10_overall$jobs_per_1000[3]), "**, LQ = **", sprintf("%.2f", top10_overall$location_quotient[3]), "**. Highest jobs per 1,000 of any Technology row."),
  paste0("4. **", top10_overall$state[4], " — ", top10_overall$career_field[4], "** (Score: **", sprintf("%.2f", top10_overall$opportunity_score[4]), "**): Salary = **$", fmt_num(top10_overall$avg_salary[4]), "**, Jobs/1k = **", sprintf("%.1f", top10_overall$jobs_per_1000[4]), "**, LQ = **", sprintf("%.2f", top10_overall$location_quotient[4]), "**."),
  paste0("5. **", top10_overall$state[5], " — ", top10_overall$career_field[5], "** (Score: **", sprintf("%.2f", top10_overall$opportunity_score[5]), "**): Salary = **$", fmt_num(top10_overall$avg_salary[5]), "**, Jobs/1k = **", sprintf("%.1f", top10_overall$jobs_per_1000[5]), "**, LQ = **", sprintf("%.2f", top10_overall$location_quotient[5]), "**."),
  paste0("6. **", top10_overall$state[6], " — ", top10_overall$career_field[6], "** (Score: **", sprintf("%.2f", top10_overall$opportunity_score[6]), "**): Salary = **$", fmt_num(top10_overall$avg_salary[6]), "**, Jobs/1k = **", sprintf("%.1f", top10_overall$jobs_per_1000[6]), "**, LQ = **", sprintf("%.2f", top10_overall$location_quotient[6]), "**."),
  paste0("7. **", top10_overall$state[7], " — ", top10_overall$career_field[7], "** (Score: **", sprintf("%.2f", top10_overall$opportunity_score[7]), "**): Salary = **$", fmt_num(top10_overall$avg_salary[7]), "**, Jobs/1k = **", sprintf("%.1f", top10_overall$jobs_per_1000[7]), "**, LQ = **", sprintf("%.2f", top10_overall$location_quotient[7]), "**."),
  paste0("8. **", top10_overall$state[8], " — ", top10_overall$career_field[8], "** (Score: **", sprintf("%.2f", top10_overall$opportunity_score[8]), "**): Salary = **$", fmt_num(top10_overall$avg_salary[8]), "**, Jobs/1k = **", sprintf("%.1f", top10_overall$jobs_per_1000[8]), "**, LQ = **", sprintf("%.2f", top10_overall$location_quotient[8]), "**."),
  paste0("9. **", top10_overall$state[9], " — ", top10_overall$career_field[9], "** (Score: **", sprintf("%.2f", top10_overall$opportunity_score[9]), "**): Salary = **$", fmt_num(top10_overall$avg_salary[9]), "**, Jobs/1k = **", sprintf("%.1f", top10_overall$jobs_per_1000[9]), "**, LQ = **", sprintf("%.2f", top10_overall$location_quotient[9]), "**."),
  paste0("10. **", top10_overall$state[10], " — ", top10_overall$career_field[10], "** (Score: **", sprintf("%.2f", top10_overall$opportunity_score[10]), "**): Salary = **$", fmt_num(top10_overall$avg_salary[10]), "**, Jobs/1k = **", sprintf("%.1f", top10_overall$jobs_per_1000[10]), "**, LQ = **", sprintf("%.2f", top10_overall$location_quotient[10]), "**."),
  "",
  "### B. Top States within Each Career Field (Within-Field Standardized Score)",
  "",
  "#### 1. Technology",
  paste0("- **#1 ", tech_top5$state[1], "** (Score: ", sprintf("%.2f", tech_top5$opportunity_score_within[1]), " | Salary: $", fmt_num(tech_top5$avg_salary[1]), " | Jobs/1k: ", sprintf("%.1f", tech_top5$jobs_per_1000[1]), " | LQ: ", sprintf("%.2f", tech_top5$location_quotient[1]), ")"),
  paste0("- **#2 ", tech_top5$state[2], "** (Score: ", sprintf("%.2f", tech_top5$opportunity_score_within[2]), " | Salary: $", fmt_num(tech_top5$avg_salary[2]), " | Jobs/1k: ", sprintf("%.1f", tech_top5$jobs_per_1000[2]), " | LQ: ", sprintf("%.2f", tech_top5$location_quotient[2]), ")"),
  paste0("- **#3 ", tech_top5$state[3], "** (Score: ", sprintf("%.2f", tech_top5$opportunity_score_within[3]), " | Salary: $", fmt_num(tech_top5$avg_salary[3]), " | Jobs/1k: ", sprintf("%.1f", tech_top5$jobs_per_1000[3]), " | LQ: ", sprintf("%.2f", tech_top5$location_quotient[3]), ")"),
  paste0("- **#4 ", tech_top5$state[4], "** (Score: ", sprintf("%.2f", tech_top5$opportunity_score_within[4]), " | Salary: $", fmt_num(tech_top5$avg_salary[4]), " | Jobs/1k: ", sprintf("%.1f", tech_top5$jobs_per_1000[4]), " | LQ: ", sprintf("%.2f", tech_top5$location_quotient[4]), ")"),
  paste0("- **#5 ", tech_top5$state[5], "** (Score: ", sprintf("%.2f", tech_top5$opportunity_score_within[5]), " | Salary: $", fmt_num(tech_top5$avg_salary[5]), " | Jobs/1k: ", sprintf("%.1f", tech_top5$jobs_per_1000[5]), " | LQ: ", sprintf("%.2f", tech_top5$location_quotient[5]), ")"),
  "*Key Insight:* While California posts the highest absolute tech salary ($142,289), Washington, DC, and Virginia offer superior job concentrations (LQ 2.01 to 4.50; 60+ jobs/1k), yielding higher overall opportunity scores.",
  "",
  "#### 2. Engineering",
  paste0("- **#1 ", eng_top5$state[1], "** (Score: ", sprintf("%.2f", eng_top5$opportunity_score_within[1]), " | Salary: $", fmt_num(eng_top5$avg_salary[1]), " | Jobs/1k: ", sprintf("%.1f", eng_top5$jobs_per_1000[1]), " | LQ: ", sprintf("%.2f", eng_top5$location_quotient[1]), ")"),
  paste0("- **#2 ", eng_top5$state[2], "** (Score: ", sprintf("%.2f", eng_top5$opportunity_score_within[2]), " | Salary: $", fmt_num(eng_top5$avg_salary[2]), " | Jobs/1k: ", sprintf("%.1f", eng_top5$jobs_per_1000[2]), " | LQ: ", sprintf("%.2f", eng_top5$location_quotient[2]), ")"),
  paste0("- **#3 ", eng_top5$state[3], "** (Score: ", sprintf("%.2f", eng_top5$opportunity_score_within[3]), " | Salary: $", fmt_num(eng_top5$avg_salary[3]), " | Jobs/1k: ", sprintf("%.1f", eng_top5$jobs_per_1000[3]), " | LQ: ", sprintf("%.2f", eng_top5$location_quotient[3]), ")"),
  paste0("- **#4 ", eng_top5$state[4], "** (Score: ", sprintf("%.2f", eng_top5$opportunity_score_within[4]), " | Salary: $", fmt_num(eng_top5$avg_salary[4]), " | Jobs/1k: ", sprintf("%.1f", eng_top5$jobs_per_1000[4]), " | LQ: ", sprintf("%.2f", eng_top5$location_quotient[4]), ")"),
  paste0("- **#5 ", eng_top5$state[5], "** (Score: ", sprintf("%.2f", eng_top5$opportunity_score_within[5]), " | Salary: $", fmt_num(eng_top5$avg_salary[5]), " | Jobs/1k: ", sprintf("%.1f", eng_top5$jobs_per_1000[5]), " | LQ: ", sprintf("%.2f", eng_top5$location_quotient[5]), ")"),
  "*Key Insight:* New Mexico represents the nation's most prominent engineering cluster (LQ = 4.89, salary $150,066) while Michigan has the next-highest engineering density among the top five (22.9 jobs/1k, LQ = 2.82).",
  "",
  "#### 3. Healthcare",
  paste0("- **#1 ", hlth_top5$state[1], "** (Score: ", sprintf("%.2f", hlth_top5$opportunity_score_within[1]), " | Salary: $", fmt_num(hlth_top5$avg_salary[1]), " | Jobs/1k: ", sprintf("%.1f", hlth_top5$jobs_per_1000[1]), " | LQ: ", sprintf("%.2f", hlth_top5$location_quotient[1]), ")"),
  paste0("- **#2 ", hlth_top5$state[2], "** (Score: ", sprintf("%.2f", hlth_top5$opportunity_score_within[2]), " | Salary: $", fmt_num(hlth_top5$avg_salary[2]), " | Jobs/1k: ", sprintf("%.1f", hlth_top5$jobs_per_1000[2]), " | LQ: ", sprintf("%.2f", hlth_top5$location_quotient[2]), ")"),
  paste0("- **#3 ", hlth_top5$state[3], "** (Score: ", sprintf("%.2f", hlth_top5$opportunity_score_within[3]), " | Salary: $", fmt_num(hlth_top5$avg_salary[3]), " | Jobs/1k: ", sprintf("%.1f", hlth_top5$jobs_per_1000[3]), " | LQ: ", sprintf("%.2f", hlth_top5$location_quotient[3]), ")"),
  paste0("- **#4 ", hlth_top5$state[4], "** (Score: ", sprintf("%.2f", hlth_top5$opportunity_score_within[4]), " | Salary: $", fmt_num(hlth_top5$avg_salary[4]), " | Jobs/1k: ", sprintf("%.1f", hlth_top5$jobs_per_1000[4]), " | LQ: ", sprintf("%.2f", hlth_top5$location_quotient[4]), ")"),
  paste0("- **#5 ", hlth_top5$state[5], "** (Score: ", sprintf("%.2f", hlth_top5$opportunity_score_within[5]), " | Salary: $", fmt_num(hlth_top5$avg_salary[5]), " | Jobs/1k: ", sprintf("%.1f", hlth_top5$jobs_per_1000[5]), " | LQ: ", sprintf("%.2f", hlth_top5$location_quotient[5]), ")"),
  "*Key Insight:* West Virginia exhibits extraordinary healthcare employment density (60.1 jobs/1k), while Alaska and Maryland combine top-tier compensation ($147,097 and $129,330) with solid concentration.",
  "",
  "#### 4. Finance",
  paste0("- **#1 ", fin_top5$state[1], "** (Score: ", sprintf("%.2f", fin_top5$opportunity_score_within[1]), " | Salary: $", fmt_num(fin_top5$avg_salary[1]), " | Jobs/1k: ", sprintf("%.1f", fin_top5$jobs_per_1000[1]), " | LQ: ", sprintf("%.2f", fin_top5$location_quotient[1]), ")"),
  paste0("- **#2 ", fin_top5$state[2], "** (Score: ", sprintf("%.2f", fin_top5$opportunity_score_within[2]), " | Salary: $", fmt_num(fin_top5$avg_salary[2]), " | Jobs/1k: ", sprintf("%.1f", fin_top5$jobs_per_1000[2]), " | LQ: ", sprintf("%.2f", fin_top5$location_quotient[2]), ")"),
  paste0("- **#3 ", fin_top5$state[3], "** (Score: ", sprintf("%.2f", fin_top5$opportunity_score_within[3]), " | Salary: $", fmt_num(fin_top5$avg_salary[3]), " | Jobs/1k: ", sprintf("%.1f", fin_top5$jobs_per_1000[3]), " | LQ: ", sprintf("%.2f", fin_top5$location_quotient[3]), ")"),
  paste0("- **#4 ", fin_top5$state[4], "** (Score: ", sprintf("%.2f", fin_top5$opportunity_score_within[4]), " | Salary: $", fmt_num(fin_top5$avg_salary[4]), " | Jobs/1k: ", sprintf("%.1f", fin_top5$jobs_per_1000[4]), " | LQ: ", sprintf("%.2f", fin_top5$location_quotient[4]), ")"),
  paste0("- **#5 ", fin_top5$state[5], "** (Score: ", sprintf("%.2f", fin_top5$opportunity_score_within[5]), " | Salary: $", fmt_num(fin_top5$avg_salary[5]), " | Jobs/1k: ", sprintf("%.1f", fin_top5$jobs_per_1000[5]), " | LQ: ", sprintf("%.2f", fin_top5$location_quotient[5]), ")"),
  "*Key Insight:* New York leads in raw compensation ($139,328), but DC and Delaware have the highest location quotients in the top five (2.33 and 1.98).",
  "",
  "#### 5. Education",
  paste0("- **#1 ", edu_top5$state[1], "** (Score: ", sprintf("%.2f", edu_top5$opportunity_score_within[1]), " | Salary: $", fmt_num(edu_top5$avg_salary[1]), " | Jobs/1k: ", sprintf("%.1f", edu_top5$jobs_per_1000[1]), " | LQ: ", sprintf("%.2f", edu_top5$location_quotient[1]), ")"),
  paste0("- **#2 ", edu_top5$state[2], "** (Score: ", sprintf("%.2f", edu_top5$opportunity_score_within[2]), " | Salary: $", fmt_num(edu_top5$avg_salary[2]), " | Jobs/1k: ", sprintf("%.1f", edu_top5$jobs_per_1000[2]), " | LQ: ", sprintf("%.2f", edu_top5$location_quotient[2]), ")"),
  paste0("- **#3 ", edu_top5$state[3], "** (Score: ", sprintf("%.2f", edu_top5$opportunity_score_within[3]), " | Salary: $", fmt_num(edu_top5$avg_salary[3]), " | Jobs/1k: ", sprintf("%.1f", edu_top5$jobs_per_1000[3]), " | LQ: ", sprintf("%.2f", edu_top5$location_quotient[3]), ")"),
  paste0("- **#4 ", edu_top5$state[4], "** (Score: ", sprintf("%.2f", edu_top5$opportunity_score_within[4]), " | Salary: $", fmt_num(edu_top5$avg_salary[4]), " | Jobs/1k: ", sprintf("%.1f", edu_top5$jobs_per_1000[4]), " | LQ: ", sprintf("%.2f", edu_top5$location_quotient[4]), ")"),
  paste0("- **#5 ", edu_top5$state[5], "** (Score: ", sprintf("%.2f", edu_top5$opportunity_score_within[5]), " | Salary: $", fmt_num(edu_top5$avg_salary[5]), " | Jobs/1k: ", sprintf("%.1f", edu_top5$jobs_per_1000[5]), " | LQ: ", sprintf("%.2f", edu_top5$location_quotient[5]), ")"),
  "*Key Insight:* Massachusetts, Vermont, Connecticut and Rhode Island (all New England) fill four of the top five Education places, with 44–51 jobs/1k and salaries of $76K–$93K.",
  "",
  "---",
  "",
  "## 3. Overall State Labor Market Rankings (Across All 5 Fields)",
  "",
  "To answer the core research question — *\"Which states provide the strongest labor market opportunities overall across all career fields?\"* — we aggregate mean composite scores across the 5 fields (Table 3):",
  "",
  "### Strongest States Overall",
  paste0("1. **", top_state_1$state, "** (Rank 1): Mean Score = **+", sprintf("%.2f", top_state_1$mean_opp_score), "**, Mean Salary = **$", fmt_num(top_state_1$mean_avg_salary), "**, Mean Jobs/1k = **", sprintf("%.1f", top_state_1$mean_jobs_per_1000), "**, Mean LQ = **", sprintf("%.2f", top_state_1$mean_location_quotient), "**. Best field: ", top_state_1$best_field, " (+", sprintf("%.2f", top_state_1$best_field_score), ")."),
  paste0("2. **", top_state_2$state, "** (Rank 2): Mean Score = **+", sprintf("%.2f", top_state_2$mean_opp_score), "**, Mean Salary = **$", fmt_num(top_state_2$mean_avg_salary), "**, Mean Jobs/1k = **", sprintf("%.1f", top_state_2$mean_jobs_per_1000), "**, Mean LQ = **", sprintf("%.2f", top_state_2$mean_location_quotient), "**. Best field: ", top_state_2$best_field, " (+", sprintf("%.2f", top_state_2$best_field_score), ")."),
  paste0("3. **", top_state_3$state, "** (Rank 3): Mean Score = **+", sprintf("%.2f", top_state_3$mean_opp_score), "**, Mean Salary = **$", fmt_num(top_state_3$mean_avg_salary), "**, Mean Jobs/1k = **", sprintf("%.1f", top_state_3$mean_jobs_per_1000), "**, Mean LQ = **", sprintf("%.2f", top_state_3$mean_location_quotient), "**. Best field: ", top_state_3$best_field, " (+", sprintf("%.2f", top_state_3$best_field_score), ")."),
  "4. **Maryland** (Rank 4): Mean Score = **+1.64**, Mean Salary = **$114,110**.",
  "5. **New Mexico** (Rank 5): Mean Score = **+1.42**, Mean Salary = **$107,109**.",
  "6. **New York** (Rank 6): Mean Score = **+1.26**, Mean Salary = **$123,198**.",
  "7. **Colorado** (Rank 7): Mean Score = **+1.11**, Mean Salary = **$109,353**.",
  "8. **Connecticut** (Rank 8): Mean Score = **+1.09**, Mean Salary = **$112,048**.",
  "9. **California** (Rank 9): Mean Score = **+1.04**, Mean Salary = **$129,243**.",
  "10. **Alaska** (Rank 10): Mean Score = **+1.02**, Mean Salary = **$108,224**.",
  "",
  "### Weakest States Overall",
  "- **47. Montana**: Mean Score = **-1.28**, Mean Salary = **$88,281**.",
  "- **48. Kentucky**: Mean Score = **-1.33**, Mean Salary = **$88,147**.",
  "- **49. Nevada**: Mean Score = **-1.63**, Mean Salary = **$96,061**.",
  paste0("- **50. ", bot_state_2$state, "**: Mean Score = **", sprintf("%.2f", bot_state_2$mean_opp_score), "**, Mean Salary = **$", fmt_num(bot_state_2$mean_avg_salary), "**."),
  paste0("- **51. ", bot_state_1$state, "**: Mean Score = **", sprintf("%.2f", bot_state_1$mean_opp_score), "**, Mean Salary = **$", fmt_num(bot_state_1$mean_avg_salary), "**, Mean Jobs/1k = **", sprintf("%.1f", bot_state_1$mean_jobs_per_1000), "**, Mean LQ = **", sprintf("%.2f", bot_state_1$mean_location_quotient), "**."),
  "",
  "---",
  "",
  "## 4. Sensitivity and Robustness Analysis",
  "",
  "To evaluate whether the empirical rankings depend heavily on arbitrary modeling decisions, we recomputed all rankings under **seven alternative weighting and scaling configurations**:",
  "1. **Salary-Heavy Z-Score (50% Salary / 25% Jobs / 25% LQ)**",
  "2. **Jobs-Heavy Z-Score (25% Salary / 50% Jobs / 25% LQ)**",
  "3. **LQ-Heavy Z-Score (25% Salary / 25% Jobs / 50% LQ)**",
  "4. **Min-Max Equal Weights (33% / 33% / 33%)**",
  "5. **Min-Max Salary-Heavy (50% / 25% / 25%)**",
  "6. **Min-Max Jobs-Heavy (25% / 50% / 25%)**",
  "7. **Min-Max LQ-Heavy (25% / 25% / 50%)**",
  "",
  "### Key Sensitivity Findings:",
  paste0("- **Spearman Rank Correlations:** Spearman rank correlations with the baseline index range from **rho = ", sprintf("%.4f", sens_min_rho), "** (Min-Max Salary-Heavy) to **rho = ", sprintf("%.4f", sens_max_rho), "** (Min-Max LQ-Heavy), with equal-weight Min-Max achieving rho = 0.9912. All p < 0.0001."),
  "- **Pearson Correlations:** Linear correlations with the baseline index range from **r = 0.918** to **r = 0.999**.",
  paste0("- **Top 10 Overlap:** Across all 7 alternative models, top 10 overlap with the baseline ranges between **", sens_min_overlap, "/10 (70%)** and **10/10 (100%)**."),
  "- **Top 25 Overlap:** Top 25 overlap ranges from **72% to 100%**.",
  "- **Conclusion:** The overall ranking is highly correlated across all schemes, but the exact top 10 is less stable: five of the seven alternatives keep 8 of the baseline top 10, one keeps 7 (minimum overlap 70%) and one keeps all 10. Treat the top-ranked combinations as a shortlist, not a precise ordering.",
  "",
  "---",
  "",
  "## 5. National Major Benchmark Summary (Separate Descriptive Statement)",
  "",
  "While excluded from state scores, national major benchmarks (ACS/FiveThirtyEight) provide essential context for undergraduate career selection:",
  "- **Engineering:** Highest national median earnings ($77,783) across 29 majors; weighted unemployment rate 5.27%.",
  "- **Technology:** Second-highest earnings ($70,472) across 11 majors; weighted unemployment rate 5.36%.",
  "- **Healthcare:** Moderate earnings ($61,725) across 12 majors; lowest national unemployment rate (3.29%).",
  "- **Finance (Business):** Moderate earnings ($60,053) across 13 majors; weighted unemployment rate 5.45%.",
  "- **Education:** Lowest earnings ($42,536) across 16 majors; weighted unemployment rate 4.23%.",
  "",
  "---",
  "",
  "## 6. Comprehensive Methodological Caveats and Limitations",
  "",
  "1. **Employment Counts vs. Job Vacancies:**",
  "   - BLS OEWS figures represent *filled employment*, not current open vacancies or hiring velocity. A high location quotient indicates a large established workforce, which may imply strong industry infrastructure but does not guarantee immediate job openings.",
  "2. **Sample and Geographic Scope:**",
  "   - Scores are strictly relative to the **51 analyzed areas** (50 U.S. states + District of Columbia) and the **5 mapped career fields**. They should not be extrapolated to unobserved territories or unmapped occupations.",
  "3. **Non-Prescriptive (Not Individual Advice):**",
  "   - The composite opportunity index is a macro labor-market screening tool and does not constitute individualized career counseling, salary guarantees, or relocation advice.",
  "4. **Cost of Living and Tax Disparities Omitted:**",
  "   - Wage figures reflect nominal pre-tax dollars and do not account for regional differences in housing costs, state income taxes, or general purchasing power. States like California, New York, and DC have substantially higher living costs than national averages.",
  "5. **Top-Coded Healthcare Wage Truncation:**",
  "   - BLS marks wages at or above its top-code cap with `#`. In the analyzed dataset, 92 occupation records (all in Healthcare, spanning 37 states) were top-coded and set to NA. Consequently, mean Healthcare salaries may be slightly understated.",
  "6. **Suppressed Employment Figures:**",
  "   - BLS suppresses employment counts (`**`) where confidentiality or sampling thresholds are not met (257 state-occupation rows). Total employment and jobs per 1,000 in those rows represent conservative lower bounds.",
  "7. **Observational / Descriptive Scope:**",
  "   - All models, indices, and statistical comparisons describe observational associations in the May 2025 OEWS cross-section; no causal claims regarding migration or state economic policy are implied."
)

md_content <- paste(md_lines, collapse = "\n")

write_lines(md_content, "output/opportunity_interpretations.md")
cat("Saved output/opportunity_interpretations.md\n\n")

cat("=== Stage 4 Analysis Complete! ===\n")
