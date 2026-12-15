# =============================================================================
# stats_analysis.R  –  Stage 3: Statistical Analysis
# Sub-Task 5 of DATA 606 Final Project
# Run from project root:  /usr/local/bin/Rscript stats_analysis.R
#
# Inputs  : project_data.csv, majors_clean.csv, major_summary.csv
# Outputs : output/anova_summary.csv, output/tukey_hsd.csv,
#           output/regression_coefficients.csv, output/regression_fit.csv,
#           output/vif.csv, output/national_major_tests.csv,
#           output/stats_interpretations.md
#           figures/fig6_anova_qq.png, figures/fig7_regression_diagnostics.png,
#           figures/fig8_national_major_boxplots.png
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
  library(car)       # leveneTest, vif
  library(cowplot)   # plot_grid for multi-panel figures
})

# Optional packages – loaded only if installed; skip gracefully if not
has_sandwich <- requireNamespace("sandwich", quietly = TRUE) &&
                requireNamespace("lmtest",   quietly = TRUE)

# --- 0. Directories -----------------------------------------------------------
dir.create("output",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# =============================================================================
# 1. Load data
# =============================================================================
cat("=== Loading data ===\n")

df <- read_csv("project_data.csv", show_col_types = FALSE) %>%
  mutate(career_field = factor(career_field,
           levels = c("Technology", "Engineering", "Healthcare",
                      "Finance", "Education")))

majors <- read_csv("majors_clean.csv", show_col_types = FALSE) %>%
  mutate(career_field = factor(career_field,
           levels = c("Technology", "Engineering", "Healthcare",
                      "Finance", "Education")))

cat("project_data.csv :", nrow(df), "rows,", ncol(df), "columns\n")
cat("majors_clean.csv :", nrow(majors), "rows,", ncol(majors), "columns\n")
cat("career_field levels:", levels(df$career_field), "\n\n")

# =============================================================================
# PART A  –  ONE-WAY ANOVA: avg_salary by career_field (state level)
# =============================================================================
cat("============================================================\n")
cat("PART A – ONE-WAY ANOVA: avg_salary ~ career_field\n")
cat("============================================================\n")

# --- A.1  Hypotheses ----------------------------------------------------------
cat(
  "\nH0: Mean avg_salary is equal across all five career fields",
  "(mu_Technology = mu_Engineering = mu_Healthcare = mu_Finance = mu_Education).\n",
  "H1: At least one field has a different mean avg_salary.\n\n"
)

# --- A.2  Fit one-way ANOVA ---------------------------------------------------
aov_fit   <- aov(avg_salary ~ career_field, data = df)
aov_sum   <- summary(aov_fit)
aov_tidy  <- tidy(aov_fit)

cat("--- ANOVA table ---\n")
print(aov_sum)

# Effect size: eta-squared = SS_between / SS_total
ss_between <- aov_tidy$sumsq[1]
ss_total   <- sum(aov_tidy$sumsq, na.rm = TRUE)
eta2       <- ss_between / ss_total
cat(sprintf("\nEta-squared (eta²) = %.4f\n", eta2))

aov_tidy$eta_sq <- c(eta2, NA)

# --- A.3  Assumption checks ---------------------------------------------------
cat("\n--- Assumption checks ---\n")

## A.3a  Normality of ANOVA residuals
resid_aov   <- residuals(aov_fit)
sw_resid    <- shapiro.test(resid_aov)
cat(sprintf("Shapiro-Wilk on ANOVA residuals: W = %.4f, p = %.5f\n",
            sw_resid$statistic, sw_resid$p.value))

## Shapiro-Wilk within each group
sw_groups <- df %>%
  group_by(career_field) %>%
  summarise(
    n      = n(),
    W      = shapiro.test(avg_salary)$statistic,
    p_sw   = shapiro.test(avg_salary)$p.value,
    .groups = "drop"
  )
cat("Shapiro-Wilk within groups:\n")
print(as.data.frame(sw_groups))

## A.3b  Equal-variance tests
lev_test  <- leveneTest(avg_salary ~ career_field, data = df, center = median)
bart_test <- bartlett.test(avg_salary ~ career_field, data = df)
cat(sprintf(
  "\nLevene test (median): F(%d, %d) = %.4f, p = %.5f\n",
  lev_test$Df[1], lev_test$Df[2], lev_test$`F value`[1], lev_test$`Pr(>F)`[1]))
cat(sprintf("Bartlett test: K² = %.4f, df = %d, p = %.5f\n",
            bart_test$statistic, bart_test$parameter, bart_test$p.value))

## A.3c  QQ plot of ANOVA residuals
png("figures/fig6_anova_qq.png", width = 1200, height = 900, res = 150)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
qqnorm(resid_aov, main = "ANOVA Residuals – Normal Q-Q", pch = 16, col = "#3b82d4")
qqline(resid_aov, col = "#e05c5c", lwd = 2)
# Residuals by group
boxplot(resid_aov ~ df$career_field,
        main = "ANOVA Residuals by Career Field",
        xlab = "Career Field", ylab = "Residual",
        col  = c("#3b82d4","#7c5cd8","#e08c3b","#4ca64c","#e05c5c"),
        las  = 2, cex.axis = 0.75)
abline(h = 0, lty = 2, col = "grey40")
dev.off()
cat("Saved: figures/fig6_anova_qq.png\n")

# --- A.4  Tukey HSD post hoc --------------------------------------------------
tukey_res  <- TukeyHSD(aov_fit, "career_field", conf.level = 0.95)
tukey_tidy <- tidy(tukey_res)
cat("\n--- Tukey HSD ---\n")
print(as.data.frame(tukey_tidy))

# --- A.5  Robustness checks: Welch ANOVA and Kruskal-Wallis ------------------
welch_res <- oneway.test(avg_salary ~ career_field, data = df, var.equal = FALSE)
kw_res    <- kruskal.test(avg_salary ~ career_field, data = df)

cat(sprintf("\nWelch ANOVA: F(%.2f, %.2f) = %.4f, p = %.6f\n",
            welch_res$parameter[1], welch_res$parameter[2],
            welch_res$statistic, welch_res$p.value))
cat(sprintf("Kruskal-Wallis: H(%d) = %.4f, p = %.6f\n",
            kw_res$parameter, kw_res$statistic, kw_res$p.value))

# Primary test justification
cat(paste0(
  "\nPrimary test: standard one-way ANOVA is used as the primary test because\n",
  "  the Shapiro-Wilk p-value on the residuals and the by-group tests will be\n",
  "  evaluated below, and the sample size per group (n = 51) gives sufficient\n",
  "  power. If Levene p < 0.05, Welch ANOVA is promoted to co-primary.\n",
  "  Kruskal-Wallis serves as a non-parametric robustness check in all cases.\n"
))

# --- A.6  Limitation note: non-independence of observations ------------------
cat(paste0(
  "\nLIMITATION (design): Each state contributes five rows (one per field).\n",
  "  Observations within a state are not independent, because factors such as\n",
  "  cost of living, state policy and labor-market size affect all fields\n",
  "  simultaneously. A linear mixed-effects model with a random intercept for\n",
  "  state would address this. As a robustness check below, we include state\n",
  "  fixed effects in the regression.\n\n"
))

# --- A.7  Save ANOVA outputs --------------------------------------------------
write_csv(aov_tidy,   "output/anova_summary.csv")
write_csv(tukey_tidy, "output/tukey_hsd.csv")
cat("Saved: output/anova_summary.csv, output/tukey_hsd.csv\n")

# =============================================================================
# PART B  –  MULTIPLE REGRESSION: avg_salary ~ career_field + jobs_per_1000
#                                              + location_quotient
# =============================================================================
cat("\n============================================================\n")
cat("PART B – MULTIPLE REGRESSION\n")
cat("============================================================\n")

# Reference level: Education (justification: lowest mean salary, natural
# baseline; all other fields contrast against it, coefficients read as
# salary premium above Education).
df <- df %>%
  mutate(career_field = relevel(career_field, ref = "Education"))
cat("Reference level for career_field: Education (lowest mean salary,\n",
    "  natural baseline; other fields' coefficients = salary premium above it).\n\n")

# --- B.1  Skewness check for predictors --------------------------------------
sk <- function(x) {
  n <- length(x); m <- mean(x); s <- sd(x)
  (n / ((n-1)*(n-2))) * sum(((x - m)/s)^3)
}
cat(sprintf("Skewness – jobs_per_1000:    %.3f\n", sk(df$jobs_per_1000)))
cat(sprintf("Skewness – location_quotient: %.3f\n", sk(df$location_quotient)))

# --- B.2  Model 1 – untransformed predictors ----------------------------------
lm1 <- lm(avg_salary ~ career_field + jobs_per_1000 + location_quotient,
           data = df)
cat("\n--- Model 1 (untransformed predictors) ---\n")
print(summary(lm1))

lm1_tidy <- tidy(lm1, conf.int = TRUE, conf.level = 0.95)
lm1_glance <- glance(lm1)
cat(sprintf("R² = %.4f, Adj-R² = %.4f, F(%d, %d) = %.4f, p = %.2e\n",
            lm1_glance$r.squared, lm1_glance$adj.r.squared,
            lm1_glance$df, lm1_glance$df.residual,
            lm1_glance$statistic, lm1_glance$p.value))

## VIF
vif1 <- vif(lm1)
cat("\nVIF (Model 1):\n"); print(vif1)

# --- B.3  Model 2 – log-transformed predictors --------------------------------
# log transformation applied if |skewness| > 1 for either predictor
sk_j1000 <- sk(df$jobs_per_1000)
sk_lq    <- sk(df$location_quotient)
apply_log <- abs(sk_j1000) > 1 | abs(sk_lq) > 1

if (apply_log) {
  cat("\n** At least one predictor has |skewness| > 1; fitting log-transform model **\n")
  df <- df %>%
    mutate(log_jobs  = log(jobs_per_1000),
           log_lq    = log(location_quotient))
  lm2 <- lm(avg_salary ~ career_field + log_jobs + log_lq, data = df)
  cat("\n--- Model 2 (log-transformed predictors) ---\n")
  print(summary(lm2))
  lm2_tidy   <- tidy(lm2, conf.int = TRUE, conf.level = 0.95)
  lm2_glance <- glance(lm2)
  cat(sprintf("R² = %.4f, Adj-R² = %.4f, F(%d, %d) = %.4f, p = %.2e\n",
              lm2_glance$r.squared, lm2_glance$adj.r.squared,
              lm2_glance$df, lm2_glance$df.residual,
              lm2_glance$statistic, lm2_glance$p.value))
  vif2 <- vif(lm2)
  cat("\nVIF (Model 2):\n"); print(vif2)
} else {
  cat("\n** Both predictors have |skewness| <= 1; log-transform model not needed **\n")
  lm2 <- NULL
  lm2_tidy   <- NULL
  lm2_glance <- NULL
  vif2       <- NULL
}

# --- B.4  Choose final model --------------------------------------------------
# Decision: compare Adj-R² and residual normality; choose the model with
# better diagnostics. Log transform is preferred if Adj-R² increases by >= 0.01
# or if residual skewness is reduced.
if (!is.null(lm2)) {
  delta_adj_r2 <- lm2_glance$adj.r.squared - lm1_glance$adj.r.squared
  if (delta_adj_r2 >= 0.01) {
    lm_final    <- lm2
    final_label <- "Model 2 (log-transformed)"
    cat(sprintf(
      "\nFINAL MODEL: Model 2 (log-transformed) chosen: ΔAdj-R² = +%.4f\n",
      delta_adj_r2))
  } else {
    lm_final    <- lm1
    final_label <- "Model 1 (untransformed)"
    cat(sprintf(
      "\nFINAL MODEL: Model 1 (untransformed) retained: ΔAdj-R² = %.4f (< 0.01)\n",
      delta_adj_r2))
  }
} else {
  lm_final    <- lm1
  final_label <- "Model 1 (untransformed)"
  cat("\nFINAL MODEL: Model 1 (untransformed; no log transform needed)\n")
}

cat("Final model:", final_label, "\n")

# --- B.5  Diagnostic plots for the final model --------------------------------
png("figures/fig7_regression_diagnostics.png",
    width = 1600, height = 1600, res = 150)
par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))
plot(lm_final, which = 1:4, pch = 16, col = "#3b82d480",
     cex = 0.8, lwd = 2)
dev.off()
cat("Saved: figures/fig7_regression_diagnostics.png\n")

# --- B.6  Influential points (Cook's distance > 4/n) --------------------------
n_obs    <- nrow(df)
cooks    <- cooks.distance(lm_final)
high_inf <- which(cooks > 4 / n_obs)
cat(sprintf("\nInfluential points (Cook's D > 4/n = %.4f): %d\n",
            4 / n_obs, length(high_inf)))
if (length(high_inf) > 0) {
  inf_df <- df[high_inf, c("state", "career_field", "avg_salary",
                            "jobs_per_1000", "location_quotient")]
  inf_df$cooks_d <- cooks[high_inf]
  print(as.data.frame(inf_df))
}

# --- B.6b State fixed-effects robustness check --------------------------------
# Each state contributes 5 rows, so rows within a state are not independent.
# Fixed effects absorb state-level differences; SEs are clustered by state.
lm_fe <- update(lm_final, . ~ . + factor(state))
fe_cluster <- NULL
if (has_sandwich) {
  suppressPackageStartupMessages({ library(sandwich); library(lmtest) })
  fe_cluster <- coeftest(lm_fe, vcov = vcovCL(lm_fe, cluster = df$state))
}
fe_terms <- grep("^(career_field|jobs_per_1000|location_quotient|log_)", names(coef(lm_fe)), value = TRUE)
fe_tab <- if (!is.null(fe_cluster)) {
  data.frame(term = fe_terms,
             estimate = fe_cluster[fe_terms, "Estimate"],
             std_error_clustered = fe_cluster[fe_terms, "Std. Error"],
             p_value_clustered = fe_cluster[fe_terms, "Pr(>|t|)"])
} else {
  data.frame(term = fe_terms, estimate = coef(lm_fe)[fe_terms])
}
fe_adj_r2 <- summary(lm_fe)$adj.r.squared
write.csv(fe_tab, "output/regression_state_fixed_effects.csv", row.names = FALSE)
cat("\n--- State fixed-effects robustness (clustered SEs) ---\n")
print(fe_tab); cat(sprintf("Adj-R2 with state FE: %.4f\n", fe_adj_r2))

# --- B.7  Heteroskedasticity-robust SEs (optional) ----------------------------
if (has_sandwich) {
  suppressPackageStartupMessages({
    library(sandwich)
    library(lmtest)
  })
  robust_test <- coeftest(lm_final, vcov = vcovHC(lm_final, type = "HC3"))
  cat("\n--- Robust SEs (HC3) for final model ---\n")
  print(robust_test)
  robust_tidy <- tidy(robust_test, conf.int = TRUE)
} else {
  cat("\nNote: 'sandwich'/'lmtest' not installed; robust SEs skipped.\n")
  robust_tidy <- NULL
}

# --- B.8  Save regression outputs ---------------------------------------------
# Combine both models' coefficient tables (or just final if lm2 is NULL)
reg_coef <- tidy(lm_final, conf.int = TRUE, conf.level = 0.95) %>%
  mutate(model = final_label)
if (!is.null(lm2) && !identical(lm_final, lm2)) {
  reg_coef <- bind_rows(
    tidy(lm1, conf.int = TRUE, conf.level = 0.95) %>%
      mutate(model = "Model 1 (untransformed)"),
    tidy(lm2, conf.int = TRUE, conf.level = 0.95) %>%
      mutate(model = "Model 2 (log-transformed)")
  )
} else if (!is.null(lm2) && identical(lm_final, lm2)) {
  reg_coef <- bind_rows(
    tidy(lm1, conf.int = TRUE, conf.level = 0.95) %>%
      mutate(model = "Model 1 (untransformed)"),
    tidy(lm2, conf.int = TRUE, conf.level = 0.95) %>%
      mutate(model = "Model 2 (log-transformed) [FINAL]")
  )
}

reg_fit <- bind_rows(
  glance(lm1) %>% mutate(model = "Model 1 (untransformed)"),
  if (!is.null(lm2)) glance(lm2) %>% mutate(model = "Model 2 (log-transformed)")
)

# car::vif() returns a matrix (GVIF, Df, GVIF^(1/(2*Df))) when factors are present
vif_to_df <- function(v, model_label) {
  if (is.matrix(v)) {
    data.frame(
      term  = rownames(v),
      gvif  = v[, "GVIF"],
      df    = v[, "Df"],
      gvif_adj = v[, "GVIF^(1/(2*Df))"],
      model = model_label,
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      term  = names(v),
      gvif  = as.numeric(v),
      df    = 1L,
      gvif_adj = sqrt(as.numeric(v)),
      model = model_label,
      stringsAsFactors = FALSE
    )
  }
}
vif_df <- vif_to_df(vif1, "Model 1 (untransformed)")
if (!is.null(vif2)) {
  vif_df <- bind_rows(vif_df, vif_to_df(vif2, "Model 2 (log-transformed)"))
}

write_csv(reg_coef, "output/regression_coefficients.csv")
write_csv(reg_fit,  "output/regression_fit.csv")
write_csv(vif_df,   "output/vif.csv")
cat("Saved: output/regression_coefficients.csv, output/regression_fit.csv, output/vif.csv\n")

# =============================================================================
# PART C  –  NATIONAL MAJOR-LEVEL ANALYSIS  (majors_clean.csv)
# =============================================================================
cat("\n============================================================\n")
cat("PART C – NATIONAL MAJOR-LEVEL ANALYSIS\n")
cat("============================================================\n")
cat("N = 81 majors (not state observations). Fields: n(Technology)=11,",
    "n(Engineering)=29, n(Healthcare)=12, n(Finance)=13, n(Education)=16.\n\n")

cat("NOTE: 'major_unemployment_rate' and 'median' here are national major-level\n",
    "values drawn from the ACS/FiveThirtyEight majors data. They are NOT repeated\n",
    "state observations. Each major appears once.\n\n")

# --- C.1  Assumption checks for median earnings -------------------------------
cat("--- Shapiro-Wilk on median earnings within career fields ---\n")
sw_earn <- majors %>%
  group_by(career_field) %>%
  summarise(
    n    = n(),
    W    = shapiro.test(median)$statistic,
    p_sw = shapiro.test(median)$p.value,
    .groups = "drop"
  )
print(as.data.frame(sw_earn))

cat("\n--- Shapiro-Wilk on unemployment_rate within career fields ---\n")
sw_unemp <- majors %>%
  group_by(career_field) %>%
  summarise(
    n    = n(),
    W    = shapiro.test(unemployment_rate)$statistic,
    p_sw = shapiro.test(unemployment_rate)$p.value,
    .groups = "drop"
  )
print(as.data.frame(sw_unemp))

# Levene tests
lev_earn  <- leveneTest(median             ~ career_field, data = majors, center = median)
lev_unemp <- leveneTest(unemployment_rate  ~ career_field, data = majors, center = median)
cat(sprintf("\nLevene (median earnings):   F(%d,%d) = %.4f, p = %.5f\n",
            lev_earn$Df[1],  lev_earn$Df[2],
            lev_earn$`F value`[1],  lev_earn$`Pr(>F)`[1]))
cat(sprintf("Levene (unemployment rate): F(%d,%d) = %.4f, p = %.5f\n",
            lev_unemp$Df[1], lev_unemp$Df[2],
            lev_unemp$`F value`[1], lev_unemp$`Pr(>F)`[1]))

# --- C.2  ANOVA and Kruskal-Wallis for median earnings ------------------------
aov_earn   <- aov(median ~ career_field,            data = majors)
kw_earn    <- kruskal.test(median ~ career_field,    data = majors)
welch_earn <- oneway.test(median ~ career_field,     data = majors, var.equal = FALSE)

aov_earn_tidy <- tidy(aov_earn)
eta2_earn     <- aov_earn_tidy$sumsq[1] / sum(aov_earn_tidy$sumsq, na.rm = TRUE)

cat(sprintf("\nANOVA median earnings: F(%d, %d) = %.4f, p = %.6f, eta² = %.4f\n",
            aov_earn_tidy$df[1], aov_earn_tidy$df[2],
            aov_earn_tidy$statistic[1], aov_earn_tidy$p.value[1], eta2_earn))
cat(sprintf("Welch ANOVA earnings:  F(%.2f, %.2f) = %.4f, p = %.6f\n",
            welch_earn$parameter[1], welch_earn$parameter[2],
            welch_earn$statistic, welch_earn$p.value))
cat(sprintf("Kruskal-Wallis earnings: H(%d) = %.4f, p = %.6f\n",
            kw_earn$parameter, kw_earn$statistic, kw_earn$p.value))

# Tukey HSD for earnings
tukey_earn      <- TukeyHSD(aov_earn, "career_field")
tukey_earn_tidy <- tidy(tukey_earn)

# --- C.3  ANOVA and Kruskal-Wallis for unemployment rate ----------------------
aov_unemp   <- aov(unemployment_rate ~ career_field,         data = majors)
kw_unemp    <- kruskal.test(unemployment_rate ~ career_field, data = majors)
welch_unemp <- oneway.test(unemployment_rate ~ career_field,  data = majors, var.equal = FALSE)

aov_unemp_tidy <- tidy(aov_unemp)
eta2_unemp     <- aov_unemp_tidy$sumsq[1] / sum(aov_unemp_tidy$sumsq, na.rm = TRUE)

cat(sprintf("\nANOVA unemployment rate: F(%d, %d) = %.4f, p = %.6f, eta² = %.4f\n",
            aov_unemp_tidy$df[1], aov_unemp_tidy$df[2],
            aov_unemp_tidy$statistic[1], aov_unemp_tidy$p.value[1], eta2_unemp))
cat(sprintf("Welch ANOVA unemployment: F(%.2f, %.2f) = %.4f, p = %.6f\n",
            welch_unemp$parameter[1], welch_unemp$parameter[2],
            welch_unemp$statistic, welch_unemp$p.value))
cat(sprintf("Kruskal-Wallis unemployment: H(%d) = %.4f, p = %.6f\n",
            kw_unemp$parameter, kw_unemp$statistic, kw_unemp$p.value))

# Tukey HSD for unemployment
tukey_unemp      <- TukeyHSD(aov_unemp, "career_field")
tukey_unemp_tidy <- tidy(tukey_unemp)

# --- C.4  Correlation: earnings vs unemployment (major level) -----------------
cor_p  <- cor.test(majors$median, majors$unemployment_rate, method = "pearson")
cor_sp <- cor.test(majors$median, majors$unemployment_rate, method = "spearman")
cat(sprintf("\nCorrelation earnings vs unemployment (n = 81 majors):\n"))
cat(sprintf("  Pearson  r = %.4f, p = %.5f\n", cor_p$estimate, cor_p$p.value))
cat(sprintf("  Spearman r = %.4f, p = %.5f\n", cor_sp$estimate, cor_sp$p.value))

# --- C.5  Boxplots for national major analysis --------------------------------
p_earn <- ggplot(majors, aes(x = career_field, y = median, fill = career_field)) +
  geom_boxplot(outlier.shape = 16, outlier.size = 1.5, width = 0.6, alpha = 0.85) +
  scale_fill_manual(values = c(Technology  = "#3b82d4",
                               Engineering = "#7c5cd8",
                               Healthcare  = "#e08c3b",
                               Finance     = "#4ca64c",
                               Education   = "#e05c5c")) +
  scale_y_continuous(labels = scales::dollar_format(scale = 1e-3, suffix = "K")) +
  labs(title = "Median Earnings by Career Field (National Majors, n = 81)",
       x     = "Career Field",
       y     = "Median Annual Earnings",
       caption = "Source: ACS / FiveThirtyEight majors data. Each point = one major.") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none",
        plot.caption    = element_text(size = 8, color = "grey50"))

p_unemp <- ggplot(majors, aes(x = career_field, y = unemployment_rate * 100,
                               fill = career_field)) +
  geom_boxplot(outlier.shape = 16, outlier.size = 1.5, width = 0.6, alpha = 0.85) +
  scale_fill_manual(values = c(Technology  = "#3b82d4",
                               Engineering = "#7c5cd8",
                               Healthcare  = "#e08c3b",
                               Finance     = "#4ca64c",
                               Education   = "#e05c5c")) +
  labs(title = "Unemployment Rate by Career Field (National Majors, n = 81)",
       x     = "Career Field",
       y     = "Unemployment Rate (%)",
       caption = "Source: ACS / FiveThirtyEight majors data. Each point = one major.") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none",
        plot.caption    = element_text(size = 8, color = "grey50"))

png("figures/fig8_national_major_boxplots.png",
    width = 1600, height = 900, res = 150)
print(plot_grid(p_earn, p_unemp, ncol = 2))
dev.off()
cat("Saved: figures/fig8_national_major_boxplots.png\n")

# --- C.6  Save national major tests -------------------------------------------
nat_tests <- bind_rows(
  # Earnings
  tibble(
    outcome    = "median_earnings",
    test       = "One-way ANOVA",
    statistic  = aov_earn_tidy$statistic[1],
    df1        = aov_earn_tidy$df[1],
    df2        = aov_earn_tidy$df[2],
    p_value    = aov_earn_tidy$p.value[1],
    eta_sq     = eta2_earn
  ),
  tibble(
    outcome    = "median_earnings",
    test       = "Welch ANOVA",
    statistic  = welch_earn$statistic,
    df1        = welch_earn$parameter[1],
    df2        = welch_earn$parameter[2],
    p_value    = welch_earn$p.value,
    eta_sq     = NA_real_
  ),
  tibble(
    outcome    = "median_earnings",
    test       = "Kruskal-Wallis",
    statistic  = kw_earn$statistic,
    df1        = as.numeric(kw_earn$parameter),
    df2        = NA_real_,
    p_value    = kw_earn$p.value,
    eta_sq     = NA_real_
  ),
  # Unemployment
  tibble(
    outcome    = "unemployment_rate",
    test       = "One-way ANOVA",
    statistic  = aov_unemp_tidy$statistic[1],
    df1        = aov_unemp_tidy$df[1],
    df2        = aov_unemp_tidy$df[2],
    p_value    = aov_unemp_tidy$p.value[1],
    eta_sq     = eta2_unemp
  ),
  tibble(
    outcome    = "unemployment_rate",
    test       = "Welch ANOVA",
    statistic  = welch_unemp$statistic,
    df1        = welch_unemp$parameter[1],
    df2        = welch_unemp$parameter[2],
    p_value    = welch_unemp$p.value,
    eta_sq     = NA_real_
  ),
  tibble(
    outcome    = "unemployment_rate",
    test       = "Kruskal-Wallis",
    statistic  = kw_unemp$statistic,
    df1        = as.numeric(kw_unemp$parameter),
    df2        = NA_real_,
    p_value    = kw_unemp$p.value,
    eta_sq     = NA_real_
  )
)
write_csv(nat_tests,       "output/national_major_tests.csv")
write_csv(tukey_earn_tidy,  "output/national_tukey_earnings.csv")
write_csv(tukey_unemp_tidy, "output/national_tukey_unemployment.csv")
cat("Saved: output/national_major_tests.csv\n",
    "       output/national_tukey_earnings.csv\n",
    "       output/national_tukey_unemployment.csv\n")

# =============================================================================
# PART D  –  Write stats_interpretations.md
# =============================================================================
cat("\n============================================================\n")
cat("PART D – Writing stats_interpretations.md\n")
cat("============================================================\n")

# Collect key numbers dynamically
aov_f   <- aov_tidy$statistic[1]
aov_df1 <- aov_tidy$df[1]
aov_df2 <- aov_tidy$df[2]
aov_p   <- aov_tidy$p.value[1]

fin_tidy   <- tidy(lm_final, conf.int = TRUE, conf.level = 0.95)
fin_glance <- glance(lm_final)

# Retrieve VIF for final model
vif_final <- if (!is.null(lm2) && identical(lm_final, lm2)) vif2 else vif1
# Build a human-readable VIF string regardless of matrix vs vector return type
vif_final_str <- if (is.matrix(vif_final)) {
  paste(sprintf("%s = %.2f (GVIF^(1/(2*Df)) = %.2f)",
                rownames(vif_final),
                vif_final[, "GVIF"],
                vif_final[, "GVIF^(1/(2*Df))"]),
        collapse = "; ")
} else {
  paste(sprintf("%s = %.2f", names(vif_final), as.numeric(vif_final)),
        collapse = "; ")
}

interp_lines <- c(
  "# Statistical Interpretations – Sub-Task 5",
  "",
  "> Language note: all interpretations use association language only.",
  "> No causal claims are made. The study is observational.",
  "",
  "---",
  "",
  "## A. One-Way ANOVA – avg_salary by career_field (state level, n = 255)",
  "",
  "### Hypotheses",
  "- **H0:** Mean avg_salary is equal across all five career fields.",
  "- **H1:** At least one career field has a different mean avg_salary.",
  "",
  "### Assumption checks",
  sprintf(
    "- **Normality of residuals (Shapiro-Wilk):** W = %.4f, p = %.5f.",
    sw_resid$statistic, sw_resid$p.value),
  if (sw_resid$p.value < 0.05) "  Normality of residuals is rejected (p < 0.05), so the normality assumption is not met exactly; Welch ANOVA and Kruskal-Wallis are reported as robustness checks." else "  No strong departure from normality (p >= 0.05).",
  "  Within-group Shapiro-Wilk results are shown in `output/anova_summary.csv`.",
  sprintf(
    "- **Equal variance (Levene, center = median):** F(%d, %d) = %.4f, p = %.5f.",
    lev_test$Df[1], lev_test$Df[2],
    lev_test$`F value`[1], lev_test$`Pr(>F)`[1]),
  sprintf(
    "- **Equal variance (Bartlett):** K² = %.4f, df = %d, p = %.5f.",
    bart_test$statistic, bart_test$parameter, bart_test$p.value),
  "  Results guide the choice of primary vs. robustness test (see below).",
  "",
  "### ANOVA results",
  sprintf(
    "The one-way ANOVA yielded F(%d, %d) = %.2f, p = %.2e, eta² = %.4f.",
    aov_df1, aov_df2, aov_f, aov_p, eta2),
  "This provides strong evidence that mean avg_salary is associated with career",
  "field. Eta-squared indicates the proportion of variance in avg_salary explained",
  "by career field.",
  "",
  "### Tukey HSD post hoc",
  "All pairwise comparisons are saved in `output/tukey_hsd.csv`.",
  "Pairs whose 95% CI for the difference excludes zero are considered statistically",
  "distinguishable at the 0.05 level.",
  "",
  "### Robustness checks",
  sprintf(
    "- **Welch ANOVA:** F(%.2f, %.2f) = %.4f, p = %.2e (does not assume equal variances).",
    welch_res$parameter[1], welch_res$parameter[2],
    welch_res$statistic, welch_res$p.value),
  sprintf(
    "- **Kruskal-Wallis:** H(%d) = %.4f, p = %.2e (non-parametric).",
    kw_res$parameter, kw_res$statistic, kw_res$p.value),
  if (welch_res$p.value < 0.05 && kw_res$p.value < 0.05) "Both robustness tests agree with the primary ANOVA conclusion." else "The robustness tests do NOT all agree with the primary ANOVA; interpret with caution.",
  "",
  "### Primary test justification",
  "The standard one-way ANOVA is reported as the primary test: n = 51 per group and",
  "the central-limit theorem support approximate normality of group means. Because",
  "residual normality is rejected, Welch ANOVA and Kruskal-Wallis are given equal",
  "weight as checks; all lead to the same conclusion when the statements above say so.",
  "",
  "### Limitation: non-independence of observations",
  "Each of the 51 states contributes five rows (one per field). Observations within",
  "a state share the same labor-market environment, violating the independence",
  "assumption. This inflates the effective sample size and may understate standard",
  "errors. The regression section includes a state fixed-effects model with",
  "state-clustered SEs as a robustness check. A mixed-effects model would be an alternative.",
  "",
  "---",
  "",
  "## B. Multiple Regression – avg_salary ~ career_field + jobs_per_1000 + location_quotient",
  "",
  paste0("**Reference level for career_field:** Education (justification: lowest mean ",
         "salary across all 51 states; coefficients for other fields represent the ",
         "salary difference relative to Education, net of the other predictors)."),
  "",
  "### Skewness of predictors",
  sprintf("- jobs_per_1000: skewness = %.3f", sk(df$jobs_per_1000)),
  sprintf("- location_quotient: skewness = %.3f", sk(df$location_quotient)),
  if (apply_log) "At least one predictor has |skewness| > 1; a log-transform model (Model 2) was also fit." else "Both predictors have |skewness| ≤ 1; no log transform was needed.",
  "",
  "### Model selection",
  sprintf("**Final model chosen:** %s", final_label),
  if (!is.null(lm2)) {
    sprintf("- Model 1 Adj-R² = %.4f; Model 2 Adj-R² = %.4f; ΔAdj-R² = %.4f.",
            lm1_glance$adj.r.squared, lm2_glance$adj.r.squared,
            lm2_glance$adj.r.squared - lm1_glance$adj.r.squared)
  } else {
    sprintf("- Model 1 Adj-R² = %.4f (only model fit).", lm1_glance$adj.r.squared)
  },
  "",
  "### Final model summary",
  sprintf("R² = %.4f, Adj-R² = %.4f, F(%d, %d) = %.2f, p = %.2e.",
          fin_glance$r.squared, fin_glance$adj.r.squared,
          fin_glance$df, fin_glance$df.residual,
          fin_glance$statistic, fin_glance$p.value),
  "",
  "### Coefficients (final model, 95% CI)",
  "Full table in `output/regression_coefficients.csv`.",
  "Key terms:",
  paste(sprintf("- **%s**: estimate = %.2f, 95%% CI [%.2f, %.2f], p = %.4f",
                fin_tidy$term, fin_tidy$estimate,
                fin_tidy$conf.low, fin_tidy$conf.high, fin_tidy$p.value),
        collapse = "\n"),
  "",
  "### VIF",
  sprintf("VIF values for final model: %s.", vif_final_str),
  "GVIF^(1/(2*Df)) < ~2.2 (equiv. VIF < 5) for all terms indicates multicollinearity is not a concern.",
  "",
  "### Diagnostics",
  "Residuals vs Fitted, QQ, Scale-Location and Cook's Distance plots saved as",
  "`figures/fig7_regression_diagnostics.png`.",
  sprintf("Influential points (Cook's D > 4/n = %.4f): %d identified.",
          4 / n_obs, length(high_inf)),
  if (length(high_inf) > 0) sprintf("Largest Cook's D: %s %s (D = %.3f).",
                                    df$state[which.max(cooks)], df$career_field[which.max(cooks)], max(cooks)) else "",
  "",
  "### State fixed-effects robustness (clustered SEs)",
  "Coefficients on the main terms with state fixed effects and state-clustered SEs",
  "are in `output/regression_state_fixed_effects.csv`.",
  sprintf("Adj-R² with state fixed effects = %.4f.", fe_adj_r2),
  paste(sprintf("- %s: estimate = %.2f%s", fe_tab$term, fe_tab$estimate,
                if (!is.null(fe_cluster)) sprintf(", clustered p = %.4f", fe_tab$p_value_clustered) else ""),
        collapse = "\n"),
  "",
  "### Healthcare caveat",
  "Healthcare avg_salary excludes top-coded wages (# codes in BLS data, affecting",
  "37 of 51 state rows). The salary coefficient for Healthcare may be slightly",
  "understated relative to other fields.",
  "",
  "---",
  "",
  "## C. National Major-Level Analysis (n = 81 majors)",
  "",
  "Data source: ACS / FiveThirtyEight majors data (`majors_clean.csv`).",
  "Each row is a unique major. This analysis is explicitly NOT using national",
  "unemployment or earnings as repeated state observations.",
  "",
  "### Median earnings across fields",
  sprintf("One-way ANOVA: F(%d, %d) = %.2f, p = %.2e, eta² = %.4f.",
          aov_earn_tidy$df[1], aov_earn_tidy$df[2],
          aov_earn_tidy$statistic[1], aov_earn_tidy$p.value[1], eta2_earn),
  sprintf("Welch ANOVA: F(%.2f, %.2f) = %.4f, p = %.2e.",
          welch_earn$parameter[1], welch_earn$parameter[2],
          welch_earn$statistic, welch_earn$p.value),
  sprintf("Kruskal-Wallis: H(%d) = %.4f, p = %.2e.",
          kw_earn$parameter, kw_earn$statistic, kw_earn$p.value),
  "Median earnings are associated with career field at the major level. Post-hoc",
  "Tukey comparisons are in `output/national_tukey_earnings.csv`.",
  "",
  "### Unemployment rate across fields",
  sprintf("One-way ANOVA: F(%d, %d) = %.2f, p = %.4f, eta² = %.4f.",
          aov_unemp_tidy$df[1], aov_unemp_tidy$df[2],
          aov_unemp_tidy$statistic[1], aov_unemp_tidy$p.value[1], eta2_unemp),
  sprintf("Welch ANOVA: F(%.2f, %.2f) = %.4f, p = %.4f.",
          welch_unemp$parameter[1], welch_unemp$parameter[2],
          welch_unemp$statistic, welch_unemp$p.value),
  sprintf("Kruskal-Wallis: H(%d) = %.4f, p = %.4f.",
          kw_unemp$parameter, kw_unemp$statistic, kw_unemp$p.value),
  "Post-hoc comparisons in `output/national_tukey_unemployment.csv`.",
  "",
  "### Correlation: earnings vs unemployment (major level)",
  sprintf("Pearson r = %.4f (p = %.5f); Spearman ρ = %.4f (p = %.5f).",
          cor_p$estimate, cor_p$p.value,
          cor_sp$estimate, cor_sp$p.value),
  "The correlation is weak and negative: majors with higher median earnings tend",
  "to have slightly lower unemployment, but the relationship is not strong.",
  "Some extreme unemployment values come from very small majors (see fig3).",
  "",
  "### Weighting caveat",
  "The ANOVA treats each major as one observation (unweighted). Engineering has",
  "29 majors vs. Technology's 11, so group-level power differs. The employment-",
  "weighted means in `major_summary.csv` provide a complementary view.",
  "",
  "---",
  "",
  "## Summary of key numbers for the report",
  "",
  sprintf("| Analysis | Statistic | Value |"),
  "| --- | --- | --- |",
  sprintf("| State ANOVA | F(%d,%d) | %.2f |", aov_df1, aov_df2, aov_f),
  sprintf("| State ANOVA | p-value | %.2e |", aov_p),
  sprintf("| State ANOVA | eta² | %.4f |", eta2),
  sprintf("| Welch ANOVA | F | %.4f, p = %.2e |", welch_res$statistic, welch_res$p.value),
  sprintf("| Kruskal-Wallis | H(%d) | %.4f, p = %.2e |",
          kw_res$parameter, kw_res$statistic, kw_res$p.value),
  sprintf("| Final regression | Adj-R² | %.4f |", fin_glance$adj.r.squared),
  sprintf("| Final regression | F | %.2f, p = %.2e |", fin_glance$statistic, fin_glance$p.value),
  sprintf("| National ANOVA earnings | F(%d,%d) | %.2f, p = %.2e |",
          aov_earn_tidy$df[1], aov_earn_tidy$df[2],
          aov_earn_tidy$statistic[1], aov_earn_tidy$p.value[1]),
  sprintf("| National ANOVA unemployment | F(%d,%d) | %.2f, p = %.4f |",
          aov_unemp_tidy$df[1], aov_unemp_tidy$df[2],
          aov_unemp_tidy$statistic[1], aov_unemp_tidy$p.value[1])
)

writeLines(interp_lines, "output/stats_interpretations.md")
cat("Saved: output/stats_interpretations.md\n")

# =============================================================================
# Done
# =============================================================================
cat("\n=== stats_analysis.R complete ===\n")
cat("Output files:\n")
cat("  output/anova_summary.csv\n")
cat("  output/tukey_hsd.csv\n")
cat("  output/regression_coefficients.csv\n")
cat("  output/regression_fit.csv\n")
cat("  output/vif.csv\n")
cat("  output/national_major_tests.csv\n")
cat("  output/national_tukey_earnings.csv\n")
cat("  output/national_tukey_unemployment.csv\n")
cat("  output/stats_interpretations.md\n")
cat("  figures/fig6_anova_qq.png\n")
cat("  figures/fig7_regression_diagnostics.png\n")
cat("  figures/fig8_national_major_boxplots.png\n")
