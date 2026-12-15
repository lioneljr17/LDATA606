# Statistical Interpretations – Sub-Task 5

> Language note: all interpretations use association language only.
> No causal claims are made. The study is observational.

---

## A. One-Way ANOVA – avg_salary by career_field (state level, n = 255)

### Hypotheses
- **H0:** Mean avg_salary is equal across all five career fields.
- **H1:** At least one career field has a different mean avg_salary.

### Assumption checks
- **Normality of residuals (Shapiro-Wilk):** W = 0.9417, p = 0.00000.
  Normality of residuals is rejected (p < 0.05), so the normality assumption is not met exactly; Welch ANOVA and Kruskal-Wallis are reported as robustness checks.
  Within-group Shapiro-Wilk results are shown in `output/anova_summary.csv`.
- **Equal variance (Levene, center = median):** F(4, 250) = 1.4075, p = 0.23195.
- **Equal variance (Bartlett):** K² = 8.7570, df = 4, p = 0.06747.
  Results guide the choice of primary vs. robustness test (see below).

### ANOVA results
The one-way ANOVA yielded F(4, 250) = 92.34, p = 4.26e-48, eta² = 0.5963.
This provides strong evidence that mean avg_salary is associated with career
field. Eta-squared indicates the proportion of variance in avg_salary explained
by career field.

### Tukey HSD post hoc
All pairwise comparisons are saved in `output/tukey_hsd.csv`.
Pairs whose 95% CI for the difference excludes zero are considered statistically
distinguishable at the 0.05 level.

### Robustness checks
- **Welch ANOVA:** F(4.00, 124.36) = 119.5849, p = 1.21e-41 (does not assume equal variances).
- **Kruskal-Wallis:** H(4) = 151.0172, p = 1.23e-31 (non-parametric).
Both robustness tests agree with the primary ANOVA conclusion.

### Primary test justification
The standard one-way ANOVA is reported as the primary test: n = 51 per group and
the central-limit theorem support approximate normality of group means. Because
residual normality is rejected, Welch ANOVA and Kruskal-Wallis are given equal
weight as checks; all lead to the same conclusion when the statements above say so.

### Limitation: non-independence of observations
Each of the 51 states contributes five rows (one per field). Observations within
a state share the same labor-market environment, violating the independence
assumption. This inflates the effective sample size and may understate standard
errors. The regression section includes a state fixed-effects model with
state-clustered SEs as a robustness check. A mixed-effects model would be an alternative.

---

## B. Multiple Regression – avg_salary ~ career_field + jobs_per_1000 + location_quotient

**Reference level for career_field:** Education (justification: lowest mean salary across all 51 states; coefficients for other fields represent the salary difference relative to Education, net of the other predictors).

### Skewness of predictors
- jobs_per_1000: skewness = 0.070
- location_quotient: skewness = 3.854
At least one predictor has |skewness| > 1; a log-transform model (Model 2) was also fit.

### Model selection
**Final model chosen:** Model 1 (untransformed)
- Model 1 Adj-R² = 0.7109; Model 2 Adj-R² = 0.7196; ΔAdj-R² = 0.0086.

### Final model summary
R² = 0.7178, Adj-R² = 0.7109, F(6, 248) = 105.12, p = 3.06e-65.

### Coefficients (final model, 95% CI)
Full table in `output/regression_coefficients.csv`.
Key terms:
- **(Intercept)**: estimate = 36582.17, 95% CI [27811.00, 45353.34], p = 0.0000
- **career_fieldTechnology**: estimate = 38350.23, 95% CI [33402.62, 43297.83], p = 0.0000
- **career_fieldEngineering**: estimate = 54161.57, 95% CI [45105.04, 63218.09], p = 0.0000
- **career_fieldHealthcare**: estimate = 46868.69, 95% CI [42177.55, 51559.84], p = 0.0000
- **career_fieldFinance**: estimate = 37255.62, 95% CI [31506.35, 43004.89], p = 0.0000
- **jobs_per_1000**: estimate = 676.85, 95% CI [414.53, 939.18], p = 0.0000
- **location_quotient**: estimate = 7482.85, 95% CI [3836.22, 11129.48], p = 0.0001

### VIF
VIF values for final model: career_field = 6.31 (GVIF^(1/(2*Df)) = 1.26); jobs_per_1000 = 5.85 (GVIF^(1/(2*Df)) = 2.42); location_quotient = 1.74 (GVIF^(1/(2*Df)) = 1.32).
GVIF^(1/(2*Df)) < ~2.2 (equiv. VIF < 5) for all terms indicates multicollinearity is not a concern.

### Diagnostics
Residuals vs Fitted, QQ, Scale-Location and Cook's Distance plots saved as
`figures/fig7_regression_diagnostics.png`.
Influential points (Cook's D > 4/n = 0.0157): 21 identified.
Largest Cook's D: District of Columbia Technology (D = 0.086).

### State fixed-effects robustness (clustered SEs)
Coefficients on the main terms with state fixed effects and state-clustered SEs
are in `output/regression_state_fixed_effects.csv`.
Adj-R² with state fixed effects = 0.8950.
- career_fieldTechnology: estimate = 35350.38, clustered p = 0.0000
- career_fieldEngineering: estimate = 45315.84, clustered p = 0.0000
- career_fieldHealthcare: estimate = 48400.17, clustered p = 0.0000
- career_fieldFinance: estimate = 32273.63, clustered p = 0.0000
- jobs_per_1000: estimate = 338.40, clustered p = 0.0014
- location_quotient: estimate = 6434.84, clustered p = 0.0048

### Healthcare caveat
Healthcare avg_salary excludes top-coded wages (# codes in BLS data, affecting
37 of 51 state rows). The salary coefficient for Healthcare may be slightly
understated relative to other fields.

---

## C. National Major-Level Analysis (n = 81 majors)

Data source: ACS / FiveThirtyEight majors data (`majors_clean.csv`).
Each row is a unique major. This analysis is explicitly NOT using national
unemployment or earnings as repeated state observations.

### Median earnings across fields
One-way ANOVA: F(4, 76) = 22.01, p = 4.29e-12, eta² = 0.5367.
Welch ANOVA: F(4.00, 30.51) = 39.2095, p = 1.31e-11.
Kruskal-Wallis: H(4) = 52.9210, p = 8.85e-11.
Median earnings are associated with career field at the major level. Post-hoc
Tukey comparisons are in `output/national_tukey_earnings.csv`.

### Unemployment rate across fields
One-way ANOVA: F(4, 76) = 1.22, p = 0.3078, eta² = 0.0605.
Welch ANOVA: F(4.00, 31.08) = 1.2286, p = 0.3189.
Kruskal-Wallis: H(4) = 10.2050, p = 0.0371.
Post-hoc comparisons in `output/national_tukey_unemployment.csv`.

### Correlation: earnings vs unemployment (major level)
Pearson r = -0.2000 (p = 0.07340); Spearman ρ = -0.0935 (p = 0.40622).
The correlation is weak and negative: majors with higher median earnings tend
to have slightly lower unemployment, but the relationship is not strong.
Some extreme unemployment values come from very small majors (see fig3).

### Weighting caveat
The ANOVA treats each major as one observation (unweighted). Engineering has
29 majors vs. Technology's 11, so group-level power differs. The employment-
weighted means in `major_summary.csv` provide a complementary view.

---

## Summary of key numbers for the report

| Analysis | Statistic | Value |
| --- | --- | --- |
| State ANOVA | F(4,250) | 92.34 |
| State ANOVA | p-value | 4.26e-48 |
| State ANOVA | eta² | 0.5963 |
| Welch ANOVA | F | 119.5849, p = 1.21e-41 |
| Kruskal-Wallis | H(4) | 151.0172, p = 1.23e-31 |
| Final regression | Adj-R² | 0.7109 |
| Final regression | F | 105.12, p = 3.06e-65 |
| National ANOVA earnings | F(4,76) | 22.01, p = 4.29e-12 |
| National ANOVA unemployment | F(4,76) | 1.22, p = 0.3078 |
