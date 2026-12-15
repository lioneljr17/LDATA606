# Stage 4: State-Career Opportunity Analysis Findings & Interpretations

**DATA 606 Final Project — Labor Market Opportunity Index**

---

## 1. Opportunity Score Methodology & Mathematical Formulation

### A. Core Mathematical Formula
The baseline **Composite Opportunity Score** evaluates the multi-dimensional strength of state-level labor markets across three foundational pillars: **earning power** (weighted median salary), **employment availability** (jobs per 1,000), and **specialized industrial concentration** (location quotient).

For state $i$ ($i = 1, \dots, 51$) and career field $j$ ($j = 1, \dots, 5$):

$$\text{Opportunity Score}_{ij} = z(\text{avg\_salary}_{ij}) + z(\text{jobs\_per\_1000}_{ij}) + z(\text{location\_quotient}_{ij})$$

where:
$$z(X_{ij}) = \frac{X_{ij} - \bar{X}}{s_X}$$
with $\bar{X}$ and $s_X$ computed across all $N = 255$ state $\times$ career field observations.

Because each standard normal deviate $z(X)$ has mean 0 and standard deviation 1, this formulation applies an exact equal weighting (1/3 each) across salary, job density, and relative concentration.

### B. Exclusion of National Major Unemployment from the State Score
National major unemployment rates (from the American Community Survey / FiveThirtyEight dataset) are explicitly **excluded** from the state-level composite opportunity score for two rigorous methodological reasons:
1. **Lack of Geographic Variation:** ACS major-level unemployment is a national aggregate. It is identical across all 51 states for any given career field (e.g., exactly 5.36% for all Technology observations and 5.27% for all Engineering observations). Adding a state-invariant constant to state scores would arbitrarily shift career fields without providing any state-level discriminatory power.
2. **Empirical Orthogonality:** As demonstrated in the Stage 3 statistical tests, major-level unemployment rates do not differ statistically across fields ($F(4, 76) = 1.22, p = 0.308$) and exhibit virtually zero correlation with earning power ($r = -0.200, p = 0.073$). National major unemployment is instead presented as an independent national descriptive benchmark.

### C. Methodological Caveat: Pooled vs. Within-Field Standardization
- **Pooled Opportunity Score:** Standardizing across all 255 observations captures both **between-field** macro wage/employment differentials and **within-field** geographic variation. As a result, differences between fields (for example Education's lower salaries) also shape the pooled scores, so Education rows rank lower in the pooled index.
- **Within-Field Opportunity Score:** To evaluate states for students or professionals committed to a specific discipline, we also compute:
  $$\text{Opportunity Score (Within)}_{ij} = z_{\text{field}}(X_{ij}) = \frac{X_{ij} - \bar{X}_j}{s_{X, j}}$$
  This isolates state-level performance relative strictly to the 51 state markets within that specific career track.
- **Usage Designation:**
  - The **Pooled Opportunity Score** is used for nationwide cross-field comparisons (e.g., Table 1: Top 10 Overall Combinations, Figure 9, and Figure 10 Heatmap).
  - The **Within-Field Score** is used for field-specific recommendations (e.g., Table 2: Top 5 States Per Field and Figure 11).

---

## 2. Key Empirical Findings

### A. Top 10 Overall State $\times$ Career Field Combinations (Pooled Index)
Across all 255 state-field combinations, the top 10 labor markets nationwide are all in Technology, Engineering, Healthcare or Finance:

1. **District of Columbia — Technology** (Score: **10.39**): Salary = **$134,370**, Jobs/1k = **60.9**, LQ = **4.50**.
2. **New Mexico — Engineering** (Score: **8.94**): Salary = **$150,066**, Jobs/1k = **22.3**, LQ = **4.89**.
3. **Washington — Technology** (Score: **7.00**): Salary = **$142,277**, Jobs/1k = **67.4**, LQ = **2.31**. Highest jobs per 1,000 of any Technology row.
4. **District of Columbia — Engineering** (Score: **5.13**): Salary = **$142,120**, Jobs/1k = **11.5**, LQ = **3.54**.
5. **Virginia — Technology** (Score: **5.04**): Salary = **$124,201**, Jobs/1k = **60.3**, LQ = **2.01**.
6. **District of Columbia — Finance** (Score: **4.80**): Salary = **$138,190**, Jobs/1k = **40.3**, LQ = **2.33**.
7. **Alaska — Engineering** (Score: **4.59**): Salary = **$125,967**, Jobs/1k = **12.6**, LQ = **3.60**.
8. **Maryland — Technology** (Score: **3.93**): Salary = **$123,422**, Jobs/1k = **50.3**, LQ = **1.84**.
9. **Alaska — Healthcare** (Score: **3.59**): Salary = **$147,097**, Jobs/1k = **45.2**, LQ = **1.30**.
10. **West Virginia — Healthcare** (Score: **3.58**): Salary = **$112,716**, Jobs/1k = **60.1**, LQ = **1.54**.

### B. Top States within Each Career Field (Within-Field Standardized Score)

#### 1. Technology
- **#1 District of Columbia** (Score: 10.35 | Salary: $134,370 | Jobs/1k: 60.9 | LQ: 4.50)
- **#2 Washington** (Score: 7.72 | Salary: $142,277 | Jobs/1k: 67.4 | LQ: 2.31)
- **#3 Virginia** (Score: 5.47 | Salary: $124,201 | Jobs/1k: 60.3 | LQ: 2.01)
- **#4 Maryland** (Score: 4.30 | Salary: $123,422 | Jobs/1k: 50.3 | LQ: 1.84)
- **#5 Colorado** (Score: 3.85 | Salary: $122,107 | Jobs/1k: 47.2 | LQ: 1.78)
*Key Insight:* While California posts the highest absolute tech salary ($142,289), Washington, DC, and Virginia offer superior job concentrations (LQ 2.01 to 4.50; 60+ jobs/1k), yielding higher overall opportunity scores.

#### 2. Engineering
- **#1 New Mexico** (Score: 10.49 | Salary: $150,066 | Jobs/1k: 22.3 | LQ: 4.89)
- **#2 District of Columbia** (Score: 5.20 | Salary: $142,120 | Jobs/1k: 11.5 | LQ: 3.54)
- **#3 Michigan** (Score: 4.51 | Salary: $105,124 | Jobs/1k: 22.9 | LQ: 2.82)
- **#4 Alaska** (Score: 4.26 | Salary: $125,967 | Jobs/1k: 12.6 | LQ: 3.60)
- **#5 Colorado** (Score: 3.41 | Salary: $121,967 | Jobs/1k: 17.5 | LQ: 2.00)
*Key Insight:* New Mexico represents the nation's most prominent engineering cluster (LQ = 4.89, salary $150,066) while Michigan has the next-highest engineering density among the top five (22.9 jobs/1k, LQ = 2.82).

#### 3. Healthcare
- **#1 West Virginia** (Score: 4.76 | Salary: $112,716 | Jobs/1k: 60.1 | LQ: 1.54)
- **#2 Maryland** (Score: 3.41 | Salary: $129,330 | Jobs/1k: 43.0 | LQ: 1.64)
- **#3 Alaska** (Score: 3.17 | Salary: $147,097 | Jobs/1k: 45.2 | LQ: 1.30)
- **#4 Delaware** (Score: 3.11 | Salary: $122,648 | Jobs/1k: 52.4 | LQ: 1.37)
- **#5 New Jersey** (Score: 2.77 | Salary: $128,688 | Jobs/1k: 45.2 | LQ: 1.46)
*Key Insight:* West Virginia exhibits extraordinary healthcare employment density (60.1 jobs/1k), while Alaska and Maryland combine top-tier compensation ($147,097 and $129,330) with solid concentration.

#### 4. Finance
- **#1 District of Columbia** (Score: 10.08 | Salary: $138,190 | Jobs/1k: 40.3 | LQ: 2.33)
- **#2 New York** (Score: 6.83 | Salary: $139,328 | Jobs/1k: 35.8 | LQ: 1.60)
- **#3 Delaware** (Score: 6.21 | Salary: $109,307 | Jobs/1k: 36.5 | LQ: 1.98)
- **#4 Connecticut** (Score: 4.97 | Salary: $131,539 | Jobs/1k: 27.7 | LQ: 1.68)
- **#5 Massachusetts** (Score: 3.74 | Salary: $127,499 | Jobs/1k: 28.7 | LQ: 1.33)
*Key Insight:* New York leads in raw compensation ($139,328), but DC and Delaware have the highest location quotients in the top five (2.33 and 1.98).

#### 5. Education
- **#1 Massachusetts** (Score: 5.29 | Salary: $93,239 | Jobs/1k: 48.8 | LQ: 1.46)
- **#2 District of Columbia** (Score: 5.28 | Salary: $96,680 | Jobs/1k: 33.1 | LQ: 2.03)
- **#3 Vermont** (Score: 4.66 | Salary: $76,267 | Jobs/1k: 50.5 | LQ: 1.59)
- **#4 Connecticut** (Score: 4.25 | Salary: $83,905 | Jobs/1k: 48.3 | LQ: 1.44)
- **#5 Rhode Island** (Score: 3.38 | Salary: $86,415 | Jobs/1k: 44.6 | LQ: 1.35)
*Key Insight:* Massachusetts, Vermont, Connecticut and Rhode Island (all New England) fill four of the top five Education places, with 44–51 jobs/1k and salaries of $76K–$93K.

---

## 3. Overall State Labor Market Rankings (Across All 5 Fields)

To answer the core research question — *"Which states provide the strongest labor market opportunities overall across all career fields?"* — we aggregate mean composite scores across the 5 fields (Table 3):

### Strongest States Overall
1. **District of Columbia** (Rank 1): Mean Score = **+4.42**, Mean Salary = **$125,022**, Mean Jobs/1k = **35.2**, Mean LQ = **2.65**. Best field: Technology (+10.39).
2. **Massachusetts** (Rank 2): Mean Score = **+2.01**, Mean Salary = **$120,523**, Mean Jobs/1k = **36.3**, Mean LQ = **1.48**. Best field: Technology (+2.76).
3. **Washington** (Rank 3): Mean Score = **+1.86**, Mean Salary = **$124,408**, Mean Jobs/1k = **34.9**, Mean LQ = **1.36**. Best field: Technology (+7.00).
4. **Maryland** (Rank 4): Mean Score = **+1.64**, Mean Salary = **$114,110**.
5. **New Mexico** (Rank 5): Mean Score = **+1.42**, Mean Salary = **$107,109**.
6. **New York** (Rank 6): Mean Score = **+1.26**, Mean Salary = **$123,198**.
7. **Colorado** (Rank 7): Mean Score = **+1.11**, Mean Salary = **$109,353**.
8. **Connecticut** (Rank 8): Mean Score = **+1.09**, Mean Salary = **$112,048**.
9. **California** (Rank 9): Mean Score = **+1.04**, Mean Salary = **$129,243**.
10. **Alaska** (Rank 10): Mean Score = **+1.02**, Mean Salary = **$108,224**.

### Weakest States Overall
- **47. Montana**: Mean Score = **-1.28**, Mean Salary = **$88,281**.
- **48. Kentucky**: Mean Score = **-1.33**, Mean Salary = **$88,147**.
- **49. Nevada**: Mean Score = **-1.63**, Mean Salary = **$96,061**.
- **50. Arkansas**: Mean Score = **-1.65**, Mean Salary = **$82,672**.
- **51. Mississippi**: Mean Score = **-1.75**, Mean Salary = **$79,743**, Mean Jobs/1k = **25.3**, Mean LQ = **0.95**.

---

## 4. Sensitivity and Robustness Analysis

To evaluate whether the empirical rankings depend heavily on arbitrary modeling decisions, we recomputed all rankings under **seven alternative weighting and scaling configurations**:
1. **Salary-Heavy Z-Score (50% Salary / 25% Jobs / 25% LQ)**
2. **Jobs-Heavy Z-Score (25% Salary / 50% Jobs / 25% LQ)**
3. **LQ-Heavy Z-Score (25% Salary / 25% Jobs / 50% LQ)**
4. **Min-Max Equal Weights (33% / 33% / 33%)**
5. **Min-Max Salary-Heavy (50% / 25% / 25%)**
6. **Min-Max Jobs-Heavy (25% / 50% / 25%)**
7. **Min-Max LQ-Heavy (25% / 25% / 50%)**

### Key Sensitivity Findings:
- **Spearman Rank Correlations:** Spearman rank correlations with the baseline index range from **rho = 0.9165** (Min-Max Salary-Heavy) to **rho = 0.9995** (Min-Max LQ-Heavy), with equal-weight Min-Max achieving rho = 0.9912. All p < 0.0001.
- **Pearson Correlations:** Linear correlations with the baseline index range from **r = 0.918** to **r = 0.999**.
- **Top 10 Overlap:** Across all 7 alternative models, top 10 overlap with the baseline ranges between **7/10 (70%)** and **10/10 (100%)**.
- **Top 25 Overlap:** Top 25 overlap ranges from **72% to 100%**.
- **Conclusion:** The overall ranking is highly correlated across all schemes, but the exact top 10 is less stable: five of the seven alternatives keep 8 of the baseline top 10, one keeps 7 (minimum overlap 70%) and one keeps all 10. Treat the top-ranked combinations as a shortlist, not a precise ordering.

---

## 5. National Major Benchmark Summary (Separate Descriptive Statement)

While excluded from state scores, national major benchmarks (ACS/FiveThirtyEight) provide essential context for undergraduate career selection:
- **Engineering:** Highest national median earnings ($77,783) across 29 majors; weighted unemployment rate 5.27%.
- **Technology:** Second-highest earnings ($70,472) across 11 majors; weighted unemployment rate 5.36%.
- **Healthcare:** Moderate earnings ($61,725) across 12 majors; lowest national unemployment rate (3.29%).
- **Finance (Business):** Moderate earnings ($60,053) across 13 majors; weighted unemployment rate 5.45%.
- **Education:** Lowest earnings ($42,536) across 16 majors; weighted unemployment rate 4.23%.

---

## 6. Comprehensive Methodological Caveats and Limitations

1. **Employment Counts vs. Job Vacancies:**
   - BLS OEWS figures represent *filled employment*, not current open vacancies or hiring velocity. A high location quotient indicates a large established workforce, which may imply strong industry infrastructure but does not guarantee immediate job openings.
2. **Sample and Geographic Scope:**
   - Scores are strictly relative to the **51 analyzed areas** (50 U.S. states + District of Columbia) and the **5 mapped career fields**. They should not be extrapolated to unobserved territories or unmapped occupations.
3. **Non-Prescriptive (Not Individual Advice):**
   - The composite opportunity index is a macro labor-market screening tool and does not constitute individualized career counseling, salary guarantees, or relocation advice.
4. **Cost of Living and Tax Disparities Omitted:**
   - Wage figures reflect nominal pre-tax dollars and do not account for regional differences in housing costs, state income taxes, or general purchasing power. States like California, New York, and DC have substantially higher living costs than national averages.
5. **Top-Coded Healthcare Wage Truncation:**
   - BLS marks wages at or above its top-code cap with `#`. In the analyzed dataset, 92 occupation records (all in Healthcare, spanning 37 states) were top-coded and set to NA. Consequently, mean Healthcare salaries may be slightly understated.
6. **Suppressed Employment Figures:**
   - BLS suppresses employment counts (`**`) where confidentiality or sampling thresholds are not met (257 state-occupation rows). Total employment and jobs per 1,000 in those rows represent conservative lower bounds.
7. **Observational / Descriptive Scope:**
   - All models, indices, and statistical comparisons describe observational associations in the May 2025 OEWS cross-section; no causal claims regarding migration or state economic policy are implied.
