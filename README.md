# Where Should Durham City Focus to Raise Residents' Satisfaction?

Group 6 mini-project for *Introduction to Statistics for Data Science* (MATH42715), Durham University, 2026.

Using government data on 318 English local authorities, we asked which local indicators are most strongly associated with the share of residents who are satisfied with their area, and what that suggests for Durham City, which is not in the data.

The full report is [`Report/Group6_ISDS_Mini_Project_Report.pdf`](Report/Group6_ISDS_Mini_Project_Report.pdf). The statement of contributions is at the end of this README.

## Key findings

| Indicator | Typical difference in satisfaction* | Evidence |
|---|---|---|
| Perceived anti-social behaviour | About 9 percentage points lower | Strong, consistent in every check |
| Civic participation | About 0.8 percentage points higher | Moderate, small but consistent |
| Alcohol-related hospital admissions | About 0.7 percentage points lower | Weak, sensitive to one authority |

*Between an authority ranked a quarter of the way up each indicator and one ranked three-quarters of the way up (lower and upper quartiles of the model sample), with the other two indicators held fixed.

- Final model: `Overall ~ ASB + Hospital + Participation`, N = 288, adjusted R² = 0.842.
- Crime, litter, belonging, residents' confidence in police and council, CO₂ reduction and climate adaptation added little once these three were known.
- The results are associations between areas at one point in time, not causal effects.

## Method in brief

1. **Data checks.** Ranges, missing values (21 cells in 19 authorities) and 1.5 × IQR outlier screening. No values were changed and all flagged values were kept.
2. **Sample.** Complete cases (N = 299), then County Councils removed because some or all of their District Councils also appear in the data, so the same residents would be counted twice (N = 288).
3. **Variables.** Smoking was excluded before modelling because its values appear to be shared across wider service areas (for example, Hampshire County Council and 11 of its District Councils all share 725).
4. **Model selection.** Multiple linear regression with backward elimination by partial F-tests at the 5% level, from nine candidate predictors, repeated with HC3 robust tests (same result).
5. **Diagnostics.** Residual plots, Breusch–Pagan test with HC3 robust standard errors, Shapiro–Wilk test, VIFs, Cook's distance and a refit without the most influential authority (Tower Hamlets).
6. **Robustness.** The same analysis at each earlier data step (Models A and B, which keep Smoking).

## Repository structure

```
ISDS-group-project/
├── Data/
│   ├── Project2026data.csv          original data (318 authorities, 12 variables)
│   └── data_clean.csv               working copy used by the team scripts (identical values)
├── QA/                              data checks: missing values, ranges, outlier flags
├── Templates/
│   ├── master_analysis.R            runs the whole analysis in order
│   └── B_C_template.R               shared template for the exploratory analysis
├── Team_Outputs/
│   ├── TeamB/                       exploratory analysis: safety and health indicators
│   ├── TeamC/                       exploratory analysis: satisfaction and community indicators
│   ├── TeamD/                       regression: model selection and Models A, B and C
│   └── TeamE/                       regression diagnostics
│       (each with Scripts/ and Outputs/Figures, Outputs/Tables)
└── Report/
    ├── Group6_ISDS_Mini_Project_Report.pdf   the report, without the statement of contributions
    ├── main.tex                     LaTeX source of the report
    ├── report_appendix_code.R       Appendix A of the report: reproduces every number in it
    ├── report_figures.R             draws Figures 1–7 of the report
    └── figures/                     the report figures (PDF)
```

The work was split into five parts (A to E), which is why the folders are named by team.

| Part | Content | Lead |
|---|---|---|
| A | Data checks and master script | Jewoo Lee |
| B | Exploratory analysis: SACR, Litter, Hospital, ASU, ASB | Yan Lin |
| C | Exploratory analysis: Overall, Belonging, Participation, C02, Stage, Smoking | HaoXuan Li |
| D | Regression modelling, model comparison and master script | Kunhee Park |
| E | Residual diagnostics and influence checks | Yuanyuan Wang |

## How to reproduce

Requires R (tested with R 4.3 and later) and RStudio.

1. Open `ISDS_MiniProj.Rproj` so that the working directory is the project root.
2. Install the packages once:
   ```r
   install.packages(c("ggplot2", "car", "lmtest", "sandwich"))
   ```
3. Run `Templates/master_analysis.R`. It runs every part in order, from the data checks to the report figures, saves the team figures and tables under `Team_Outputs/` and the report figures under `Report/figures/`, and ends with `Master script run finished.`

To reproduce only the numbers in the report, run `Report/report_appendix_code.R` on its own. It is identical to Appendix A of the report except for the data path, reads the original CSV and does not write any files. `Report/report_figures.R` redraws the report figures on its own. To rebuild the report PDF, run `pdflatex main.tex` twice inside `Report/` (this needs a LaTeX installation).

## Data notes

- Source: data.gov.uk, as provided for the module.
- `Hospital` and `Smoking` are per 100,000 residents (corrected by the module leader; the original instructions said per 10,000).
- `Stage` takes the values 0 to 3 in the data and is treated as a categorical variable.
- `C02` is a percentage change, so negative values are valid.

## Team and contributions

Kunhee Park, Jewoo Lee, Yan Lin, HaoXuan Li and Yuanyuan Wang (Group 6). Working documents were shared on Microsoft Teams and are not included here. In the submitted report, the statement below was Section 5.

Roles are described using the CRediT contributor roles, as set out in the Workshop 3 guidance. All members shared Conceptualisation equally.

Kunhee Park: Methodology and Formal Analysis (lead – sample rules, variable exclusion, regression modelling, backward elimination and sensitivity analysis), Software (equal lead – shared GitHub repository and reproducible appendix code), Validation (support – reproducibility checks), Visualisation (lead – report figures and tables), Project Administration (lead – workflow, feedback coordination and video assembly), Writing – Original Draft Preparation and Writing – Review and Editing (lead – full report draft, revision after group feedback and submission).

Jewoo Lee: Data Curation (lead – data quality checks, missing values, outliers, County–District overlap and repeated Smoking values), Software (equal lead – master script), Validation (equal lead – sensitivity comparisons and verification of the final analysis), Writing – Original Draft Preparation and Writing – Review and Editing (support – earlier draft and detailed review).

Yan Lin: Formal Analysis (lead – exploratory analysis of SACR, Litter, Hospital, ASU and ASB), Visualisation (lead – descriptive plots of these indicators), Writing – Review and Editing (support – review of the draft).

HaoXuan Li: Formal Analysis (lead – exploratory analysis of Overall, Belonging, Participation, C02, Stage and Smoking), Visualisation (lead – distribution plots of these indicators), Writing – Review and Editing (support – review of the draft).

Yuanyuan Wang: Validation (equal lead – residual diagnostics, assumption checks and influence analysis), Visualisation (lead – diagnostic plots), Writing – Review and Editing (support – review of the draft).

All members contributed to interpreting the results, choosing the final model and preparing the video presentation.
