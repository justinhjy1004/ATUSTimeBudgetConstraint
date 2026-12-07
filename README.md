# TODO as of December 7

XXX


## Code

Run in this order. Each script writes its outputs to the folder shown.

| Purpose | Script | Output |
|---|---|---|
| **Data** | `download_files.sh`: downloads the ATUS 2003-2024 respondent, roster, activity and ATUS-CPS files | `Data/` |
| | `00_clean_ATUS.R`: weekly hours per respondent and category, plus covariates | `Data/atus.rda` |
| **Estimation** | `01a_estimation_ATUS.R`: quasi-Poisson models (log link) per category and sex x children subsample, with variance parameters and Pearson residuals | `Regression/qp_regressions.rds` |
| | `01b_regression_tables_tex.R`: regression, variance and residual-correlation tables (no re-estimation) | `RegressionTables/` (`.tex`), `Output/regression_tables.pdf` |
| **Descriptives** | `02_atus_summary_stats.R`: covariate and hours tables, figures by age, status and year | `SummaryStats/` (`.tex`, `.pdf` figures), `Output/summary_stats.pdf` |
| **DVD benchmark** | `04a_dvd_extract_tables.R`: extracts the 385 demographic tables and the activity codes from `DataDictionary/DVD2023.pdf` | `Data/dvd_tables.csv`, `Data/dvd_activity_codes.csv` |
| | `04b_dvd_estimates_comparison.R`: DVD vs. raw means and model predictions, per DVD table | `Regression/dvd_comparison/*.csv` |
| | `04c_dvd_comparison_tex.R`: report on what was done and the results | `Regression/dvd_comparison/` (`.tex`, `.pdf` figures), `Output/dvd_comparison.pdf` |
| **Shared** | `util/tex_helpers.R`: booktabs tables, 3 significant figures, `pdflatex` | |

Requirements: R with `pacman` (installs the rest), `pdftotext` (poppler-utils) for `04a`, and `pdflatex` (TeX Live) for the PDFs, which are all collected in `Output/`.

## Data definitions

* **Sample:** all ATUS respondents 2003-2024, weighted by `TUFNWGTP` (`TU20FWGT` in 2020). Respondents with no minutes in any category are kept as zeros.
* **Own labor-force status (`status`):** from ATUS for employed / unemployed / not in labor force and full- vs. part-time (the diary week), and from CPS (`PEMLR`, `PENLFACT`) for the reason of not being in the labor force: retired, disabled, in school, homemaker, other.
* **Spouse status:** ATUS `TESPEMPNOT` / `TRSPFTPT`; includes unmarried partners.

## Activity groupings vs. *The Dollar Value of a Day* (DVD 2023)

| Our category | DVD subgroups (table) | Differences |
|---|---|---|
| Inside Housework | Inside Housework (386) + Food Cooking & Clean-up (387) | none |
| Maintenance | Pets, Home & Vehicles (388) | none (includes lawn, garden and pet care) |
| Errands | Household Management (389), Shopping (390), Obtaining Services (391), Travel for Household Activity (392) | we omit `080602` and `090502` (waiting for real-estate and vehicle-repair services) |
| Childcare | Household Children (393) | none |
| Adultcare | Household Adults (394) | none |
| Work and Studies (regressor) | Working at Job (410), Educational Activities (411), Commuting (412) | we add job-related socializing, eating and sports (`050201`-`050203`), income-generating activities (`0503xx`), job search (`0504xx`) and personal-interest classes (`060102`, `060302`, `060402`); we omit `160103` (calls to education providers) |

Not in any of our categories, as in the DVD: care travel (`180381`, `180382`, `180399`, `180801`; DVD 396). Not covered: care for non-household members (`04xxxx`, `1804xx`; DVD 395, 397).

## DVD comparison (`04a`-`04c`)

For each DVD table we assign ATUS respondents (2003-2023) to the same demographic cell and compare the DVD weekly hours with (i) our raw weighted mean, (ii) the mean of the respondents' model predictions (`y_reg`, the main estimate) and (iii) the prediction at the DVD-reported cell averages (`y_plugin`). The cell rules reproduce the DVD respondent counts within 1% for all 385 tables. *Married* includes unmarried partners; own labor-force status and age come from the **CPS** interview (`PEMLR`, `PRFTLF`, `PENLFACT`, `PRTAGE`); household size is `HRNUMHOU`; children are `TRCHILDNUM` / `TRYHHCHILD`. These rules only select respondents; the model always uses its own covariates. Method, tables and figures: `Output/dvd_comparison.pdf`.

I think it makes sense for me to add (1) and (2).
