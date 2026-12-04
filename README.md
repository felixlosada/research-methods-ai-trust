# Does AI Change Candidate Trust?

This project was developed for **Research Methods for International Relations at IE University**. It examines whether AI-generated political advertisements receive lower candidate-trust ratings than non-AI advertisements, and whether that difference varies between red and blue backgrounds.

The repository contains our **research poster**, **fact sheet**, and supporting R analysis of **70 questionnaire responses across eight regression models**. Candidate trust was measured on a **1–10 scale**.

## Project materials

- [Research poster](poster.pdf): research question, methods, results, and conclusions.
- [Fact sheet](fact_sheet.pdf): advertisement examples, study design, main findings, limitations, and author contributions.
- [Analysis script](final_analysis.R): data validation, eight trust models, comparisons, diagnostics, tables, and figures.
- [Regression tables](results/tables/eight_model_tables.html): all eight models with conventional OLS, HC1, and available HC3 standard errors. Download and open the HTML file in a browser to view the formatted tables.

## Study design

Our main hypothesis was that **AI advertisements would receive lower candidate-trust ratings than non-AI advertisements**. The study compared four conditions, combining advertisement source with background color:

| Advertisement source | Background | Responses |
|---|---|---:|
| Non-AI | Blue | 22 |
| AI | Blue | 23 |
| Non-AI | Red | 13 |
| AI | Red | 12 |
| **Total** | | **70** |

All 70 responses were included in every trust model, with no missing values or analysis exclusions in the supplied analysis dataset. Age range, gender, and political preference were included as controls in selected models. Policy belief and interest in seeing more advertisements were analyzed separately as exploratory outcomes.

## Main findings

The main comparison gives red and blue backgrounds equal weight and measures **AI minus non-AI trust**, in points on the 1–10 scale:

| Model | Estimated difference | 95% HC1 confidence interval | Two-sided p-value |
|---|---:|---|---:|
| M6: source, color, and their interaction | −0.640 | [−1.543, 0.262] | 0.161 |
| M8: same model with demographic controls | −0.832 | [−1.777, 0.113] | 0.083 |

AI advertisements received lower estimated trust ratings in both comparisons, consistent with the direction of our hypothesis. **Both confidence intervals include zero, so the evidence is inconclusive at the 5% significance level.** This does not establish that the two advertisement sources have equivalent effects. The source-by-color interaction was also uncertain.

These estimates and intervals are reported in [direct_contrasts.csv](results/tables/direct_contrasts.csv). The sample is small and predominantly young: **65 of 70 respondents were aged 18–24**. Sparse demographic groups limit adjusted inference. The fact sheet also identifies differences in candidate appearance across advertisement versions as an issue for future studies to address, limiting attribution of the observed differences to AI use alone.

## Analysis

The eight ordinary least squares (OLS) models use the same respondents:

| Model | Predictors |
|---|---|
| M1 | Background color |
| M2 | Background color + controls |
| M3 | Advertisement source |
| M4 | Advertisement source + controls |
| M5 | Background color + advertisement source |
| M6 | Background color + advertisement source + their interaction |
| M7 | Background color + advertisement source + controls |
| M8 | Background color + advertisement source + their interaction + controls |

Controls are age range, gender, and political preference. The main figures compare M6 and M8 using **HC1 robust standard errors and pointwise 95% confidence intervals**. M8 predictions average over the same observed demographic distribution for all four conditions. In M6 and M8, the AI coefficient alone is the AI–non-AI comparison under a blue background; the overall comparison averages the source differences across both colors.

Conventional OLS and HC3 standard errors are included for comparison where available. HC3 uncertainty is undefined for **M2, M4, M7, and M8**, because those models contain two observations with leverage equal to one. Trust comparisons are unadjusted for multiple testing; the two exploratory outcome tests also report Holm-adjusted p-values.

See the [validation report](results/validation_report.txt) for checks and interpretation notes, and [session information](results/session_info.txt) for the R environment used to generate the published outputs.

## Repository structure

```text
.
├── .gitignore
├── README.md
├── poster.pdf
├── fact_sheet.pdf
├── final_analysis.R
└── results/
    ├── poster/
    │   ├── 01_condition_trust.pdf
    │   ├── 01_condition_trust.png
    │   ├── 02_direct_comparisons.pdf
    │   └── 02_direct_comparisons.png
    ├── supplementary/
    │   ├── 03_eight_model_coefficients.pdf
    │   ├── 03_eight_model_coefficients.png
    │   ├── 04_model_diagnostics.pdf
    │   ├── 04_model_diagnostics.png
    │   ├── exploratory_outcome_descriptives.csv
    │   └── exploratory_source_contrasts.csv
    ├── tables/
    │   ├── coefficients_all_methods.csv
    │   ├── condition_counts.csv
    │   ├── condition_predictions_HC1.csv
    │   ├── diagnostic_summary.csv
    │   ├── direct_contrasts.csv
    │   ├── eight_model_table_HC1.csv
    │   ├── eight_model_table_HC3.csv
    │   ├── eight_model_table_OLS.csv
    │   ├── eight_model_tables.html
    │   ├── leave_one_out_summary.csv
    │   ├── missingness.csv
    │   ├── model_fit.csv
    │   └── trust_descriptives.csv
    ├── session_info.txt
    └── validation_report.txt
```

The root `poster.pdf` is the complete research poster. The `results/poster/` folder contains the individual figures used in it. Supplementary files provide coefficient comparisons, model diagnostics, and exploratory analyses; the tables contain the numerical results and sensitivity checks.

## Reproducing the analysis

The script uses **R 4.x and its standard packages**, with no additional package installation required. The published outputs were generated with R 4.6.1.

**The response-level survey CSV is not included in this repository.** To rerun the analysis, you need a local copy of the analysis dataset. Place it at `data/survey_data.csv`, then run this command from the repository root:

```sh
Rscript final_analysis.R
```

You can also specify the input file and output directory:

```sh
Rscript final_analysis.R path/to/survey_data.csv results_reproduced
```

The script expects exactly these columns:

```text
response_id,ad_source,background,condition,age_range,gender,political_preference,trust_candidate,believe_policy,want_more_ads,n_outcomes
```

- `response_id`: a unique, nonblank identifier.
- `ad_source`: `ai` or `non_ai`; `background`: `blue` or `red`.
- `condition`: the matching combination, such as `ai_blue` or `non_ai_red`.
- `age_range`: `18-24`, `25-34`, or `45-54`.
- `gender`: `Female`, `Male`, or `Non-Binary`.
- `political_preference`: `Democratic`, `Conservative`, `Moderate`, or `Prefer Not to Say`.
- Outcome fields: integer ratings from 1 through 10, or missing values.
- `n_outcomes`: the number of nonmissing ratings across the three outcome fields.

The script validates the input, uses a common complete-case sample for the eight trust models, and writes tables, figures, a validation report, and session information to the selected output directory. Running with the default output directory replaces the generated files in `results/`. The `data/` directory is excluded from version control by `.gitignore`.

## Authors

Listed alphabetically by surname:

- **María del Carmen García Lea**
- **Félix Losada Ottino**
- **Martín Pinzás**

Law and International Relations, Class of 2030  
**IE University**

## Acknowledgments

This project was developed for **Research Methods for International Relations**, drawing on R skills acquired in **Technology II**.

We thank **Professor Daniel Alejandro Pereira Arellano** for his assistance and guidance, and all participants who completed our questionnaires.

## Contact

| Author | Email |
|---|---|
| María del Carmen García Lea | [mdcgarcia.ieu2025@student.ie.edu](mailto:mdcgarcia.ieu2025@student.ie.edu) |
| Félix Losada Ottino | [flosada.ieu2025@student.ie.edu](mailto:flosada.ieu2025@student.ie.edu) |
| Martín Pinzás | [mpinzas.ieu2025@student.ie.edu](mailto:mpinzas.ieu2025@student.ie.edu) |
