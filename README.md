# Is the Gap Closing? Open-Weight versus Closed AI Models on Capability Benchmarks

Final project for the Data Analysis course (MADAV), Degree in Artificial Intelligence, La Salle.

The project compares open-weight and closed AI models on capability benchmarks: how large the performance gap is, how it changes over time, and how it differs by domain and by country (US vs China).

## Data

[Epoch AI](https://epoch.ai/data), licensed under CC-BY 4.0:

- `benchmark_data.zip`: benchmark scores (one CSV per benchmark) plus benchmark and model metadata.
- `all_ai_models.csv`: one row per AI model (accessibility, country, parameters, compute).

Epoch updates these files almost every day, so the analysis uses a fixed copy downloaded on **2026-11-24**, stored unmodified in `data/raw/`.

## How to reproduce

1. Open `open-vs-closed-llm-gap.Rproj` in RStudio, so paths are relative to the project folder.
2. Run the scripts in `R/` in order:
   - `01_download.R`: downloads the data into `data/raw/`. Only needed to get a newer copy; running it creates new files with that day's date.
   - `02_explore.R`: initial exploratory data analysis on the 2026-11-24 snapshot (metadata, joins, missing values, benchmark coverage, and two quick plots saved to `figures/`).
   - `03_clean.R`: filters the 9-benchmark panel across 3 domains, joins model metadata, resolves duplicates and multiple configurations, and writes `scores_clean.csv` and `cleaning_summary.csv` into `data/processed/`.
   - `04_analysis.R`: runs the statistical tests for RQ1–RQ3 on the logit-transformed frontier, exports summary tables (`table1_descriptives_benchmark.csv` to `table4_rq3_country_access.csv`) to `data/processed/`, and saves the paper figures (`fig1`–`fig4` and `figS1`) into `figures/`.

## Structure

```
data/raw/         raw data, never modified
data/processed/   cleaned data
R/                analysis scripts, run in numeric order
figures/          figures for the paper
paper/            the paper
```
