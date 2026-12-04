# Is the Gap Closing? Open-Weight versus Closed AI Models on Capability Benchmarks

Final project for the Data Analysis course (MADAV), BSc in Artificial Intelligence and Data Science, La Salle – Universitat Ramon Llull.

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

## Key findings

- **RQ1 (Overall gap & trend):** Across 978 evaluations (273 unique models, 267 frontier records) on 9 active benchmarks (2023–2026), closed models significantly lead open-weight models on the logit scale (Welch *t* = 3.20, *p* = .0015; benchmark-adjusted *β* = −1.034, *p* < .001). Once ceiling compression is corrected, frontier trajectories remain parallel over time (`time_years:accessOpen` *p* = .541; *R*² = .844).
- **RQ2 (Domains):** No significant `access:domain` ANOVA interaction (*p* = .274); closed models lead consistently across Mathematics, Coding, and Science & Knowledge, with the widest raw gaps on `SimpleQA Verified` (31.8 pp) and `Terminal Bench` (29.4 pp).
- **RQ3 (US vs. China):** Access and geography are strongly confounded (*χ*² = 80.18, *p* < .001; 80.2% of US models Closed vs. 78.7% of Chinese models Open). Controlling for date and benchmark (*n* = 347, *R*² = .831), a large open–closed gap holds within the US (*β* = −1.685, *p* < .001) but not within China (interaction *β* = +1.900, *p* < .001).

## Structure

```
data/raw/         raw Epoch AI snapshot (2026-11-24), never modified
data/processed/   cleaned 9-benchmark dataset and summary CSV tables
R/                analysis scripts, run in numeric order (01 to 04)
figures/          exploratory plots and final 300 dpi paper figures
paper/            IMRD paper with Supplementary Material (Appendices A–D)
```
