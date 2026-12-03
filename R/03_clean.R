# Clean and prepare the 2026-11-24 Epoch AI snapshot for RQ1-RQ3.

# Load required tidyverse packages
library(readr)
library(dplyr)
library(stringr)
library(lubridate)

# Block 1: select the 9 active benchmarks across 3 domains and read their CSVs.

# Folder containing the unzipped 2026-11-24 benchmark CSVs
benchmarks_folder <- "data/raw/epoch_benchmark_data_2026-11-24"

# Read benchmark and model metadata from the ZIP
bench_meta <- read_csv(paste0(benchmarks_folder, "/benchmark_metadata.csv"), show_col_types = FALSE)
model_meta <- read_csv(paste0(benchmarks_folder, "/model_metadata.csv"), show_col_types = FALSE)

# Selected benchmark panel (9 active ECI benchmarks, 3 domains: D25)
math_benchmarks <- c(
  "OTIS Mock AIME 2024-2025",
  "MATH level 5",
  "FrontierMath-Tiers-1-3-v2-Private"
)

science_benchmarks <- c(
  "GPQA diamond",
  "SimpleQA Verified"
)

coding_benchmarks <- c(
  "WeirdML",
  "Aider polyglot",
  "Terminal Bench",
  "FrontierCode"
)

panel_benchmarks <- c(math_benchmarks, science_benchmarks, coding_benchmarks)

# Filter metadata to the 9 selected benchmarks and tag domain and Epoch-run status
selected_meta <- bench_meta %>%
  filter(benchmark %in% panel_benchmarks, is.na(superseded_by)) %>%
  mutate(
    domain = ifelse(
      benchmark %in% math_benchmarks, "Mathematics",
      ifelse(benchmark %in% science_benchmarks, "Science & Knowledge", "Coding")
    ),
    epoch_run = !str_detect(source_file, "_external")
  )

# Read and standardize each of the 9 benchmark CSVs into [0, 1] scale
score_list <- list()

for (i in 1:nrow(selected_meta)) {
  file_name <- selected_meta$source_file[i]
  score_col <- selected_meta$score_column[i]
  score_scale <- selected_meta$scale[i]

  raw_bench <- read_csv(paste0(benchmarks_folder, "/", file_name), show_col_types = FALSE)

  score_list[[i]] <- tibble(
    benchmark = selected_meta$benchmark[i],
    domain = selected_meta$domain[i],
    epoch_run = selected_meta$epoch_run[i],
    score_ceiling = selected_meta$score_ceiling[i],
    random_baseline = selected_meta$random_baseline[i],
    model_version = as.character(raw_bench[["Model version"]]),
    score = as.numeric(raw_bench[[score_col]]) * score_scale,
    release_date = as.Date(raw_bench[["Release date"]])
  )
}

scores_raw <- bind_rows(score_list)

# Block 2: join model_metadata and create access, country_group, and date variables.

# Deduplicate model_metadata on model_version before joining (D22, PR6)
model_meta_unique <- model_meta %>%
  filter(!is.na(model_version)) %>%
  distinct(model_version, .keep_all = TRUE) %>%
  select(model_version, model_group, meta_date = date, country, accessibility)

# Join metadata and recode access (D23), country_group (D24), and date (D29)
scores_joined <- scores_raw %>%
  left_join(model_meta_unique, by = "model_version") %>%
  mutate(
    access = ifelse(
      is.na(accessibility), NA_character_,
      ifelse(
        str_detect(accessibility, "^Open weights"), "Open",
        ifelse(
          accessibility %in% c("API access", "Hosted access (no API)", "Unreleased"),
          "Closed",
          NA_character_
        )
      )
    ),
    country_group = ifelse(
      is.na(country), "Unknown",
      ifelse(
        country == "United States of America", "US",
        ifelse(country %in% c("China", "Hong Kong,China"), "China", "Other")
      )
    ),
    date = as.Date(ifelse(is.na(release_date), as.character(meta_date), as.character(release_date)))
  )

# Block 3: exclude missing/unlinked rows, average repeated versions, and keep best config.

# Step 1: drop rows without score or model_version (D28)
scores_step1 <- scores_joined %>%
  filter(!is.na(score), !is.na(model_version))

# Step 2: keep only rows with valid Open/Closed access and model_group (D23, D28)
scores_step2 <- scores_step1 %>%
  filter(!is.na(access), !is.na(model_group), !is.na(date))

# Step 3: average repeated external rows of the same (benchmark, model_version) (D27)
scores_by_version <- scores_step2 %>%
  group_by(
    benchmark, domain, epoch_run, score_ceiling, random_baseline,
    model_group, model_version, access, accessibility, country_group, country
  ) %>%
  summarise(
    score = mean(score),
    date = min(date),
    .groups = "drop"
  )

# Step 4: keep the best configuration per (benchmark, model_group) (D26)
scores_clean <- scores_by_version %>%
  group_by(
    benchmark, domain, epoch_run, score_ceiling, random_baseline,
    model_group, access, accessibility, country_group, country
  ) %>%
  summarise(
    score = max(score),
    date = min(date),
    n_configs = n(),
    .groups = "drop"
  ) %>%
  mutate(year = year(date)) %>%
  arrange(domain, benchmark, date, model_group)

# Block 4: verify the cleaned dataset, summarize the cleaning funnel, and save CSVs.

# Track rows and distinct models retained at each cleaning step (for Methods 2.2)
cleaning_summary <- tibble(
  step = c(
    "1. Raw rows from 9 selected benchmarks",
    "2. After dropping NA score / model_version",
    "3. After keeping valid Open/Closed access & date",
    "4. After averaging repeated (benchmark, model_version)",
    "5. Final: best configuration per (benchmark, model_group)"
  ),
  rows = c(
    nrow(scores_raw),
    nrow(scores_step1),
    nrow(scores_step2),
    nrow(scores_by_version),
    nrow(scores_clean)
  ),
  distinct_models = c(
    n_distinct(scores_joined$model_group, na.rm = TRUE),
    n_distinct(scores_step1$model_group, na.rm = TRUE),
    n_distinct(scores_step2$model_group, na.rm = TRUE),
    n_distinct(scores_by_version$model_group),
    n_distinct(scores_clean$model_group)
  )
)

print(cleaning_summary)

# Check for remaining NAs, score bounds, date range, and duplicate (benchmark, model_group) keys
colSums(is.na(scores_clean))
range(scores_clean$score)
range(scores_clean$date)

scores_clean %>%
  count(benchmark, model_group) %>%
  filter(n > 1)

# Quick descriptive checks by domain, benchmark, and access x country_group
scores_clean %>%
  count(domain, access)

scores_clean %>%
  group_by(domain, benchmark, epoch_run) %>%
  summarise(
    n_models = n(),
    n_open = sum(access == "Open"),
    n_closed = sum(access == "Closed"),
    min_date = min(date),
    max_date = max(date),
    .groups = "drop"
  ) %>%
  arrange(domain, desc(n_models))

models_clean <- scores_clean %>%
  distinct(model_group, .keep_all = TRUE)

table(models_clean$access, models_clean$country_group)

# Save cleaned dataset and cleaning funnel summary to data/processed/
write_csv(scores_clean, "data/processed/scores_clean.csv")
write_csv(cleaning_summary, "data/processed/cleaning_summary.csv")

