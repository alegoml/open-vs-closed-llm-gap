# Explore the 2026-11-24 Epoch AI snapshot before any cleaning.

# Load required tidyverse packages
library(readr)
library(dplyr)
library(stringr)
library(lubridate)
library(ggplot2)

# Block 1: read metadata and models tables, and check their structure.

# Folder containing the unzipped benchmark CSVs
benchmarks_folder <- "data/raw/epoch_benchmark_data_2026-11-24"

# Read the two metadata tables from the ZIP and the general models catalog
bench_meta <- read_csv(paste0(benchmarks_folder, "/benchmark_metadata.csv"))
model_meta <- read_csv(paste0(benchmarks_folder, "/model_metadata.csv"))
all_models <- read_csv("data/raw/epoch_all_ai_models_2026-11-24.csv")

# Check dimensions, column names, and first 6 rows of each table
dim(bench_meta)
names(bench_meta)
head(bench_meta)

dim(model_meta)
names(model_meta)
head(model_meta)

dim(all_models)
names(all_models)
head(all_models)

# Block 2: inspect benchmark_metadata and read all 58 benchmarks with a score column.

# Count how many of the 91 benchmarks are in ECI and have a score column
bench_meta %>%
  count(in_eci, has_score_column = !is.na(score_column))

# List benchmarks replaced by a newer version
bench_meta %>%
  filter(!is.na(superseded_by)) %>%
  select(benchmark, source_file, superseded_by)

# Keep only the 58 benchmarks with a known CSV file and score column
usable_benchmarks <- bench_meta %>%
  filter(!is.na(source_file), !is.na(score_column))

# Empty list to store each benchmark table inside the loop
score_list <- list()

# Loop over the 58 usable benchmarks and standardize their columns
for (i in 1:nrow(usable_benchmarks)) {
  # Get file name, score column name, and scale factor for row i
  file_name <- usable_benchmarks$source_file[i]
  score_col <- usable_benchmarks$score_column[i]
  score_scale <- usable_benchmarks$scale[i]

  # Read the benchmark CSV without printing column types
  raw_bench <- read_csv(paste0(benchmarks_folder, "/", file_name), show_col_types = FALSE)

  # Build a clean 7-column table with scores scaled to [0, 1]
  score_list[[i]] <- tibble(
    benchmark = usable_benchmarks$benchmark[i],
    source_file = file_name,
    model_version = as.character(raw_bench[["Model version"]]),
    score = as.numeric(raw_bench[[score_col]]) * score_scale,
    release_date = as.Date(raw_bench[["Release date"]]),
    organization = as.character(raw_bench[["Organization"]]),
    country = as.character(raw_bench[["Country"]])
  )
}

# bind_rows() stacks all 58 tables vertically (one below another) into one table
scores <- bind_rows(score_list)

# Overall size, distinct benchmarks/versions, date span, and score range
dim(scores)
n_distinct(scores$benchmark)
n_distinct(scores$model_version, na.rm = TRUE)
range(scores$release_date, na.rm = TRUE)
range(scores$score, na.rm = TRUE)

# Summary table per benchmark (rows, versions, dates, max score)
benchmark_summary <- scores %>%
  group_by(benchmark, source_file) %>%
  summarise(
    rows = n(),
    n_versions = n_distinct(model_version, na.rm = TRUE),
    min_date = min(release_date, na.rm = TRUE),
    max_date = max(release_date, na.rm = TRUE),
    max_score = max(score, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(rows))

# Print the top 20 benchmarks by row count
print(benchmark_summary, n = 20)

# Block 3: explore accessibility and country categories.

# Count accessibility categories in all_models and check against "Open model weights?"
all_models %>%
  count(`Model accessibility`, `Open model weights?`, sort = TRUE)

# Count accessibility categories in model_meta (ZIP metadata)
model_meta %>%
  count(accessibility, sort = TRUE)

# Count countries in model_meta (already clean, no repeated country names)
model_meta %>%
  count(country, sort = TRUE)

# Top 12 country strings in all_models (notice repeated countries like "China,China")
all_models %>%
  count(`Country (of organization)`, sort = TRUE) %>%
  head(12)

# Proportion of missing values in Parameters and Training compute in all_models
mean(is.na(all_models$Parameters))
mean(is.na(all_models$`Training compute (FLOP)`))

# Block 4: check join keys, compare direct vs bridge joins, and count losses.

# Check for duplicate or missing join keys before joining
model_meta %>%
  filter(!is.na(model_version)) %>%
  count(model_version) %>%
  filter(n > 1)

sum(is.na(model_meta$model_version))

all_models %>%
  count(Model) %>%
  filter(n > 1)

# Count score rows missing model_version, and distinct non-NA versions
sum(is.na(scores$model_version))

score_versions <- scores %>%
  filter(!is.na(model_version)) %>%
  distinct(model_version)

nrow(score_versions)

# Try joining model_version directly to all_models$Model (matches very few)
direct_join <- score_versions %>%
  inner_join(all_models %>% distinct(Model), by = c("model_version" = "Model"))

nrow(direct_join)
nrow(direct_join) / nrow(score_versions)

# Keep one row per key so left_join does not duplicate rows
model_meta_unique <- model_meta %>%
  filter(!is.na(model_version)) %>%
  distinct(model_version, .keep_all = TRUE) %>%
  select(model_version, model_group, meta_date = date, meta_country = country, accessibility)

all_models_unique <- all_models %>%
  distinct(Model, .keep_all = TRUE) %>%
  select(Model, access_all = `Model accessibility`, country_all = `Country (of organization)`)

# Bridge join: score_versions -> model_meta -> all_models
versions_joined <- score_versions %>%
  left_join(model_meta_unique, by = "model_version") %>%
  left_join(all_models_unique, by = c("model_group" = "Model"))

# Coverage at each step: in model_meta, with accessibility (route 1), and via all_models (route 2)
sum(versions_joined$model_version %in% model_meta_unique$model_version)
sum(!is.na(versions_joined$accessibility))
mean(!is.na(versions_joined$accessibility))

sum(versions_joined$model_group %in% all_models_unique$Model)
sum(!is.na(versions_joined$access_all))
mean(!is.na(versions_joined$access_all))

# Check agreement when both sources report accessibility
both_sources <- versions_joined %>%
  filter(!is.na(accessibility), !is.na(access_all))

sum(both_sources$accessibility == both_sources$access_all)
nrow(both_sources)

# Join metadata onto all 5,696 score rows for the next exploration blocks
scores_joined <- scores %>%
  left_join(model_meta_unique, by = "model_version") %>%
  left_join(all_models_unique, by = c("model_group" = "Model"))

nrow(scores_joined)
n_distinct(scores_joined$model_group, na.rm = TRUE)
sum(!is.na(scores_joined$model_version) & is.na(scores_joined$accessibility) & is.na(scores_joined$access_all))

# Block 5: access x country table, missing values, and multiple configurations.

# Create provisional Open/Closed and country groups (just for exploration, not final decisions)
scores_eda <- scores_joined %>%
  mutate(
    access_any = ifelse(is.na(accessibility), access_all, accessibility),
    access_group = ifelse(
      is.na(access_any), "Missing",
      ifelse(
        str_detect(access_any, "^Open weights"), "Open",
        ifelse(access_any %in% c("API access", "Hosted access (no API)", "Unreleased"), "Closed", "Limited")
      )
    ),
    country_group = ifelse(
      is.na(meta_country), "Unknown",
      ifelse(
        meta_country == "United States of America", "US",
        ifelse(meta_country == "China", "China", "Other / Multi")
      )
    )
  )

# Access x country cross-table at the distinct model level (one row per model_group)
models_eda <- scores_eda %>%
  filter(!is.na(model_group)) %>%
  distinct(model_group, .keep_all = TRUE)

table(models_eda$access_group, models_eda$country_group)

# Missing values (counts and percentages) in the key columns of scores_eda
missing_cols <- scores_eda %>%
  select(model_version, release_date, score, access_any, meta_country)

colSums(is.na(missing_cols))
round(colMeans(is.na(missing_cols)) * 100, 1)

sum(str_detect(score_versions$model_version, "_high$"))
sum(str_detect(score_versions$model_version, "_low$"))
sum(str_detect(score_versions$model_version, "_medium$"))
sum(str_detect(score_versions$model_version, "_none$"))
sum(str_detect(score_versions$model_version, "_xhigh$"))
sum(str_detect(score_versions$model_version, "_max$"))

# Check how much scores vary across configurations of the same model on GPQA diamond
gpqa_multi <- scores_eda %>%
  filter(benchmark == "GPQA diamond", !is.na(model_group)) %>%
  group_by(model_group) %>%
  summarise(
    n_versions = n(),
    min_score = min(score, na.rm = TRUE),
    max_score = max(score, na.rm = TRUE),
    spread = max_score - min_score,
    .groups = "drop"
  ) %>%
  filter(n_versions > 1)

nrow(gpqa_multi)
max(gpqa_multi$n_versions)
round(median(gpqa_multi$spread) * 100, 1)

# Count repeated (benchmark, model_version) pairs and see which benchmarks have the most
repeated_pairs <- scores_eda %>%
  filter(!is.na(model_version)) %>%
  count(benchmark, model_version) %>%
  filter(n > 1)

nrow(repeated_pairs)
repeated_pairs %>%
  count(benchmark, sort = TRUE) %>%
  head(10)

# Block 6: benchmark coverage (Open vs Closed) and quick exploratory plots.

# Count distinct Open and Closed models per benchmark, plus dates and ceiling
bench_coverage <- scores_eda %>%
  filter(access_group %in% c("Open", "Closed"), !is.na(model_group)) %>%
  group_by(benchmark) %>%
  summarise(
    n_models = n_distinct(model_group),
    n_open = n_distinct(model_group[access_group == "Open"]),
    n_closed = n_distinct(model_group[access_group == "Closed"]),
    min_date = min(release_date, na.rm = TRUE),
    max_date = max(release_date, na.rm = TRUE),
    max_score = max(score, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(bench_meta %>% select(benchmark, score_ceiling), by = "benchmark") %>%
  arrange(desc(n_models))

print(bench_coverage, n = 15)

# Keep the 6 benchmarks with the most distinct Open/Closed models for quick plots
top6_benchmarks <- bench_coverage$benchmark[1:6]

plot_data <- scores_eda %>%
  filter(
    benchmark %in% top6_benchmarks,
    access_group %in% c("Open", "Closed"),
    !is.na(release_date),
    !is.na(score)
  )

# Plot 1: score over time by access group across the top 6 benchmarks
p_access <- ggplot(plot_data, aes(x = release_date, y = score, color = access_group)) +
  geom_point(alpha = 0.55, size = 1.6) +
  facet_wrap(~ benchmark, ncol = 3) +
  labs(
    title = "Exploratory view: score over time by access group (top 6 benchmarks)",
    x = "Release date",
    y = "Score (0-1)",
    color = "Access"
  ) +
  theme_minimal()

ggsave("figures/explore_score_vs_date_access.png", plot = p_access, width = 10, height = 6, dpi = 150)

# Plot 2: score over time by country group across the same top 6 benchmarks
p_country <- ggplot(plot_data, aes(x = release_date, y = score, color = country_group)) +
  geom_point(alpha = 0.55, size = 1.6) +
  facet_wrap(~ benchmark, ncol = 3) +
  labs(
    title = "Exploratory view: score over time by country group (top 6 benchmarks)",
    x = "Release date",
    y = "Score (0-1)",
    color = "Country"
  ) +
  theme_minimal()

ggsave("figures/explore_score_vs_date_country.png", plot = p_country, width = 10, height = 6, dpi = 150)
