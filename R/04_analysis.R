# Statistical analysis and final figures for RQ1-RQ3 (Epoch AI 2026-11-24 snapshot).

# Load required packages from class
library(readr)
library(dplyr)
library(lubridate)
library(ggplot2)

# Block 1: load cleaned data, apply logit (D30) and frontier filter (D31), and build Table 1.

# Read cleaned dataset and compute time in years, clipped logit score (D30), and frontier
scores <- read_csv("data/processed/scores_clean.csv", show_col_types = FALSE) %>%
  mutate(
    access = factor(access, levels = c("Closed", "Open")),
    domain = factor(domain, levels = c("Mathematics", "Science & Knowledge", "Coding")),
    time_years = as.numeric(date - min(date)) / 365.25,
    score_clipped = ifelse(score < 0.005, 0.005, ifelse(score > 0.995, 0.995, score)),
    score_logit = log(score_clipped / (1 - score_clipped))
  ) %>%
  arrange(date, score) %>%
  group_by(benchmark, access) %>%
  mutate(frontier_score = cummax(score)) %>%
  ungroup()

# Keep frontier-setting models per (benchmark, access) for RQ1 and RQ2 (D31)
frontier <- scores %>%
  filter(score == frontier_score)

# Table 1: descriptive summary by domain and benchmark
table1_bench <- scores %>%
  group_by(domain, benchmark, epoch_run, score_ceiling) %>%
  summarise(
    n_total = n(),
    n_frontier_closed = sum(access == "Closed" & score == frontier_score),
    n_frontier_open = sum(access == "Open" & score == frontier_score),
    best_closed = round(max(score[access == "Closed"]), 3),
    best_open = round(max(score[access == "Open"]), 3),
    latest_gap_pp = round(100 * (best_closed - best_open), 1),
    pct_near_ceiling = round(100 * sum(score >= score_ceiling - 0.05) / n(), 1),
    .groups = "drop"
  ) %>%
  arrange(domain, desc(n_total))

print(table1_bench)
write_csv(table1_bench, "data/processed/table1_descriptives_benchmark.csv")

# Block 2: RQ1 - frontier Open vs. Closed gap and evolution over time (logit scale).

# Overall frontier gap: Welch t-test and benchmark-adjusted lm
t_rq1 <- t.test(score_logit ~ access, data = frontier)
print(t_rq1)

lm_rq1_adj <- lm(score_logit ~ access + benchmark, data = frontier)
summary(lm_rq1_adj)
confint(lm_rq1_adj)

# Time trend on the frontier: interaction time_years:accessOpen tests gap closing
lm_rq1_time <- lm(score_logit ~ time_years * access + benchmark, data = frontier)
summary(lm_rq1_time)
confint(lm_rq1_time)

# Annual frontier gap in logit units per benchmark and correlation with year
frontier_year <- frontier %>%
  group_by(benchmark, access, year) %>%
  summarise(max_logit = max(score_logit), .groups = "drop") %>%
  arrange(year) %>%
  group_by(benchmark, access) %>%
  mutate(cum_logit = cummax(max_logit)) %>%
  ungroup()

gap_year <- inner_join(
  frontier_year %>% filter(access == "Closed") %>% select(benchmark, year, closed_logit = cum_logit),
  frontier_year %>% filter(access == "Open") %>% select(benchmark, year, open_logit = cum_logit),
  by = c("benchmark", "year")
) %>%
  mutate(logit_gap = round(closed_logit - open_logit, 3))

cor_rq1 <- cor.test(gap_year$year, gap_year$logit_gap)
print(cor_rq1)

write_csv(gap_year, "data/processed/table2_rq1_gap_by_year.csv")

# Block 3: RQ2 - frontier gap across the 3 task domains (ANOVA, Tukey, per-domain lm).

# Two-way ANOVA and TukeyHSD on frontier models (access * domain)
aov_rq2 <- aov(score_logit ~ access * domain, data = frontier)
summary(aov_rq2)
TukeyHSD(aov_rq2)

# Separate Welch t-test and benchmark-adjusted lm inside each domain
math_f <- frontier %>% filter(domain == "Mathematics")
sci_f <- frontier %>% filter(domain == "Science & Knowledge")
code_f <- frontier %>% filter(domain == "Coding")

t.test(score_logit ~ access, data = math_f)
t.test(score_logit ~ access, data = sci_f)
t.test(score_logit ~ access, data = code_f)

summary(lm(score_logit ~ access + benchmark, data = math_f))
summary(lm(score_logit ~ access + benchmark, data = sci_f))
summary(lm(score_logit ~ access + benchmark, data = code_f))

# Table 3: descriptive frontier summary by domain and access
table3_rq2 <- frontier %>%
  group_by(domain, access) %>%
  summarise(
    n_frontier = n(),
    mean_score = round(mean(score), 3),
    mean_logit = round(mean(score_logit), 3),
    sd_logit = round(sd(score_logit), 3),
    .groups = "drop"
  )

print(table3_rq2)
write_csv(table3_rq2, "data/processed/table3_rq2_domains.csv")

# Block 4: RQ3 - country of origin (US vs. China) and confounding with access.

# Chi-squared test of independence on unique models (273 all; 251 US vs. China)
models_unique <- scores %>%
  distinct(model_group, .keep_all = TRUE)

table(models_unique$access, models_unique$country_group)
chisq.test(table(models_unique$access, models_unique$country_group))

models_us_cn <- models_unique %>%
  filter(country_group %in% c("US", "China"))

table(models_us_cn$access, models_us_cn$country_group)
chisq.test(table(models_us_cn$access, models_us_cn$country_group))

# Country breakdown on the global frontier (shows why RQ3 needs per-group frontiers)
table(frontier$country_group, frontier$access)

# Frontier-setting models within each (benchmark, country_group, access) for US vs. China
frontier_us_cn <- scores %>%
  filter(country_group %in% c("US", "China")) %>%
  mutate(country_group = factor(country_group, levels = c("US", "China"))) %>%
  arrange(date, score) %>%
  group_by(benchmark, country_group, access) %>%
  mutate(group_frontier = cummax(score)) %>%
  ungroup() %>%
  filter(score == group_frontier)

# Two-way ANOVA, TukeyHSD, and multiple lm controlling for date and benchmark
aov_rq3 <- aov(score_logit ~ access * country_group, data = frontier_us_cn)
summary(aov_rq3)
TukeyHSD(aov_rq3)

lm_rq3 <- lm(score_logit ~ access * country_group + time_years + benchmark, data = frontier_us_cn)
summary(lm_rq3)
confint(lm_rq3)

# Table 4: US vs. China frontier cell summary
table4_rq3 <- frontier_us_cn %>%
  group_by(country_group, access) %>%
  summarise(
    n_frontier = n(),
    n_models = n_distinct(model_group),
    mean_score = round(mean(score), 3),
    mean_logit = round(mean(score_logit), 3),
    sd_logit = round(sd(score_logit), 3),
    .groups = "drop"
  )

print(table4_rq3)
write_csv(table4_rq3, "data/processed/table4_rq3_country_access.csv")

# Block 5: generate 4 main figures + 1 supplementary figure in figures/.

# Shared colorblind-friendly palette
access_colors <- c("Closed" = "#1f78b4", "Open" = "#e66101")

# Figure 1 (RQ1): scores, cummax frontier, and ceiling across all 9 benchmarks
bench_order <- c(
  "OTIS Mock AIME 2024-2025", "MATH level 5", "FrontierMath-Tiers-1-3-v2-Private",
  "GPQA diamond", "SimpleQA Verified", "WeirdML",
  "Aider polyglot", "Terminal Bench", "FrontierCode"
)

scores_fig1 <- scores %>%
  mutate(
    benchmark_label = factor(
      benchmark,
      levels = bench_order,
      labels = c(
        "OTIS Mock AIME (Math)", "MATH level 5 (Math)", "FrontierMath T1-3 (Math)",
        "GPQA diamond (Science)", "SimpleQA Verified (Science)", "WeirdML (Coding)",
        "Aider polyglot (Coding)", "Terminal Bench (Coding)", "FrontierCode (Coding)"
      )
    )
  )

fig1 <- ggplot(scores_fig1, aes(x = date, y = score, color = access)) +
  geom_hline(aes(yintercept = score_ceiling), linetype = "dashed", color = "grey45", linewidth = 0.45) +
  geom_point(alpha = 0.30, size = 1.2) +
  geom_step(aes(y = frontier_score), linewidth = 0.85) +
  facet_wrap(~ benchmark_label, ncol = 3) +
  scale_color_manual(values = access_colors) +
  scale_y_continuous(limits = c(0, 1.03), breaks = c(0, 0.25, 0.50, 0.75, 1.00)) +
  labs(
    title = "Frontier Performance of Open-Weight vs. Closed Models Across 9 Benchmarks",
    subtitle = "Faint points = all models (n = 978); step lines = cumulative frontier (cummax); dashed line = ceiling",
    x = "Model release date",
    y = "Benchmark score (0-1 scale)",
    color = "Access"
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold", size = 9), panel.grid.minor = element_blank())

ggsave("figures/fig1_frontier_over_time.png", fig1, width = 10.5, height = 7.8, dpi = 300, bg = "white")

# Figure 2 (RQ1 + D30): linearized frontier trend on the logit scale across domains
fig2 <- ggplot(frontier, aes(x = date, y = score_logit, color = access)) +
  geom_point(alpha = 0.65, size = 1.9) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.9, alpha = 0.15) +
  facet_wrap(~ domain) +
  scale_color_manual(values = access_colors) +
  labs(
    title = "Frontier Progress Over Time on the Logit Scale (n = 267 Frontier Records)",
    subtitle = "Logit transformation corrects ceiling compression; overall time x access interaction p = 0.541 (R2 = 0.844)",
    x = "Model release date",
    y = "Logit benchmark score",
    color = "Access"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold", size = 10), panel.grid.minor = element_blank())

ggsave("figures/fig2_logit_frontier_trend.png", fig2, width = 10.0, height = 4.6, dpi = 300, bg = "white")

# Figure 3 (RQ2): frontier score distribution across the 3 task domains (logit scale)
fig3 <- ggplot(frontier, aes(x = domain, y = score_logit, fill = access, color = access)) +
  geom_boxplot(alpha = 0.25, outlier.shape = NA, position = position_dodge(width = 0.75), width = 0.6) +
  geom_point(position = position_jitterdodge(jitter.width = 0.18, dodge.width = 0.75), alpha = 0.50, size = 1.6) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3.6, color = "black", position = position_dodge(width = 0.75)) +
  scale_fill_manual(values = access_colors) +
  scale_color_manual(values = access_colors) +
  labs(
    title = "Frontier Open-Weight vs. Closed Performance Across Task Domains",
    subtitle = "Frontier models (n = 267); black diamonds = means (ANOVA access:domain interaction p = 0.274)",
    x = "Task domain",
    y = "Logit benchmark score",
    fill = "Access",
    color = "Access"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

ggsave("figures/fig3_gap_by_domain.png", fig3, width = 8.4, height = 5.0, dpi = 300, bg = "white")

# Figure 4 (RQ3): frontier performance by access and country of origin (US vs. China)
fig4_data <- frontier_us_cn %>%
  mutate(
    country_label = ifelse(
      country_group == "US",
      "United States (159 Closed / 54 Open frontier obs.)",
      "China (38 Closed / 96 Open frontier obs.)"
    ),
    country_label = factor(country_label, levels = c(
      "United States (159 Closed / 54 Open frontier obs.)",
      "China (38 Closed / 96 Open frontier obs.)"
    ))
  )

fig4 <- ggplot(fig4_data, aes(x = access, y = score_logit, fill = access, color = access)) +
  geom_boxplot(alpha = 0.25, outlier.shape = NA, width = 0.55) +
  geom_jitter(width = 0.18, alpha = 0.45, size = 1.6) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3.8, color = "black") +
  facet_wrap(~ country_label) +
  scale_fill_manual(values = access_colors) +
  scale_color_manual(values = access_colors) +
  labs(
    title = "Disentangling Access and Country of Origin on the Frontier (US vs. China)",
    subtitle = "Group-specific frontier records (n = 347); black diamonds = means (lm access x country p = 1.58e-15)",
    x = "Model access",
    y = "Logit benchmark score",
    fill = "Access",
    color = "Access"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none", strip.text = element_text(face = "bold", size = 10), panel.grid.minor = element_blank())

ggsave("figures/fig4_country_access.png", fig4, width = 8.8, height = 4.8, dpi = 300, bg = "white")

# Supplementary Figure S1 (RQ3 confounding): access composition by country (273 unique models)
models_fig_s1 <- models_unique %>%
  mutate(country_group = factor(country_group, levels = c("US", "China", "Other")))

fig_s1 <- ggplot(models_fig_s1, aes(x = country_group, fill = access)) +
  geom_bar(position = "fill", width = 0.6) +
  scale_fill_manual(values = access_colors) +
  scale_y_continuous(breaks = c(0, 0.25, 0.50, 0.75, 1.00)) +
  labs(
    title = "Confounding Between Country of Origin and Model Access",
    subtitle = "Share of unique models (n = 273; chi-squared = 94.81, df = 2, p < 2.2e-16)",
    x = "Country of organization",
    y = "Proportion of models",
    fill = "Access"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

ggsave("figures/figS1_access_country_confounding.png", fig_s1, width = 6.8, height = 4.5, dpi = 300, bg = "white")

# Print R and package versions for reproducibility
sessionInfo()
