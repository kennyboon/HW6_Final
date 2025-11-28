#!/usr/bin/env Rscript
# HW6_Final analysis: Replicate Card & Krueger (1994) exercises with card_krueger.xls
# Install once if needed:
# install.packages(c("readxl","dplyr","tidyr","stringr","purrr","ggplot2","broom","MatchIt","readr"))

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(ggplot2)
  library(broom)
  library(MatchIt)
  library(readr)
})

options(dplyr.summarise.inform = FALSE)
theme_set(theme_minimal(base_size = 12))

if (!dir.exists("outputs")) {
  dir.create("outputs")
}

# -----------------------------------------------------------------------------
# Load and clean the data -----------------------------------------------------
# -----------------------------------------------------------------------------

data_raw <- read_excel("card_krueger.xls")
ck <- data_raw %>%
  slice(-1) %>%
  mutate(across(everything(), ~ suppressWarnings(as.numeric(.x)))) %>%
  mutate(
    store_id = row_number(),
    state = case_when(
      nj == 1 ~ "NJ",
      pa == 1 ~ "PA",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(state))

# Helper list for labeling metrics
metric_labels <- tribble(
  ~metric, ~label,
  "wage_st", "Starting wage ($/hour)",
  "emptot", "FTE employment",
  "hrsopen", "Hours open per day",
  "pmeal", "Meal price ($)"
)

# -----------------------------------------------------------------------------
# Q1. Replicate Table 2 with Welch two-sample t-tests -------------------------
# -----------------------------------------------------------------------------

table2_long <- ck %>%
  select(store_id, state, wage_st, wage_st2, emptot, emptot2, hrsopen, hrsopen2, pmeal, pmeal2) %>%
  pivot_longer(
    cols = -c(store_id, state),
    names_to = "raw_metric",
    values_to = "value"
  ) %>%
  mutate(
    wave = if_else(str_detect(raw_metric, "2$"), "Wave 2 (Nov 1992)", "Wave 1 (Feb 1992)"),
    metric = str_remove(raw_metric, "2$")
  ) %>%
  inner_join(metric_labels, by = "metric") %>%
  filter(!is.na(value))

# State-level means that appear in Table 2
replicated_table2 <- table2_long %>%
  group_by(label, wave, state) %>%
  summarise(
    obs = n(),
    mean = mean(value),
    sd = sd(value)
  ) %>%
  arrange(label, wave, state)

# Welch t-tests NJ vs PA for each metric/wave
welch_tests <- table2_long %>%
  group_by(label, wave) %>%
  group_modify(~ {
    test <- t.test(value ~ state, data = .x, var.equal = FALSE)
    tibble(
      nj_mean = mean(.x$value[.x$state == "NJ"], na.rm = TRUE),
      pa_mean = mean(.x$value[.x$state == "PA"], na.rm = TRUE),
      diff = nj_mean - pa_mean,
      t_stat = unname(test$statistic),
      p_value = test$p.value
    )
  }) %>%
  ungroup()

# -----------------------------------------------------------------------------
# Q2. FTE-focused summary to interpret Table 2 --------------------------------
# -----------------------------------------------------------------------------

fte_diff <- welch_tests %>%
  filter(label == "FTE employment") %>%
  mutate(across(c(nj_mean, pa_mean, diff), round, 2))

# -----------------------------------------------------------------------------
# Q3. Replicate Figure 1 (wage distribution by wave and state) ----------------
# -----------------------------------------------------------------------------

wage_long <- ck %>%
  select(store_id, state, wage_st, wage_st2) %>%
  pivot_longer(cols = c(wage_st, wage_st2), names_to = "wave", values_to = "wage") %>%
  filter(!is.na(wage)) %>%
  mutate(
    wave = recode(wave,
                  "wage_st" = "Wave 1 (Feb 1992)",
                  "wage_st2" = "Wave 2 (Nov 1992)")
  )

fig1 <- ggplot(wage_long, aes(x = wage, fill = state, color = state)) +
  geom_density(alpha = 0.35, size = 1) +
  facet_wrap(~wave, ncol = 1) +
  scale_fill_manual(values = c("NJ" = "#1b9e77", "PA" = "#d95f02")) +
  scale_color_manual(values = c("NJ" = "#1b9e77", "PA" = "#d95f02")) +
  labs(
    title = "Replication of Card & Krueger Figure 1",
    x = "Starting wage ($/hour)",
    y = "Kernel density",
    fill = "State",
    color = "State"
  ) +
  theme(legend.position = "top")

ggsave("outputs/figure1_replication.png", fig1, width = 7, height = 8, dpi = 300)

# -----------------------------------------------------------------------------
# Q4. Replicate Table 4 regressions (employment change models) ----------------
# -----------------------------------------------------------------------------

table4_df <- ck %>%
  mutate(
    delta_emp = emptot2 - emptot,
    base_fte = emptot,
    gap = case_when(
      state == "NJ" & !is.na(wage_st) ~ pmax(0, 5.05 - wage_st) / wage_st,
      state == "PA" ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(delta_emp), !is.na(gap), !is.na(base_fte))

model_list <- list(
  "(i) NJ dummy" = lm(delta_emp ~ nj, data = table4_df),
  "(ii) + chain & ownership" = lm(delta_emp ~ nj + co_owned + bk + kfc + roys + wendys, data = table4_df),
  "(iii) GAP only" = lm(delta_emp ~ gap, data = table4_df),
  "(iv) GAP + controls" = lm(delta_emp ~ gap + co_owned + bk + kfc + roys + wendys, data = table4_df),
  "(v) GAP + NJ + regions" = lm(delta_emp ~ gap + nj + co_owned + bk + kfc + roys + wendys + southj + centralj + pa1 + pa2, data = table4_df)
)

table4_results <- imap_dfr(model_list, ~ tidy(.x, conf.int = TRUE) %>% mutate(model = .y))
key_terms_table4 <- table4_results %>%
  filter(term %in% c("nj", "gap")) %>%
  select(model, term, estimate, conf.low, conf.high, p.value)

# -----------------------------------------------------------------------------
# Q5. Matched DiD regression with lagged outcomes -----------------------------
# -----------------------------------------------------------------------------

match_ready <- table4_df %>%
  filter(!is.na(hrsopen), !is.na(pmeal), !is.na(wage_st))

match_formula <- nj ~ base_fte + wage_st + hrsopen + pmeal + co_owned + bk + kfc + roys + wendys
match_mod <- matchit(match_formula, data = match_ready, method = "nearest", ratio = 1)
matched_data <- match.data(match_mod)

panel_df <- matched_data %>%
  mutate(store_id = row_number()) %>%
  pivot_longer(cols = c(emptot, emptot2), names_to = "wave", values_to = "fte") %>%
  mutate(
    post = if_else(wave == "emptot2", 1, 0),
    base_fte = emptot
  )

did_model <- lm(
  fte ~ nj * post + base_fte + wage_st + hrsopen + pmeal + co_owned + bk + kfc + roys + wendys,
  data = panel_df,
  weights = weights
)

did_results <- tidy(did_model, conf.int = TRUE)
did_effect <- did_results %>% filter(term == "nj:post")

# -----------------------------------------------------------------------------
# Export tabular outputs ------------------------------------------------------
# -----------------------------------------------------------------------------

write_csv(replicated_table2, "outputs/table2_state_means.csv")
write_csv(welch_tests, "outputs/table2_welch_tests.csv")
write_csv(key_terms_table4, "outputs/table4_key_terms.csv")
write_csv(did_effect, "outputs/did_effect.csv")

# Print key summaries to the console for quick inspection
print(replicated_table2)
print(welch_tests)
print(key_terms_table4)
print(did_effect)
