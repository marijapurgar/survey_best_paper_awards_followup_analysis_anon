# =============================================================================
# BP Awards Follow-up: Descriptive Statistics and Figures
# =============================================================================
# Purpose : All summary tables and figures comparing award transparency
#           characteristics before vs. after the follow-up, and Control
#           (wolf) vs. Prodding (bear) groups.
#
# Input   : de-identified files in data_public/ (see README):
#           combined_df_public.rds  -- coded characteristics, long format
#           bodies_public.rds       -- awarding-body type, names replaced by codes
#           word_counts_public.rds  -- word count per award description
#           tokens_public.rds       -- mentions of the 17 pre-specified stems
#           Award names, description text and links are not included.
#
# Output  : figures/transparency_comparison_characteristics.png
#           figures/transparency_comparison_criteria.png
#           figures/word_count_distribution.png
#           figures/word_count_distribution_by_group.png
#           figures/word_frequency_AB.png
#           figures/word_frequency_by_time_4panel.png
#           outputs/S9_Table.xlsx
#
# NOTE    : `group` and `time` arrive from combined_df.rds already as factors
#           with levels set in data_preparation.R:
#           group: wolf-before, wolf-after, bear-before, bear-after
#           time: before, after
# =============================================================================


#### Load packages ####
required_pkgs <- c("here", "tidyverse", "writexl", "SnowballC", 
                   "tidytext", "patchwork")
new_pkgs <- required_pkgs[!required_pkgs %in% installed.packages()[, "Package"]]
if (length(new_pkgs) > 0) {
  message("Installing missing packages: ", paste(new_pkgs, collapse = ", "))
  install.packages(new_pkgs, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages(
  invisible(lapply(required_pkgs, library, character.only = TRUE))
)

#### Load data ####
combined_df           <- readRDS(here("data_public", "combined_df_public.rds"))
exact_match_original  <- readRDS(here("data_public", "bodies_public.rds"))  # names coded

dir.create(here("figures"), showWarnings = FALSE)
dir.create(here("outputs"), showWarnings = FALSE)


# =============================================================================
# PART A -- AWARDING BODY TYPE (society / journal / publisher), n = 185 active
# =============================================================================
# Uses exact_match_original.rds, which retains the awarding-body columns that
# were not carried into combined_df. This dataframe was already restricted to
# the 185 active awards at the end of data_preparation.R, so this IS the
# analytic-sample version (no separate "before active filter" version exists
# any more -- that duplicate computation from the original script was removed
# since combined_df/exact_match_original are already active-only downstream).

exact_match_original_body_types <- exact_match_original %>%
  mutate(
    has_society   = !is.na(`Full name of the awarding society`) & `Full name of the awarding society` != "NA" & `Full name of the awarding society` != "",
    has_journal   = !is.na(`Full name of the awarding journal`) & `Full name of the awarding journal` != "NA" & `Full name of the awarding journal` != "",
    has_publisher = !is.na(`Full name of the awarding publisher/other body`) & `Full name of the awarding publisher/other body` != "NA" & `Full name of the awarding publisher/other body` != "",
    group_label = case_when(
      group == "wolf-before" ~ "Control",
      group == "bear-before" ~ "Prodding",
      TRUE ~ as.character(group)
    )
  )

# Sanity check: should match the confirmed active split (94 wolf / 91 bear,
# i.e. 94 Control / 91 Prodding)
exact_match_original_body_types %>% count(group_label)

# How many awards have more than one body type simultaneously? (expected --
# original paper notes many awards have >1 type)
exact_match_original_body_types %>%
  count(has_society, has_journal, has_publisher)

# Counts of AWARDS (not unique bodies) linked to each body type
awards_by_body_type_total <- exact_match_original_body_types %>%
  summarise(
    n_society   = sum(has_society),
    n_journal   = sum(has_journal),
    n_publisher = sum(has_publisher),
    n_total     = n()
  )
print(awards_by_body_type_total)

awards_by_body_type_group <- exact_match_original_body_types %>%
  group_by(group_label) %>%
  summarise(
    n_society   = sum(has_society),
    n_journal   = sum(has_journal),
    n_publisher = sum(has_publisher),
    n_total     = n(),
    .groups = "drop"
  ) %>%
  mutate(
    pct_society   = round(100 * n_society / n_total, 1),
    pct_journal   = round(100 * n_journal / n_total, 1),
    pct_publisher = round(100 * n_publisher / n_total, 1)
  )
print(awards_by_body_type_group)

# Counts of UNIQUE bodies of each type (distinct names, not award counts)
unique_bodies_total <- tibble(
  n_unique_societies  = n_distinct(exact_match_original_body_types$`Full name of the awarding society`[exact_match_original_body_types$has_society]),
  n_unique_journals   = n_distinct(exact_match_original_body_types$`Full name of the awarding journal`[exact_match_original_body_types$has_journal]),
  n_unique_publishers = n_distinct(exact_match_original_body_types$`Full name of the awarding publisher/other body`[exact_match_original_body_types$has_publisher])
)
print(unique_bodies_total)

unique_bodies_by_group <- exact_match_original_body_types %>%
  group_by(group_label) %>%
  summarise(
    n_unique_societies  = n_distinct(`Full name of the awarding society`[has_society]),
    n_unique_journals   = n_distinct(`Full name of the awarding journal`[has_journal]),
    n_unique_publishers = n_distinct(`Full name of the awarding publisher/other body`[has_publisher]),
    .groups = "drop"
  )
print(unique_bodies_by_group)


# =============================================================================
# PART B -- AWARD CHARACTERISTICS & CRITERIA: Fig 3A/3B-style comparison
# =============================================================================

#### 1. Map dataset variable names to the original manuscript's order + labels ####
# Order and phrasing follow Fig 3A (Award characteristics), then Fig 3B (Award
# criteria), then Fig 6A (Cash and other perks) from the original study.
# "Award impact metrics only" is the Fig 3B row directly below "...mentioned
# in criteria". "Award cash" isn't part of Fig 3 in the original paper -- it
# comes from a separate figure (Fig 6A) -- appended here as its own item so
# it isn't silently dropped from the comparison.

variable_order_labels <- c(
  "Flexibility of the eligibility criteria" = "Eligibility career timeline is flexible",
  "Assessor transparency"                   = "Assessors are revealed",
  "Letter required"                         = "Nomination letter is required",
  "Self-nomination allowed"                 = "Self-nomination is allowed",
  "Award contact provided"                  = "Award contact point is provided",
  "Award integrity mentioned"               = "Award integrity mentioned",
  "Inclusivity statement"                   = "Inclusivity statement or encouragement is provided",
  "Process transparency"                    = "Process is transparent",
  "Feedback availability"                   = "Feedback is available",
  "Criteria transparency"                   = "Assessment criteria are detailed out",
  "Award impact metrics mentioned"          = "Impact metrics are mentioned in criteria",
  "Award impact metrics only"               = "Impact metrics are only criteria",
  "Valuing Open Science"                    = "Open Science practices are valued",
  "Award cash"                              = "Award cash prize is offered"
)

# Update transparency_vars to follow this exact order (instead of the original order)
transparency_vars <- names(variable_order_labels)


#### 2.a Follow-up study only descriptive stats table ####

comparison_tbl_followup <- combined_df %>%
  filter(time == "after") %>%
  select(record_nr, all_of(transparency_vars)) %>%
  pivot_longer(
    cols      = all_of(transparency_vars),
    names_to  = "variable",
    values_to = "response"
  ) %>%
  mutate(response = str_to_lower(str_trim(response))) %>%
  count(variable, response) %>%
  arrange(variable, response)

comparison_tbl_prop_followup <- comparison_tbl_followup %>%
  group_by(variable) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

comparison_tbl_prop_followup %>%
  print(n = Inf)

#### 2.b Count yes/no/etc. for each variable, across all four groups ####

comparison_tbl <- combined_df %>%
  select(record_nr, group, time, all_of(transparency_vars)) %>%
  pivot_longer(
    cols      = all_of(transparency_vars),
    names_to  = "variable",
    values_to = "response"
  ) %>%
  count(variable, group, response) %>%
  arrange(variable, group, response)

comparison_tbl_prop <- comparison_tbl %>%
  group_by(variable, group) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

comparison_tbl_prop %>%
  print(n = Inf)

# Sanity check: proportions should sum to 1 within each variable/group
comparison_tbl_prop %>%
  group_by(variable, group) %>%
  summarise(total_prop = sum(prop), .groups = "drop") %>%
  print(n = Inf)


#### Wide summary table: Variable x Response, columns = the 4 groups ####

summary_table_wide <- comparison_tbl %>%
  mutate(
    group_label = case_when(
      group == "wolf-before" ~ "Control Before",
      group == "wolf-after"  ~ "Control After",
      group == "bear-before" ~ "Prodding Before",
      group == "bear-after"  ~ "Prodding After"
    ),
    group_label = factor(group_label,
                         levels = c("Control Before", "Control After",
                                    "Prodding Before", "Prodding After")),
    response = factor(response,
                      levels = c("yes", "no", "not available", "not applicable"),
                      labels = c("Yes", "No", "Not available", "Not applicable")),
    variable = factor(variable, levels = names(variable_order_labels))
  ) %>%
  select(variable, response, group_label, n) %>%
  pivot_wider(
    names_from  = group_label,
    values_from = n,
    values_fill = 0   # combos with zero awards won't otherwise appear
  ) %>%
  arrange(variable, response)

print(summary_table_wide, n = Inf)
write_xlsx(summary_table_wide, here("outputs", "S9_Table.xlsx"))

#### 3. Add display labels/ordering for plotting ####
# `group` is already an ordered factor (wolf-before/wolf-after/bear-before/
# bear-after) from data_preparation.R -- no need to re-level it here. We just
# derive the Control/Prodding display label directly from those levels.

comparison_tbl_prop <- comparison_tbl_prop %>%
  mutate(
    response = factor(response,
                      levels = c("yes", "no", "not available", "not applicable"),
                      labels = c("Yes", "No", "Not available", "Not applicable")),
    group_label = factor(
      case_when(
        group == "wolf-before" ~ "Control: before",
        group == "wolf-after"  ~ "Control: after",
        group == "bear-before" ~ "Prodding: before",
        group == "bear-after"  ~ "Prodding: after"
      ),
      levels = c("Control: before", "Control: after", "Prodding: before", "Prodding: after")
    ),
    variable = factor(variable, levels = names(variable_order_labels))
  )

comparison_tbl_prop


#### 4. Create Panel A (Award characteristics) and Panel B (Award criteria) ####
# Matches the original manuscript's Fig 3A / Fig 3B split. Award cash has no
# home in the original Fig 3 (it's Fig 6A in the source paper) -- grouped
# into Panel B here since a third panel wasn't requested.

response_colours <- c(
  "Yes"            = "#f2c45f",
  "No"             = "#8cc5e3",
  "Not available"  = "#5e4c5f",
  "Not applicable" = "#d9d9d9"
)

text_size <- 22

panel_a_vars <- c(
  "Flexibility of the eligibility criteria", "Assessor transparency",
  "Letter required", "Self-nomination allowed", "Award contact provided",
  "Award integrity mentioned", "Inclusivity statement", "Process transparency",
  "Feedback availability"
)

panel_b_vars <- c(
  "Criteria transparency", "Award impact metrics mentioned",
  "Award impact metrics only", "Valuing Open Science"
)

shared_theme <- theme_bw() +
  theme(
    axis.text.x       = element_text(angle = 45, hjust = 1, size = text_size),
    axis.title.y      = element_text(size = text_size),
    axis.text.y       = element_text(size = text_size),
    strip.text        = element_text(size = text_size, face = "plain"),
    strip.background  = element_blank(),
    legend.position   = "bottom",
    legend.text       = element_text(size = text_size),
    legend.title      = element_blank(),
    legend.key.size   = unit(1.1, "cm"),
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),
    legend.margin     = margin(t = 20, b = 0, l = 0, r = 0),
    legend.key.spacing.x = unit(0.9, "cm")
  )

wrapped_labels <- function(x) str_wrap(variable_order_labels[x], width = 25)

plot_a <- comparison_tbl_prop %>%
  filter(variable %in% panel_a_vars) %>%
  mutate(variable = factor(variable, levels = panel_a_vars)) %>%
  ggplot(aes(x = group_label, y = prop, fill = response)) +
  geom_bar(stat = "identity", position = "stack") +
  facet_wrap(~ variable, ncol = 3, labeller = as_labeller(wrapped_labels)) +
  scale_fill_manual(values = response_colours) +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(x = NULL, y = "Proportion", fill = "Response") +
  shared_theme
plot_a

plot_b <- comparison_tbl_prop %>%
  filter(variable %in% panel_b_vars) %>%
  mutate(variable = factor(variable, levels = panel_b_vars)) %>%
  ggplot(aes(x = group_label, y = prop, fill = response)) +
  geom_bar(stat = "identity", position = "stack") +
  facet_wrap(~ variable, ncol = 2, labeller = as_labeller(wrapped_labels)) +
  scale_fill_manual(values = response_colours) +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(x = NULL, y = "Proportion", fill = "Response") +
  shared_theme
plot_b

ggsave(here("figures", "transparency_comparison_characteristics.png"),
       plot = plot_a, width = 17, height = 17, dpi = 300)

ggsave(here("figures", "transparency_comparison_criteria.png"),
       plot = plot_b, width = 14, height = 14, dpi = 300)


# =============================================================================
# PART C -- WORD COUNT IN AWARD DESCRIPTIONS
# =============================================================================

#### 5. Word counts per award per timepoint ####
# has_description flags placeholder text ("not available") so it can be
# excluded wherever a summary should reflect only awards that actually HAD a
# description (used in Part E). The raw word_count column intentionally
# includes these placeholder rows (str_count() will just count "not"/
# "available" as 2 words) -- this matches the original study's Fig 1C-style
# histogram, which plots the full distribution including near-zero entries.

# Computed from the full description text before de-identification
# (00_make_public_data.R); same definitions as below:
#   word_count      = str_count(`Information text`, "\\w+")
#   has_description = `Information text` != "not available"
word_counts <- readRDS(here("data_public", "word_counts_public.rds"))

word_counts %>%
  select(record_nr, group, time, word_count) %>%
  print(n = 10)


#### 6. Compare word counts before vs. after, per award ####

word_count_diff <- word_counts %>%
  select(record_nr, time, word_count) %>%
  pivot_wider(names_from = time, values_from = word_count) %>%
  mutate(
    difference = after - before,
    abs_diff   = abs(difference),
    direction  = case_when(
      difference > 0  ~ "more words after",
      difference < 0  ~ "fewer words after",
      difference == 0 ~ "no change"
    )
  ) %>%
  arrange(as.numeric(record_nr))

word_count_diff %>% count(direction)

# Awards with FEWER words after the follow-up -- flagged for manual review
check_diff <- word_count_diff %>%
  filter(difference < 0) %>%
  arrange(difference, record_nr)

# write_xlsx(check_diff, here("outputs", "BP_awards_word_count_diff_flagged.xlsx"))

word_count_diff %>%
  filter(direction != "no change") %>%
  select(record_nr, before, after, difference, direction) %>%
  print(n = Inf)


#### 7. Median word count, matching original paper's "median 123 words" framing ####

word_counts_labeled <- word_counts %>%
  mutate(
    group_label = case_when(
      group %in% c("wolf-before", "wolf-after") ~ "Control",
      group %in% c("bear-before", "bear-after") ~ "Prodding"
    ),
    time_label = factor(
      case_when(
        time == "before" ~ "Previous assessment",
        time == "after"  ~ "Follow-up"
      ),
      levels = c("Previous assessment", "Follow-up")
    )
  )

median_words_overall <- word_counts_labeled %>%
  group_by(time_label) %>%
  summarise(
    n_awards     = n(),
    median_words = median(word_count, na.rm = TRUE),
    mean_words   = round(mean(word_count, na.rm = TRUE), 1),
    min_words    = min(word_count, na.rm = TRUE),
    max_words    = max(word_count, na.rm = TRUE),
    .groups = "drop"
  )
print(median_words_overall)

median_words_by_group <- word_counts_labeled %>%
  group_by(group_label, time_label) %>%
  summarise(
    n_awards     = n(),
    median_words = median(word_count, na.rm = TRUE),
    mean_words   = round(mean(word_count, na.rm = TRUE), 1),
    min_words    = min(word_count, na.rm = TRUE),
    max_words    = max(word_count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(group_label, time_label)
print(median_words_by_group)


#### 8. Fig 1C-style histograms: distribution of word counts ####

ggplot(word_counts_labeled, aes(x = word_count)) +
  geom_histogram(binwidth = 25, fill = "black", color = "white") +
  facet_wrap(~ time_label, ncol = 1) +
  labs(x = "Number of words in award description", y = "Award count") +
  theme_bw() +
  theme(
    strip.background  = element_blank(),
    strip.text        = element_text(face = "bold"),
    panel.grid.minor  = element_blank()
  )

ggsave(here("figures", "word_count_distribution.png"), width = 7, height = 7, dpi = 300)

ggplot(word_counts_labeled, aes(x = word_count, fill = group_label)) +
  geom_histogram(binwidth = 25, position = "identity", alpha = 0.5, color = "white") +
  facet_wrap(~ time_label, ncol = 1) +
  scale_fill_manual(values = c("Control" = "#8cc5e3", "Prodding" = "#f2c45f")) +
  labs(x = "Number of words in award description", y = "Award count", fill = NULL) +
  theme_bw() +
  theme(
    strip.background  = element_blank(),
    strip.text        = element_text(face = "bold"),
    panel.grid.minor  = element_blank(),
    legend.position   = "bottom"
  )

ggsave(here("figures", "word_count_distribution_by_group.png"), width = 7, height = 7, dpi = 300)


# =============================================================================
# PART D -- ELIGIBILITY, INCLUSIVITY & DESCRIPTION SUMMARIES (185 active awards)
# =============================================================================
# Connects to original study's: "21 (81% out of 26) did not mention whether
# eligibility can be extended... and only 5 did (19%)" and "only 2 awards (1%)
# provided inclusivity statements".

# group_label/time_label derived directly from the group/time factor levels
# set in data_preparation.R -- no string-matching (str_detect) needed.
group_time_labels <- function(df) {
  df %>%
    mutate(
      group_label = case_when(
        group %in% c("wolf-before", "wolf-after") ~ "Control",
        group %in% c("bear-before", "bear-after") ~ "Prodding"
      ),
      time_label = factor(
        case_when(
          time == "before" ~ "Previous assessment",
          time == "after"  ~ "Follow-up study"
        ),
        levels = c("Previous assessment", "Follow-up study")
      )
    )
}


#### 10. Target career stage ####

career_stage_overall <- combined_df %>%
  count(`Target career stage of eligible applicants`, name = "n") %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  arrange(desc(n))
print(career_stage_overall, n = Inf)

career_stage_by_group_time <- combined_df %>%
  group_time_labels() %>%
  count(group_label, time_label, `Target career stage of eligible applicants`, name = "n") %>%
  group_by(group_label, time_label) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  arrange(group_label, time_label, desc(n))
print(career_stage_by_group_time, n = Inf)

career_stage_by_group_time %>%
  filter(time_label == "Follow-up study") %>%
  group_by(`Target career stage of eligible applicants`) %>%
  summarise(n = sum(n)) %>%
  arrange(desc(n))


#### Wide summary table: Target career stage x group/time ####

career_stage_wide <- combined_df %>%
  group_time_labels() %>%
  count(group_label, time_label, `Target career stage of eligible applicants`, name = "n") %>%
  mutate(
    group_time_label = case_when(
      group_label == "Control"  & time_label == "Previous assessment" ~ "Control Before",
      group_label == "Control"  & time_label == "Follow-up study"     ~ "Control After",
      group_label == "Prodding" & time_label == "Previous assessment" ~ "Prodding Before",
      group_label == "Prodding" & time_label == "Follow-up study"     ~ "Prodding After"
    ),
    group_time_label = factor(group_time_label,
                              levels = c("Control Before", "Control After",
                                         "Prodding Before", "Prodding After"))
  ) %>%
  select(`Target career stage of eligible applicants`, group_time_label, n) %>%
  pivot_wider(
    names_from  = group_time_label,
    values_from = n,
    values_fill = 0
  ) %>%
  # Order rows by overall total (most common career-stage category first)
  mutate(row_total = rowSums(across(where(is.numeric)))) %>%
  arrange(desc(row_total)) %>%
  select(-row_total)

print(career_stage_wide, n = Inf)

# write_xlsx(career_stage_wide, here("models", "BP_awards_career_stage_wide.xlsx"))

#### Monetary benefits: range of cash prizes among follow-up awards ####

cash_range <- combined_df %>%
  group_time_labels() %>%
  filter(time_label == "Follow-up study") %>%
  mutate(
    cash_response = str_to_lower(str_trim(`Award cash`)),
    cash_amount   = as.numeric(`Award cash max USD per person`)
  ) %>%
  filter(cash_response == "yes")

message("Awards with cash = yes: ", nrow(cash_range))  # 95, out of 185 = 51.4%

message("Of these, awards with a numeric amount recorded: ", sum(!is.na(cash_range$cash_amount)))

cash_summary <- cash_range %>%
  filter(!is.na(cash_amount)) %>%
  summarise(
    n_with_amount = n(),
    min_usd = min(cash_amount, na.rm = TRUE),
    max_usd = max(cash_amount, na.rm = TRUE),
    median_usd = median(cash_amount, na.rm = TRUE)
  )

print(cash_summary)


#### 11. Flexibility of the eligibility criteria ####

flexibility_overall_all <- combined_df %>%
  mutate(response = str_to_lower(str_trim(`Flexibility of the eligibility criteria`))) %>%
  count(response, name = "n") %>%
  mutate(pct_of_all = round(100 * n / sum(n), 1))
print(flexibility_overall_all)

# Restricted to awards where a time limit actually applied (yes/no only) --
# mirrors the original study's denominator of 26 awards
flexibility_applicable_overall <- combined_df %>%
  mutate(response = str_to_lower(str_trim(`Flexibility of the eligibility criteria`))) %>%
  filter(response %in% c("yes", "no")) %>%
  count(response, name = "n") %>%
  mutate(pct_of_applicable = round(100 * n / sum(n), 1))
print(flexibility_applicable_overall)

flexibility_by_group_time <- combined_df %>%
  mutate(response = str_to_lower(str_trim(`Flexibility of the eligibility criteria`))) %>%
  group_time_labels() %>%
  filter(response %in% c("yes", "no")) %>%
  count(group_label, time_label, response, name = "n") %>%
  group_by(group_label, time_label) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  arrange(group_label, time_label, response)
print(flexibility_by_group_time, n = Inf)


#### 12. Inclusivity statement ####

inclusivity_overall <- combined_df %>%
  mutate(response = str_to_lower(str_trim(`Inclusivity statement`))) %>%
  filter(response %in% c("yes", "no")) %>%
  count(response, name = "n") %>%
  mutate(pct = round(100 * n / sum(n), 1))
print(inclusivity_overall)

inclusivity_by_group_time <- combined_df %>%
  mutate(response = str_to_lower(str_trim(`Inclusivity statement`))) %>%
  group_time_labels() %>%
  filter(response %in% c("yes", "no")) %>%
  count(group_label, time_label, response, name = "n") %>%
  group_by(group_label, time_label) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  arrange(group_label, time_label, response)
print(inclusivity_by_group_time, n = Inf)


#### 13. Description availability & word counts, restricted to real descriptions ####
# Connects to original study's "median 123 words" and "5% of eligible awards
# had no descriptions". Unlike Part C's word_counts_labeled (which includes
# placeholder "not available" rows to match the original Fig 1C-style full
# distribution), the summaries below use `has_description` to restrict to
# awards that actually had a description -- a different, narrower denominator
# used deliberately for these specific original-study comparisons.

no_description_summary <- word_counts %>%
  group_time_labels() %>%
  mutate(has_no_description = !has_description) %>%
  group_by(time_label) %>%
  summarise(
    n_total             = n(),
    n_no_description    = sum(has_no_description, na.rm = TRUE),
    pct_no_description  = round(100 * n_no_description / n_total, 1),
    .groups = "drop"
  )
print(no_description_summary)

word_counts_summary_overall <- word_counts %>%
  group_time_labels() %>%
  filter(has_description) %>%
  group_by(time_label) %>%
  summarise(
    n_awards     = n(),
    median_words = median(word_count),
    mean_words   = round(mean(word_count), 1),
    min_words    = min(word_count),
    max_words    = max(word_count),
    .groups = "drop"
  )
print(word_counts_summary_overall)

word_counts_summary_by_group <- word_counts %>%
  group_time_labels() %>%
  filter(has_description) %>%
  group_by(group_label, time_label) %>%
  summarise(
    n_awards     = n(),
    median_words = median(word_count),
    mean_words   = round(mean(word_count), 1),
    min_words    = min(word_count),
    max_words    = max(word_count),
    .groups = "drop"
  ) %>%
  arrange(group_label, time_label)
print(word_counts_summary_by_group, n = Inf)


# =============================================================================
# PART E -- TEXT MINING OF AWARD DESCRIPTIONS (mirrors original study's Fig 4)
# =============================================================================

#### 14. Tokenise, stem, and drop stopwords ####
# Every award description becomes one word per row. Awards with no
# description at all ("not available") are dropped, everything is
# lowercased, common filler words are removed, and each remaining word is
# reduced to its root form (e.g. "outstanding"/"outstandingly" -> "outstand").

# Tokenised, stopword-filtered and stemmed from the full text in
# 00_make_public_data.R, using exactly the steps described above, then
# restricted to the 18 stems in specific_words (rigor and rigour separate).
# The full text is not shared, so word_freq_overall lists only these stems.
description_tokens <- readRDS(here("data_public", "tokens_public.rds")) %>%
  group_time_labels()

word_freq_overall <- description_tokens %>% count(word, sort = TRUE)
print(word_freq_overall, n = 30)


#### 15. Fixed word list, with rigor/rigour merged in place ####

specific_words <- c("best", "outstand", "origin", "impact", "excel",
                    "signific", "merit", "novel", "innov", "creativ",
                    "rigor", "rigour", "replic", "trust", "transparen",
                    "robust", "reproduc", "reliab")

# Same list, rigor/rigour combined into one entry, kept in its original
# position -- this is the authoritative order used everywhere below
word_order_merged <- c("best", "outstand", "origin", "impact", "excel",
                       "signific", "merit", "novel", "innov", "creativ",
                       "rigor/rigour", "replic", "trust", "transparen",
                       "robust", "reproduc", "reliab")

# "buzzword" = generic excellence language, "quality" = transparency/robustness language
buzzword_stems <- c("best", "outstand", "origin", "impact", "excel",
                    "signific", "merit", "novel", "innov", "creativ")

word_categories <- tibble(
  Words    = word_order_merged,
  category = if_else(Words %in% buzzword_stems, "buzzword", "quality")
)
print(word_categories)   # check: 10 buzzword, 7 quality; "creativ" = buzzword


#### 16. Count how often each word appears, two ways ####

# Every single mention -- an award repeating a word several times adds several
count_all_mentions <- specific_words %>%
  map_int(~ sum(description_tokens$word == .x))

# Each award counted once per word, regardless of how many times it repeats it
mentions_per_award <- description_tokens %>%
  distinct(record_nr, time, word) %>%
  count(word, name = "n_awards_mentioning")

count_once_per_award <- specific_words %>%
  map_int(~ {
    val <- mentions_per_award$n_awards_mentioning[mentions_per_award$word == .x]
    if (length(val) == 0) 0L else val
  })

words_df <- tibble(
  Words      = specific_words,
  Count_all  = count_all_mentions,
  Count_once = count_once_per_award
)

# Combine "rigor"/"rigour" into one row, restore the exact requested order
words_df <- words_df %>%
  filter(Words %in% c("rigor", "rigour")) %>%
  summarise(Words = "rigor/rigour", across(c(Count_all, Count_once), sum)) %>%
  bind_rows(words_df %>% filter(!Words %in% c("rigor", "rigour")), .) %>%
  mutate(Words = factor(Words, levels = word_order_merged)) %>%
  arrange(Words) %>%
  mutate(Words = as.character(Words)) %>%
  left_join(word_categories, by = "Words")

print(words_df)   # row order matches word_order_merged exactly


#### 17. Build the two-panel figure (equivalent of original study's Fig 4A/4B) ####
# Bars stay black; the buzzword/quality category is drawn as a background
# band behind each word's row. Word order follows the FIXED list (best ->
# reliab, top to bottom), not sorted by count.

category_colours <- c("buzzword" = "#CC79A7", "quality" = "#009E73")

# rev() is needed because coord_flip() puts the FIRST factor level at the
# bottom of the plot -- reversing here makes "best" appear at the top
word_order_for_plot <- rev(word_order_merged)

shading_A <- words_df %>%
  mutate(word_factor = factor(Words, levels = word_order_for_plot)) %>%
  mutate(pos = as.integer(word_factor)) %>%
  select(Words, word_factor, pos, category)

fig_word_freq_A <- words_df %>%
  mutate(Words = factor(Words, levels = word_order_for_plot)) %>%
  ggplot(aes(x = Words, y = Count_all)) +
  geom_rect(data = shading_A,
            aes(xmin = pos - 0.5, xmax = pos + 0.5, ymin = -Inf, ymax = Inf, fill = category),
            inherit.aes = FALSE, alpha = 0.2) +
  geom_col(width = 0.8, fill = "black") +
  coord_flip() +
  scale_fill_manual(values = category_colours, guide = "none") +
  theme_bw() +
  labs(x = "Word stem", y = "Count of all mentions") +
  theme(axis.title.x = element_text(size = 10), panel.grid.minor = element_blank()) +
  scale_y_continuous(limits = c(0, 400), breaks = seq(0, 400, 100), expand = c(0, 0))
fig_word_freq_A

fig_word_freq_B <- words_df %>%
  mutate(Words = factor(Words, levels = word_order_for_plot)) %>%
  ggplot(aes(x = Words, y = Count_once)) +
  geom_rect(data = shading_A,
            aes(xmin = pos - 0.5, xmax = pos + 0.5, ymin = -Inf, ymax = Inf, fill = category),
            inherit.aes = FALSE, alpha = 0.2) +
  geom_col(width = 0.8, fill = "black", alpha = 0.7) +
  coord_flip() +
  scale_fill_manual(values = category_colours, guide = "none") +
  theme_bw() +
  labs(x = "", y = "Count of first mention per award") +
  scale_x_discrete(labels = NULL) +
  theme(axis.title.x = element_text(size = 10), panel.grid.minor = element_blank()) +
  scale_y_continuous(limits = c(0, 400), breaks = seq(0, 400, 100), expand = c(0, 0))

fig_word_freq_combined <- fig_word_freq_A + fig_word_freq_B +
  plot_layout(ncol = 2, nrow = 1) +
  plot_annotation(tag_levels = "A")
fig_word_freq_combined

ggsave(here("figures", "word_frequency_AB.png"),
       plot = fig_word_freq_combined, width = 18, height = 8,
       units = "cm", dpi = 300, bg = "white")


#### 18. Same 17 words, split into previous-assessment vs. follow-up panels ####
# NOTE: the original script built a "quick" version of this table+plot here,
# then rebuilt it more completely a few lines later (with both Count_all and
# Count_once) for the final combined figure -- the quick version was fully
# superseded, so it's been removed and we go straight to the complete version.

count_all_by_time <- description_tokens %>%
  mutate(word = if_else(word %in% c("rigor", "rigour"), "rigor/rigour", word)) %>%
  filter(word %in% word_order_merged) %>%
  count(time_label, word, name = "Count_all")

count_once_by_time <- description_tokens %>%
  mutate(word = if_else(word %in% c("rigor", "rigour"), "rigor/rigour", word)) %>%
  filter(word %in% word_order_merged) %>%
  distinct(record_nr, time_label, word) %>%
  count(time_label, word, name = "Count_once")

words_df_by_time <- count_all_by_time %>%
  full_join(count_once_by_time, by = c("time_label", "word")) %>%
  complete(time_label, word = word_order_merged, fill = list(Count_all = 0, Count_once = 0)) %>%
  left_join(word_categories, by = c("word" = "Words")) %>%
  mutate(
    word = factor(word, levels = word_order_for_plot),
    pos  = as.integer(word),
    time_label = if_else(time_label == "Follow-up", "Follow-up study", time_label)
  )

print(words_df_by_time, n = Inf)

print(words_df)

# Total mentions of buzzword vs. quality-category words, by timepoint.
# NOTE: in the original script this was computed BEFORE words_df_by_time
# existed (an object-not-found bug) -- moved here, after it's built.
category_totals_by_time <- words_df_by_time %>%
  group_by(time_label, category) %>%
  summarise(
    total_all_mentions   = sum(Count_all),
    total_once_per_award = sum(Count_once),
    .groups = "drop"
  ) %>%
  arrange(time_label, category)
print(category_totals_by_time)


#### 19. Panel set 1: count of ALL mentions, split by timepoint ####

fig_by_time_all <- ggplot(words_df_by_time, aes(x = word, y = Count_all)) +
  geom_rect(aes(xmin = pos - 0.5, xmax = pos + 0.5, ymin = -Inf, ymax = Inf, fill = category),
            alpha = 0.2) +
  geom_col(fill = "black") +
  coord_flip() +
  facet_wrap(~ time_label) +
  scale_fill_manual(values = category_colours, guide = "none") +
  theme_bw() +
  labs(x = "Word stem", y = "Count of all mentions") +
  theme(
    panel.grid.minor  = element_blank(),
    strip.background  = element_rect(fill = "white", colour = "black"),
    strip.text        = element_text(colour = "black")
  ) +
  scale_y_continuous(limits = c(0, 200), breaks = seq(0, 200, 50))


#### 20. Panel set 2: count of first mention per award, split by timepoint ####

fig_by_time_once <- ggplot(words_df_by_time, aes(x = word, y = Count_once)) +
  geom_rect(aes(xmin = pos - 0.5, xmax = pos + 0.5, ymin = -Inf, ymax = Inf, fill = category),
            alpha = 0.2) +
  geom_col(fill = "black", alpha = 0.7) +
  coord_flip() +
  facet_wrap(~ time_label) +
  scale_fill_manual(values = category_colours, guide = "none") +
  theme_bw() +
  labs(x = "Word stem", y = "Count of first mention per award") +
  theme(
    panel.grid.minor  = element_blank(),
    strip.background  = element_rect(fill = "white", colour = "black"),
    strip.text        = element_text(colour = "black")
  ) +
  scale_y_continuous(limits = c(0, 200), breaks = seq(0, 200, 50))


#### 21. Combine into one 2x2 figure: row 1 = all mentions, row 2 = first mention ####

fig_by_time_combined <- fig_by_time_all / fig_by_time_once +
  plot_layout(heights = c(1, 1)) +
  plot_annotation(tag_levels = "A")
fig_by_time_combined

ggsave(here("figures", "word_frequency_by_time_4panel.png"),
       plot = fig_by_time_combined, width = 18, height = 22, units = "cm", dpi = 300, bg = "white")


#### Prodding-group awards where any transparency variable changed before -> after ####

prodding_changes <- combined_df %>%
  filter(group %in% c("bear-before", "bear-after")) %>%
  select(record_nr, time, all_of(transparency_vars)) %>%
  pivot_longer(cols = all_of(transparency_vars), names_to = "variable", values_to = "response") %>%
  pivot_wider(names_from = time, values_from = response) %>%
  mutate(changed = before != after) %>%
  filter(changed) %>%
  arrange(as.numeric(record_nr), variable)

print(prodding_changes, n = Inf)

# One row per award that had ANY change (regardless of how many variables changed)
prodding_awards_with_change <- prodding_changes %>%
  distinct(record_nr) %>%
  arrange(as.numeric(record_nr))

message("Prodding awards with at least one changed characteristic: ",
        nrow(prodding_awards_with_change))
print(prodding_awards_with_change, n = Inf)

# Bonus: how many variables changed per award, most-changed first
prodding_change_counts <- prodding_changes %>%
  count(record_nr, name = "n_variables_changed") %>%
  arrange(desc(n_variables_changed))
print(prodding_change_counts, n = Inf)


# 1. Overall direction of changes (e.g., increased vs. decreased transparency)
change_direction_summary <- prodding_changes %>%
  mutate(transition = paste(before, "->", after)) %>%
  count(transition, name = "count") %>%
  mutate(percentage = round(count / sum(count) * 100, 1)) %>%
  arrange(desc(count))

message("--- Summary: Direction of Variable Changes ---")
print(change_direction_summary)

# 2. Most frequently changed transparency variables across all awards
variable_change_summary <- prodding_changes %>%
  count(variable, name = "times_changed") %>%
  mutate(pct_of_total_changes = round(times_changed / sum(times_changed) * 100, 1)) %>%
  arrange(desc(times_changed))

message("--- Summary: Most Frequently Changed Variables ---")
print(variable_change_summary)

# 3. Combined breakdown: Variable vs. Transition Type
detailed_variable_summary <- prodding_changes %>%
  count(variable, before, after, name = "count") %>%
  arrange(variable, desc(count))

message("--- Detailed Summary: Changes per Variable ---")
print(detailed_variable_summary, n = Inf)


#### Full before/after comparison for 8 specific awards who replied ####

# Record numbers of the 8 intervention-group awards whose organisations replied
awards_of_interest <- c("68", "76", "88", "112", "120", "136", "144", "192")

# Sanity check: all 8 present (prints character(0) if so)
setdiff(awards_of_interest, as.character(combined_df$record_nr))

awards_of_interest_comparison <- combined_df %>%
  filter(as.character(record_nr) %in% awards_of_interest) %>%
  select(record_nr, time, all_of(transparency_vars)) %>%
  pivot_longer(cols = all_of(transparency_vars), names_to = "variable", values_to = "response") %>%
  pivot_wider(names_from = time, values_from = response) %>%
  mutate(changed = before != after) %>%
  arrange(as.numeric(record_nr), variable)

# Full comparison, every variable, every one of the 8 awards
print(awards_of_interest_comparison, n = Inf)

# Just the changes, for a quick scan
awards_of_interest_comparison %>%
  filter(changed) %>%
  print(n = Inf)






#### 4. Create Figure 1 (Award characteristics) and Figure 2 (Award criteria) ####
# Bars are placed on a numeric x-axis so the Control and Prodded pairs can be
# separated by a visible gap. Each bar is labelled Before/After (bottom axis);
# the group name is shown once above each pair (top/secondary axis).

response_colours <- c(
  "Yes"            = "#f2c45f",
  "No"             = "#8cc5e3",
  "Not available"  = "#5e4c5f",
  "Not applicable" = "#d9d9d9"
)

text_size <- 22

# x positions: gap of 1.5 between the two groups (instead of 1)
x_positions <- c("wolf-before" = 1, "wolf-after" = 2,
                 "bear-before" = 3.5, "bear-after" = 4.5)
group_centres <- c(1.5, 4)          # midpoints of each pair, for group labels
group_divider <- 2.75               # dashed line between the groups

comparison_tbl_plot <- comparison_tbl_prop %>%
  mutate(x_pos = unname(x_positions[as.character(group)]))

panel_a_vars <- c(
  "Flexibility of the eligibility criteria", "Assessor transparency",
  "Letter required", "Self-nomination allowed", "Award contact provided",
  "Award integrity mentioned", "Inclusivity statement", "Process transparency",
  "Feedback availability"
)

panel_b_vars <- c(
  "Criteria transparency", "Award impact metrics mentioned",
  "Award impact metrics only", "Valuing Open Science"
)

shared_x_scale <- scale_x_continuous(
  breaks   = unname(x_positions),
  labels   = c("Before", "After", "Before", "After"),
  expand   = expansion(add = 0.6),
  sec.axis = dup_axis(breaks = group_centres,
                      labels = c("Control", "Prodded"))
)

shared_theme <- theme_bw() +
  theme(
    axis.text.x.bottom   = element_text(size = text_size, colour = "black"),
    axis.text.x.top      = element_text(size = text_size, colour = "black",
                                        face = "bold"),
    axis.ticks.x.top     = element_blank(),
    axis.title.y         = element_text(size = text_size),
    axis.text.y          = element_text(size = text_size, colour = "black"),
    strip.text           = element_text(size = text_size, face = "plain"),
    strip.background     = element_blank(),
    legend.position      = "top",
    legend.text          = element_text(size = text_size),
    legend.title         = element_blank(),
    legend.key.size      = unit(1.1, "cm"),
    panel.grid.major     = element_blank(),
    panel.grid.minor     = element_blank(),
    panel.spacing        = unit(1.5, "lines"),
    legend.margin        = margin(t = 20, b = 0, l = 0, r = 0),
    legend.key.spacing.x = unit(0.9, "cm")
  )

wrapped_labels <- function(x) str_wrap(variable_order_labels[x], width = 25)

make_panel <- function(vars, ncol) {
  comparison_tbl_plot %>%
    filter(variable %in% vars) %>%
    mutate(variable = factor(variable, levels = vars)) %>%
    ggplot(aes(x = x_pos, y = prop, fill = response)) +
    geom_col(width = 0.85, position = "stack") +
    geom_vline(xintercept = group_divider, linetype = "dashed",
               colour = "grey50", linewidth = 0.4) +
    facet_wrap(~ variable, ncol = ncol, axes = "all_x",
               labeller = as_labeller(wrapped_labels)) +
    scale_fill_manual(values = response_colours) +
    shared_x_scale +
    scale_y_continuous(labels = scales::percent_format(),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(x = NULL, y = "Proportion", fill = "Response") +
    shared_theme
}

plot_a <- make_panel(panel_a_vars, ncol = 3)
plot_b <- make_panel(panel_b_vars, ncol = 2)
plot_a
plot_b

ggsave(here("figures", "transparency_comparison_characteristics2.png"),
       plot = plot_a, width = 17, height = 18, dpi = 300)

ggsave(here("figures", "transparency_comparison_criteria2.png"),
       plot = plot_b, width = 14, height = 14, dpi = 300)



#### 4. Create Figure 1 (Award characteristics) and Figure 2 (Award criteria) ####
# Bars are placed on a numeric x-axis so the Control and Prodded pairs can be
# separated by a visible gap. Each bar is labelled Before/After (x-axis), and
# the group name is printed once beneath each pair (text drawn outside the
# panel with clip = "off").

response_colours <- c(
  "Yes"            = "#f2c45f",
  "No"             = "#8cc5e3",
  "Not available"  = "#5e4c5f",
  "Not applicable" = "#d9d9d9"
)

text_size <- 26

# x positions: gap of 1.5 between the two groups (instead of 1)
x_positions <- c("wolf-before" = 1, "wolf-after" = 2,
                 "bear-before" = 3.5, "bear-after" = 4.5)
group_divider <- 2.75               # dashed line between the groups

# Group labels beneath each pair. group_label_y is in data units (0 = bottom
# of panel, 1 = top); make it more negative if the labels overlap
# "Before/After", less negative if they sit too far below.
group_label_y <- -0.12
group_labels_df <- tibble(
  x_pos = c(1.5, 3.9),
  label = c("Control", "Intervention")
)

comparison_tbl_plot <- comparison_tbl_prop %>%
  mutate(x_pos = unname(x_positions[as.character(group)]))

panel_a_vars <- c(
  "Flexibility of the eligibility criteria", "Assessor transparency",
  "Letter required", "Self-nomination allowed", "Award contact provided",
  "Award integrity mentioned", "Inclusivity statement", "Process transparency",
  "Feedback availability"
)

panel_b_vars <- c(
  "Criteria transparency", "Award impact metrics mentioned",
  "Award impact metrics only", "Valuing Open Science"
)

shared_theme <- theme_bw() +
  theme(
    axis.text.x          = element_text(size = text_size, colour = "black"),
    axis.title.y         = element_text(size = text_size),
    axis.text.y          = element_text(size = text_size, colour = "black"),
    strip.text           = element_text(size = text_size, face = "plain"),
    strip.background     = element_blank(),
    legend.position      = "top",
    legend.text          = element_text(size = text_size),
    legend.title         = element_blank(),
    legend.key.size      = unit(1.2, "cm"),
    panel.grid.major     = element_blank(),
    panel.grid.minor     = element_blank(),
    panel.spacing.x      = unit(1.5, "lines"),
    panel.spacing.y      = unit(4, "lines"),   # room for the group labels
    plot.margin          = margin(10, 10, 40, 10),
    legend.margin        = margin(t = 0, b = 0, l = 0, r = 0),
    legend.key.spacing.x = unit(0.9, "cm"),
    legend.box.spacing   = unit(3, "lines"),   # gap between panels and legend
  )

wrapped_labels <- function(x) str_wrap(variable_order_labels[x], width = 25)

make_panel <- function(vars, ncol) {
  comparison_tbl_plot %>%
    filter(variable %in% vars) %>%
    mutate(variable = factor(variable, levels = vars)) %>%
    ggplot(aes(x = x_pos, y = prop, fill = response)) +
    geom_col(width = 0.85, position = "stack") +
    geom_vline(xintercept = group_divider, linetype = "dashed",
               colour = "grey50", linewidth = 0.4) +
    # group_labels_df has no `variable` column, so it repeats in every panel
    geom_text(data = group_labels_df,
              aes(x = x_pos, y = group_label_y, label = label),
              inherit.aes = FALSE, vjust = 1, fontface = "bold",
              size = text_size / .pt) +
    facet_wrap(~ variable, ncol = ncol, axes = "all_x",
               labeller = as_labeller(wrapped_labels)) +
    scale_fill_manual(values = response_colours) +
    scale_x_continuous(
      breaks = unname(x_positions),
      labels = c("Before", "After", "Before", "After"),
      expand = expansion(add = 0.6)
    ) +
    scale_y_continuous(labels = scales::percent_format(),
                       expand = expansion(mult = c(0, 0.02))) +
    coord_cartesian(ylim = c(0, 1), clip = "off") +
    labs(x = NULL, y = "Proportion", fill = "Response") +
    shared_theme 
}

plot_a <- make_panel(panel_a_vars, ncol = 3)
plot_b <- make_panel(panel_b_vars, ncol = 2)
plot_a
plot_b

ggsave(here("figures", "transparency_comparison_characteristics3.png"),
       plot = plot_a, width = 18, height = 20, dpi = 300)

ggsave(here("figures", "transparency_comparison_criteria3.png"),
       plot = plot_b, width = 15, height = 16, dpi = 300)