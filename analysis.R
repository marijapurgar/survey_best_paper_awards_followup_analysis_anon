# =============================================================================
# BP Awards Follow-up: main analysis, mixed models, sensitivity checks, Table 1
# =============================================================================
# Purpose : For each award characteristic, estimate whether the before -> after
#           change differed between the control and intervention groups.
#
# Analysis (final, agreed with Shinichi, Nov 2026):
#   MAIN    Paired change per group in percentage points (awards coded yes/no
#           at both timepoints), and the difference in change between groups
#           (intervention - control) with a 95% percentile bootstrap CI.
#           -> Table 1.
#   MODEL   Binomial GLMM per characteristic: response ~ Time * Group + (1 | ID),
#           logit link, REML = TRUE, normal(0, 10) priors on all fixed effects
#           (stabilises estimates under (quasi-)complete separation).
#           Interaction reported as OR with Wald 95% CI and p, in S3 Table,
#           with prior-dependent / no-change characteristics flagged.
#           No additive-vs-interaction LRT/AIC (not valid under REML).
#   CHECKS  - Prior sensitivity: prior SD 2.5, 5, 10, 20 (S4 Table).
#           - Exact McNemar tests: within-group change only (S5 Table).
#           - Diagnostics: convergence, pdHess, random-intercept SD, and
#             model-implied vs observed percentages on the same sample
#             (S2 Table). Fitted probabilities are NOT used in the results.
#   No multiplicity adjustment and no q-values (Shinichi: dropping them is
#   preferable to recalculating them for outcomes selected after fitting).
#   Feedback availability is descriptive only (every response is "No").
#
#   Time  = Before / After the intervention
#   Group = Control / Intervention (raw data codes: wolf = Control,
#           bear = Intervention; recoded once below, used everywhere after)
#   ID    = record_nr (random intercept)
#
# Input   : data_public/combined_df_public.rds (de-identified; see README)
# Output  : models/BP_awards_response_summary.xlsx
#           models/BP_awards_response_summary_manuscript.xlsx   (S9 Table)
#           models/BP_awards_observed_change_bootstrap.xlsx
#           models/BP_awards_reml_interaction.xlsx               (S3 Table)
#           models/BP_awards_reml_prior_sensitivity.xlsx         (S4 Table)
#           models/BP_awards_mcnemar.xlsx                        (S5 Table)
#           models/BP_awards_reml_fit_checks.xlsx                (S2 Table A)
#           models/BP_awards_reml_pred_vs_obs.xlsx               (S2 Table B)
#           models/BP_awards_descriptive_cells.xlsx
#           models/Table1.xlsx, models/Table1.docx               (Table 1)
#           models/BP_awards_reml_models.rds
#           models/sessionInfo_reml.txt
#
# Requires glmmTMB >= 1.1.10 (priors argument). If you see a TMB version
# mismatch warning, reinstall glmmTMB from source:
#   install.packages("glmmTMB", type = "source")
# =============================================================================

#### Load packages ####
required_pkgs <- c("here", "tidyverse", "readxl", "glmmTMB", "writexl", "gt")

# new_pkgs <- required_pkgs[!required_pkgs %in% installed.packages()[, "Package"]]
# if (length(new_pkgs) > 0) install.packages(new_pkgs,
#                                            repos = "https://cloud.r-project.org")

suppressPackageStartupMessages(invisible(lapply(required_pkgs,
                                                library,
                                                character.only = TRUE)))

dir.create(here("models"), showWarnings = FALSE)

#### Load data ####
data <- readRDS(here("data_public", "combined_df_public.rds"))

#### Prepare ID / Time / Group ####
# The raw data code the groups as "wolf" (control) and "bear" (intervention).
# They are recoded here, once; nothing below refers to wolf/bear.
model_data_base <- data %>%
  mutate(
    ID = factor(record_nr),
    Time = factor(
      case_when(time == "before" ~ "Before",
                time == "after"  ~ "After"),
      levels = c("Before", "After")
    ),
    Group = factor(
      case_when(
        str_detect(group, "wolf") ~ "Control",
        str_detect(group, "bear") ~ "Intervention"
      ),
      levels = c("Control", "Intervention")
    )
  ) %>%
  relocate(ID, Time, Group)

# Check the recoding: expect 94 Control and 91 Intervention at each timepoint
print(table(raw_group = data$group, Group = model_data_base$Group))


#### Summary table: response coding overview (four categories) ####
summary_vars <- c(
  "Flexibility of the eligibility criteria",
  "Inclusivity statement",
  "Assessor transparency",
  "Process transparency",
  "Feedback availability",
  "Criteria transparency",
  "Valuing Open Science",
  "Self-nomination allowed",
  "Letter required",
  "Award impact metrics mentioned",
  "Award impact metrics only",
  "Award contact provided",
  "Award integrity mentioned",
  "Award cash"
)

get_response_summary <- function(var_name) {
  model_data_base %>%
    mutate(response_raw = case_when(
      str_to_lower(str_trim(.data[[var_name]])) == "yes"            ~ "Yes",
      str_to_lower(str_trim(.data[[var_name]])) == "no"             ~ "No",
      str_to_lower(str_trim(.data[[var_name]])) == "not applicable" ~ "Not_applicable",
      TRUE ~ "Not_available"
    )) %>%
    mutate(group = as.character(Group), time = as.character(Time)) %>%
    count(group, time, response_raw, name = "n") %>%
    mutate(variable = var_name) %>%
    relocate(variable)
}

response_summary_long <- map_dfr(summary_vars, get_response_summary) %>%
  pivot_wider(names_from = response_raw, values_from = n, values_fill = 0) %>%
  mutate(
    group = factor(group, levels = c("Control", "Intervention")),
    time  = factor(time,  levels = c("Before", "After"))
  ) %>%
  arrange(match(variable, summary_vars), group, time)
print(response_summary_long, n = Inf, width = Inf)

# Cross-check: 94/94 control, 91/91 intervention records
print(model_data_base %>% count(Group, Time, name = "n_total_records"))

write_xlsx(response_summary_long, here("models", "BP_awards_response_summary.xlsx"))


#### S9 Table: response counts by group and time ####
response_order <- c("Yes", "No", "Not available", "Not applicable")

response_summary_manuscript <- map_dfr(summary_vars, get_response_summary) %>%
  mutate(
    response = recode(response_raw,
                      "Yes" = "Yes", "No" = "No",
                      "Not_available" = "Not available",
                      "Not_applicable" = "Not applicable"),
    response = factor(response, levels = response_order),
    group    = factor(group, levels = c("Control", "Intervention")),
    time     = factor(time, levels = c("Before", "After")),
    variable = factor(variable, levels = summary_vars)
  ) %>%
  select(-response_raw) %>%
  complete(variable, response, group, time, fill = list(n = 0)) %>%
  unite(col = "group_time", group, time, sep = "_") %>%
  pivot_wider(names_from = group_time, values_from = n, values_fill = 0) %>%
  arrange(variable, response) %>%
  rename(Variable = variable, Response = response,
         `Control Before`      = Control_Before,
         `Control After`       = Control_After,
         `Intervention Before` = Intervention_Before,
         `Intervention After`  = Intervention_After) %>%
  mutate(Variable = as.character(Variable),
         Variable = if_else(duplicated(Variable), "", Variable))
print(response_summary_manuscript, n = Inf, width = Inf)

write_xlsx(response_summary_manuscript,
           here("models", "BP_awards_response_summary_manuscript.xlsx"))


#### Helpers ####
recode_binary <- function(x) {
  case_when(
    str_to_lower(str_trim(x)) == "yes" ~ 1L,
    str_to_lower(str_trim(x)) == "no"  ~ 0L,
    TRUE ~ NA_integer_                         # not applicable / not available
  )
}

prep_var <- function(var_name) {
  model_data_base %>%
    mutate(response = recode_binary(.data[[var_name]])) %>%
    filter(!is.na(response), !is.na(Group))
}


# =============================================================================
#### MAIN ANALYSIS: paired change per award ####
# =============================================================================
# Only awards coded yes/no at BOTH timepoints (complete pairs).
change_long <- map_dfr(summary_vars, function(v) {
  model_data_base %>%
    mutate(y = recode_binary(.data[[v]])) %>%
    select(ID, Group, Time, y) %>%
    pivot_wider(names_from = Time, values_from = y) %>%
    filter(!is.na(Before), !is.na(After)) %>%
    mutate(change   = After - Before,           # -1 lost, 0 same, 1 gained
           variable = v)
})

# Paired counts per group (used for Table 1 before -> after columns)
paired_desc <- change_long %>%
  group_by(variable, Group) %>%
  summarise(n = n(), before_yes = sum(Before), after_yes = sum(After),
            .groups = "drop") %>%
  pivot_wider(names_from = Group, values_from = c(n, before_yes, after_yes),
              names_glue = "{Group}_{.value}")

# Change in percentage points, and bootstrap CI for the difference in change
set.seed(2026)
observed_change <- change_long %>%
  group_by(variable) %>%
  group_modify(~ {
    ctrl <- .x$change[.x$Group == "Control"]
    int  <- .x$change[.x$Group == "Intervention"]
    boot <- replicate(5000, 100 * (mean(sample(int,  replace = TRUE)) -
                                     mean(sample(ctrl, replace = TRUE))))
    tibble(n_control = length(ctrl), n_intervention = length(int),
           change_control_pp      = 100 * mean(ctrl),
           change_intervention_pp = 100 * mean(int),
           diff_pp                = 100 * (mean(int) - mean(ctrl)),
           diff_CI_low            = unname(quantile(boot, 0.025)),
           diff_CI_high           = unname(quantile(boot, 0.975)))
  }) %>%
  ungroup() %>%
  arrange(match(variable, summary_vars))
print(observed_change, n = Inf, width = Inf)


# =============================================================================
#### Within-group check: exact McNemar (S5 Table) ####
# =============================================================================
# Two-sided binomial test on awards that gained vs lost the characteristic.
# Describes change WITHIN each group; does not compare groups.
mcnemar_table <- change_long %>%
  group_by(variable, Group) %>%
  summarise(n_paired      = n(),
            improved      = sum(change == 1),
            worsened      = sum(change == -1),
            unchanged     = sum(change == 0),
            net_change_pp = 100 * mean(change),
            .groups = "drop") %>%
  rowwise() %>%
  mutate(p_mcnemar_exact = if (improved + worsened > 0)
    binom.test(improved, improved + worsened)$p.value else NA_real_) %>%
  ungroup() %>%
  arrange(match(variable, summary_vars), Group)
print(mcnemar_table, n = Inf, width = Inf)

# Characteristics in which no award changed coding in either group
no_change_vars <- mcnemar_table %>%
  group_by(variable) %>%
  summarise(none = all(improved + worsened == 0), .groups = "drop") %>%
  filter(none) %>%
  pull(variable)


# =============================================================================
#### MIXED MODELS (REML + priors) ####
# =============================================================================
descriptive_only_vars <- c("Feedback availability")   # every response "No"
modelled_vars <- setdiff(summary_vars, descriptive_only_vars)

make_priors <- function(prior_sd = 10) {
  data.frame(
    prior = rep(sprintf("normal(0,%s)", prior_sd), 2),
    class = c("fixef", "fixef"),
    coef  = c("(Intercept)", "")              # "" = all other fixed effects
  )
}
prior_sd_main        <- 10
prior_sd_sensitivity <- c(2.5, 5, 10, 20)

fit_int <- function(dat, prior_sd = prior_sd_main) {
  glmmTMB(
    response ~ Time * Group + (1 | ID),
    data   = dat,
    family = binomial,
    REML   = TRUE,
    priors = make_priors(prior_sd)
  )
}

check_fit <- function(mod, variable, prior_sd = prior_sd_main) {
  tibble(
    variable  = variable,
    prior_sd  = prior_sd,
    n_obs     = nobs(mod),
    n_awards  = n_distinct(mod$frame$ID),
    converged = mod$fit$convergence == 0,
    pdHess    = isTRUE(mod$sdr$pdHess),
    re_sd     = as.numeric(attr(VarCorr(mod)$cond$ID, "stddev"))
  )
}

# Coefficient names (reference levels: Before, Control)
term_after        <- "TimeAfter"
term_intervention <- "GroupIntervention"
term_interaction  <- "TimeAfter:GroupIntervention"

get_interaction_row <- function(mod, variable, prior_sd = prior_sd_main) {
  cf  <- summary(mod)$coefficients$cond
  est <- cf[term_interaction, "Estimate"]
  se  <- cf[term_interaction, "Std. Error"]
  tibble(
    variable   = variable,
    prior_sd   = prior_sd,
    log_odds   = est,
    se         = se,
    OR         = exp(est),
    OR_CI_low  = exp(est - qnorm(0.975) * se),
    OR_CI_high = exp(est + qnorm(0.975) * se),
    p_wald     = cf[term_interaction, "Pr(>|z|)"]
  )
}

#### Fit one model per characteristic ####
results <- list()
for (v in modelled_vars) {
  message("Fitting: ", v)
  dat <- prep_var(v)
  print(table(Time = dat$Time, Group = dat$Group, response = dat$response))
  results[[v]] <- list(data = dat, m_int = fit_int(dat))
}

fit_checks <- map_dfr(names(results), ~ check_fit(results[[.x]]$m_int, .x))
print(fit_checks, n = Inf)
stopifnot(all(fit_checks$converged), all(fit_checks$pdHess))


#### Prior sensitivity (S4 Table) ####
prior_sensitivity <- map_dfr(modelled_vars, function(v) {
  dat <- results[[v]]$data
  map_dfr(prior_sd_sensitivity, function(s) {
    mod <- fit_int(dat, prior_sd = s)
    left_join(get_interaction_row(mod, v, s),
              check_fit(mod, v, s) %>%
                select(variable, prior_sd, converged, pdHess, re_sd),
              by = c("variable", "prior_sd"))
  })
})
print(prior_sensitivity, n = Inf, width = Inf)

# Prior-dependent: interaction OR differs more than 2-fold across prior SDs
prior_ratio <- prior_sensitivity %>%
  group_by(variable) %>%
  summarise(OR_max_min_ratio = max(OR) / min(OR), .groups = "drop")
print(prior_ratio, n = Inf)

prior_dependent_vars <- prior_ratio %>%
  filter(OR_max_min_ratio > 2, !variable %in% no_change_vars) %>%
  pull(variable)

message("No change: ", paste(no_change_vars, collapse = "; "))
message("Prior-dependent: ", paste(prior_dependent_vars, collapse = "; "))


#### Interaction estimates with reliability flag (S3 Table) ####
# Convergence does not guarantee reliable intervals when few awards changed,
# so every estimate carries a flag; only "stable" estimates are interpreted.
interaction_table <- map_dfr(names(results),
                             ~ get_interaction_row(results[[.x]]$m_int, .x)) %>%
  mutate(estimate_status = case_when(
    variable %in% no_change_vars       ~ "No award changed: not interpreted",
    variable %in% prior_dependent_vars ~ "Prior-dependent: not interpreted",
    TRUE                               ~ "Stable"
  ))
print(interaction_table, n = Inf, width = Inf)


#### Diagnostic: model-implied vs observed percentages, same sample (S2 Table B) ####
# Model-implied percentages are averaged over the award random effects.
# Observed percentages use the SAME sample as the model (all awards coded
# yes/no at that timepoint). Not used in the results.
descriptive_cells <- map_dfr(summary_vars, function(v) {
  prep_var(v) %>%
    group_by(Group, Time) %>%
    summarise(n = n(), n_yes = sum(response), .groups = "drop") %>%
    mutate(variable = v, pct_obs = 100 * n_yes / n)
})

pred_vs_obs <- map_dfr(names(results), function(v) {
  m <- results[[v]]$m_int
  b <- fixef(m)$cond
  s <- as.numeric(attr(VarCorr(m)$cond$ID, "stddev"))
  u <- qnorm(ppoints(5000), 0, s)                     # spread of awards
  avg <- function(eta) 100 * mean(plogis(eta + u))
  tibble(variable = v,
         Group = factor(c("Control", "Control", "Intervention", "Intervention"),
                        levels = c("Control", "Intervention")),
         Time  = factor(c("Before", "After", "Before", "After"),
                        levels = c("Before", "After")),
         pct_model = c(avg(b["(Intercept)"]),
                       avg(b["(Intercept)"] + b[term_after]),
                       avg(b["(Intercept)"] + b[term_intervention]),
                       avg(sum(b))),
         re_sd = s)
}) %>%
  left_join(descriptive_cells, by = c("variable", "Group", "Time")) %>%
  select(variable, Group, Time, n, n_yes, pct_obs, pct_model, re_sd) %>%
  arrange(match(variable, summary_vars), Group, Time)
print(pred_vs_obs, n = Inf, width = Inf)

# Valuing Open Science: award-level SD and rates on the same sample
print(pred_vs_obs %>% filter(variable == "Valuing Open Science"))


# =============================================================================
#### Table 1 ####
# =============================================================================
table1_rows <- tribble(
  ~variable,                                 ~section,                                                                          ~label,
  "Flexibility of the eligibility criteria", "General characteristics related to accessibility, inclusivity, and transparency", "Flexibility of eligibility criteria",
  "Assessor transparency",                   "General characteristics related to accessibility, inclusivity, and transparency", "Assessor transparency",
  "Letter required",                         "General characteristics related to accessibility, inclusivity, and transparency", "Letter required",
  "Self-nomination allowed",                 "General characteristics related to accessibility, inclusivity, and transparency", "Self-nomination allowed",
  "Award contact provided",                  "General characteristics related to accessibility, inclusivity, and transparency", "Award contact provided",
  "Award integrity mentioned",               "General characteristics related to accessibility, inclusivity, and transparency", "Conflict-of-interest handling",
  "Inclusivity statement",                   "General characteristics related to accessibility, inclusivity, and transparency", "Inclusivity statement",
  "Process transparency",                    "General characteristics related to accessibility, inclusivity, and transparency", "Process transparency",
  "Feedback availability",                   "General characteristics related to accessibility, inclusivity, and transparency", "Feedback availability",
  "Award cash",                              "General characteristics related to accessibility, inclusivity, and transparency", "Award cash",
  "Criteria transparency",                   "Transparency and type of assessment criteria",                                  "Criteria transparency",
  "Award impact metrics mentioned",          "Transparency and type of assessment criteria",                                  "Award impact metrics mentioned",
  "Award impact metrics only",               "Transparency and type of assessment criteria",                                  "Award impact metrics only",
  "Valuing Open Science",                    "Transparency and type of assessment criteria",                                  "Valuing Open Science"
)

fmt_cell <- function(n_yes, n) sprintf("%d/%d (%.1f%%)", n_yes, n, 100 * n_yes / n)
fmt_pp   <- function(x) if_else(abs(x) < 0.05, "0.0",
                                str_replace(sprintf("%+.1f", x), "^-", "−"))
fmt_ci   <- function(x) str_replace(sprintf("%.1f", x), "^-", "−")
fmt_num  <- function(x) if_else(x >= 10,
                                formatC(x, format = "f", digits = 1, big.mark = ","),
                                sprintf("%.2f", x))

# All columns use complete pairs (awards coded yes/no at both timepoints), so
# the before -> after cells and the change columns always agree.
table1 <- table1_rows %>%
  left_join(paired_desc,     by = "variable") %>%
  left_join(observed_change, by = "variable") %>%
  left_join(interaction_table %>% select(variable, OR, OR_CI_low, OR_CI_high),
            by = "variable") %>%
  mutate(
    flag = case_when(
      variable %in% no_change_vars       ~ "‡",
      variable %in% prior_dependent_vars ~ "†",
      TRUE ~ ""
    ),
    Characteristic = paste0(label, flag),
    `Control: before → after` = paste(
      fmt_cell(Control_before_yes, Control_n), "→",
      fmt_cell(Control_after_yes,  Control_n)),
    `Change, control (pp)` = fmt_pp(change_control_pp),
    `Intervention: before → after` = paste(
      fmt_cell(Intervention_before_yes, Intervention_n), "→",
      fmt_cell(Intervention_after_yes,  Intervention_n)),
    `Change, intervention (pp)` = fmt_pp(change_intervention_pp),
    `Difference in change, pp (95% CI)` = if_else(
      variable %in% no_change_vars, "—",
      sprintf("%s (%s to %s)", fmt_pp(diff_pp), fmt_ci(diff_CI_low), fmt_ci(diff_CI_high))),
    `Interaction OR (95% CI)` = if_else(
      flag != "" | is.na(OR), "—",
      sprintf("%s (%s–%s)", fmt_num(OR), fmt_num(OR_CI_low), fmt_num(OR_CI_high)))
  ) %>%
  select(section, Characteristic,
         `Control: before → after`,      `Change, control (pp)`,
         `Intervention: before → after`, `Change, intervention (pp)`,
         `Difference in change, pp (95% CI)`, `Interaction OR (95% CI)`)
print(table1, n = Inf, width = Inf)

write_xlsx(table1, here("models", "Table1.xlsx"))

table1_gt <- table1 %>%
  gt(groupname_col = "section") %>%
  tab_source_note(paste(
    "All columns use awards coded “yes” or “no” at both timepoints",
    "(93 of 94 control and 88 of 91 intervention awards; 10 and 13 for flexibility of",
    "eligibility criteria); cells show awards coded “yes” / awards included (%).",
    "pp, percentage points. Difference in change: intervention minus control, with 95%",
    "percentile bootstrap confidence interval (5,000 resamples of awards within groups).",
    "Interaction OR: odds ratio for the time × group interaction from a binomial",
    "mixed model (REML; normal(0, 10) priors on fixed effects), with Wald 95% confidence",
    "interval (S3 Table). Values may not add up exactly because of rounding.")) %>%
  tab_source_note(paste(
    "† Few awards changed coding; the interaction odds ratio differed more than",
    "two-fold across prior standard deviations of 2.5–20 (S4 Table) and is not shown.")) %>%
  tab_source_note("‡ No award changed coding in either group.")
table1_gt
gtsave(table1_gt, here("models", "Table1.docx"))


# =============================================================================
#### Check: models match Shinichi's example ####
# =============================================================================
priors_fixed <- data.frame(
  prior = c("normal(0,10)", "normal(0,10)"),
  class = c("fixef", "fixef"),
  coef  = c("(Intercept)", "")
)
stopifnot(identical(make_priors(10), priors_fixed))

check_all <- map_dfr(modelled_vars, function(v) {
  m_check <- glmmTMB(response ~ Time * Group + (1 | ID),
                     data = prep_var(v), family = binomial,
                     REML = TRUE, priors = priors_fixed)
  tibble(variable          = v,
         convergence       = m_check$fit$convergence,
         pdHess            = m_check$sdr$pdHess,
         same_as_main_loop = isTRUE(all.equal(fixef(m_check)$cond,
                                              fixef(results[[v]]$m_int)$cond)))
})
print(check_all, n = Inf)
stopifnot(all(check_all$convergence == 0), all(check_all$pdHess),
          all(check_all$same_as_main_loop))


# =============================================================================
#### Save outputs ####
# =============================================================================
# Doubles -> 2 decimals; p-values -> 3 decimals; counts unchanged.
round_for_export <- function(df) {
  df %>%
    mutate(
      across(where(is.double) & !matches("^p_"), ~ round(.x, 2)),
      across(where(is.double) &  matches("^p_"), ~ round(.x, 3))
    )
}

write_xlsx(round_for_export(observed_change),   here("models", "BP_awards_observed_change_bootstrap.xlsx"))
write_xlsx(round_for_export(interaction_table), here("models", "BP_awards_reml_interaction.xlsx"))        # S3
write_xlsx(round_for_export(prior_sensitivity), here("models", "BP_awards_reml_prior_sensitivity.xlsx"))  # S4
write_xlsx(round_for_export(mcnemar_table),     here("models", "BP_awards_mcnemar.xlsx"))                 # S5
write_xlsx(round_for_export(fit_checks),        here("models", "BP_awards_reml_fit_checks.xlsx"))         # S2 A
write_xlsx(round_for_export(pred_vs_obs),       here("models", "BP_awards_reml_pred_vs_obs.xlsx"))        # S2 B
write_xlsx(round_for_export(descriptive_cells), here("models", "BP_awards_descriptive_cells.xlsx"))
saveRDS(results,                                here("models", "BP_awards_reml_models.rds"))
writeLines(capture.output(sessionInfo()),       here("models", "sessionInfo_reml.txt"))