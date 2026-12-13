
library(dplyr)
library(tidyr)
library(gtsummary)
library(gt)

source("question_3_tlg/common.R")


# 1. Prepare safety population ---------------------------------
# Include all safety subjects, regardless of whether they
# experienced a treatment-emergent adverse event.

safety_pop <- pop %>%
  select(USUBJID, ACTARM) %>%
  distinct()

stopifnot(
  nrow(safety_pop) > 0,
  !anyDuplicated(safety_pop$USUBJID),
  !anyNA(safety_pop$USUBJID),
  !anyNA(safety_pop$ACTARM),
  all(trimws(as.character(safety_pop$ACTARM)) != "")
)


# 2. Prepare treatment-emergent adverse events -----------------
# Restrict the analysis to subjects in the safety population.

teae_data <- teae %>%
  semi_join(safety_pop, by = "USUBJID")


# 3. Derive subject-level SOC incidence -------------------------
# Count each subject only once within each system organ class,
# regardless of the number of events experienced.

soc_incidence <- teae_data %>%
  filter(!is.na(AESOC), trimws(AESOC) != "") %>%
  mutate(AESOC = trimws(AESOC)) %>%
  distinct(USUBJID, AESOC)


# 4. Determine SOC display order -------------------------------
# Sort SOCs by descending overall subject incidence.
# Use alphabetical order to resolve ties.

soc_order <- soc_incidence %>%
  count(AESOC, name = "n_subjects") %>%
  arrange(desc(n_subjects), AESOC) %>%
  pull(AESOC)


# 5. Create subject-level incidence flags -----------------------
# TRUE indicates at least one TEAE within the corresponding SOC.
# FALSE indicates no TEAE within that SOC.

soc_flags <- soc_incidence %>%
  mutate(FLAG = TRUE) %>%
  pivot_wider(
    names_from = AESOC,
    values_from = FLAG,
    values_fill = FALSE
  )


# 6. Construct the analysis dataset ----------------------------
# A left join retains all safety subjects, including those
# without any treatment-emergent adverse events.

ae_summary_data <- safety_pop %>%
  mutate(
    ANY_TEAE = USUBJID %in% teae_data$USUBJID
  ) %>%
  left_join(
    soc_flags,
    by = "USUBJID"
  ) %>%
  mutate(
    across(
      all_of(soc_order),
      ~ replace_na(.x, FALSE)
    )
  ) %>%
  select(
    USUBJID,
    ACTARM,
    ANY_TEAE,
    all_of(soc_order)
  )


# 7. Quality control -------------------------------------------

# Confirm that all safety subjects are retained.

stopifnot(
  nrow(ae_summary_data) == nrow(safety_pop),
  !anyDuplicated(ae_summary_data$USUBJID),
  !anyNA(ae_summary_data)
)

# Validate overall TEAE incidence.

stopifnot(
  sum(ae_summary_data$ANY_TEAE) ==
    n_distinct(teae_data$USUBJID)
)

# Validate subject counts for each SOC.

for (soc in soc_order) {
  
  expected_n <- soc_incidence %>%
    filter(AESOC == soc) %>%
    summarise(n = n_distinct(USUBJID)) %>%
    pull(n)
  
  observed_n <- sum(ae_summary_data[[soc]])
  
  stopifnot(observed_n == expected_n)
}


# 8. Create AE summary table -----------------------------------
# Percentages are based on the total number of safety subjects
# within each treatment group.

summary_table <- ae_summary_data %>%
  select(-USUBJID) %>%
  tbl_summary(
    by = ACTARM,
    type = everything() ~ "dichotomous",
    value = everything() ~ TRUE,
    statistic = everything() ~ "{n} ({p}%)",
    digits = everything() ~ c(0, 1),
    label = list(
      ANY_TEAE ~ "Subjects with at least one TEAE"
    ),
    percent = "column",
    missing = "no"
  ) %>%
  add_overall(
    last = TRUE,
    col_label = "**Total**  \n(N = {N})"
  ) %>%
  modify_header(
    label = "**System Organ Class**"
  ) %>%
  bold_labels()


# 9. Format the clinical summary table -------------------------

gt_table <- summary_table %>%
  as_gt() %>%
  tab_header(
    title = md("**Summary of Treatment-Emergent Adverse Events by System Organ Class**"),
    subtitle = "Safety Population"
  ) %>%
  tab_source_note(
    source_note = "TEAE = Treatment-emergent adverse event."
  ) %>%
  tab_source_note(
    source_note = paste(
      "N = Number of subjects in the safety population;",
      "n = Number of subjects with at least one event."
    )
  ) %>%
  tab_source_note(
    source_note = paste(
      "Percentages are calculated using the number of safety",
      "subjects in the corresponding treatment group."
    )
  ) %>%
  tab_source_note(
    source_note = paste(
      "Subjects with multiple events within the same system",
      "organ class are counted only once."
    )
  ) %>%
  tab_source_note(
    source_note = paste(
      "System organ classes are sorted by descending",
      "overall subject incidence."
    )
  ) %>%
  tab_options(
    table.font.names = "Arial",
    table.font.size = px(12),
    heading.align = "center",
    data_row.padding = px(6),
    table.width = pct(100)
  )


# 10. Export summary table -------------------------------------

gtsave(
  gt_table,
  filename = "question_3_tlg/ae_summary_table.html"
)


# 11. Display QC summary ---------------------------------------

cat("\n--- AE Summary Table Quality Control ---\n")

cat(
  "Safety population:",
  nrow(safety_pop), "\n"
)

cat(
  "Total TEAE records:",
  nrow(teae_data), "\n"
)

cat(
  "Subjects with at least one TEAE:",
  n_distinct(teae_data$USUBJID), "\n"
)

cat(
  "Overall TEAE incidence:",
  round(mean(ae_summary_data$ANY_TEAE) * 100, 1),
  "%\n"
)

cat(
  "Number of system organ classes:",
  length(soc_order), "\n"
)

cat("\nSafety population by treatment arm:\n")

print(
  safety_pop %>%
    count(ACTARM, name = "N")
)

cat("\nSubjects with TEAEs by treatment arm:\n")

print(
  ae_summary_data %>%
    group_by(ACTARM) %>%
    summarise(
      N = n(),
      n = sum(ANY_TEAE),
      Percentage = round(100 * n / N, 1),
      .groups = "drop"
    )
)

cat("\nAE summary table exported successfully.\n")

gt_table
