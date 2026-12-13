
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(stringr)


# 1. Load analysis data ----------------------------------------
# Use all ADAE records for both visualizations, consistent
# with the sample outputs provided in the assessment.

adae <- pharmaverseadam::adae

stopifnot(
  nrow(adae) > 0,
  !anyNA(adae$USUBJID),
  !anyNA(adae$ACTARM)
)

# The sample incidence plot uses subjects with at least one AE
# rather than the entire safety population.

N <- n_distinct(adae$USUBJID)

output_dir <- "question_3_tlg"

dir.create(
  output_dir,
  showWarnings = FALSE,
  recursive = TRUE
)


# 2. Define a consistent plotting theme ------------------------

clinical_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 15,
      colour = "#16324F"
    ),
    plot.subtitle = element_text(
      size = 11,
      colour = "grey40"
    ),
    plot.caption = element_text(
      size = 9,
      colour = "grey40",
      hjust = 0
    ),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(colour = "grey25"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.margin = margin(15, 20, 15, 15)
  )


# ==============================================================
# Plot 1: AE Severity Distribution by Treatment
# ==============================================================

# 3. Prepare severity data -------------------------------------
# Count individual AE records, not unique subjects.

severity_levels <- c(
  "MILD",
  "MODERATE",
  "SEVERE",
  "MISSING",
  "OTHER"
)

severity_data <- adae %>%
  mutate(
    AESEV = toupper(trimws(as.character(AESEV))),
    AESEV = case_when(
      is.na(AESEV) | AESEV == "" ~ "MISSING",
      AESEV %in% c("MILD", "MODERATE", "SEVERE") ~ AESEV,
      TRUE ~ "OTHER"
    )
  ) %>%
  count(
    ACTARM,
    AESEV,
    name = "n_events"
  ) %>%
  mutate(
    AESEV = factor(
      AESEV,
      levels = severity_levels
    )
  )

# Confirm that all AE records are included.

stopifnot(
  sum(severity_data$n_events) == nrow(adae)
)


# 4. Calculate total events by treatment -----------------------

severity_totals <- severity_data %>%
  group_by(ACTARM) %>%
  summarise(
    total_events = sum(n_events),
    .groups = "drop"
  )


# 5. Create severity distribution plot ------------------------

severity_colours <- c(
  "MILD" = "#79B8A4",
  "MODERATE" = "#E5B75A",
  "SEVERE" = "#C65D57",
  "MISSING" = "#B8BEC5",
  "OTHER" = "#7E8794"
)

p1 <- ggplot(
  severity_data,
  aes(
    x = ACTARM,
    y = n_events,
    fill = AESEV
  )
) +
  geom_col(
    width = 0.65,
    colour = "white",
    linewidth = 0.3
  ) +
  geom_text(
    aes(
      label = if_else(
        n_events >= 15,
        as.character(n_events),
        ""
      )
    ),
    position = position_stack(vjust = 0.5),
    size = 3.5
  ) +
  geom_text(
    data = severity_totals,
    aes(
      x = ACTARM,
      y = total_events,
      label = comma(total_events)
    ),
    inherit.aes = FALSE,
    vjust = -0.6,
    fontface = "bold",
    size = 4
  ) +
  scale_fill_manual(
    values = severity_colours
  ) +
  scale_y_continuous(
    labels = label_comma(),
    expand = expansion(mult = c(0, 0.12))
  ) +
  scale_x_discrete(
    labels = label_wrap(20)
  ) +
  labs(
    title = "AE Severity Distribution by Treatment",
    subtitle = paste0(
      "All adverse events (", 
      comma(nrow(adae)),
      " records)"
    ),
    x = "Actual Treatment Arm",
    y = "Number of Adverse Events",
    fill = "Severity",
    caption = paste(
      "Counts represent individual adverse event records,",
      "not unique subjects.",
      "\nSegment labels are displayed for counts of 15 or more."
    )
  ) +
  clinical_theme +
  theme(
    panel.grid.major.x = element_blank()
  )


# 6. Export Plot 1 ---------------------------------------------

ggsave(
  filename = file.path(output_dir, "ae_severity.png"),
  plot = p1,
  width = 9,
  height = 5.5,
  dpi = 300,
  bg = "white"
)


# ==============================================================
# Plot 2: Top 10 Most Frequent Adverse Events
# ==============================================================

# 7. Calculate subject-level AE frequency ----------------------
# Count each subject only once per reported adverse event term.

ae_incidence <- adae %>%
  filter(
    !is.na(AETERM),
    trimws(AETERM) != ""
  ) %>%
  mutate(
    AETERM = toupper(trimws(AETERM))
  ) %>%
  distinct(
    USUBJID,
    AETERM
  ) %>%
  count(
    AETERM,
    name = "n_subjects"
  ) %>%
  arrange(
    desc(n_subjects),
    AETERM
  )


# 8. Select the 10 most frequent adverse events ----------------
# Use the number of unique subjects in ADAE as the denominator,
# consistent with the assessment sample plot.

top_ae <- ae_incidence %>%
  slice_head(n = 10) %>%
  mutate(
    N = N,
    incidence = n_subjects / N
  )

stopifnot(
  nrow(top_ae) > 0,
  nrow(top_ae) <= 10,
  all(top_ae$n_subjects <= N),
  all(top_ae$incidence >= 0),
  all(top_ae$incidence <= 1)
)


# 9. Calculate exact 95% binomial confidence intervals ---------
# Clopper-Pearson confidence intervals.

confidence_intervals <- t(
  vapply(
    top_ae$n_subjects,
    function(n) {
      binom.test(
        x = n,
        n = N,
        conf.level = 0.95
      )$conf.int
    },
    numeric(2)
  )
)

top_ae <- top_ae %>%
  mutate(
    lower_ci = confidence_intervals[, 1],
    upper_ci = confidence_intervals[, 2],
    incidence_label = sprintf(
      "%d (%.1f%%)",
      n_subjects,
      incidence * 100
    )
  )


# Validate confidence interval boundaries.

stopifnot(
  all(top_ae$lower_ci >= 0),
  all(top_ae$upper_ci <= 1),
  all(top_ae$lower_ci <= top_ae$incidence),
  all(top_ae$upper_ci >= top_ae$incidence)
)


# 10. Create plotting dataset ---------------------------------

top_ae_plot <- top_ae %>%
  mutate(
    AETERM = factor(
      AETERM,
      levels = rev(AETERM)
    )
  )


# 11. Create incidence plot -----------------------------------

p2 <- ggplot(
  top_ae_plot,
  aes(
    x = incidence,
    y = AETERM
  )
) +
  geom_segment(
    aes(
      x = lower_ci,
      xend = upper_ci,
      y = AETERM,
      yend = AETERM
    ),
    colour = "#7297B8",
    linewidth = 1
  ) +
  geom_point(
    colour = "#16324F",
    size = 3.5
  ) +
  geom_text(
    aes(
      x = upper_ci,
      label = incidence_label
    ),
    hjust = -0.2,
    size = 3.5,
    colour = "#16324F"
  ) +
  scale_x_continuous(
    labels = label_percent(accuracy = 1),
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.30))
  ) +
  scale_y_discrete(
    labels = function(x) {
      str_wrap(str_to_sentence(x), width = 30)
    }
  ) +
  labs(
    title = "Top 10 Most Frequent Adverse Events",
    subtitle = paste0(
      "N = ", N,
      " subjects with AEs | Exact 95% Confidence Intervals"
    ),
    x = "Percentage of Subjects with AEs (%)",
    y = NULL,
    caption = paste(
      "Each subject is counted once per adverse event term.",
      "\nPercentages are based on subjects with at least one AE",
      "in ADAE, not the entire safety population.",
      "\nConfidence intervals use the Clopper-Pearson method."
    )
  ) +
  clinical_theme +
  theme(
    panel.grid.major.y = element_blank()
  )


# 12. Export Plot 2 --------------------------------------------

ggsave(
  filename = file.path(output_dir, "top_10_ae.png"),
  plot = p2,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)


# 13. Export supporting analysis data -------------------------

write.csv(
  severity_data,
  file.path(output_dir, "ae_severity_data.csv"),
  row.names = FALSE
)

write.csv(
  top_ae,
  file.path(output_dir, "top_10_ae.csv"),
  row.names = FALSE
)


# 14. Quality control summary ---------------------------------

cat("\n--- AE Visualization Quality Control ---\n")

cat(
  "Total AE records:",
  nrow(adae), "\n"
)

cat(
  "Subjects with at least one AE:",
  N, "\n"
)

cat("\nSeverity distribution by treatment:\n")

print(
  severity_data,
  n = Inf,
  width = Inf
)

cat("\nTotal adverse events by treatment:\n")

print(
  severity_totals,
  width = Inf
)

cat("\nTop 10 adverse events with confidence intervals:\n")

print(
  top_ae %>%
    select(
      AETERM,
      n_subjects,
      N,
      incidence,
      lower_ci,
      upper_ci
    ),
  n = Inf,
  width = Inf
)

cat("\nAll programmed QC checks passed.\n")
cat("Both plots exported successfully.\n")

print(p1)
print(p2)
