
library(admiral)
library(dplyr)
library(stringr)
library(rlang)

# 1. Load source datasets --------------------------------------

adsl <- pharmaversesdtm::dm
ex <- pharmaversesdtm::ex
vs <- pharmaversesdtm::vs
ae <- pharmaversesdtm::ae
ds <- pharmaversesdtm::ds

keys <- c("STUDYID", "USUBJID")

stopifnot(!anyDuplicated(adsl[keys]))


# 2. Define helper functions -----------------------------------

# A valid dose is either:
# - A positive dose
# - A zero dose for placebo treatment

valid_dose <- function(dose, treatment) {
  !is.na(dose) &
    (
      dose > 0 |
        (
          dose == 0 &
            str_detect(
              coalesce(treatment, ""),
              fixed("PLACEBO", ignore_case = TRUE)
            )
        )
    )
}


# Extract complete dates without imputing missing date parts.

complete_date <- function(x) {
  date <- substr(as.character(x), 1, 10)
  
  date[
    is.na(date) |
      !grepl("^\\d{4}-\\d{2}-\\d{2}$", date)
  ] <- NA_character_
  
  as.Date(date, format = "%Y-%m-%d")
}


# 3. Derive AGEGR9 and AGEGR9N ---------------------------------

adsl <- adsl %>%
  mutate(
    AGEGR9 = case_when(
      AGE < 18 ~ "<18",
      AGE >= 18 & AGE <= 50 ~ "18 - 50",
      AGE > 50 ~ ">50",
      TRUE ~ NA_character_
    ),
    AGEGR9N = case_when(
      AGEGR9 == "<18" ~ 1L,
      AGEGR9 == "18 - 50" ~ 2L,
      AGEGR9 == ">50" ~ 3L,
      TRUE ~ NA_integer_
    )
  )


# 4. Derive ITTFL ----------------------------------------------
# Subjects with a populated ARM are considered randomized
# according to the assessment specification.

adsl <- adsl %>%
  mutate(
    ITTFL = if_else(
      !is.na(ARM) & trimws(ARM) != "",
      "Y",
      "N"
    )
  )


# 5. Prepare exposure data -------------------------------------
# Include only valid doses.
# Impute missing time components but not missing date parts.
# Seconds-only imputation does not populate the time flag.

ex_ext <- ex %>%
  filter(valid_dose(EXDOSE, EXTRT)) %>%
  derive_vars_dtm(
    dtc = EXSTDTC,
    new_vars_prefix = "EXST",
    highest_imputation = "h",
    time_imputation = "first",
    ignore_seconds_flag = TRUE
  ) %>%
  derive_vars_dtm(
    dtc = EXENDTC,
    new_vars_prefix = "EXEN",
    highest_imputation = "h",
    time_imputation = "last",
    ignore_seconds_flag = TRUE
  ) %>%
  mutate(
    EXSTTMF = na_if(EXSTTMF, ""),
    EXSTTMF = if_else(
      EXSTTMF == "S",
      NA_character_,
      EXSTTMF
    )
  )


# 6. Derive TRTSDTM and TRTSTMF --------------------------------
# Select the first valid exposure record with a complete
# start date, ordered by exposure datetime.

adsl <- adsl %>%
  derive_vars_merged(
    dataset_add = ex_ext,
    by_vars = exprs(STUDYID, USUBJID),
    filter_add = !is.na(EXSTDTM) &
      !is.na(complete_date(EXSTDTC)),
    new_vars = exprs(
      TRTSDTM = EXSTDTM,
      TRTSTMF = EXSTTMF
    ),
    order = exprs(EXSTDTM, EXSEQ),
    mode = "first"
  )


# 7. Derive TRTEDTM --------------------------------------------
# Select the latest valid exposure end datetime.

adsl <- adsl %>%
  derive_vars_merged(
    dataset_add = ex_ext,
    by_vars = exprs(STUDYID, USUBJID),
    filter_add = !is.na(EXENDTM) &
      !is.na(complete_date(EXENDTC)),
    new_vars = exprs(
      TRTEDTM = EXENDTM
    ),
    order = exprs(EXENDTM, EXSEQ),
    mode = "last"
  )


# 8. Prepare dates for LSTAVLDT ---------------------------------

# Source 1: Vital signs with valid results.

vs_dates <- vs %>%
  filter(
    !is.na(VSSTRESN) |
      (
        !is.na(VSSTRESC) &
          trimws(VSSTRESC) != ""
      )
  ) %>%
  transmute(
    STUDYID,
    USUBJID,
    ALIVEDT = complete_date(VSDTC)
  )


# Source 2: Adverse event start dates.

ae_dates <- ae %>%
  transmute(
    STUDYID,
    USUBJID,
    ALIVEDT = complete_date(AESTDTC)
  )


# Source 3: Disposition event dates.

ds_dates <- ds %>%
  transmute(
    STUDYID,
    USUBJID,
    ALIVEDT = complete_date(DSSTDTC)
  )


# Source 4: Last valid exposure dates.

ex_dates <- adsl %>%
  transmute(
    STUDYID,
    USUBJID,
    ALIVEDT = as.Date(TRTEDTM, tz = "UTC")
  )


# 9. Derive LSTAVLDT -------------------------------------------
# Combine all four sources and select the latest complete
# date for each subject.

alive_dates <- bind_rows(
  vs_dates,
  ae_dates,
  ds_dates,
  ex_dates
) %>%
  filter(!is.na(ALIVEDT))

adsl <- adsl %>%
  derive_vars_merged(
    dataset_add = alive_dates,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(
      LSTAVLDT = ALIVEDT
    ),
    order = exprs(ALIVEDT),
    mode = "last",
    check_type = "none"
  )


# 10. Quality control ------------------------------------------

# Confirm one record per subject.

stopifnot(
  nrow(adsl) == nrow(pharmaversesdtm::dm),
  !anyDuplicated(adsl[keys]),
  !anyNA(adsl$USUBJID)
)

# Check valid age groups.

stopifnot(
  all(
    adsl$AGEGR9 %in% c("<18", "18 - 50", ">50") |
      is.na(adsl$AGEGR9)
  ),
  all(
    adsl$AGEGR9N %in% c(1L, 2L, 3L) |
      is.na(adsl$AGEGR9N)
  )
)

# Check ITT population flag.

stopifnot(
  all(adsl$ITTFL %in% c("Y", "N"))
)

# Check time imputation flag.

stopifnot(
  all(
    adsl$TRTSTMF %in% c("H", "M") |
      is.na(adsl$TRTSTMF)
  )
)

# Check treatment date consistency.

stopifnot(
  all(
    adsl$TRTSDTM <= adsl$TRTEDTM,
    na.rm = TRUE
  )
)

# Test valid dose logic.

stopifnot(
  identical(
    valid_dose(
      c(0, 0, 1, NA),
      c("PLACEBO", "ACTIVE", "ACTIVE", "ACTIVE")
    ),
    c(TRUE, FALSE, TRUE, FALSE)
  )
)


# 11. Display QC summary ---------------------------------------

cat("\n--- ADSL Quality Control Summary ---\n")

cat("Number of records:", nrow(adsl), "\n")

cat(
  "Number of subjects:",
  n_distinct(adsl$USUBJID),
  "\n"
)

cat("Number of variables:", ncol(adsl), "\n")

cat(
  "Number of ITT subjects:",
  sum(adsl$ITTFL == "Y"),
  "\n"
)

cat(
  "Missing TRTSDTM:",
  sum(is.na(adsl$TRTSDTM)),
  "\n"
)

cat(
  "Missing TRTEDTM:",
  sum(is.na(adsl$TRTEDTM)),
  "\n"
)

cat(
  "Missing LSTAVLDT:",
  sum(is.na(adsl$LSTAVLDT)),
  "\n"
)

cat("\nAge Group Distribution:\n")
print(table(adsl$AGEGR9, useNA = "ifany"))

cat("\nITT Population:\n")
print(table(adsl$ITTFL, useNA = "ifany"))

cat("\nTreatment Start Time Imputation Flags:\n")
print(table(adsl$TRTSTMF, useNA = "ifany"))


# 12. Export final ADSL dataset --------------------------------

dir.create(
  "question_2_adam",
  showWarnings = FALSE,
  recursive = TRUE
)

saveRDS(
  adsl,
  "question_2_adam/adsl.rds"
)

write.csv(
  adsl,
  "question_2_adam/adsl.csv",
  row.names = FALSE,
  na = ""
)

cat("\nADSL dataset exported successfully.\n")
