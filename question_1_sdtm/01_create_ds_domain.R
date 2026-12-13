
library(dplyr)
library(sdtm.oak)
library(stringr)


# 1. Load study controlled terminology -------------------------

study_ct <- read.csv(
  "question_1_sdtm/sdtm_ct.csv",
  stringsAsFactors = FALSE,
  na.strings = ""
) %>%
  filter(codelist_code == "C66727")


# 2. Load and prepare source data ------------------------------

dm <- pharmaversesdtm::dm

raw <- pharmaverseraw::ds_raw %>%
  mutate(
    across(
      where(is.character),
      ~ na_if(trimws(.x), "")
    )
  ) %>%
  generate_oak_id_vars(
    pat_var = "PATNUM",
    raw_src = "ds_raw"
  )


# 3. Prepare disposition terms --------------------------------
# Follow the mapping rules specified in the Subject
# Disposition aCRF.
#
# OTHERSP takes precedence over IT.DSTERM and IT.DSDECOD.
# Randomized records represent protocol milestones.

raw <- raw %>%
  mutate(
    term = coalesce(
      as.character(OTHERSP),
      as.character(IT.DSTERM)
    ),
    code = as.character(IT.DSDECOD),
    
    # Only disposition events require C66727 mapping.
    ct_code = case_when(
      !is.na(OTHERSP) ~ NA_character_,
      toupper(code) == "RANDOMIZED" ~ NA_character_,
      TRUE ~ code
    )
  )


# Normalize standardized terms to their collected CT values.
# For example, "Completed" maps to the collected value
# "Complete", which is then standardized to "COMPLETED".

ct_index <- match(
  toupper(raw$ct_code),
  toupper(study_ct$term_value)
)

raw$ct_code <- coalesce(
  study_ct$collected_value[ct_index],
  raw$ct_code
)


# 4. Map raw variables to SDTM variables -----------------------

ds <- assign_no_ct(
  raw_dat = raw,
  raw_var = "term",
  tgt_var = "DSTERM",
  id_vars = oak_id_vars()
) %>%
  assign_ct(
    raw_dat = raw,
    raw_var = "ct_code",
    tgt_var = "DSDECOD",
    ct_spec = study_ct,
    ct_clst = "C66727",
    id_vars = oak_id_vars()
  ) %>%
  assign_no_ct(
    raw_dat = raw,
    raw_var = "STUDY",
    tgt_var = "STUDYID",
    id_vars = oak_id_vars()
  ) %>%
  assign_no_ct(
    raw_dat = raw,
    raw_var = "PATNUM",
    tgt_var = "PATNUM",
    id_vars = oak_id_vars()
  ) %>%
  assign_no_ct(
    raw_dat = raw,
    raw_var = "INSTANCE",
    tgt_var = "VISIT",
    id_vars = oak_id_vars()
  ) %>%
  assign_no_ct(
    raw_dat = raw,
    raw_var = "DSTMCOL",
    tgt_var = "COLTIME",
    id_vars = oak_id_vars()
  ) %>%
  assign_no_ct(
    raw_dat = raw,
    raw_var = "OTHERSP",
    tgt_var = "OTHERSP",
    id_vars = oak_id_vars()
  ) %>%
  assign_no_ct(
    raw_dat = raw,
    raw_var = "IT.DSDECOD",
    tgt_var = "RAW_DSDECOD",
    id_vars = oak_id_vars()
  )


# 5. Derive DSDECOD and DSCAT ----------------------------------
# Other events retain their collected free-text values.
# Randomization is classified as a protocol milestone.
# All remaining records are disposition events.

ds <- ds %>%
  mutate(
    DSDECOD = case_when(
      !is.na(OTHERSP) ~ as.character(OTHERSP),
      toupper(RAW_DSDECOD) == "RANDOMIZED" ~ "RANDOMIZED",
      TRUE ~ as.character(DSDECOD)
    ),
    DSCAT = case_when(
      !is.na(OTHERSP) ~ "OTHER EVENT",
      toupper(RAW_DSDECOD) == "RANDOMIZED" ~
        "PROTOCOL MILESTONE",
      TRUE ~ "DISPOSITION EVENT"
    )
  )


# 6. Derive ISO 8601 dates -------------------------------------
# DSDTC combines the collection date and time.
# DSSTDTC represents the disposition event start date.
#
# IT.DSSTDAT is the actual variable name in the source data.

ds <- ds %>%
  assign_datetime(
    raw_dat = raw,
    raw_var = "DSDTCOL",
    tgt_var = "DSDTC",
    raw_fmt = "mm-dd-yyyy",
    id_vars = oak_id_vars()
  ) %>%
  assign_datetime(
    raw_dat = raw,
    raw_var = "IT.DSSTDAT",
    tgt_var = "DSSTDTC",
    raw_fmt = "mm-dd-yyyy",
    id_vars = oak_id_vars()
  ) %>%
  mutate(
    DSDTC = as.character(DSDTC),
    DSSTDTC = as.character(DSSTDTC),
    COLTIME = as.character(COLTIME),
    DSDTC = if_else(
      !is.na(DSDTC) &
        str_detect(
          coalesce(COLTIME, ""),
          "^\\d{2}:\\d{2}(:\\d{2})?$"
        ),
      paste0(DSDTC, "T", COLTIME),
      DSDTC
    )
  )


# 7. Derive USUBJID -------------------------------------------
# PATNUM includes both site and subject identifiers.
# Validate the derived identifier against the DM domain.

ds <- ds %>%
  mutate(
    USUBJID = paste0("01-", PATNUM)
  )

stopifnot(
  !anyNA(ds$PATNUM),
  !anyNA(ds$USUBJID),
  all(ds$USUBJID %in% dm$USUBJID)
)


# 8. Derive VISITNUM ------------------------------------------
# Use the subject-level visit mapping from the SV domain.

sv <- pharmaversesdtm::sv %>%
  mutate(
    visit_key = toupper(trimws(VISIT))
  ) %>%
  select(
    STUDYID, USUBJID, visit_key, VISITNUM
  ) %>%
  distinct()

stopifnot(
  !anyDuplicated(
    sv[c("STUDYID", "USUBJID", "visit_key")]
  )
)

ds <- ds %>%
  mutate(
    visit_key = toupper(trimws(VISIT))
  ) %>%
  left_join(
    sv,
    by = c("STUDYID", "USUBJID", "visit_key")
  )


# 9. Derive DOMAIN and DSSEQ -----------------------------------

ds <- ds %>%
  mutate(
    DOMAIN = "DS"
  ) %>%
  arrange(
    STUDYID,
    USUBJID,
    DSSTDTC,
    DSTERM,
    oak_id
  ) %>%
  group_by(STUDYID, USUBJID) %>%
  mutate(
    DSSEQ = row_number()
  ) %>%
  ungroup()


# 10. Derive DSSTDY -------------------------------------------
# Study day is relative to RFSTDTC from DM.
# Subjects without a reference start date retain missing
# study day values. There is no Study Day 0.

ds <- ds %>%
  derive_study_day(
    dm_domain = dm,
    tgdt = "DSSTDTC",
    refdt = "RFSTDTC",
    study_day_var = "DSSTDY"
  )


# 11. Select required SDTM variables --------------------------

ds <- ds %>%
  select(
    STUDYID,
    DOMAIN,
    USUBJID,
    DSSEQ,
    DSTERM,
    DSDECOD,
    DSCAT,
    VISITNUM,
    VISIT,
    DSDTC,
    DSSTDTC,
    DSSTDY
  )


# 12. Quality control -----------------------------------------

# Check dataset structure, record counts and unique keys.

stopifnot(
  nrow(ds) == nrow(pharmaverseraw::ds_raw),
  ncol(ds) == 12,
  !anyDuplicated(
    ds[c("STUDYID", "USUBJID", "DSSEQ")]
  ),
  !anyNA(ds$STUDYID),
  !anyNA(ds$USUBJID),
  !anyNA(ds$DSTERM),
  !anyNA(ds$DSDECOD),
  !anyNA(ds$DSCAT),
  !anyNA(ds$VISITNUM)
)


# Validate controlled terminology for disposition events.

disposition_events <- ds %>%
  filter(DSCAT == "DISPOSITION EVENT")

stopifnot(
  all(
    disposition_events$DSDECOD %in%
      study_ct$term_value
  )
)


# Validate protocol milestone mapping.

protocol_events <- ds %>%
  filter(DSCAT == "PROTOCOL MILESTONE")

stopifnot(
  all(protocol_events$DSDECOD == "RANDOMIZED")
)


# Validate free-text mapping for other events.

other_events <- ds %>%
  filter(DSCAT == "OTHER EVENT")

stopifnot(
  all(other_events$DSTERM == other_events$DSDECOD)
)


# Check ISO 8601 date formats.

stopifnot(
  all(
    str_detect(
      ds$DSSTDTC,
      "^\\d{4}-\\d{2}-\\d{2}$"
    ),
    na.rm = TRUE
  ),
  all(
    str_detect(
      ds$DSDTC,
      "^\\d{4}-\\d{2}-\\d{2}(T\\d{2}:\\d{2}(:\\d{2})?)?$"
    ),
    na.rm = TRUE
  ),
  !any(ds$DSSTDY == 0, na.rm = TRUE)
)


# 13. Display QC summary --------------------------------------

cat("\n--- DS Quality Control Summary ---\n")

cat("Number of records:", nrow(ds), "\n")
cat("Number of subjects:", n_distinct(ds$USUBJID), "\n")
cat("Number of variables:", ncol(ds), "\n")

cat("\nMissing values by variable:\n")
print(colSums(is.na(ds)))

cat("\nDisposition category distribution:\n")
print(table(ds$DSCAT, useNA = "ifany"))

cat("\nStandardized disposition term distribution:\n")
print(table(ds$DSDECOD, useNA = "ifany"))

cat("\nRecords with missing study day:\n")

print(
  ds %>%
    filter(is.na(DSSTDY)) %>%
    count(DSCAT, DSDECOD)
)

cat("\nAll programmed QC checks passed.\n")


# 14. Export final SDTM dataset -------------------------------

write.csv(
  ds,
  "question_1_sdtm/ds.csv",
  row.names = FALSE,
  na = ""
)

saveRDS(
  ds,
  "question_1_sdtm/ds.rds"
)

cat("\nDS dataset exported successfully.\n")
