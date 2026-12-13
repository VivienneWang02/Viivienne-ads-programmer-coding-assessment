
# Run all required R scripts from the repository root.
# Usage: Rscript run_all.R
# Alternatively: source("run_all.R") in RStudio.

# 1. Define scripts --------------------------------------------

scripts <- c(
  "question_1_sdtm/01_create_ds_domain.R",
  "question_2_adam/create_adsl.R",
  "question_3_tlg/01_create_ae_summary_table.R",
  "question_3_tlg/02_create_visualizations.R"
)

# 2. Check that all scripts exist ------------------------------

stopifnot(all(file.exists(scripts)))

# Store batch execution logs separately to preserve
# the original, individually validated execution logs.

log_dir <- "run_all_logs"

dir.create(
  log_dir,
  showWarnings = FALSE,
  recursive = TRUE
)

# 3. Execute each script in a separate R session --------------

statuses <- vapply(
  scripts,
  function(script) {
    
    log_file <- file.path(
      log_dir,
      sub("\\.R$", ".log", basename(script))
    )
    
    cat("\nRunning:", script, "\n")
    
    status <- system2(
      command = file.path(R.home("bin"), "Rscript"),
      args = c("--vanilla", shQuote(script)),
      stdout = log_file,
      stderr = log_file
    )
    
    cat(
      "\nExit status:", status, "\n",
      file = log_file,
      append = TRUE
    )
    
    cat("Exit status:", status, "\n")
    
    as.integer(status)
  },
  integer(1)
)

# 4. Summarize execution results -------------------------------

run_status <- data.frame(
  script = scripts,
  exit_status = unname(statuses),
  result = ifelse(
    statuses == 0,
    "PASS",
    "FAIL"
  ),
  row.names = NULL
)

write.csv(
  run_status,
  "run_status.csv",
  row.names = FALSE
)

cat("\n--- Execution Summary ---\n")
print(run_status, row.names = FALSE)

# 5. Confirm successful execution ------------------------------

if (any(statuses != 0L)) {
  stop(
    "One or more scripts failed. Please review run_all_logs/.",
    call. = FALSE
  )
}

cat("\nAll required R scripts completed successfully.\n")

