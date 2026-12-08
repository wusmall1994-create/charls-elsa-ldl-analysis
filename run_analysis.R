# Run from the repository root: Rscript run_analysis.R CHARLS_DIR ELSA_DIR
# CHARLS_DIR contains the original year folders and Harmonized CHARLS Version D.
# ELSA_DIR contains the extracted UKDS 5050 Stata data files, including Harmonized
# ELSA Version H and wave-specific core and nurse files. Obtain data from their
# providers under the applicable access terms. R packages: haven and survey.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, all(dir.exists(args)))
Sys.setenv(CHARLS_DIR = args[1], ELSA_DIR = args[2])
for (script in c("followup_sensitivity", "threshold_analysis", "measurement_audit",
                 "medication", "diagnosis_followup", "reporting_checks")) {
  cat("\n", script, "\n")
  source(paste0("charls_elsa_", script, ".R"))
}
cat("Trajectory plot:", file.path(tempdir(), "CHARLS_ELSA_LDL_trajectories.png"), "\n")
source("charls_residence.R")
