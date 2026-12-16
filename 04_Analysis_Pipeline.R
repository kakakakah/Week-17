# 04_Analysis_Pipeline.R
# Runs the whole analysis in order. Run from the project root folder.
# 00 downloads the raw data only if it is not already there.

scripts <- file.path("R", c("00_download.R", "01_clean.R", "02_eda.R",
  "03_inference.R", "04_regression.R", "05_classification.R",
  "06_ancova.R", "07_timeseries.R"))
missing <- scripts[!file.exists(scripts)]
if (length(missing) > 0) {
  stop("Missing scripts: ", paste(missing, collapse = ", "),
       "\nSet the working directory to the project root.", call. = FALSE)
}
for (s in scripts) {
  message("\n===== Running ", s, " =====")
  source(s, local = new.env())
}
message("\nPipeline finished.")
