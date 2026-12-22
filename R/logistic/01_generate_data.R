# =============================================================================
# 01_generate_data.R
# DATA SOURCE STEP.
#
# This assignment analyses a REAL dataset supplied by the group
# ("FINALIZED DATA KA IDA.sav"). No data are simulated, so no set.seed()
# outcome-generating mechanism is used here. The file name is kept because the
# assignment's required repository structure lists it.
#
# What this script does:
#   1. Confirms the raw SPSS file exists and records its checksum, so any later
#      change to the raw data can be detected.
#   2. Writes a plain-text CSV copy of the raw file (all rows and columns,
#      value codes unchanged) to data/raw/ for readers without SPSS.
#   3. Exports the SPSS variable labels and value labels to docs/ as a
#      machine-generated codebook.
# The original .sav file is never modified.
# =============================================================================

source(file.path("R", "logistic", "00_setup.R"))

stopifnot(file.exists(path_raw))
raw_md5 <- unname(tools::md5sum(path_raw))
message("Raw file MD5: ", raw_md5)

raw_sav <- haven::read_sav(path_raw)

# CSV copy of the raw data: numeric codes, no cleaning
raw_sav |>
  haven::zap_labels() |>
  readr::write_csv(path_raw_csv, na = "")

# Codebook from the SPSS metadata
codebook <- purrr::imap_dfr(raw_sav, function(x, nm) {
  lbls <- attr(x, "labels")
  tibble(
    variable     = nm,
    spss_label   = paste(as.character(attr(x, "label") %||% NA_character_), collapse = " "),
    value_labels = if (is.null(lbls)) NA_character_ else
      paste0(unname(lbls), " = ", names(lbls), collapse = "; ")
  )
})
readr::write_csv(codebook, file.path("docs", "spss_codebook.csv"))

writeLines(
  c(paste("raw_file:", path_raw), paste("md5:", raw_md5),
    paste("rows:", nrow(raw_sav)), paste("columns:", ncol(raw_sav)),
    paste("checked:", format(Sys.Date()))),
  file.path("data", "raw", "RAW_FILE_CHECKSUM.txt")
)
