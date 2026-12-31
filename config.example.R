# Copy to config.R for personal use. Run wrapped.R from the project root.
wrapped_year <- 2026
mode <- "demo" # demo | folders | csv
carpetas <- c(personal = "~/Documents/Projects")
input_dir <- "Input"
backup_sources <- character() # e.g. c("backup")
source_date_orders <- c() # e.g. c(work = "mdy")
privacy_mode <- TRUE
# These options only apply with privacy_mode <- FALSE
export_inventory <- FALSE
export_detailed_statistics <- FALSE
source_labels <- c() # e.g. c(personal = "Personal")
