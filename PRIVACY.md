# Data Analyst Wrapped

Extract the folder and run from its root. Install dependencies once with
`install.packages(c("tidyverse", "lubridate", "scales", "knitr", "fs"))`.
Run `source("wrapped.R")` for the synthetic demo in Output/Demo.

For personal use, copy config.example.R to config.R. Set mode to "folders"
and edit carpetas, or use "csv" to read every inventory in Input.
Keep config.R private. Only run configurations you trust, since they contain R code.

Private mode processes metadata locally, uses generic source labels, suppresses
custom milestones and writes six PNG cards to Output/Private. The extractor
is a helper called by wrapped.R. Paths are used transiently to filter files and
classify possible charts. Project file contents are not read. Legacy inventories
are read locally and left unchanged. Errors may include local paths.

With privacy_mode set to FALSE, source names may appear in Output/Detailed.
Enable export_inventory or export_detailed_statistics separately. Inventories
omit names and paths but contain dates and sizes. Use neutral source names.
When reimporting numbered inventories, update backup_sources to their new IDs.
Keep all inventories private. Turning exports off does not erase prior files.

Review cards for sensitive schedules and patterns before sharing. Avoid synced
folders if you want to prevent cloud copies. Git ignore rules do not affect
tracked files or history. The only CSV intended for Git is the synthetic example.

Run Rscript --vanilla tests/privacy.R from the root to check private exports.
