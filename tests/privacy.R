local({
  tmp <- tempfile()
  dir.create(tmp)
  stopifnot(file.copy(c("wrapped.R", "extraer_inventario.R"), tmp))
  dir.create(file.path(tmp, "Input"))
  demo <- read.csv("examples/archivos_demo.csv")
  demo$FullName <- paste0("SecretClient/", demo$FullName)
  demo$Name <- paste0("SecretClient_", demo$Name)
  write.csv(demo, file.path(tmp, "Input", "archivos_demo.csv"), row.names = FALSE)
  old <- setwd(tmp)
  tryCatch({
    cfg <- c('mode <- "csv"', 'wrapped_year <- 2026',
             'export_inventory <- TRUE', 'export_detailed_statistics <- TRUE')
    writeLines(cfg, "config.R")
    source("wrapped.R")
    stopifnot(length(list.files("Output/Private", pattern = "[.]png$")) == 6,
              !length(list.files("Output", pattern = "[.]csv$", recursive = TRUE)))
    writeLines(c(cfg, "privacy_mode <- FALSE"), "config.R")
    source("wrapped.R")
    files <- list.files("Output/Detailed", pattern = "[.]csv$", full.names = TRUE, recursive = TRUE)
    stopifnot(length(files) == 15,
              !any(grepl("SecretClient|FullName", unlist(lapply(files, readLines)))),
              read.csv("Output/Detailed/summary.csv")$eligible_code_files == 360)
  }, finally = setwd(old))
})
