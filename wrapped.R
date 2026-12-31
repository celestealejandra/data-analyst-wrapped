# Run source("wrapped.R") from the project root. Defaults to synthetic data.
local({
library(tidyverse)
library(lubridate)
library(scales)
if (!requireNamespace("knitr", quietly = TRUE)) stop("Install knitr first.")
# Configuration --------------------------------------------------------

wrapped_year <- as.integer(format(Sys.Date(), "%Y"))
input_dir <- "Input"
output_dir <- "Output"

# Local timestamps in inventories are interpreted in this time zone.
timezone <- Sys.timezone()
if (is.na(timezone) || !nzchar(timezone)) timezone <- "UTC"

# For non-ISO dates: choose "dmy" or "mdy".
date_order <- "dmy"
source_date_orders <- c() # e.g. c(work = "mdy", home = "dmy")

# Names are derived from filenames: archivos_backup.csv -> backup.
# Ignore creation timestamps for copied/backed-up files.
backup_sources <- character(0) # e.g. c("backup")
source_labels <- c() # e.g. c(work = "Industry", home = "Personal")

milestone_date <- as.Date(NA) # optional, e.g. as.Date("2026-09-14")
milestone_label <- ""
mode <- "demo"
privacy_mode <- TRUE
export_inventory <- export_detailed_statistics <- FALSE
sys.source(if (file.exists("config.R")) "config.R" else "config.example.R",
           envir = environment())
stopifnot(mode %in% c("demo", "folders", "csv"))
if (!identical(privacy_mode, FALSE)) {
  export_inventory <- export_detailed_statistics <- FALSE
  source_labels <- NULL
  milestone_date <- as.Date(NA)
}
output_dir <- file.path("Output", if (mode == "demo") "Demo" else
                          if (identical(privacy_mode, FALSE)) "Detailed" else "Private")

excluded_directories <- c(
  "dist", "build", "_internal", "site-packages", "dist-packages",
  ".venv", "venv", "virtualenv", "node_modules", "renv", "__pycache__",
  ".ipynb_checkpoints", ".git", ".cache", ".conda", "anaconda3",
  "miniconda3"
)

# Editable extension dictionary. Notebook and report formats are not
# necessarily tied to a specific programming language.
language_dictionary <- tribble(
  ~Extension, ~lenguaje,
  ".r",       "R",
  ".rmd",     "R Markdown",
  ".py",      "Python",
  ".ipynb",   "Jupyter",
  ".do",      "Stata",
  ".ado",     "Stata",
  ".sql",     "SQL",
  ".qmd",     "Quarto",
  ".jl",      "Julia",
  ".sas",     "SAS",
  ".m",       "MATLAB",
  ".js",      "JavaScript",
  ".ts",      "TypeScript",
  ".scala",   "Scala",
  ".java",    "Java",
  ".cpp",     "C++",
  ".c",       "C",
  ".sh",      "Shell",
  ".ps1",     "PowerShell",
  ".rs",      "Rust",
  ".go",      "Go",
  ".dax",     "DAX"
)

chart_extensions <- c(
  ".png", ".svg", ".pdf", ".jpeg", ".jpg", ".gph", ".tiff", ".tif", ".eps"
)

# A heuristic, not proof that an image is a statistical chart.
chart_pattern <- "plot|graf|gráf|graph|chart|figura|figure|visualiz|ggplot"

if (!date_order %in% c("dmy", "mdy") ||
    any(!source_date_orders %in% c("dmy", "mdy"))) {
  stop("Date orders must be dmy or mdy.")
}

if (anyDuplicated(language_dictionary$Extension)) {
  stop("Each extension must occur only once in language_dictionary.")
}

start_date <- as.Date(sprintf("%04d-01-01", wrapped_year))
year_end <- as.Date(sprintf("%04d-12-31", wrapped_year))
end_date <- min(year_end, Sys.Date())

if (is.na(start_date) || end_date < start_date) {
  stop("Choose a valid year that has already started.")
}


dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Helpers --------------------------------------------------------------

parse_timestamp <- function(x, order = date_order) {
  x <- str_trim(as.character(x))
  x <- str_replace_all(x, regex("a\\.?\\s*m\\.?", ignore_case = TRUE), "AM")
  x <- str_replace_all(x, regex("p\\.?\\s*m\\.?", ignore_case = TRUE), "PM")

  # ISO timestamps have an unambiguous year-first format.
  iso <- !is.na(x) & str_detect(x, "^\\d{4}[-/.]")
  result <- rep(as.POSIXct(NA, tz = timezone), length(x))
  if (any(iso)) result[iso] <- parse_date_time(
    x[iso], orders = c("ymd HMSz", "ymd HMz", "ymd HMS", "ymd HM", "ymd"),
    tz = timezone, quiet = TRUE, train = FALSE
  )
  if (any(!iso)) result[!iso] <- parse_date_time(
    x[!iso], orders = paste(order, c("IMS p", "IM p", "HMS", "HM", "")),
    tz = timezone, quiet = TRUE, train = FALSE
  )
  result
}

local_date <- function(x) as.Date(x, tz = timezone)
in_period <- function(x) !is.na(x) & x >= start_date & x <= end_date

is_dependency <- function(path) {
  # Compare literal directory names instead of treating them as regex.
  map_lgl(str_split(str_to_lower(path), fixed("/")), function(parts) {
    if (length(parts) < 2) return(FALSE)
    any(head(parts, -1) %in% str_to_lower(excluded_directories))
  })
}

# Load inventories -----------------------------------------------------

if (mode == "folders") {
  sys.source("extraer_inventario.R", envir = environment())
  inventories <- extraer_inventario(
    carpetas, c(excluded_directories, ".rproj.user", "$recycle.bin", "system volume information"),
    substring(c(language_dictionary$Extension, chart_extensions), 2),
    chart_pattern, "Output"
  )
} else {
  files <- if (mode == "demo") "examples/archivos_demo.csv" else
    list.files(input_dir, pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE)
  if (!length(files)) stop("No inventory CSV found.")
  ids <- str_remove(tools::file_path_sans_ext(basename(files)),
                    regex("^(archivos_|files_|inventory_)", ignore_case = TRUE))
  if (anyDuplicated(ids) || any(!nzchar(ids))) stop("Use unique source names.")
  inventories <- setNames(as.list(files), ids)
}
if (length(setdiff(backup_sources, names(inventories)))) stop("Unknown backup source.")
if (isTRUE(export_inventory)) dir.create(file.path(output_dir, "Inventories"), showWarnings = FALSE)

archivos <- imap_dfr(inventories, function(item, id) {
  data <- if (is.character(item)) read_csv(
    item, col_types = cols(.default = col_character()), show_col_types = FALSE,
    progress = FALSE
  ) else item
  required <- c("Extension", "Length", "CreationTime", "LastWriteTime")
  if (!all(required %in% names(data))) stop("Missing inventory columns.")
  if ("FullName" %in% names(data)) {
    data <- data %>%
      mutate(ruta = chartr("\\", "/", FullName)) %>%
      filter(!is.na(ruta), nzchar(ruta)) %>%
      distinct(ruta, .keep_all = TRUE) %>%
      mutate(dependencia = is_dependency(ruta),
             probable_grafico = str_to_lower(Extension) == ".gph" |
               str_detect(ruta, regex(chart_pattern, ignore_case = TRUE)))
  } else {
    if (!all(c("file_id", "probable_grafico") %in% names(data))) stop("Invalid inventory.")
    data <- distinct(data, file_id, .keep_all = TRUE)
    if (!"dependencia" %in% names(data)) data$dependencia <- FALSE
  }
  idx <- match(id, names(inventories))
  ord <- if (id %in% names(source_date_orders)) source_date_orders[[id]] else date_order
  clean <- data %>%
    transmute(Extension = str_to_lower(str_trim(Extension)),
              Length = suppressWarnings(as.numeric(Length)),
              fecha_creacion = parse_timestamp(CreationTime, ord),
              tiene_hora = str_detect(LastWriteTime, "[0-9]{1,2}:[0-9]{2}"),
              fecha_modificacion = parse_timestamp(LastWriteTime, ord),
              dependencia = as.logical(dependencia),
              probable_grafico = as.logical(probable_grafico)) %>%
    filter(Extension %in% c(language_dictionary$Extension, chart_extensions))
  if (isTRUE(export_inventory)) {
    clean %>%
      transmute(file_id = sprintf("file_%07d", row_number()), Extension, Length,
                CreationTime = format(fecha_creacion, "%Y-%m-%d %H:%M:%S", tz = timezone),
                LastWriteTime = format(fecha_modificacion, "%Y-%m-%d %H:%M:%S", tz = timezone),
                dependencia, probable_grafico) %>%
      write_csv(file.path(output_dir, "Inventories", paste0("inventory_", idx, ".csv")), na = "")
  }
  clean %>% mutate(origen = if (identical(privacy_mode, FALSE)) id else paste("Source", idx),
                   creacion_confiable = !id %in% backup_sources)
}) %>%
  mutate(dia_creacion = local_date(fecha_creacion),
         dia_modificacion = local_date(fecha_modificacion),
         modificacion_en_periodo = in_period(dia_modificacion),
         creacion_en_periodo = creacion_confiable & in_period(dia_creacion)) %>%
  left_join(language_dictionary, by = "Extension")
rm(inventories)

scripts <- archivos %>%
  filter(!is.na(lenguaje))

auditoria <- scripts %>%
  count(origen, lenguaje, dependencia, name = "archivos")

calidad_fechas <- archivos %>%
  group_by(origen) %>%
  summarise(
    archivos = n(),
    creacion_no_parseada = sum(is.na(fecha_creacion)),
    modificacion_no_parseada = sum(is.na(fecha_modificacion)),
    .groups = "drop"
  )

if (any(calidad_fechas$modificacion_no_parseada > 0)) {
  warning("Some modification timestamps could not be parsed. Check date_order and date_audit.csv.")
}

master <- scripts %>%
  filter(!dependencia, modificacion_en_periodo | creacion_en_periodo)

if (!nrow(master)) stop("No eligible code files found for the selected period.")

# All activity statistics below use LAST modification only, not all edits.
actividad <- master %>% filter(modificacion_en_periodo)

# Statistics -----------------------------------------------------------

resumen_lenguajes <- master %>%
  count(lenguaje, sort = TRUE) %>%
  arrange(desc(n), lenguaje) %>%
  mutate(pct = n / sum(n))

resumen_origen <- master %>%
  group_by(origen) %>%
  summarise(
    archivos = n(),
    lenguajes_formatos = n_distinct(lenguaje),
    creacion_registrada = sum(creacion_en_periodo),
    ultima_modificacion_en_periodo = sum(modificacion_en_periodo),
    dias_observados = n_distinct(dia_modificacion[modificacion_en_periodo]),
    .groups = "drop"
  )

evolucion <- actividad %>%
  mutate(mes = floor_date(dia_modificacion, "month")) %>%
  count(mes, lenguaje) %>%
  complete(
    mes = seq.Date(start_date, floor_date(end_date, "month"), by = "month"),
    lenguaje = unique(master$lenguaje),
    fill = list(n = 0L)
  )

actividad_diaria <- actividad %>%
  count(dia = dia_modificacion, sort = TRUE)

rachas <- actividad_diaria %>%
  arrange(dia) %>%
  mutate(racha = cumsum(is.na(lag(dia)) | as.integer(dia - lag(dia)) != 1L)) %>%
  group_by(racha) %>%
  summarise(inicio = min(dia), fin = max(dia), dias = n(), .groups = "drop") %>%
  arrange(desc(dias), inicio)

horarios <- actividad %>%
  filter(tiene_hora) %>%
  mutate(
    hora = hour(fecha_modificacion),
    horario = case_when(
      hora < 6 ~ "Overnight",
      hora < 12 ~ "Morning",
      hora < 18 ~ "Afternoon",
      TRUE ~ "Evening"
    )
  )

reloj <- horarios %>%
  count(hora) %>%
  complete(hora = 0:23, fill = list(n = 0L))

fines_semana <- actividad_diaria %>%
  summarise(
    dias_observados = n(),
    dias_fin_de_semana = sum(wday(dia, week_start = 1) >= 6),
    pct = if (n() > 0) dias_fin_de_semana / n() else NA_real_
  )

versatilidad <- actividad %>%
  mutate(mes = floor_date(dia_modificacion, "month")) %>%
  group_by(mes) %>%
  summarise(
    lenguajes_formatos = n_distinct(lenguaje),
    archivos = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(lenguajes_formatos), desc(archivos))

# File sizes are not lines of code. Notebooks may include rendered output.
tamanos <- master %>%
  filter(is.finite(Length), Length >= 0) %>%
  group_by(lenguaje) %>%
  summarise(
    archivos = n(),
    kib_totales = sum(Length) / 1024,
    kib_mediana = median(Length) / 1024,
    kib_maximo = max(Length) / 1024,
    .groups = "drop"
  ) %>%
  arrange(desc(kib_totales))

graficos <- archivos %>%
  filter(!dependencia, Extension %in% chart_extensions, modificacion_en_periodo)

resumen_graficos <- graficos %>%
  count(origen, probable_grafico)

eras <- master %>%
  mutate(era = origen)

if (length(source_labels)) {
  eras <- eras %>%
    mutate(era = coalesce(unname(source_labels[origen]), origen))
}

eras <- eras %>%
  count(era, lenguaje) %>%
  group_by(era) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup()

n_graficos <- sum(graficos$probable_grafico)
resumen_general <- tibble(
  year = wrapped_year,
  through = end_date,
  eligible_code_files = nrow(master),
  language_formats = n_distinct(master$lenguaje),
  top_language_format = first(resumen_lenguajes$lenguaje),
  observed_modification_days = nrow(actividad_diaria),
  longest_observed_streak = if (nrow(rachas)) max(rachas$dias) else 0L,
  potential_chart_files = n_graficos
)

print(knitr::kable(resumen_general))
print(knitr::kable(resumen_lenguajes))

# Visual identity ------------------------------------------------------

font_family <- "sans"
base_palette <- c(
  "R" = "#C2F970", "SQL" = "#FF90E8", "Stata" = "#B8A1FF",
  "Python" = "#FFC857", "Quarto" = "#71E5FF", "Jupyter" = "#FF9B73",
  "R Markdown" = "#95D5B2"
)

languages <- sort(unique(master$lenguaje))
extra_languages <- setdiff(languages, names(base_palette))
extra_palette <- if (length(extra_languages)) {
  set_names(hue_pal(l = 75, c = 70)(length(extra_languages)), extra_languages)
} else character(0)
paleta <- c(base_palette, extra_palette)

fondo <- "#171717"
theme_wrapped <- theme_minimal(base_family = font_family, base_size = 11) +
  theme(
    plot.background = element_rect(fill = fondo, colour = NA),
    panel.background = element_rect(fill = fondo, colour = NA),
    text = element_text(colour = "white"),
    axis.text = element_text(colour = "white"),
    panel.grid.major.y = element_line(colour = "#353535"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(size = 23, face = "bold"),
    plot.subtitle = element_text(size = 12, colour = "grey80"),
    plot.caption = element_text(size = 9, colour = "grey75", hjust = 0),
    legend.position = "bottom",
    legend.title = element_blank(),
    plot.margin = margin(18, 18, 18, 18)
  )

# Charts ---------------------------------------------------------------

# Limit the ranking to seven categories for legibility; the CSV is complete.
ranking <- resumen_lenguajes %>% slice_head(n = 7)
top_formats <- resumen_lenguajes %>%
  filter(n == max(n)) %>% pull(lenguaje)
top_title <- if (length(top_formats) == 1L) {
  paste0("Your top format:\n", top_formats)
} else "A tie at the top."

plot_lenguajes <- ggplot(ranking, aes(n, fct_reorder(lenguaje, n), fill = lenguaje)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(n, " / ", percent(pct, accuracy = 0.1))),
            hjust = -0.08, colour = "white", family = font_family, size = 3.6) +
  scale_fill_manual(values = paleta) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.55))) +
  labs(
    title = top_title,
    subtitle = paste(nrow(master), "eligible code files"),
    caption = paste("FILE COUNTS, NOT TIME SPENT /", wrapped_year),
    x = NULL, y = NULL
  ) +
  theme_wrapped +
  theme(axis.text.x = element_blank(), panel.grid = element_blank(),
        legend.position = "none", axis.text.y = element_text(size = 11))

# Calendar arranged by month for a readable 4:5 card.
calendario <- tibble(dia = seq.Date(start_date, end_date, by = "day")) %>%
  left_join(actividad_diaria, by = "dia") %>%
  mutate(
    n = replace_na(n, 0L),
    mes = factor(month(dia), levels = 1:12, labels = month.abb),
    dia_semana = wday(dia, week_start = 1),
    semana = as.integer(
      (floor_date(dia, "week", week_start = 1) -
         floor_date(floor_date(dia, "month"), "week", week_start = 1)) / 7
    ) + 1L
  )

plot_calendario <- ggplot(calendario, aes(dia_semana, semana, fill = n)) +
  geom_tile(width = 0.86, height = 0.86) +
  facet_wrap(~mes, ncol = 3, drop = FALSE) +
  scale_fill_gradientn(colours = c("#303030", "#648F39", "#C2F970"), trans = "sqrt") +
  scale_x_continuous(breaks = 1:7, labels = c("M", "T", "W", "T", "F", "S", "S"),
                     limits = c(0.5, 7.5)) +
  scale_y_reverse(breaks = NULL, limits = c(6.5, 0.5)) +
  coord_equal() +
  labs(title = "A year in code.",
       subtitle = paste(nrow(actividad_diaria), "observed modification days"),
       caption = "Last modification dates only. Future days are omitted.",
       x = NULL, y = NULL) +
  theme_wrapped +
  theme(panel.grid = element_blank(), strip.text = element_text(colour = "white"),
        axis.text.x = element_text(size = 7), legend.position = "bottom")

plot_horarios <- ggplot(reloj, aes(hora, n)) +
  geom_col(fill = "#B8A1FF", width = 0.8) +
  scale_x_continuous(breaks = seq(0, 23, 3),
                     labels = sprintf("%02d:00", seq(0, 23, 3)),
                     limits = c(-0.5, 23.5)) +
  coord_polar(start = 0) +
  labs(title = "When data calls.",
       subtitle = if (nrow(horarios)) "Your observed coding clock" else "No timed modifications found",
       caption = "Local time of last recorded file modification. Not working hours.",
       x = NULL, y = NULL) +
  theme_wrapped +
  theme(axis.text.y = element_blank(), panel.grid.major.x = element_blank())

plot_evolucion <- ggplot(evolucion, aes(mes, n, fill = lenguaje)) +
  geom_col(width = 23) +
  scale_fill_manual(values = paleta) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b") +
  labs(title = "Your coding eras.",
       subtitle = "A year of changing interests",
       caption = paste("Last modification dates /", wrapped_year),
       x = NULL, y = "Files") +
  theme_wrapped

if (!is.na(milestone_date) && milestone_date >= start_date && milestone_date <= end_date) {
  plot_evolucion <- plot_evolucion +
    geom_vline(xintercept = milestone_date, colour = "white", linetype = "dashed") +
    labs(subtitle = if (nzchar(milestone_label)) milestone_label else "A milestone in your year")
}

# Source labels can be anonymized in configuration.
plot_eras <- ggplot(eras, aes(era, pct, fill = lenguaje)) +
  geom_col(width = 0.7) +
  scale_fill_manual(values = paleta) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 15)) +
  scale_y_continuous(labels = label_percent()) +
  labs(title = "Same nerd.\nDifferent sources.",
       subtitle = "Your coding toolbox by inventory",
       caption = "Distribution of eligible code files by source.",
       x = NULL, y = NULL) +
  theme_wrapped +
  theme(axis.text.x = element_text(size = 10))

plot_graficos <- ggplot() +
  annotate("text", x = 0.5, y = 0.85, label = "DATA MADE VISIBLE.",
           family = font_family, size = 6, colour = fondo) +
  annotate("text", x = 0.5, y = 0.52, label = format(n_graficos, big.mark = ","),
           family = font_family, size = 34, colour = fondo) +
  annotate("text", x = 0.5, y = 0.27, label = "Potential chart files",
           family = font_family, size = 6, colour = fondo) +
  annotate("text", x = 0.5, y = 0.12, label = "Detected from extensions and paths.",
           family = font_family, size = 3.7, colour = fondo) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
  theme_void() +
  theme(plot.background = element_rect(fill = "#FF90E8", colour = NA))

# Export ---------------------------------------------------------------

plots <- list(
  "01_top_formats" = plot_lenguajes,
  "02_coding_calendar" = plot_calendario,
  "03_coding_clock" = plot_horarios,
  "04_monthly_evolution" = plot_evolucion,
  "05_source_comparison" = plot_eras,
  "06_potential_charts" = plot_graficos
)

iwalk(plots, ~ ggsave(
  filename = file.path(output_dir, paste0(.y, ".png")),
  plot = .x, width = 6, height = 7.5, units = "in", dpi = 180, bg = NULL
))

# Aggregated statistics only: no source paths or filenames are exported.
# Source names may still be sensitive; review outputs before sharing.
tables <- list(
  summary = resumen_general,
  languages = resumen_lenguajes,
  sources = resumen_origen,
  dependency_audit = auditoria,
  date_audit = calidad_fechas,
  monthly = evolucion,
  daily = actividad_diaria,
  streaks = rachas,
  clock = reloj,
  time_of_day = horarios %>% count(horario, sort = TRUE),
  weekends = fines_semana,
  versatility = versatilidad,
  file_sizes = tamanos,
  chart_candidates = resumen_graficos
)

if (isTRUE(export_detailed_statistics)) iwalk(tables, ~ write_csv(.x, file.path(output_dir, paste0(.y, ".csv"))))

message("Wrapped created in ", normalizePath(output_dir))
message("Review results before sharing. Never commit private inventory CSVs.")
invisible(NULL)
})
