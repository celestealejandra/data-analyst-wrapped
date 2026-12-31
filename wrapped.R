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

# Personality: playful rules, evaluated in order. Require 10 files for
# specialization, 20 timed saves for night hours and 15 days for weekends.
p <- resumen_lenguajes$pct
k <- length(p)
diversity <- if (k > 1) -sum(p * log(p)) / log(k) else 0
share <- function(formats) sum(p[resumen_lenguajes$lenguaje %in% formats])
night <- sum(reloj$n[reloj$hora >= 22 | reloj$hora < 5]) / max(1, sum(reloj$n))
weekend <- fines_semana$dias_fin_de_semana / max(1, nrow(actividad_diaria))
stats_mix <- share(c("R","Stata","SAS"))
reports <- share(c("R Markdown","Quarto","Jupyter"))
top <- resumen_lenguajes$lenguaje[1]
pct_text <- function(x) sprintf("%.1f%%",100*x)
profile <- function(title,line,reason) list(title=title,line=line,reason=reason)
persona <- if (nrow(master) < 10) {
  profile("The Explorer","A few files. Plenty of possibilities.",
          "Fewer than 10 files. Too early to pick a specialty.")
} else if (sum(reloj$n) >= 20 && night >= .4) {
  profile("The Night Owl","The moon saw your final draft.",
          paste(pct_text(night),"of timed saves fell between 10 PM and 5 AM."))
} else if (nrow(actividad_diaria) >= 15 && weekend >= .45) {
  profile("The Weekend Warrior","Saturday had a few more rows.",
          paste(pct_text(weekend),"of observed days were weekends."))
} else if (n_graficos >= 10 && n_graficos >= .75*nrow(master)) {
  profile("The Data Artist","You came for the data. You stayed for the palette.",
          paste(n_graficos,"possible charts for",nrow(master),"code files."))
} else if (reports >= .5) {
  profile("The Academic Survivor","One more render before the deadline.",
          paste(pct_text(reports),"of files were notebooks or reports."))
} else if (p[1] >= .65) {
  title <- switch(top, R="The R Evangelist", Python="The Pythonista",
                  SQL="The Query Whisperer", "The Specialist")
  profile(title,"You know exactly which tool to reach for.",
          paste(top,"accounted for",pct_text(p[1]),"of your files."))
} else if (stats_mix >= .6 &&
           sum(p[resumen_lenguajes$lenguaje %in% c("R","Stata","SAS")] >= .15) >= 2) {
  profile("The Statistical Alchemist","One dataset. Several schools of thought.",
          paste("R, Stata and SAS together made up",pct_text(stats_mix),"of files."))
} else if (k >= 4 && diversity >= .75) {
  profile("The Polyglot","You switch syntax like you switch tabs.",
          paste(k,"formats with a normalized Shannon score of",sprintf("%.2f",diversity)))
} else {
  profile("The Generalist","A different tool for every question.",
          paste(k,"formats. The largest share was",pct_text(p[1])))
}
resumen_general$personality <- persona$title
resumen_general$personality_reason <- persona$reason
print(knitr::kable(resumen_general))
print(knitr::kable(resumen_lenguajes))
ranking <- resumen_lenguajes %>% slice_head(n = 7)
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

library(grid)
card <- function(name,bg) {
  png(file.path(output_dir,paste0(name,".png")),1080,1350,res=144,bg=bg)
  grid.newpage()
}
txt <- function(x,y,s,label,col,align="left",weight=2,width=476) {
 label <- as.character(label)
 probe <- textGrob(label,gp=gpar(fontfamily="sans",fontface=weight,fontsize=s))
 measured <- convertWidth(grobWidth(probe),"in",valueOnly=TRUE)*72
 s <- s*min(1,width/max(1,measured))
 grid.text(label,x=x/540,y=1-y/675,just=c(align,"centre"),
 gp=gpar(fontfamily="sans",fontface=weight,fontsize=s,col=col))
}
boxx <- function(x,y,w,h,col) {
 if(w>0 && h>0) grid.rect(x/540,1-y/675,w/540,h/675,just=c("left","top"),gp=gpar(fill=col,col=NA))
}
num <- function(n) format(n,big.mark=",",scientific=FALSE,trim=TRUE)
peak <- which.max(reloj$n)
shade <- function(n) c("#E4DBCA","#BEB0F7","#9076FA","#5C3CC7","#201940")[1+findInterval(n,c(1,2,3,5))]
card("01_top_formats","#15141C")
txt(32,37,13,"DATA ANALYST WRAPPED","#FFF9EC","left",2)
txt(508,37,13,paste0(wrapped_year,"   /   01"),"#FFF9EC","right",2)
boxx(32,61,476,2,"#FFF9EC")
txt(32,117,46,"Your top formats","#FFF9EC","left",2)
txt(32,177,24,paste(num(nrow(master)), "files across", nrow(resumen_lenguajes), "formats"),"#CBF65C","left",2)
colors <- c("#CBF65C","#FF94CB","#B7ABFF","#FFBC66","#76DFE3","#FD8B64","#ECE5D7")
for(i in seq_len(nrow(ranking))) {
 y <- 239+(i-1)*54
 txt(32,y,16,ranking$lenguaje[i],"#FFF9EC",width=116)
 boxx(157,y-10,226*ranking$n[i]/max(ranking$n),20,colors[i])
 txt(508,y,15,paste0(num(ranking$n[i]),"   ",sprintf("%.1f%%",100*ranking$pct[i])),"#FFF9EC","right",width=117)
}
boxx(32,612,476,1,"#FFF9EC")
txt(32,640,13,"Ranked by file count. Each file counts once.","#FFF9EC","left",1)
dev.off()
card("02_coding_calendar","#FFF9EC")
txt(32,37,13,"DATA ANALYST WRAPPED","#15141C","left",2)
txt(508,37,13,paste0(wrapped_year,"   /   02"),"#15141C","right",2)
boxx(32,61,476,2,"#15141C")
txt(32,115,44,paste(nrow(actividad_diaria),"days on record"),"#15141C","left",2)
txt(32,169,21,paste("Longest streak   /  ", resumen_general$longest_observed_streak,"days"),"#5C3CC7","left",2)
for(m in 0:11) {
 x <- 32+m%%4*123
 y <- 215+(m%/%4)*121
 txt(x,y,13,toupper(month.abb[m+1]),"#15141C")
 z <- calendario[as.integer(calendario$mes)==m+1,]
 for(j in seq_len(nrow(z))) boxx(x+(z$dia_semana[j]-1)*14,y+15+(z$semana[j]-1)*14,12,12,shade(z$n[j]))
}
txt(32,586,13,"Files per day","#15141C","left",2)
boxx(157,580,12,12,"#E4DBCA")
txt(174,586,12,"0","#15141C","left",2)
boxx(227,580,12,12,"#BEB0F7")
txt(244,586,12,"1","#15141C","left",2)
boxx(297,580,12,12,"#9076FA")
txt(314,586,12,"2","#15141C","left",2)
boxx(367,580,12,12,"#5C3CC7")
txt(384,586,12,"3-4","#15141C","left",2)
boxx(437,580,12,12,"#201940")
txt(454,586,12,"5+","#15141C","left",2)
boxx(32,612,476,1,"#15141C")
txt(32,640,13,"Monday first. Only the last modification of each file is visible.","#15141C","left",1)
dev.off()
card("03_coding_clock","#FF94CB")
txt(32,37,13,"DATA ANALYST WRAPPED","#15141C","left",2)
txt(508,37,13,paste0(wrapped_year,"   /   03"),"#15141C","right",2)
boxx(32,61,476,2,"#15141C")
txt(32,116,44,"Peak hour","#15141C","left",2)
txt(26,221,99,if(sum(reloj$n)>0) sprintf("%02d:00",reloj$hora[peak]) else "N/A","#15141C","left",2)
txt(32,309,20,paste(num(reloj$n[peak]),"files last saved during this hour"),"#15141C","left",2)
for(i in 1:24){
 h <- 175*reloj$n[i]/max(1,reloj$n)
 boxx(32+(i-1)*20,540-h,15,h,if(i==peak) "#FFF9EC" else "#15141C")
}
boxx(32,540,476,2,"#15141C")
txt(39,565,13,"00","#15141C","centre",2)
txt(99,565,13,"03","#15141C","centre",2)
txt(159,565,13,"06","#15141C","centre",2)
txt(219,565,13,"09","#15141C","centre",2)
txt(279,565,13,"12","#15141C","centre",2)
txt(339,565,13,"15","#15141C","centre",2)
txt(399,565,13,"18","#15141C","centre",2)
txt(459,565,13,"21","#15141C","centre",2)
boxx(32,612,476,1,"#15141C")
txt(32,640,13,"Local time. Each file contributes its last save only.","#15141C","left",1)
dev.off()
# Remaining cards share a header, baseline and footer.
ink <- "#15141C"
paper <- "#FFF9EC"
lime <- "#CBF65C"
purple <- "#B7ABFF"
orange <- "#FFBC66"
frame <- function(id,name,bg,fg,title,note) {
  card(paste0(id,"_",name), bg)
  txt(32,37,13,"DATA ANALYST WRAPPED",fg)
  txt(508,37,13,paste0(wrapped_year,"   /   ",id),fg,"right")
  boxx(32,61,476,2,fg)
  txt(32,115,44,title,fg)
  boxx(32,612,476,1,fg)
  txt(32,640,13,note,fg,"left",1)
}
# Monthly composition: keep color assignments consistent with card 01.
keys <- head(ranking$lenguaje,4)
bucket <- function(x) ifelse(x %in% keys, x, "Other")
groups <- c(keys,if(k>4) "Other")
monthly <- evolucion %>%
  mutate(m=month(mes),format_group=bucket(lenguaje)) %>%
  group_by(m,format_group) %>% summarise(total=sum(n),.groups="drop")
totals <- vapply(1:12,function(i) sum(monthly$total[monthly$m==i]),numeric(1))
frame("04","monthly_evolution",ink,paper,"Your coding eras",
      "Monthly file counts by last modification date.")
txt(32,173,21,if(max(totals)>0) paste("Peak month  / ",month.name[which.max(totals)],
    " / ",num(max(totals)),"files") else "No observed modifications", lime)
for(i in 1:12) {
  x <- 34+(i-1)*40
  y <- 468
  for(j in seq_along(groups)) {
    h <- 230*sum(monthly$total[monthly$m==i & monthly$format_group==groups[j]])/max(1,totals)
    boxx(x,y-h,30,h,colors[j])
    y <- y-h
  }
  if(totals[i]>0) txt(x+15,y-14,12,num(totals[i]),paper,"centre",width=38)
  txt(x+15,488,11,toupper(month.abb[i]),paper,"centre")
}
boxx(32,468,476,1,paper)
for(j in seq_along(groups)){
  x <- 32+(j-1)%%3*160
  y <- 536+(j-1)%/%3*33
  boxx(x,y-6,12,12,colors[j])
  txt(x+20,y,14,groups[j],paper,width=135)
}
if(!is.na(milestone_date) && in_period(milestone_date)) {
  txt(32,202,14,paste(format(milestone_date,"%b %d"),milestone_label),paper)
}
dev.off()

sources <- eras %>% count(era,wt=n,sort=TRUE,name="files")
if(nrow(sources)>1){
  frame("05","source_comparison",purple,ink,"Different sources",
        "Top format and its share within each source. Up to six sources shown.")
  txt(32,174,21,paste(nrow(sources),"sources  / ",num(nrow(master)),"files"),ink)
  for(i in seq_len(min(6,nrow(sources)))){
    z <- eras %>% filter(era==sources$era[i]) %>% arrange(desc(n),lenguaje)
    y <- 236+(i-1)*63
    txt(32,y,17,str_trunc(str_squish(z$era[1]),24),ink,width=216)
    txt(508,y,16,paste(z$lenguaje[1],pct_text(z$pct[1])),ink,"right",width=238)
    boxx(32,y+18,476,10,paper)
    boxx(32,y+18,476*z$pct[1],10,ink)
  }
} else {
  frame("05","source_comparison",purple,ink,"Your weekend mix",
        "Each date with a last modification counts once, regardless of file count.")
  txt(25,245,102,if(nrow(actividad_diaria)) pct_text(weekend) else "N/A",ink)
  txt(32,347,22,"of observed days fell on a weekend",ink)
  day_counts <- tabulate(wday(actividad_diaria$dia,week_start=1),nbins=7)
  for(i in 1:7){
    x <- 32+(i-1)*69
    h <- 130*day_counts[i]/max(1,day_counts)
    boxx(x,537-h,58,h,if(i>=6) paper else ink)
    txt(x+29,520-h,14,day_counts[i],ink,"centre")
    txt(x+29,565,13,c("MON","TUE","WED","THU","FRI","SAT","SUN")[i],ink,"centre")
  }
}
dev.off()

frame("06","potential_charts",orange,ink,"Data made visible",
      "Estimated from file paths and extensions. Some matches may be documents.")
txt(25,251,122,num(n_graficos),ink)
txt(32,356,23,"possible chart exports",ink)
txt(32,399,17,paste("Among",num(nrow(graficos)),"image and document files"),ink,"left",1)
hits <- graficos %>% filter(probable_grafico) %>% count(Extension,sort=TRUE)
for(i in seq_len(min(3,nrow(hits)))) {
  y <- 463+44*(i-1)
  txt(32,y,16,toupper(hits$Extension[i]),ink)
  boxx(114,y-8,300*hits$n[i]/max(hits$n),16,ink)
  txt(508,y,16,num(hits$n[i]),ink,"right",width=86)
}
dev.off()

frame("07","personality",lime,ink,"Analyst personality",
      "A playful reading of your file metadata. Rules are in wrapped.R.")
txt(32,203,26,"THE",ink)
words <- str_split(sub("^The ","",persona$title)," ")[[1]]
for(i in seq_along(words)) txt(28,277+77*(i-1),74,words[i],ink)
if(length(words)==1) {
  parts <- c(head(p,6),sum(tail(p,max(0,k-6))))
  for(i in seq_along(parts)) if(parts[i]>0) {
    x <- 32+476*sum(parts[seq_len(i-1)])
    boxx(x,365,476*parts[i],15,if(i==7) ink else colors[i+1])
  }
}
txt(32,432,21,persona$line,ink)
boxx(32,480,476,2,ink)
txt(32,519,14,"WHY THIS MATCH?",ink)
txt(32,560,18,persona$reason,ink,"left",1)
dev.off()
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
