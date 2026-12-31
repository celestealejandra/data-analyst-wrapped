# Data Analyst Wrapped | Ejecuta desde la carpeta que contiene wrapped.R
# Instala una vez con install.packages(c("fs", "readr"))
# Mantén este archivo con tus rutas y los CSV privados fuera de Git.

# Configuración -----------------------------------------------------------
carpetas <- c(
  personal = "~/Documents"
  # , trabajo = "C:/Proyectos"
  # , maestria = "E:/BACKUPS/MAESTRIA COLMEX"
)

directorio_salida <- "Input"
sobrescribir <- FALSE  # TRUE reemplaza el inventario anterior del mismo origen

# No filtramos por año. wrapped.R aplica el periodo y las reglas de respaldo.
# Usa nombres de origen neutros, pueden aparecer en las tarjetas.

extraer_inventario <- function(carpetas, directorio_salida, sobrescribir = FALSE) {
  for (paquete in c("fs", "readr")) {
    if (!requireNamespace(paquete, quietly = TRUE)) {
      stop("Instala el paquete con install.packages('", paquete, "')")
    }
  }

  origenes <- names(carpetas)
  if (!length(carpetas) || is.null(origenes) || anyNA(origenes) ||
      any(!grepl("^[a-zA-Z0-9_-]+$", origenes)) ||
      anyDuplicated(tolower(origenes))) {
    stop("Usa nombres de origen únicos con letras simples, números, _ o -.")
  }
  if (anyNA(carpetas) || any(!nzchar(carpetas)) || !all(fs::dir_exists(carpetas))) {
    stop("Revisa las rutas configuradas. Todas deben ser carpetas existentes.")
  }

  raices <- fs::path_real(unname(carpetas))
  clave <- function(ruta) {
    ruta <- sub("/+$", "", as.character(ruta))
    if (.Platform$OS.type == "windows") tolower(ruta) else ruta
  }
  claves <- paste0(clave(raices), "/")
  for (ruta in claves) {
    if (sum(startsWith(claves, ruta)) > 1L) {
      stop("Hay carpetas repetidas o anidadas. Elige raíces independientes.")
    }
  }

  fs::dir_create(directorio_salida)
  destinos <- fs::path(directorio_salida, paste0("archivos_", origenes, ".csv"))
  existentes <- destinos[fs::file_exists(destinos)]
  if (length(existentes) && !sobrescribir) {
    stop("Ya existe: ", paste(existentes, collapse = ", "),
         ". Para actualizar estos CSV usa sobrescribir <- TRUE.")
  }

  excluir <- c(
    "dist", "build", "_internal", "site-packages", "dist-packages",
    ".venv", "venv", "virtualenv", "node_modules", "renv", "__pycache__",
    ".ipynb_checkpoints", ".git", ".cache", ".conda", "anaconda3",
    "miniconda3", ".rproj.user", "$recycle.bin", "system volume information"
  )
  extensiones <- c(
    "r", "rmd", "py", "ipynb", "do", "ado", "sql", "qmd", "jl", "sas",
    "m", "js", "ts", "scala", "java", "cpp", "c", "sh", "ps1", "rs", "go", "dax",
    "png", "svg", "pdf", "jpeg", "jpg", "gph", "tiff", "tif", "eps"
  )
  omitir <- clave(fs::path_real(directorio_salida))
  if (file.exists("wrapped.R") && fs::dir_exists("Output")) {
    omitir <- c(omitir, clave(fs::path_real("Output")))
  }
  if (any(clave(raices) %in% omitir)) stop("Elige carpetas de proyectos como origen.")

  # Recorre una carpeta a la vez para saltar dependencias antes de entrar.
  explorar <- function(raiz) {
    pendientes <- as.character(raiz)
    bloques <- list()
    while (length(pendientes)) {
      actual <- pendientes[[length(pendientes)]]
      pendientes <- pendientes[-length(pendientes)]
      rutas <- fs::dir_ls(actual, all = TRUE, recurse = FALSE, fail = FALSE)
      if (!length(rutas)) next
      info <- fs::file_info(rutas, follow = FALSE, fail = FALSE)
      if (anyNA(info$type)) warning("Hay entradas sin metadatos en ", actual)
      entrar <- info$type %in% "directory" &
        !tolower(fs::path_file(info$path)) %in% excluir &
        !clave(info$path) %in% omitir
      pendientes <- c(pendientes, as.character(info$path[entrar]))

      ext <- tolower(fs::path_ext(info$path))
      tomar <- info$type %in% "file" & ext %in% extensiones
      if (!any(tomar)) next
      archivos <- info[tomar, ]
      # La fecha de creación queda vacía si el sistema no la proporciona.
      bloques[[length(bloques) + 1L]] <- data.frame(
        Name = as.character(fs::path_file(archivos$path)),
        FullName = as.character(archivos$path),
        Extension = paste0(".", ext[tomar]),
        Length = as.numeric(archivos$size),
        CreationTime = format(archivos$birth_time, "%Y-%m-%d %H:%M:%S", tz = ""),
        LastWriteTime = format(archivos$modification_time, "%Y-%m-%d %H:%M:%S", tz = ""),
        stringsAsFactors = FALSE
      )
    }
    if (!length(bloques)) stop("No se encontraron archivos compatibles en ", raiz)
    do.call(rbind, bloques)
  }

  conteos <- integer(length(raices))
  for (i in seq_along(raices)) {
    message("Explorando ", origenes[i], "...")
    inventario <- explorar(raices[i])
    readr::write_csv(inventario, destinos[i], na = "")
    conteos[i] <- nrow(inventario)
  }
  data.frame(origen = origenes, archivos = conteos, csv = as.character(destinos))
}

# Ejecutar ---------------------------------------------------------------
resumen_inventario <- extraer_inventario(carpetas, directorio_salida, sobrescribir)
print(resumen_inventario, row.names = FALSE)
