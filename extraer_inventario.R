# Helper loaded by wrapped.R. Returns metadata in memory only.
extraer_inventario <- function(carpetas, excluir, extensiones, chart_pattern, output_dir) {
  if (!requireNamespace("fs", quietly = TRUE)) stop("Install fs first.")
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

  omitir <- clave(fs::path_real(output_dir))
  if (fs::dir_exists("Input")) omitir <- c(omitir, clave(fs::path_real("Input")))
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
        probable_grafico = ext[tomar] == "gph" |
          grepl(chart_pattern, archivos$path, ignore.case = TRUE),
        Extension = paste0(".", ext[tomar]),
        Length = as.numeric(archivos$size),
        CreationTime = format(archivos$birth_time, "%Y-%m-%d %H:%M:%S", tz = ""),
        LastWriteTime = format(archivos$modification_time, "%Y-%m-%d %H:%M:%S", tz = ""),
        stringsAsFactors = FALSE
      )
    }
    if (!length(bloques)) stop("No se encontraron archivos compatibles en ", raiz)
    datos <- do.call(rbind, bloques)
    rownames(datos) <- NULL
    datos$file_id <- sprintf("file_%07d", seq_len(nrow(datos)))
    datos
  }

  setNames(lapply(raices, explorar), origenes)
}
