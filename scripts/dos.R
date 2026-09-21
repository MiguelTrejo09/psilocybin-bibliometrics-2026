# ============================================================
# ANALISIS BIBLIOMETRICO DEL CORPUS DE PSILOCIBINA
# Bateria bibliometrix B01-B22
#
# Entradas:
#   1. Archivo BibTeX integrado
#   2. CSV previamente deduplicado por Python
#
# La deduplicacion se realiza externamente.
# ============================================================

suppressPackageStartupMessages({
  
  paquetes <- c(
    "bibliometrix",
    "dplyr",
    "ggplot2",
    "tidyr"
  )
  
  faltan <- paquetes[
    !paquetes %in% rownames(installed.packages())
  ]
  
  if (length(faltan) > 0) {
    install.packages(faltan)
  }
  
  invisible(
    lapply(
      paquetes,
      library,
      character.only = TRUE
    )
  )
})

# ------------------------------------------------------------
# Configuracion general
# ------------------------------------------------------------

RETRACTED <- c(
  "10.1177/02698811241234247",
  "10.3389/fnins.2023.1168911"
)

# ------------------------------------------------------------
# Funciones de normalizacion
# ------------------------------------------------------------

normalize_doi <- function(x) {
  
  x <- trimws(as.character(x))
  x <- tolower(x)
  
  x <- sub(
    "^https?://(dx\\.)?doi\\.org/",
    "",
    x
  )
  
  x <- gsub(
    "[[:space:]]+",
    "",
    x
  )
  
  x <- gsub(
    "[;,.]+$",
    "",
    x
  )
  
  x[
    is.na(x) |
      !nzchar(x) |
      x %in% c("na", "nan", "null")
  ] <- NA_character_
  
  x
}

normalize_title <- function(x) {
  
  x <- trimws(as.character(x))
  
  x <- iconv(
    x,
    from = "UTF-8",
    to = "ASCII//TRANSLIT",
    sub = ""
  )
  
  x <- tolower(x)
  x <- gsub("[^a-z0-9]", "", x)
  
  x[is.na(x) | !nzchar(x)] <- NA_character_
  
  x
}

# ------------------------------------------------------------
# Registro de mensajes y errores
# ------------------------------------------------------------

nuevo_registro <- function() {
  
  entradas <- character(0)
  
  list(
    
    nota = function(msg) {
      entradas <<- c(entradas, as.character(msg))
      cat(as.character(msg), "\n")
    },
    
    paso = function(nombre, expr_fun) {
      
      tryCatch({
        
        expr_fun()
        
        entradas <<- c(
          entradas,
          paste0("OK: ", nombre)
        )
        
        cat("OK:", nombre, "\n")
        
        TRUE
        
      }, error = function(e) {
        
        mensaje <- sprintf(
          "ERROR en '%s': %s",
          nombre,
          conditionMessage(e)
        )
        
        entradas <<- c(
          entradas,
          mensaje
        )
        
        cat(
          mensaje,
          "\n"
        )
        
        FALSE
      })
    },
    
    escribir = function(archivo) {
      writeLines(
        entradas,
        archivo,
        useBytes = TRUE
      )
    }
  )
}

# ------------------------------------------------------------
# Seleccion de archivos y carpetas
# ------------------------------------------------------------

seleccionar_archivos <- function(
    mensaje,
    multi = FALSE
) {
  
  cat(
    ">>",
    mensaje,
    "(Cancelar para omitir)\n"
  )
  
  archivos <- tryCatch({
    
    if (.Platform$OS.type == "windows") {
      
      utils::choose.files(
        caption = mensaje,
        multi = multi
      )
      
    } else if (
      requireNamespace("tcltk", quietly = TRUE)
    ) {
      
      tcltk::tk_choose.files(
        caption = mensaje,
        multi = multi
      )
      
    } else {
      
      file.choose()
    }
    
  }, error = function(e) {
    character(0)
  })
  
  archivos <- archivos[
    !is.na(archivos) &
      nzchar(archivos)
  ]
  
  if (length(archivos) == 0) {
    cat("   (omitido)\n")
  } else {
    cat(
      "   Seleccionado:",
      paste(basename(archivos), collapse = ", "),
      "\n"
    )
  }
  
  archivos
}

seleccionar_carpeta <- function(
    mensaje,
    default = getwd()
) {
  
  carpeta <- tryCatch({
    
    if (
      requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()
    ) {
      
      rstudioapi::selectDirectory(
        caption = mensaje,
        path = default
      )
      
    } else if (
      .Platform$OS.type == "windows"
    ) {
      
      utils::choose.dir(
        default = default,
        caption = mensaje
      )
      
    } else {
      
      NA_character_
    }
    
  }, error = function(e) {
    NA_character_
  })
  
  if (
    is.null(carpeta) ||
    is.na(carpeta) ||
    !nzchar(carpeta)
  ) {
    default
  } else {
    carpeta
  }
}

# ------------------------------------------------------------
# Argumentos de ejecucion
# ------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)

parse_flag_multi <- function(
    flag,
    args
) {
  
  i <- which(args == flag)
  
  if (length(i) == 0) {
    return(character(0))
  }
  
  i <- i[1]
  valores <- character(0)
  j <- i + 1
  
  while (
    j <= length(args) &&
    !startsWith(args[j], "--")
  ) {
    
    valores <- c(
      valores,
      args[j]
    )
    
    j <- j + 1
  }
  
  valores
}

parse_flag_one <- function(
    flag,
    args,
    default = NA_character_
) {
  
  valores <- parse_flag_multi(
    flag,
    args
  )
  
  if (length(valores) == 0) {
    default
  } else {
    valores[1]
  }
}

repo_root <- "."

interactivo <- (
  length(args) == 0 &&
    interactive()
)

if (interactivo) {
  
  CARPETA_DESTINO <- seleccionar_carpeta(
    "Carpeta donde se guardaran los resultados",
    getwd()
  )
  
  bib_path <- seleccionar_archivos(
    "Archivo .bib integrado",
    multi = FALSE
  )
  
  dedup_path <- seleccionar_archivos(
    "CSV deduplicado",
    