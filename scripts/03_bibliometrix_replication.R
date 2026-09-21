# Bibliometric analysis body for the psilocybin corpus
# Bateria bibliometrix B01-B22 sobre un archivo .bib integrado y un CSV ya deduplicado
#
# Orden de ejecucion del pipeline:
#   1. scripts/01_deduplication_pipeline.py   (raw/bibliom -> data/corpus_unique_tridatabase.csv)
#   2. scripts/03_integrate_references_bibtex.py (raw/bibliom -> data/references_integrated.bib)
#   3. scripts/02_bibliometrix_replication.R  (este script; data/ -> results/)
#
# Los tags del .bib se generan en minusculas (authors, title, source, ...) y
# se comparan aqui tambien en minusculas (ver field_name <- tolower(...) en
# read_bib_custom) para que ambos scripts coincidan sin importar el casing
# original de los exports de WoS/Scopus/PubMed.

suppressPackageStartupMessages({
  paquetes <- c("bibliometrix", "dplyr", "ggplot2", "tidyr")
  faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
  if (length(faltan) > 0) install.packages(faltan)
  invisible(lapply(paquetes, library, character.only = TRUE))
})

RETRACTED <- tolower(c("10.1177/02698811241234247", "10.3389/fnins.2023.1168911"))
normalize_doi <- function(x) { x <- trimws(as.character(x)); x <- tolower(x); x <- sub("^https?://(dx\\.)?doi\\.org/", "", x); x <- gsub("[[:space:]]+", "", x); x <- gsub("[;,.]+$", "", x); x[!nzchar(x) | x == "na"] <- NA_character_; x }
normalize_title <- function(x) { x <- trimws(as.character(x)); x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = ""); x <- tolower(x); x <- gsub("[^a-z0-9]", "", x); x[!nzchar(x)] <- NA_character_; x }

nuevo_registro <- function() { entradas <- character(0); list(
  nota = function(msg) { entradas <<- c(entradas, msg); cat(msg, "\n") },
  paso = function(nombre, expr_fun) { tryCatch({ expr_fun(); entradas <<- c(entradas, paste0("OK: ", nombre)); cat("OK:", nombre, "\n"); TRUE }, error = function(e) { entradas <<- c(entradas, sprintf("DECLARADO, fallo en '%s': %s", nombre, conditionMessage(e))); cat("DECLARADO, fallo en '", nombre, "': ", conditionMessage(e), "\n", sep = ""); FALSE }) },
  escribir = function(archivo) writeLines(entradas, archivo)
)}

seleccionar_archivos <- function(mensaje, multi = FALSE) {
  cat(">>", mensaje, "(Cancelar para omitir)\n")
  archivos <- tryCatch({ if (.Platform$OS.type == "windows") utils::choose.files(caption = mensaje, multi = multi) else if (requireNamespace("tcltk", quietly = TRUE)) tcltk::tk_choose.files(caption = mensaje, multi = multi) else file.choose() }, error = function(e) character(0))
  archivos <- archivos[nzchar(archivos)]
  if (length(archivos) == 0) cat("   (omitido)\n") else cat("   Seleccionado:", paste(basename(archivos), collapse = ", "), "\n")
  archivos
}
seleccionar_carpeta <- function(mensaje, default = getwd()) {
  carpeta <- tryCatch({ if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) rstudioapi::selectDirectory(caption = mensaje, path = default) else if (.Platform$OS.type == "windows") utils::choose.dir(default = default, caption = mensaje) else NA_character_ }, error = function(e) NA_character_)
  if (is.null(carpeta) || is.na(carpeta) || !nzchar(carpeta)) default else carpeta
}
args <- commandArgs(trailingOnly = TRUE)
parse_flag_multi <- function(flag, args) { i <- which(args == flag); if (length(i) == 0) return(character(0)); vals <- character(0); j <- i + 1; while (j <= length(args) && !startsWith(args[j], "--")) { vals <- c(vals, args[j]); j <- j + 1 }; vals }
parse_flag_one <- function(flag, args, default = NA_character_) { v <- parse_flag_multi(flag, args); if (length(v) == 0) default else v[1] }

# Localiza la carpeta del script de forma robusta (Rscript, RStudio o fuente
# interactiva), para que las rutas por defecto (raw/, data/, results/) no
# dependan del directorio de trabajo desde el que se invoque el script.
obtener_dir_script <- function() {
  args_completos <- commandArgs(trailingOnly = FALSE)
  patron <- "--file="
  ruta <- sub(patron, "", args_completos[grep(patron, args_completos)])
  if (length(ruta) > 0 && nzchar(ruta[1])) return(dirname(normalizePath(ruta[1])))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    ctx <- tryCatch(rstudioapi::getActiveDocumentContext(), error = function(e) NULL)
    if (!is.null(ctx) && nzchar(ctx$path)) return(dirname(ctx$path))
  }
  getwd()
}
SCRIPT_DIR <- obtener_dir_script()
REPO_ROOT <- normalizePath(file.path(SCRIPT_DIR, ".."), mustWork = FALSE)
DIR_RAW <- file.path(REPO_ROOT, "raw", "bibliom")
DIR_DATA <- file.path(REPO_ROOT, "data")
DIR_RESULTS <- file.path(REPO_ROOT, "results")

interactivo <- length(args) == 0 && interactive()
if (interactivo) {
  CARPETA_DESTINO <- seleccionar_carpeta("Carpeta donde se guardaran los resultados", DIR_RESULTS)
  bib_path <- seleccionar_archivos("Archivo .bib integrado (BibTeX)", multi = FALSE)
  dedup_path <- seleccionar_archivos("CSV ya deduplicado (corpus_unique_*.csv)", multi = FALSE)
  ANIO_MIN <- 2022L; ANIO_MAX <- 2026L
} else {
  CARPETA_DESTINO <- parse_flag_one("--out", args, DIR_RESULTS)
  bib_path <- parse_flag_one("--bib", args)
  dedup_path <- parse_flag_one("--dedup", args)
  ventana <- parse_flag_multi("--ventana", args)
  ANIO_MIN <- if (length(ventana) >= 1) as.integer(ventana[1]) else 2022L
  ANIO_MAX <- if (length(ventana) >= 2) as.integer(ventana[2]) else 2026L
  if (is.na(bib_path)) bib_path <- file.path(DIR_DATA, "references_integrated.bib")
  if (is.na(dedup_path)) dedup_path <- file.path(DIR_DATA, "corpus_unique_tridatabase.csv")
}
DIR_VERIF <- file.path(CARPETA_DESTINO, "01_verificacion"); DIR_TABLAS <- file.path(CARPETA_DESTINO, "02_tablas"); DIR_FIGURAS <- file.path(CARPETA_DESTINO, "03_figuras"); DIR_LOG <- file.path(CARPETA_DESTINO, "04_registro")
invisible(lapply(list(DIR_VERIF, DIR_TABLAS, DIR_FIGURAS, DIR_LOG), dir.create, recursive = TRUE, showWarnings = FALSE))
REG <- nuevo_registro()
REG$nota(sprintf("Corrida: %s | Salidas: %s", format(Sys.time()), CARPETA_DESTINO))
REG$nota(sprintf("Ventana: %d-%d", ANIO_MIN, ANIO_MAX))
REG$nota(sprintf("Bib: %s | Dedup CSV: %s", bib_path, dedup_path))
if (!file.exists(bib_path)) stop("No se encontro el archivo .bib: ", bib_path)
if (!file.exists(dedup_path)) stop("No se encontro el CSV deduplicado: ", dedup_path)

# ---------------------------------------------------------------------------
# Lectura del CSV ya deduplicado (V1-V3)
# ---------------------------------------------------------------------------
corpus_unico <- read.csv(dedup_path, header = TRUE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", check.names = FALSE)
corpus_unico$doi_n <- normalize_doi(corpus_unico$doi)
corpus_unico$title_n <- normalize_title(corpus_unico$title)
corpus_unico$year_num <- suppressWarnings(as.integer(substr(as.character(corpus_unico$year), 1, 4)))

v1 <- corpus_unico %>% dplyr::count(source, name = "n_R"); write.csv(v1, file.path(DIR_VERIF, "V1_conteos_crudos.csv"), row.names = FALSE); REG$nota(paste("V1 total corpus deduplicado:", nrow(corpus_unico)))
v2 <- corpus_unico %>% dplyr::filter(doi_n %in% RETRACTED) %>% dplyr::select(source, title, year, doi, document_type); write.csv(v2, file.path(DIR_VERIF, "V2_retractados_localizados.csv"), row.names = FALSE); REG$nota(paste("V2 retractados:", nrow(v2)))
v2b <- corpus_unico %>% dplyr::filter(is.na(year_num) | year_num < ANIO_MIN | year_num > ANIO_MAX) %>% dplyr::count(source, year = year_num, name = "n"); write.csv(v2b, file.path(DIR_VERIF, "V2b_fuera_de_ventana.csv"), row.names = FALSE); REG$nota(paste("Fuera de ventana:", sum(v2b$n)))
fuentes <- sort(unique(corpus_unico$source))
v2c <- outer(fuentes, fuentes, Vectorize(function(a, b) { da <- corpus_unico$doi_n[corpus_unico$source == a]; da <- da[!is.na(da)]; db <- corpus_unico$doi_n[corpus_unico$source == b]; db <- db[!is.na(db)]; length(intersect(da, db)) })); dimnames(v2c) <- list(fuentes, fuentes); write.csv(v2c, file.path(DIR_VERIF, "V2c_solapamiento_DOI_entre_bases.csv"))
v3 <- corpus_unico %>% dplyr::count(source, name = "aporte_unico"); write.csv(v3, file.path(DIR_VERIF, "V3_aporte_unico_por_base.csv"), row.names = FALSE); REG$nota(paste("V3 corpus unico (ya deduplicado por Python):", nrow(corpus_unico)))
t1 <- corpus_unico %>% dplyr::count(year = year_num, name = "Documents") %>% dplyr::arrange(year); t1$crecimiento_pct <- c(NA, round(diff(t1$Documents) / head(t1$Documents, -1) * 100, 1))
write.csv(t1, file.path(DIR_TABLAS, sprintf("T1_produccion_anual_corpus%dbases.csv", length(fuentes))), row.names = FALSE)
t7 <- corpus_unico %>% dplyr::count(document_type, name = "Documents") %>% dplyr::arrange(dplyr::desc(Documents))
write.csv(t7, file.path(DIR_TABLAS, sprintf("T7_tipos_documento_corpus%dbases.csv", length(fuentes))), row.names = FALSE)
REG$paso("figura F1", function() ggplot2::ggsave(file.path(DIR_FIGURAS, sprintf("F1_produccion_anual_corpus%dbases.png", length(fuentes))), ggplot2::ggplot(t1, ggplot2::aes(year, Documents)) + ggplot2::geom_line() + ggplot2::geom_point() + ggplot2::labs(x = "Ano", y = "Documentos"), width = 8, height = 5, dpi = 300))

# ---------------------------------------------------------------------------
# Lectura del archivo .bib con parser personalizado
# ---------------------------------------------------------------------------
# bibliometrix::convert2df falla con bib2df para este .bib; se usa parser propio
# que produce un data frame con las columnas que bibliometrix espera.
read_bib_custom <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- gsub("^\ufeff", "", lines) # BOM

  entry_starts <- which(substr(lines, 1, 1) == "@")
  if (length(entry_starts) == 0L) return(data.frame())
  entry_ends <- c(entry_starts[-1] - 1L, length(lines))
  entries <- mapply(function(s, e) lines[s:e], entry_starts, entry_ends, SIMPLIFY = FALSE, USE.NAMES = FALSE)

  parse_entry <- function(block) {
    first <- block[1]
    entry_type <- tolower(sub("^@([a-zA-Z]+)\\s*\\{.*$", "\\1", first))
    text <- paste(block, collapse = "\n")
    # Quitar la primera linea (@type{key,)
    text <- sub("^@[a-zA-Z]+\\s*\\{[^,]*,", "", text)
    # Quitar el } final
    text <- sub("\\}\\s*$", "", text)

    fields <- list()
    pos <- 1
    n <- nchar(text)
    while (pos <= n) {
      m <- regexpr("([a-zA-Z_][a-zA-Z0-9_]*)\\s*=\\s*", text, perl = TRUE)
      if (m == -1) break
      field_name <- tolower(regmatches(text, m))
      text <- substring(text, m + attr(m, "match.length"))
      n <- nchar(text)
      if (n == 0) break

      if (substr(text, 1, 1) == "{") {
        # Llaves balanceadas
        chars <- strsplit(text, "")[[1]]
        depth <- 0; end <- NA
        for (i in seq_along(chars)) {
          if (chars[i] == "{") depth <- depth + 1
          else if (chars[i] == "}") { depth <- depth - 1; if (depth == 0) { end <- i; break } }
        }
        if (is.na(end)) { value <- substring(text, 2); text <- "" }
        else { value <- substring(text, 2, end - 1); text <- substring(text, end + 1) }
      } else if (substr(text, 1, 1) == '"') {
        rest <- substring(text, 2)
        end <- regexpr('"', rest)
        if (end == -1) { value <- rest; text <- "" }
        else { value <- substring(rest, 1, end - 1); text <- substring(rest, end + 1) }
      } else {
        end <- regexpr(",", text)
        if (end == -1) { value <- trimws(text); text <- "" }
        else { value <- trimws(substring(text, 1, end - 1)); text <- substring(text, end + 1) }
      }
      value <- gsub("[\r\n]+", " ", value)
      value <- trimws(value)
      if (!field_name %in% names(fields)) fields[[field_name]] <- value
      # Avanzar hasta la siguiente coma
      comma <- regexpr(",", text)
      if (comma == -1) break
      text <- substring(text, comma + 1)
      n <- nchar(text)
      pos <- 1
    }
    fields$entry_type <- entry_type
    fields
  }

  parsed <- lapply(entries, parse_entry)
  get_field <- function(rec, field) { v <- rec[[field]]; if (is.null(v)) NA_character_ else v }

  df <- data.frame(
    AU = vapply(parsed, get_field, "authors", character(1)),
    TI = vapply(parsed, get_field, "title", character(1)),
    SO = vapply(parsed, get_field, "source", character(1)),
    DE = vapply(parsed, get_field, "author_keywords", character(1)),
    AB = vapply(parsed, get_field, "abstract", character(1)),
    PY = suppressWarnings(as.integer(vapply(parsed, get_field, "publication_year", character(1)))),
    DI = vapply(parsed, get_field, "doi", character(1)),
    DT = vapply(parsed, get_field, "document_type", character(1)),
    UT = paste0("BIB-", seq_along(parsed)),
    stringsAsFactors = FALSE
  )

  # Formatear AU al estilo bibliometrix: "Apellido, Inicial; Apellido2, Inicial2"
  # El .bib usa pares separados por comas: "Apellido, Nombre, Apellido2, Nombre2, ..."
  fa <- function(a) {
    if (is.na(a) || !nzchar(a)) return(NA_character_)
    parts <- trimws(strsplit(a, ",")[[1]])
    parts <- parts[nzchar(parts)]
    n <- length(parts)
    if (n < 2) return(NA_character_)
    n_pairs <- n %/% 2
    authors <- character(n_pairs)
    for (i in seq_len(n_pairs)) {
      apellido <- parts[2 * i - 1]
      inicial <- toupper(substr(parts[2 * i], 1, 1))
      authors[i] <- paste0(apellido, " ", inicial)
    }
    paste(authors, collapse = ";")
  }
  df$AU <- vapply(df$AU, fa, character(1))

  df$TI <- toupper(df$TI)
  df$SO <- toupper(df$SO)
  df$DE <- toupper(df$DE)
  df$DI <- normalize_doi(df$DI)

  df$DT <- dplyr::case_when(
    is.na(df$DT) | df$DT == "" ~ tools::toTitleCase(vapply(parsed, get_field, "entry_type", character(1))),
    df$DT == "article" ~ "Article",
    df$DT == "inproceedings" ~ "Conference Paper",
    TRUE ~ tools::toTitleCase(df$DT)
  )

  # Campos adicionales disponibles en el .bib
  df$ID <- vapply(parsed, get_field, "keywords_plus", character(1))   # Keywords Plus
  df$C1 <- vapply(parsed, get_field, "author_affiliations", character(1))  # Afiliaciones
  df$CR <- vapply(parsed, get_field, "cited_references", character(1))     # Referencias citadas
  df$TC <- suppressWarnings(as.integer(vapply(parsed, get_field, "times_cited", character(1))))  # Times Cited
  df$DB <- "BIBTEX"
  df
}

M_bib <- REG$paso("lectura .bib", function() { m <- read_bib_custom(bib_path); assign("M_bib_res", m, envir = .GlobalEnv) })
M_bib <- if (exists("M_bib_res")) M_bib_res else data.frame()
REG$nota(paste(".bib leido:", nrow(M_bib), "registros"))

campos_faltantes <- character(0)
tiene <- function(campo, df) campo %in% names(df) && any(!is.na(df[[campo]]) & nzchar(as.character(df[[campo]])))
if (!tiene("TC", M_bib)) campos_faltantes <- c(campos_faltantes, "TC (citas)")
if (!tiene("CR", M_bib)) campos_faltantes <- c(campos_faltantes, "CR (referencias citadas)")
if (!tiene("C1", M_bib)) campos_faltantes <- c(campos_faltantes, "C1 (afiliaciones)")
if (!tiene("DE", M_bib)) campos_faltantes <- c(campos_faltantes, "DE (keywords de autor)")
if (length(campos_faltantes) > 0) REG$nota(paste("[bib] DECLARADO: faltan ->", paste(campos_faltantes, collapse = ", ")))

# Filtrar retractados
filtrar_retractados <- function(M) { if (is.null(M) || nrow(M) == 0 || !"DI" %in% names(M)) return(M); d <- normalize_doi(M$DI); n_antes <- nrow(M); M <- M[is.na(d) | !d %in% RETRACTED, , drop = FALSE]; if (n_antes != nrow(M)) REG$nota(sprintf("Retractados filtrados: %d -> %d (-%d)", n_antes, nrow(M), n_antes - nrow(M))); M }
M_bib <- filtrar_retractados(M_bib)

# Restringir ventana temporal
restringir_ventana <- function(M) { if (is.null(M) || nrow(M) == 0 || !"PY" %in% names(M)) return(M); M[!is.na(M$PY) & M$PY >= ANIO_MIN & M$PY <= ANIO_MAX, , drop = FALSE] }
M_bib <- restringir_ventana(M_bib)
REG$nota(paste("Corpus .bib en ventana:", nrow(M_bib), "registros"))

corpora <- list(bib = M_bib)
corpora <- corpora[!sapply(corpora, is.null)]

# ---------------------------------------------------------------------------
# Bateria B01-B22 con guardas por campo (7.1-7.5)
# ---------------------------------------------------------------------------
correr_bateria <- function(M, etiqueta, dir_tablas, dir_figuras, reg) {
  dir.create(dir_tablas, recursive = TRUE, showWarnings = FALSE); dir.create(dir_figuras, recursive = TRUE, showWarnings = FALSE)
  reg$nota(sprintf("[%s] corpus %d-%d: %d registros", etiqueta, ANIO_MIN, ANIO_MAX, nrow(M)))
  tiene <- function(campo) campo %in% names(M) && any(!is.na(M[[campo]]) & nzchar(as.character(M[[campo]])))

  # --- Banderas de disponibilidad por campo ---
  au_ok <- tiene("AU"); ti_ok <- tiene("TI"); so_ok <- tiene("SO"); py_ok <- tiene("PY")
  tc_ok <- tiene("TC"); cr_ok <- tiene("CR"); c1_ok <- tiene("C1")
  base_ok <- au_ok && ti_ok && so_ok && py_ok

  # --- 7.1 Declaracion si faltan campos base (AU, TI, SO, PY) ---
  if (!base_ok) {
    faltan_base <- c(if (!au_ok) "AU", if (!ti_ok) "TI", if (!so_ok) "SO", if (!py_ok) "PY")
    reg$nota(sprintf("[%s] DECLARADO 7.1: faltan %s; B00, B01, B03, B04, B05, B05b, B06 y B21 omitidos",
                     etiqueta, paste(faltan_base, collapse = ", ")))
  }
  # --- 7.2 Declaracion si faltan citas (TC) ---
  if (!tc_ok) reg$nota(sprintf("[%s] DECLARADO 7.2: sin TC (conteo de citas); B02, B03b, B05c y B07 omitidos", etiqueta))
  # --- 7.3 Declaracion si faltan referencias citadas (CR) ---
  if (!cr_ok) reg$nota(sprintf("[%s] DECLARADO 7.3: sin CR (referencias citadas); B08, B14, B15 y B16 omitidos", etiqueta))
  # --- 7.5 Declaracion si faltan afiliaciones (C1) ---
  if (!c1_ok) reg$nota(sprintf("[%s] DECLARADO 7.5: sin C1 (afiliaciones); B17, B17b, B18, B19 y B20 omitidos", etiqueta))

  # --- 7.4 FCON: seleccion dinamica del campo conceptual (DE -> AB -> TI) ---
  Mc <- M; fcon_campo <- "DE"; fcon_origen <- "DE (keywords de autor)"; fcon_minfreq <- 5
  if (!tiene("DE")) {
    fcon_result <- tryCatch({
      if (tiene("AB")) {
        Mt <- termExtraction(M, Field = "AB", stemming = FALSE, verbose = FALSE)
        if ("AB_TM" %in% names(Mt) && any(!is.na(Mt$AB_TM) & nzchar(as.character(Mt$AB_TM)))) {
          Mt$DE <- Mt$AB_TM
          list(Mc = Mt, campo = "DE", origen = "AB (terminos extraidos de resumenes)", minfreq = 15)
        } else NULL
      } else if (tiene("TI")) {
        Mt <- termExtraction(M, Field = "TI", stemming = FALSE, verbose = FALSE)
        if ("TI_TM" %in% names(Mt) && any(!is.na(Mt$TI_TM) & nzchar(as.character(Mt$TI_TM)))) {
          Mt$DE <- Mt$TI_TM
          list(Mc = Mt, campo = "DE", origen = "TI (terminos extraidos de titulos)", minfreq = 5)
        } else NULL
      } else NULL
    }, error = function(e) { reg$nota(sprintf("[%s] FCON fallo: %s", etiqueta, conditionMessage(e))); NULL })
    if (!is.null(fcon_result)) {
      Mc <- fcon_result$Mc; fcon_origen <- fcon_result$origen; fcon_minfreq <- fcon_result$minfreq
      reg$nota(sprintf("[%s] FCON: DE ausente; usa %s (minfreq=%d). Debe declararse en metodos.", etiqueta, fcon_origen, fcon_minfreq))
    } else {
      fcon_campo <- NULL
      reg$nota(sprintf("[%s] DECLARADO 7.4: sin DE, AB ni TI validos; B09, B09b, B09c, B10, B11, B12, B12b, B13 y B22 omitidos", etiqueta))
    }
  }

  # --- 7.1 B00/B01: resumen general (siempre con AU, TI, SO, PY) ---
  resultados <- NULL; S <- NULL
  if (base_ok) {
    reg$paso(paste(etiqueta, "biblioAnalysis B00/B01"), function() {
      resultados <<- biblioAnalysis(M, sep = ";")
      S <- summary(resultados, k = 25, pause = FALSE)
      capture.output(S, file = file.path(dir_tablas, "B00_resumen.txt"))
      write.csv(S$MainInformationDF, file.path(dir_tablas, "B01_informacion_principal.csv"), row.names = FALSE)
      assign(paste0("S_", etiqueta), S, envir = .GlobalEnv)
    })
    S <- get0(paste0("S_", etiqueta), envir = .GlobalEnv)
  }

  # --- 7.2 B02: citacion media anual (TC) ---
  if (tc_ok) reg$paso(paste(etiqueta, "B02 citacion anual"), function() { anual <- M %>% dplyr::filter(!is.na(PY)) %>% dplyr::group_by(PY) %>% dplyr::summarise(Documents = dplyr::n(), MeanTC = round(mean(TC, na.rm = TRUE), 2), .groups = "drop"); write.csv(anual, file.path(dir_tablas, "B02_citacion_anual.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B02_citacion_media_anual.png"), ggplot2::ggplot(anual, ggplot2::aes(PY, MeanTC)) + ggplot2::geom_col() + ggplot2::labs(x = "Ano", y = "Citas promedio"), width = 7, height = 5, dpi = 300) })

  # --- 7.1 B03, B04, B05, B05b, B06: revistas, Bradford, autores, Lotka, produccion temporal ---
  if (base_ok && !is.null(S)) {
    reg$paso(paste(etiqueta, "B03/B04 Bradford + top fuentes"), function() { br <- bradford(M); write.csv(br$table, file.path(dir_tablas, "B04_bradford_zonas.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B04_bradford.png"), br$graph, width = 8, height = 6, dpi = 300); write.csv(S$MostRelSources, file.path(dir_tablas, "B03_top_fuentes.csv"), row.names = FALSE) })
    reg$paso(paste(etiqueta, "B03 top fuentes figura"), function() { tf <- head(S$MostRelSources, 20); ggplot2::ggsave(file.path(dir_figuras, "B03_top_fuentes.png"), ggplot2::ggplot(tf, ggplot2::aes(Articles, reorder(Sources, Articles))) + ggplot2::geom_col() + ggplot2::labs(x = "Documentos", y = NULL), width = 9, height = 7, dpi = 300) })
    reg$paso(paste(etiqueta, "B05/B05b autores top + Lotka"), function() { write.csv(S$MostProdAuthors, file.path(dir_tablas, "B05_top_autores.csv"), row.names = FALSE); ta <- head(S$MostProdAuthors, 20); ggplot2::ggsave(file.path(dir_figuras, "B05_top_autores.png"), ggplot2::ggplot(ta, ggplot2::aes(Articles, reorder(Authors, Articles))) + ggplot2::geom_col() + ggplot2::labs(x = "Documentos", y = NULL), width = 8, height = 7, dpi = 300); lo <- lotka(resultados); write.csv(lo$AuthorProd, file.path(dir_tablas, "B05b_lotka.csv"), row.names = FALSE) })
    reg$paso(paste(etiqueta, "B06 autores en el tiempo"), function() { apo <- authorProdOverTime(M, k = 15, graph = FALSE); write.csv(apo$dfAU, file.path(dir_tablas, "B06_autores_en_el_tiempo.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B06_autores_en_el_tiempo.png"), apo$graph, width = 9, height = 7, dpi = 300) })
  }

  # --- 7.2 B03b: h-index de revistas (TC) ---
  if (tc_ok && base_ok && !is.null(S)) reg$paso(paste(etiqueta, "B03b h-index fuentes"), function() { hi <- Hindex(M, field = "source", sep = ";"); write.csv(hi$H, file.path(dir_tablas, "B03b_hindex_fuentes.csv"), row.names = FALSE) })
  # --- 7.2 B05c: h-index de autores (TC) ---
  if (tc_ok && base_ok && !is.null(S)) reg$paso(paste(etiqueta, "B05c h-index autores"), function() { hi_au <- Hindex(M, field = "author", sep = ";"); write.csv(hi_au$H, file.path(dir_tablas, "B05c_hindex_autores.csv"), row.names = FALSE) })
  # --- 7.2 B07: documentos mas citados (TC) ---
  if (tc_ok && !is.null(S)) reg$paso(paste(etiqueta, "B07 mas citados global"), function() write.csv(S$MostCitedPapers, file.path(dir_tablas, "B07_mas_citados_global.csv"), row.names = FALSE))

  # --- 7.3 B08, B14, B15, B16: citacion local, co-citacion, historiografia, RPYS (CR) ---
  if (cr_ok) {
    reg$paso(paste(etiqueta, "B08 mas citados local"), function() { lc <- localCitations(M, sep = ";"); write.csv(head(lc$Papers, 25), file.path(dir_tablas, "B08_mas_citados_local.csv"), row.names = FALSE) })
    reg$paso(paste(etiqueta, "B14 co-citacion referencias"), function() { NetCR <- biblioNetwork(M, analysis = "co-citation", network = "references", sep = ";"); png(file.path(dir_figuras, "B14_cocitacion_referencias.png"), 2400, 2400, res = 300); on.exit(dev.off(), add = TRUE); networkPlot(NetCR, n = 30, Title = paste(etiqueta, "- co-citation"), type = "fruchterman", labelsize = 0.7) })
    reg$paso(paste(etiqueta, "B15 historiografia"), function() { h <- histNetwork(M, sep = ";"); png(file.path(dir_figuras, "B15_historiografia.png"), 2400, 1600, res = 300); on.exit(dev.off(), add = TRUE); histPlot(h, n = 20, label = TRUE) })
    reg$paso(paste(etiqueta, "B16 RPYS"), function() { rp <- rpys(M, sep = ";", graph = FALSE); write.csv(rp$rpysTable, file.path(dir_tablas, "B16_rpys.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B16_rpys.png"), rp$spectroscopy, width = 9, height = 6, dpi = 300) })
  }

  # --- 7.4 B09, B09b, B09c, B10, B11, B12, B12b, B13, B22: analisis conceptual (FCON) ---
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "B09 keywords/terminos"), function() {
    if (tiene("DE")) {
      write.csv(S$MostRelKeywords[, 1:2], file.path(dir_tablas, "B09_top_keywords.csv"), row.names = FALSE)
      tk <- head(S$MostRelKeywords[, 1:2], 20); names(tk) <- c("Keyword", "Articles")
      ggplot2::ggsave(file.path(dir_figuras, "B09_top_keywords.png"), ggplot2::ggplot(tk, ggplot2::aes(Articles, reorder(Keyword, Articles))) + ggplot2::geom_col() + ggplot2::labs(x = "Documentos", y = NULL), width = 8, height = 7, dpi = 300)
      GENERICOS <- c("PSILOCYBIN", "PSYCHEDELICS", "PSYCHEDELIC", "DEPRESSION", "ANXIETY")
      write.csv(head(tk[!tk$Keyword %in% GENERICOS, ], 20), file.path(dir_tablas, "B09b_top_keywords_sin_genericas.csv"), row.names = FALSE)
      kg <- KeywordGrowth(M, top.keywords = 10, cdf = TRUE, sep = ";"); write.csv(kg, file.path(dir_tablas, "B09c_crecimiento_keywords.csv"), row.names = FALSE)
      kgl <- tidyr::pivot_longer(kg, -Year, names_to = "keyword", values_to = "n")
      ggplot2::ggsave(file.path(dir_figuras, "B09c_crecimiento_keywords.png"), ggplot2::ggplot(kgl, ggplot2::aes(Year, n, color = keyword)) + ggplot2::geom_line(), width = 9, height = 6, dpi = 300)
    } else {
      tabla <- sort(table(unlist(strsplit(Mc$DE[!is.na(Mc$DE) & nzchar(as.character(Mc$DE))], ";"))), decreasing = TRUE)
      tt <- data.frame(term = names(tabla), n = as.integer(tabla))[1:min(30, length(tabla)), ]
      write.csv(tt, file.path(dir_tablas, "B09_top_terminos.csv"), row.names = FALSE)
      ggplot2::ggsave(file.path(dir_figuras, "B09_top_terminos.png"), ggplot2::ggplot(head(tt, 20), ggplot2::aes(n, reorder(term, n))) + ggplot2::geom_col() + ggplot2::labs(x = "Documentos", y = NULL), width = 8, height = 7, dpi = 300)
      GENERICOS <- c("PSILOCYBIN", "PSYCHEDELICS", "PSYCHEDELIC", "DEPRESSION", "ANXIETY")
      write.csv(head(tt[!toupper(tt$term) %in% GENERICOS, ], 20), file.path(dir_tablas, "B09b_top_terminos_sin_genericos.csv"), row.names = FALSE)
    }
  })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "B10 temas tendencia"), function() { ft <- fieldByYear(Mc, field = fcon_campo, timespan = c(ANIO_MIN, ANIO_MAX), min.freq = 3, n.items = 5, graph = FALSE); write.csv(ft$df, file.path(dir_tablas, "B10_temas_tendencia.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B10_temas_tendencia.png"), ft$graph, width = 9, height = 6, dpi = 300) })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "B11 red coocurrencia"), function() { Net <- biblioNetwork(Mc, analysis = "co-occurrences", network = "keywords", sep = ";"); png(file.path(dir_figuras, "B11_coocurrencia.png"), 2400, 2400, res = 300); on.exit(dev.off(), add = TRUE); networkPlot(Net, n = 50, Title = paste(etiqueta, "- co-occurrence"), type = "fruchterman", remove.isolates = TRUE, labelsize = 0.7, edges.min = 3) })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "B12 mapa tematico"), function() { Map <- thematicMap(Mc, field = fcon_campo, n = 250, minfreq = fcon_minfreq, stemming = FALSE, size = 0.5, repel = TRUE); write.csv(Map$words, file.path(dir_tablas, "B12_clusters_tematicos.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B12_mapa_tematico.png"), Map$map, width = 9, height = 7, dpi = 300) })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "B12b evolucion tematica"), function() { corte <- as.integer(round((ANIO_MIN + ANIO_MAX) / 2)); te <- thematicEvolution(Mc, field = fcon_campo, years = corte, n = 100, minFreq = 3); png(file.path(dir_figuras, "B12b_evolucion_tematica.png"), 2400, 1400, res = 300); on.exit(dev.off(), add = TRUE); plotThematicEvolution(te$Nodes, te$Edges) })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "B13 MCA"), function() { cs <- conceptualStructure(Mc, method = "MCA", field = fcon_campo, minDegree = fcon_minfreq, clust = 5, graph = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B13_MCA_terminos.png"), cs$graph_terms, width = 9, height = 7, dpi = 300); ggplot2::ggsave(file.path(dir_figuras, "B13b_MCA_dendrograma.png"), cs$graph_dendrogram, width = 9, height = 7, dpi = 300) })

  # --- 7.5 B17, B17b, B18, B19, B20: paises, afiliaciones, colaboracion (C1) ---
  if (c1_ok && !is.null(S)) {
    reg$paso(paste(etiqueta, "B17 paises SCP/MCP"), function() { write.csv(S$MostProdCountries, file.path(dir_tablas, "B17_paises_SCP_MCP.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B17_paises.png"), ggplot2::ggplot(head(S$MostProdCountries, 20), ggplot2::aes(Articles, reorder(trimws(Country), Articles))) + ggplot2::geom_col() + ggplot2::labs(x = "Documentos", y = NULL), width = 8, height = 7, dpi = 300) })
    if (tc_ok) { reg$paso(paste(etiqueta, "B17b citas por pais"), function() write.csv(S$TCperCountries, file.path(dir_tablas, "B17b_paises_citas.csv"), row.names = FALSE)) } else { reg$nota(sprintf("[%s] DECLARADO: B17b (citas por pais) omitido: requiere TC ademas de C1", etiqueta)) }
    reg$paso(paste(etiqueta, "B18 top afiliaciones"), function() { M2 <- metaTagExtraction(M, Field = "AU_UN", sep = ";"); afi <- sort(table(unlist(strsplit(M2$AU_UN[!is.na(M2$AU_UN)], ";"))), decreasing = TRUE); write.csv(data.frame(afiliacion = names(afi), n = as.integer(afi))[1:min(20, length(afi)), ], file.path(dir_tablas, "B18_top_afiliaciones.csv"), row.names = FALSE) })
    reg$paso(paste(etiqueta, "B19 colaboracion paises"), function() { M3 <- metaTagExtraction(M, Field = "AU_CO", sep = ";"); NetCo <- biblioNetwork(M3, analysis = "collaboration", network = "countries", sep = ";"); png(file.path(dir_figuras, "B19_colaboracion_paises.png"), 2400, 2400, res = 300); on.exit(dev.off(), add = TRUE); networkPlot(NetCo, n = 30, Title = paste(etiqueta, "- country collaboration"), type = "circle", labelsize = 0.8) })
    reg$paso(paste(etiqueta, "B20 colaboracion instituciones"), function() { NetUni <- biblioNetwork(M, analysis = "collaboration", network = "universities", sep = ";"); png(file.path(dir_figuras, "B20_colaboracion_instituciones.png"), 2400, 2400, res = 300); on.exit(dev.off(), add = TRUE); networkPlot(NetUni, n = 30, Title = paste(etiqueta, "- institution collaboration"), type = "fruchterman", labelsize = 0.7) })
  }

  # --- 7.1 B21: red de colaboracion entre autores (siempre con AU) ---
  if (au_ok) reg$paso(paste(etiqueta, "B21 colaboracion autores"), function() { NetAu <- biblioNetwork(M, analysis = "collaboration", network = "authors", sep = ";"); png(file.path(dir_figuras, "B21_colaboracion_autores.png"), 2400, 2400, res = 300); on.exit(dev.off(), add = TRUE); networkPlot(NetAu, n = 40, Title = paste(etiqueta, "- author collaboration"), type = "fruchterman", labelsize = 0.7) })

  # --- 7.4 B22: diagrama de tres campos (FCON) ---
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "B22 three-field plot"), function() { if (!requireNamespace("htmlwidgets", quietly = TRUE)) install.packages("htmlwidgets"); tfp <- threeFieldsPlot(Mc, fields = c("AU", fcon_campo, "SO"), n = c(15, 15, 15)); htmlwidgets::saveWidget(tfp, file.path(dir_figuras, "B22_three_field_plot.html"), selfcontained = FALSE) })
}

for (etiqueta in names(corpora)) correr_bateria(corpora[[etiqueta]], etiqueta, file.path(DIR_TABLAS, etiqueta), file.path(DIR_FIGURAS, etiqueta), REG)
REG$nota(sprintf("FIN. Todo en %s; detalle en 04_registro.", CARPETA_DESTINO))
REG$escribir(file.path(DIR_LOG, "registro_analisis.txt"))
