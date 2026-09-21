# Bibliometric analysis body for the psilocybin corpus
# Bateria bibliometrix B01-B22 sobre Scopus, WoS, PubMed y fusion 3 bases
# PubMed acepta CSV o MEDLINE (.txt/.nbib)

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
repo_root <- "."; raw_dir <- file.path(repo_root, "raw")
interactivo <- length(args) == 0 && interactive()
if (interactivo) {
  CARPETA_DESTINO <- seleccionar_carpeta("Carpeta donde se guardaran los resultados", getwd())
  wos_paths <- seleccionar_archivos("Archivo(s) de WoS (RIS o Plain Text)", multi = TRUE)
  scopus_paths <- seleccionar_archivos("Archivo(s) CSV de Scopus", multi = TRUE)
  pubmed_paths <- seleccionar_archivos("Archivo(s) de PubMed (CSV, MEDLINE .txt o .nbib)", multi = TRUE)
  ANIO_MIN <- 2022L; ANIO_MAX <- 2026L
} else {
  CARPETA_DESTINO <- parse_flag_one("--out", args, repo_root)
  wos_paths <- parse_flag_multi("--wos", args); scopus_paths <- parse_flag_multi("--scopus", args); pubmed_paths <- parse_flag_multi("--pubmed", args)
  ventana <- parse_flag_multi("--ventana", args)
  ANIO_MIN <- if (length(ventana) >= 1) as.integer(ventana[1]) else 2022L
  ANIO_MAX <- if (length(ventana) >= 2) as.integer(ventana[2]) else 2026L
  if (length(wos_paths) == 0) wos_paths <- list.files(raw_dir, pattern = "\\..(ris|txt|enw)$", full.names = TRUE, ignore.case = TRUE)
  if (length(scopus_paths) == 0 && file.exists(file.path(raw_dir, "scopus.csv"))) scopus_paths <- file.path(raw_dir, "scopus.csv")
  if (length(pubmed_paths) == 0) { pubmed_paths <- list.files(raw_dir, pattern = "\\..(csv|txt|nbib)$", full.names = TRUE, ignore.case = TRUE); pubmed_paths <- pubmed_paths[!basename(pubmed_paths) %in% c("scopus.csv")] }
}
DIR_VERIF <- file.path(CARPETA_DESTINO, "01_verificacion"); DIR_TABLAS <- file.path(CARPETA_DESTINO, "02_tablas"); DIR_FIGURAS <- file.path(CARPETA_DESTINO, "03_figuras"); DIR_LOG <- file.path(CARPETA_DESTINO, "04_registro")
invisible(lapply(list(DIR_VERIF, DIR_TABLAS, DIR_FIGURAS, DIR_LOG), dir.create, recursive = TRUE, showWarnings = FALSE))
REG <- nuevo_registro()
REG$nota(sprintf("Corrida: %s | Salidas: %s", format(Sys.time()), CARPETA_DESTINO))
REG$nota(sprintf("Ventana: %d-%d", ANIO_MIN, ANIO_MAX))
if (length(wos_paths) == 0 && length(scopus_paths) == 0 && length(pubmed_paths) == 0) stop("No se proporciono ningun archivo crudo")

# Lectura RIS y MEDLINE
read_ris_records <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8"); lines <- gsub("^\\.feff", "", lines)
  records <- split(lines, cumsum(grepl("^ER\\s+-\\s*$", lines)))
  rows <- lapply(records, function(block) {
    block <- block[!is.na(block) & nzchar(block)]; if (length(block) == 0L) return(list())
    current_tag <- NULL; out <- list()
    for (line in block) {
      if (grepl("^ER\\s+-\\s*$", line)) next
      if (grepl("^\\s{2,}", line)) { if (!is.null(current_tag) && nzchar(trimws(line))) out[[current_tag]] <- paste(c(out[[current_tag]], trimws(line)), collapse = " "); next }
      if (grepl("^[A-Z0-9]{2,}\\s+-", line)) { tag <- trimws(substr(line, 1, 3)); value <- trimws(sub("^[A-Z0-9]{2,}\\s+-\\s*", "", line)); current_tag <- tag; out[[tag]] <- if (!is.null(out[[tag]])) paste(c(out[[tag]], value), collapse = "; ") else value }
    }
    out
  })
  rows <- Filter(function(x) length(x) > 0L, rows); if (length(rows) == 0L) return(data.frame())
  fields <- sort(unique(unlist(lapply(rows, names), use.names = FALSE)))
  columns <- lapply(fields, function(field) vapply(rows, function(rec) if (is.null(rec[[field]])) "" else as.character(rec[[field]]), character(1)))
  names(columns) <- fields; data.frame(columns, stringsAsFactors = FALSE)
}
read_medline_records <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8"); lines <- gsub("^\\.feff", "", lines)
  records <- split(lines, cumsum(grepl("^PMID-", lines))); records <- records[names(records) != "0"]
  rows <- lapply(records, function(block) {
    block <- block[nzchar(block)]; if (length(block) == 0L) return(list())
    current_tag <- NULL; out <- list()
    for (line in block) {
      if (grepl("^[A-Z]{2,4}\\s*-\\s", line)) { tag <- trimws(sub("-.*$", "", substr(line, 1, 5))); value <- trimws(sub("^[A-Z0-9]{2,4}\\s*-\\s*", "", line)); current_tag <- tag; out[[tag]] <- if (!is.null(out[[tag]])) paste(c(out[[tag]], value), collapse = "; ") else value }
      else if (grepl("^\\s{4,}", line) && !is.null(current_tag)) out[[current_tag]] <- paste(c(out[[current_tag]], trimws(line)), collapse = " ")
    }
    out
  })
  rows <- Filter(function(x) length(x) > 0L, rows); if (length(rows) == 0L) return(data.frame())
  fields <- sort(unique(unlist(lapply(rows, names), use.names = FALSE)))
  columns <- lapply(fields, function(field) vapply(rows, function(rec) if (is.null(rec[[field]])) "" else as.character(rec[[field]]), character(1)))
  names(columns) <- fields; data.frame(columns, stringsAsFactors = FALSE)
}
extraer_doi_pubmed <- function(x) vapply(seq_along(x), function(i) { mi <- regmatches(x[i], regexpr("10\\..[0-9]{4,9}/[^ ;\\.[]+", x[i])); if (length(mi) == 0 || !nzchar(mi)) NA_character_ else mi }, character(1))
# Lectura minima (V1-V3)
read_wos_min <- function(paths) {
  frames <- Filter(function(df) nrow(df) > 0, lapply(paths, read_ris_records))
  if (length(frames) == 0L) return(data.frame())
  all_fields <- sort(unique(unlist(lapply(frames, names), use.names = FALSE)))
  frames <- lapply(frames, function(df) { for (f in setdiff(all_fields, names(df))) df[[f]] <- ""; df[, all_fields, drop = FALSE] })
  wos <- do.call(rbind, frames)
  data.frame(source = "WOS", title = if ("TI" %in% names(wos)) wos$TI else "", year = if ("PY" %in% names(wos)) wos$PY else if ("Y1" %in% names(wos)) substr(wos$Y1, 1, 4) else "", doi = if ("DO" %in% names(wos)) wos$DO else if ("DI" %in% names(wos)) wos$DI else "", document_type = if ("M3" %in% names(wos)) wos$M3 else if ("TY" %in% names(wos)) wos$TY else "", stringsAsFactors = FALSE)
}
read_scopus_min <- function(paths) {
  paths <- paths[file.exists(paths)]; if (length(paths) == 0L) return(data.frame())
  frames <- lapply(paths, function(p) read.csv(p, header = TRUE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM"))
  scopus <- do.call(dplyr::bind_rows, frames)
  keep <- intersect(c("Title", "Year", "DOI", "Document.Type"), names(scopus))
  if (length(keep) == 0L) return(data.frame())
  data.frame(source = "SCOPUS", title = if ("Title" %in% names(scopus)) scopus$Title else "", year = if ("Year" %in% names(scopus)) as.character(scopus$Year) else "", doi = if ("DOI" %in% names(scopus)) scopus$DOI else "", document_type = if ("Document.Type" %in% names(scopus)) scopus$Document.Type else "", stringsAsFactors = FALSE)
}
read_pubmed_min <- function(paths) {
  paths <- paths[file.exists(paths)]; if (length(paths) == 0L) return(data.frame())
  es_medline <- grepl("\\..(txt|nbib)$", paths, ignore.case = TRUE)
  csv_out <- data.frame()
  if (any(!es_medline)) {
    csv_frames <- lapply(paths[!es_medline], function(p) read.csv(p, header = TRUE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM"))
    pubmed <- do.call(dplyr::bind_rows, csv_frames)
    if (all(c("Title", "DOI") %in% names(pubmed))) csv_out <- data.frame(source = "PUBMED", title = pubmed$Title, year = if ("Publication.Year" %in% names(pubmed)) as.character(pubmed$Publication.Year) else NA, doi = pubmed$DOI, document_type = if ("Journal.Book" %in% names(pubmed)) pubmed$Journal.Book else "", stringsAsFactors = FALSE)
  }
  medline_out <- data.frame()
  if (any(es_medline)) {
    medline_frames <- Filter(function(df) nrow(df) > 0, lapply(paths[es_medline], read_medline_records))
    if (length(medline_frames) > 0) {
      all_fields <- sort(unique(unlist(lapply(medline_frames, names), use.names = FALSE)))
      medline_frames <- lapply(medline_frames, function(df) { for (f in setdiff(all_fields, names(df))) df[[f]] <- ""; df[, all_fields, drop = FALSE] })
      pm <- do.call(rbind, medline_frames)
      medline_out <- data.frame(source = "PUBMED", title = if ("TI" %in% names(pm)) pm$TI else "", year = if ("DP" %in% names(pm)) substr(pm$DP, 1, 4) else "", doi = if ("AID" %in% names(pm)) extraer_doi_pubmed(pm$AID) else if ("LID" %in% names(pm)) extraer_doi_pubmed(pm$LID) else NA_character_, document_type = if ("PT" %in% names(pm)) pm$PT else "", stringsAsFactors = FALSE)
    }
  }
  dplyr::bind_rows(csv_out, medline_out)
}

wos_min <- read_wos_min(wos_paths); scopus_min <- read_scopus_min(scopus_paths); pubmed_min <- read_pubmed_min(pubmed_paths)
crudo <- dplyr::bind_rows(if (nrow(wos_min) > 0) wos_min, if (nrow(scopus_min) > 0) scopus_min, if (nrow(pubmed_min) > 0) pubmed_min) %>%
  dplyr::mutate(doi_n = normalize_doi(doi), title_n = normalize_title(title), year_num = suppressWarnings(as.integer(substr(as.character(year), 1, 4))))

# V1-V3
v1 <- crudo %>% dplyr::count(source, name = "n_R"); write.csv(v1, file.path(DIR_VERIF, "V1_conteos_crudos.csv"), row.names = FALSE); REG$nota(paste("V1 total crudos:", nrow(crudo)))
v2 <- crudo %>% dplyr::filter(doi_n %in% RETRACTED) %>% dplyr::select(source, title, year, doi, document_type); write.csv(v2, file.path(DIR_VERIF, "V2_retractados_localizados.csv"), row.names = FALSE); REG$nota(paste("V2 retractados:", nrow(v2)))
crudo_ventana <- crudo %>% dplyr::filter(!doi_n %in% RETRACTED)
v2b <- crudo_ventana %>% dplyr::filter(is.na(year_num) | year_num < ANIO_MIN | year_num > ANIO_MAX) %>% dplyr::count(source, year = year_num, name = "n"); write.csv(v2b, file.path(DIR_VERIF, "V2b_fuera_de_ventana.csv"), row.names = FALSE); REG$nota(paste("Fuera de ventana:", sum(v2b$n)))
fuentes <- sort(unique(crudo_ventana$source))
v2c <- outer(fuentes, fuentes, Vectorize(function(a, b) { da <- crudo_ventana$doi_n[crudo_ventana$source == a]; da <- da[!is.na(da)]; db <- crudo_ventana$doi_n[crudo_ventana$source == b]; db <- db[!is.na(db)]; length(intersect(da, db)) })); dimnames(v2c) <- list(fuentes, fuentes); write.csv(v2c, file.path(DIR_VERIF, "V2c_solapamiento_DOI_entre_bases.csv"))
corpus_ventana <- crudo_ventana %>% dplyr::filter(!is.na(year_num), year_num >= ANIO_MIN, year_num <= ANIO_MAX)
deduplicate_priority <- function(df, orden = c("WOS", "SCOPUS", "PUBMED")) {
  seen_dois <- character(0); seen_titles <- character(0); out <- list()
  for (src in orden) { frame <- df[df$source == src, , drop = FALSE]; if (nrow(frame) == 0L) next; keep <- rep(TRUE, nrow(frame)); for (i in seq_len(nrow(frame))) { d <- frame$doi_n[i]; t <- frame$title_n[i]; if ((!is.na(d) && d %in% seen_dois) || (!is.na(t) && t %in% seen_titles)) keep[i] <- FALSE else { if (!is.na(d)) seen_dois <- c(seen_dois, d); if (!is.na(t)) seen_titles <- c(seen_titles, t) } }; out[[src]] <- frame[keep, , drop = FALSE] }
  do.call(rbind, out)
}
corpus_unico <- deduplicate_priority(corpus_ventana)
write.csv(corpus_unico %>% dplyr::select(source, title, year = year_num, doi = doi_n, document_type), file.path(DIR_TABLAS, sprintf("corpus_unico_%dbases_%d-%d.csv", length(fuentes), ANIO_MIN, ANIO_MAX)), row.names = FALSE)
v3 <- corpus_unico %>% dplyr::count(source, name = "aporte_unico"); write.csv(v3, file.path(DIR_VERIF, "V3_aporte_unico_por_base.csv"), row.names = FALSE); REG$nota(paste("V3 corpus unico:", nrow(corpus_unico)))
t1 <- corpus_unico %>% dplyr::count(year = year_num, name = "Documents") %>% dplyr::arrange(year); t1$crecimiento_pct <- c(NA, round(diff(t1$Documents) / head(t1$Documents, -1) * 100, 1))
write.csv(t1, file.path(DIR_TABLAS, sprintf("T1_produccion_anual_corpus%dbases.csv", length(fuentes))), row.names = FALSE)
t7 <- corpus_unico %>% dplyr::count(document_type, name = "Documents") %>% dplyr::arrange(dplyr::desc(Documents))
write.csv(t7, file.path(DIR_TABLAS, sprintf("T7_tipos_documento_corpus%dbases.csv", length(fuentes))), row.names = FALSE)
REG$paso("figura F1", function() ggplot2::ggsave(file.path(DIR_FIGURAS, sprintf("F1_produccion_anual_corpus%dbases.png", length(fuentes))), ggplot2::ggplot(t1, ggplot2::aes(year, Documents)) + ggplot2::geom_line() + ggplot2::geom_point() + ggplot2::labs(x = "Ano", y = "Documentos"), width = 8, height = 5, dpi = 300))
# Construccion de M para bibliometrix
construir_M_scopus <- function(paths) { paths <- paths[file.exists(paths)]; if (length(paths) == 0) return(NULL); convert2df(paths, dbsource = "scopus", format = "csv") }
construir_M_wos <- function(paths) {
  paths <- paths[file.exists(paths)]; if (length(paths) == 0) return(list(M = NULL, campos_faltantes = character(0)))
  es_txt <- grepl("\\..txt$", paths, ignore.case = TRUE)
  if (all(es_txt)) { M <- convert2df(paths, dbsource = "wos", format = "plaintext"); return(list(M = M, campos_faltantes = character(0))) }
  frames <- Filter(function(df) nrow(df) > 0, lapply(paths, read_ris_records))
  if (length(frames) == 0) return(list(M = NULL, campos_faltantes = character(0)))
  all_fields <- sort(unique(unlist(lapply(frames, names), use.names = FALSE)))
  frames <- lapply(frames, function(df) { for (f in setdiff(all_fields, names(df))) df[[f]] <- ""; df[, all_fields, drop = FALSE] })
  r <- do.call(rbind, frames)
  formatear_autor <- function(a) { partes <- strsplit(a, ",")[[1]]; apellido <- toupper(trimws(partes[1])); inicial <- if (length(partes) > 1) toupper(substr(trimws(partes[2]), 1, 1)) else ""; trimws(paste(apellido, inicial)) }
  autores_campo <- function(x) { if (!nzchar(x)) return(NA_character_); autores <- strsplit(x, ";")[[1]]; paste(vapply(autores, formatear_autor, character(1)), collapse = ";") }
  M <- data.frame(AU = vapply(if ("AU" %in% names(r)) r$AU else rep("", nrow(r)), autores_campo, character(1)), TI = if ("TI" %in% names(r)) toupper(r$TI) else "", SO = if ("T2" %in% names(r)) toupper(r$T2) else if ("JO" %in% names(r)) toupper(r$JO) else "", DT = if ("TY" %in% names(r)) r$TY else "", DE = if ("KW" %in% names(r)) toupper(r$KW) else NA_character_, AB = if ("AB" %in% names(r)) r$AB else NA_character_, PY = suppressWarnings(as.integer(substr(if ("PY" %in% names(r)) r$PY else if ("Y1" %in% names(r)) r$Y1 else "", 1, 4))), DI = if ("DO" %in% names(r)) normalize_doi(r$DO) else if ("DI" %in% names(r)) normalize_doi(r$DI) else NA_character_, TC = NA_integer_, CR = NA_character_, C1 = NA_character_, ID = NA_character_, UT = paste0("WOSRIS-", seq_len(nrow(r))), DB = "WOSRIS", stringsAsFactors = FALSE)
  campos_faltantes <- c("TC (citas)", "CR (referencias citadas)", "C1 (afiliaciones)")
  if (all(is.na(M$DE) | !nzchar(M$DE))) campos_faltantes <- c(campos_faltantes, "DE (keywords de autor)")
  list(M = M, campos_faltantes = campos_faltantes)
}
construir_M_pubmed <- function(paths) {
  paths <- paths[file.exists(paths)]; if (length(paths) == 0) return(list(M = NULL, campos_faltantes = character(0)))
  es_medline <- grepl("\\..(txt|nbib)$", paths, ignore.case = TRUE)
  if (any(es_medline)) { M <- tryCatch(convert2df(paths[es_medline], dbsource = "pubmed", format = "pubmed"), error = function(e) { REG$nota(paste("[pubmed] convert2df fallo:", conditionMessage(e))); NULL }); if (!is.null(M)) return(list(M = M, campos_faltantes = character(0))) }
  csv_out <- data.frame()
  if (any(!es_medline)) {
    csv_frames <- lapply(paths[!es_medline], function(p) read.csv(p, header = TRUE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM"))
    pubmed <- do.call(dplyr::bind_rows, csv_frames)
    if (all(c("Title", "DOI") %in% names(pubmed))) csv_out <- data.frame(AU = if ("Authors" %in% names(pubmed)) pubmed$Authors else NA_character_, TI = toupper(pubmed$Title), SO = if ("Journal.Book" %in% names(pubmed)) toupper(pubmed$Journal.Book) else "", DT = if ("Type" %in% names(pubmed)) pubmed$Type else "", DE = NA_character_, AB = if ("Abstract" %in% names(pubmed)) pubmed$Abstract else NA_character_, PY = suppressWarnings(as.integer(if ("Publication.Year" %in% names(pubmed)) pubmed$Publication.Year else NA)), DI = normalize_doi(pubmed$DOI), TC = NA_integer_, CR = NA_character_, C1 = NA_character_, ID = NA_character_, UT = paste0("PMCSV-", seq_len(nrow(pubmed))), DB = "PMCSV", stringsAsFactors = FALSE)
  }
  med_out <- data.frame()
  if (any(es_medline)) {
    medline_frames <- Filter(function(df) nrow(df) > 0, lapply(paths[es_medline], read_medline_records))
    if (length(medline_frames) > 0) {
      all_fields <- sort(unique(unlist(lapply(medline_frames, names), use.names = FALSE)))
      medline_frames <- lapply(medline_frames, function(df) { for (f in setdiff(all_fields, names(df))) df[[f]] <- ""; df[, all_fields, drop = FALSE] })
      pm <- do.call(rbind, medline_frames)
      fa <- function(a) { if (!nzchar(a)) return(NA_character_); p <- strsplit(a, ",")[[1]]; ap <- toupper(trimws(p[1])); inic <- if (length(p) > 1) toupper(substr(trimws(p[2]), 1, 1)) else ""; trimws(paste(ap, inic)) }
      af <- function(x) { if (!nzchar(x)) return(NA_character_); au <- strsplit(x, ";")[[1]]; paste(vapply(au, fa, character(1)), collapse = ";") }
      med_out <- data.frame(AU = vapply(if ("AU" %in% names(pm)) pm$AU else rep("", nrow(pm)), af, character(1)), TI = if ("TI" %in% names(pm)) toupper(pm$TI) else "", SO = if ("JT" %in% names(pm)) toupper(pm$JT) else if ("TA" %in% names(pm)) toupper(pm$TA) else "", DT = if ("PT" %in% names(pm)) pm$PT else "", DE = if ("OT" %in% names(pm)) toupper(pm$OT) else NA_character_, AB = if ("AB" %in% names(pm)) pm$AB else NA_character_, PY = suppressWarnings(as.integer(substr(if ("DP" %in% names(pm)) pm$DP else if ("PY" %in% names(pm)) pm$PY else "", 1, 4))), DI = if ("AID" %in% names(pm)) extraer_doi_pubmed(pm$AID) else if ("LID" %in% names(pm)) extraer_doi_pubmed(pm$LID) else NA_character_, TC = NA_integer_, CR = NA_character_, C1 = NA_character_, ID = NA_character_, UT = paste0("PMED-", seq_len(nrow(pm))), DB = "PMED", stringsAsFactors = FALSE)
    }
  }
  M <- dplyr::bind_rows(csv_out, med_out)
  if (nrow(M) == 0) return(list(M = NULL, campos_faltantes = character(0)))
  cf <- c("TC (citas)", "CR (referencias citadas)", "C1 (afiliaciones)")
  if (all(is.na(M$DE) | !nzchar(M$DE))) cf <- c(cf, "DE (keywords de autor)")
  list(M = M, campos_faltantes = cf)
}

M_scopus <- REG$paso("lectura Scopus", function() { m <- construir_M_scopus(scopus_paths); assign("M_scopus_res", m, envir = .GlobalEnv) }); M_scopus <- if (exists("M_scopus_res")) M_scopus_res else NULL
wos_c <- REG$paso("lectura WoS", function() { w <- construir_M_wos(wos_paths); assign("wos_c_res", w, envir = .GlobalEnv) }); wos_c <- if (exists("wos_c_res")) wos_c_res else list(M = NULL, campos_faltantes = character(0)); M_wos <- wos_c$M
if (length(wos_c$campos_faltantes) > 0) REG$nota(paste("[wos] DECLARADO: faltan ->", paste(wos_c$campos_faltantes, collapse = ", ")))
pm_c <- REG$paso("lectura PubMed", function() { p <- construir_M_pubmed(pubmed_paths); assign("pm_c_res", p, envir = .GlobalEnv) }); pm_c <- if (exists("pm_c_res")) pm_c_res else list(M = NULL, campos_faltantes = character(0)); M_pubmed <- pm_c$M
if (length(pm_c$campos_faltantes) > 0) REG$nota(paste("[pubmed] DECLARADO: faltan ->", paste(pm_c$campos_faltantes, collapse = ", ")))

# Filtrar retractados de los marcos M antes de restringir ventana
filtrar_retractados <- function(M) { if (is.null(M) || !"DI" %in% names(M)) return(M); d <- normalize_doi(M$DI); n_antes <- nrow(M); M <- M[is.na(d) | !d %in% RETRACTED, , drop = FALSE]; if (n_antes != nrow(M)) REG$nota(sprintf("Retractados filtrados del marco M: %d -> %d (-%d)", n_antes, nrow(M), n_antes - nrow(M))); M }
M_scopus <- filtrar_retractados(M_scopus); M_wos <- filtrar_retractados(M_wos); M_pubmed <- filtrar_retractados(M_pubmed)

restringir_ventana <- function(M) { if (is.null(M) || !"PY" %in% names(M)) return(M); M[!is.na(M$PY) & M$PY >= ANIO_MIN & M$PY <= ANIO_MAX, , drop = FALSE] }
M_scopus <- restringir_ventana(M_scopus); M_wos <- restringir_ventana(M_wos); M_pubmed <- restringir_ventana(M_pubmed)
fusionar_M <- function(...) { l <- list(...); l <- l[!sapply(l, is.null)]; if (length(l) == 0) return(NULL); if (length(l) == 1) return(l[[1]]); campos <- unique(unlist(lapply(l, names))); l <- lapply(l, function(x) { for (f in setdiff(campos, names(x))) x[[f]] <- NA; x[, campos, drop = FALSE] }); f <- do.call(rbind, l); if ("DI" %in% campos) { d <- normalize_doi(f$DI); t <- normalize_title(f$TI); dup <- (duplicated(d) & !is.na(d)) | (is.na(d) & duplicated(t) & !is.na(t)); f <- f[!dup, , drop = FALSE] }; f }
M_fusion <- fusionar_M(M_wos, M_scopus, M_pubmed)
if (!is.null(M_fusion)) REG$nota(paste("Fusion 3 bases:", nrow(M_fusion), "registros"))
corpora <- list(scopus = M_scopus, wos = M_wos, pubmed = M_pubmed, fusion_3bases = M_fusion)
corpora <- corpora[!sapply(corpora, is.null)]
# Bateria B01-B22
correr_bateria <- function(M, etiqueta, dir_tablas, dir_figuras, reg) {
  dir.create(dir_tablas, recursive = TRUE, showWarnings = FALSE); dir.create(dir_figuras, recursive = TRUE, showWarnings = FALSE)
  reg$nota(sprintf("[%s] corpus %d-%d: %d registros", etiqueta, ANIO_MIN, ANIO_MAX, nrow(M)))
  tiene <- function(campo) campo %in% names(M) && any(!is.na(M[[campo]]) & nzchar(as.character(M[[campo]])))
  if (!tiene("TC")) reg$nota(sprintf("[%s] DECLARADO: sin TC", etiqueta))
  if (!tiene("CR")) reg$nota(sprintf("[%s] DECLARADO: sin CR", etiqueta))
  if (!tiene("C1")) reg$nota(sprintf("[%s] DECLARADO: sin C1", etiqueta))

  # FCON: seleccion dinamica del campo conceptual (DE -> AB -> TI)
  # Si DE existe se usa directamente; si no, se extraen terminos de AB (minfreq=15)
  # o de TI (minfreq=5) con termExtraction y se copian a DE en una copia del marco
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
      reg$nota(sprintf("[%s] FCON: DE ausente; usa %s (minfreq=%d)", etiqueta, fcon_origen, fcon_minfreq))
    } else {
      fcon_campo <- NULL
      reg$nota(sprintf("[%s] DECLARADO: sin DE, AB ni TI validos; analisis conceptual omitido", etiqueta))
    }
  }

  resultados <- NULL
  reg$paso(paste(etiqueta, "biblioAnalysis"), function() { resultados <<- biblioAnalysis(M, sep = ";"); S <- summary(resultados, k = 25, pause = FALSE); capture.output(S, file = file.path(dir_tablas, "B00_resumen.txt")); write.csv(S$MainInformationDF, file.path(dir_tablas, "B01_informacion_principal.csv"), row.names = FALSE); assign(paste0("S_", etiqueta), S, envir = .GlobalEnv) })
  S <- get0(paste0("S_", etiqueta), envir = .GlobalEnv)
  if (tiene("TC")) reg$paso(paste(etiqueta, "citacion anual"), function() { anual <- M %>% dplyr::filter(!is.na(PY)) %>% dplyr::group_by(PY) %>% dplyr::summarise(Documents = dplyr::n(), MeanTC = round(mean(TC, na.rm = TRUE), 2), .groups = "drop"); write.csv(anual, file.path(dir_tablas, "B02_citacion_anual.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B02_citacion_media_anual.png"), ggplot2::ggplot(anual, ggplot2::aes(PY, MeanTC)) + ggplot2::geom_col() + ggplot2::labs(x = "Ano", y = "Citas promedio"), width = 7, height = 5, dpi = 300) })
  if (!is.null(S)) {
    reg$paso(paste(etiqueta, "Bradford"), function() { br <- bradford(M); write.csv(br$table, file.path(dir_tablas, "B04_bradford_zonas.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B04_bradford.png"), br$graph, width = 8, height = 6, dpi = 300); write.csv(S$MostRelSources, file.path(dir_tablas, "B03_top_fuentes.csv"), row.names = FALSE) })
    reg$paso(paste(etiqueta, "top fuentes figura"), function() { tf <- head(S$MostRelSources, 20); ggplot2::ggsave(file.path(dir_figuras, "B03_top_fuentes.png"), ggplot2::ggplot(tf, ggplot2::aes(Articles, reorder(Sources, Articles))) + ggplot2::geom_col() + ggplot2::labs(x = "Documentos", y = NULL), width = 9, height = 7, dpi = 300) })
    reg$paso(paste(etiqueta, "h-index fuentes"), function() { hi <- Hindex(M, field = "source", sep = ";"); write.csv(hi$H, file.path(dir_tablas, "B03b_hindex_fuentes.csv"), row.names = FALSE) })
    reg$paso(paste(etiqueta, "autores top+Lotka"), function() { write.csv(S$MostProdAuthors, file.path(dir_tablas, "B05_top_autores.csv"), row.names = FALSE); ta <- head(S$MostProdAuthors, 20); ggplot2::ggsave(file.path(dir_figuras, "B05_top_autores.png"), ggplot2::ggplot(ta, ggplot2::aes(Articles, reorder(Authors, Articles))) + ggplot2::geom_col() + ggplot2::labs(x = "Documentos", y = NULL), width = 8, height = 7, dpi = 300); lo <- lotka(resultados); write.csv(lo$AuthorProd, file.path(dir_tablas, "B05b_lotka.csv"), row.names = FALSE) })
    reg$paso(paste(etiqueta, "autores en el tiempo"), function() { apo <- authorProdOverTime(M, k = 15, graph = FALSE); write.csv(apo$dfAU, file.path(dir_tablas, "B06_autores_en_el_tiempo.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B06_autores_en_el_tiempo.png"), apo$graph, width = 9, height = 7, dpi = 300) })
  }
  if (tiene("TC")) reg$paso(paste(etiqueta, "mas citados global"), function() write.csv(S$MostCitedPapers, file.path(dir_tablas, "B07_mas_citados_global.csv"), row.names = FALSE))
  if (tiene("CR")) {
    reg$paso(paste(etiqueta, "mas citados local"), function() { lc <- localCitations(M, sep = ";"); write.csv(head(lc$Papers, 25), file.path(dir_tablas, "B08_mas_citados_local.csv"), row.names = FALSE) })
    reg$paso(paste(etiqueta, "co-citacion"), function() { NetCR <- biblioNetwork(M, analysis = "co-citation", network = "references", sep = ";"); png(file.path(dir_figuras, "B14_cocitacion_referencias.png"), 2400, 2400, res = 300); on.exit(dev.off(), add = TRUE); networkPlot(NetCR, n = 30, Title = paste(etiqueta, "- co-citation"), type = "fruchterman", labelsize = 0.7) })
    reg$paso(paste(etiqueta, "historiografia"), function() { h <- histNetwork(M, sep = ";"); png(file.path(dir_figuras, "B15_historiografia.png"), 2400, 1600, res = 300); on.exit(dev.off(), add = TRUE); histPlot(h, n = 20, label = TRUE) })
    reg$paso(paste(etiqueta, "RPYS"), function() { rp <- rpys(M, sep = ";", graph = FALSE); write.csv(rp$rpysTable, file.path(dir_tablas, "B16_rpys.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B16_rpys.png"), rp$spectroscopy, width = 9, height = 6, dpi = 300) })
  }
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "keywords/terminos"), function() {
    if (tiene("DE")) {
      write.csv(S$MostRelKeywords[, 1:2], file.path(dir_tablas, "B09_top_keywords.csv"), row.names = FALSE)
      tk <- head(S$MostRelKeywords[, 1:2], 20); names(tk) <- c("Keyword", "Articles")
      ggplot2::ggsave(file.path(dir_figuras, "B09_top_keywords.png"), ggplot2::ggplot(tk, ggplot2::aes(Articles, reorder(Keyword, Articles))) + ggplot2::geom_col() + ggplot2::labs(x = "Documentos", y = NULL), width = 8, height = 7, dpi = 300)
      GENERICOS <- c("PSILOCYBIN", "PSYCHEDELICS", "PSYCHEDELIC", "DEPRESSION", "ANXIETY")
      write.csv(head(tk[!tk$Keyword %in% GENERICOS, ], 20), file.path(dir_tablas, "B09b_top_keywords_sin_genericas.csv"), row.names = FALSE)
      kg <- keywordGrowth(M, top.keywords = 10, cdf = TRUE, sep = ";"); write.csv(kg, file.path(dir_tablas, "B09c_crecimiento_keywords.csv"), row.names = FALSE)
      kgl <- tidyr::pivot_longer(kg, -Year, names_to = "keyword", values_to = "n")
      ggplot2::ggsave(file.path(dir_figuras, "B09c_crecimiento_keywords.png"), ggplot2::ggplot(kgl, ggplot2::aes(Year, n, color = keyword)) + ggplot2::geom_line(), width = 9, height = 6, dpi = 300)
    } else {
      # FCON: terminos extraidos de AB o TI ya copiados a Mc$DE
      tabla <- sort(table(unlist(strsplit(Mc$DE[!is.na(Mc$DE) & nzchar(as.character(Mc$DE))], ";"))), decreasing = TRUE)
      tt <- data.frame(term = names(tabla), n = as.integer(tabla))[1:min(30, length(tabla)), ]
      write.csv(tt, file.path(dir_tablas, "B09_top_terminos.csv"), row.names = FALSE)
      ggplot2::ggsave(file.path(dir_figuras, "B09_top_terminos.png"), ggplot2::ggplot(head(tt, 20), ggplot2::aes(n, reorder(term, n))) + ggplot2::geom_col() + ggplot2::labs(x = "Documentos", y = NULL), width = 8, height = 7, dpi = 300)
      GENERICOS <- c("PSILOCYBIN", "PSYCHEDELICS", "PSYCHEDELIC", "DEPRESSION", "ANXIETY")
      write.csv(head(tt[!toupper(tt$term) %in% GENERICOS, ], 20), file.path(dir_tablas, "B09b_top_terminos_sin_genericos.csv"), row.names = FALSE)
    }
  })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "temas tendencia"), function() { ft <- fieldByYear(Mc, field = fcon_campo, timespan = c(ANIO_MIN, ANIO_MAX), min.freq = 3, n.items = 5, graph = FALSE); write.csv(ft$df, file.path(dir_tablas, "B10_temas_tendencia.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B10_temas_tendencia.png"), ft$graph, width = 9, height = 6, dpi = 300) })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "red coocurrencia"), function() { Net <- biblioNetwork(Mc, analysis = "co-occurrences", network = "keywords", sep = ";"); png(file.path(dir_figuras, "B11_coocurrencia.png"), 2400, 2400, res = 300); on.exit(dev.off(), add = TRUE); networkPlot(Net, n = 50, Title = paste(etiqueta, "- co-occurrence"), type = "fruchterman", remove.isolates = TRUE, labelsize = 0.7, edges.min = 3) })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "mapa tematico"), function() { Map <- thematicMap(Mc, field = fcon_campo, n = 250, minfreq = fcon_minfreq, stemming = FALSE, size = 0.5, repel = TRUE); write.csv(Map$words, file.path(dir_tablas, "B12_clusters_tematicos.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B12_mapa_tematico.png"), Map$map, width = 9, height = 7, dpi = 300) })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "evolucion tematica"), function() { corte <- as.integer(round((ANIO_MIN + ANIO_MAX) / 2)); te <- thematicEvolution(Mc, field = fcon_campo, years = corte, n = 100, minFreq = 3); png(file.path(dir_figuras, "B12b_evolucion_tematica.png"), 2400, 1400, res = 300); on.exit(dev.off(), add = TRUE); plotThematicEvolution(te$Nodes, te$Edges) })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "MCA"), function() { cs <- conceptualStructure(Mc, method = "MCA", field = fcon_campo, minDegree = fcon_minfreq, clust = 5, graph = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B13_MCA_terminos.png"), cs$graph_terms, width = 9, height = 7, dpi = 300); ggplot2::ggsave(file.path(dir_figuras, "B13b_MCA_dendrograma.png"), cs$graph_dendrogram, width = 9, height = 7, dpi = 300) })
  if (tiene("C1")) {
    reg$paso(paste(etiqueta, "paises"), function() { write.csv(S$MostProdCountries, file.path(dir_tablas, "B17_paises_SCP_MCP.csv"), row.names = FALSE); write.csv(S$TCperCountries, file.path(dir_tablas, "B17b_paises_citas.csv"), row.names = FALSE); ggplot2::ggsave(file.path(dir_figuras, "B17_paises.png"), ggplot2::ggplot(head(S$MostProdCountries, 20), ggplot2::aes(Articles, reorder(trimws(Country), Articles))) + ggplot2::geom_col() + ggplot2::labs(x = "Documentos", y = NULL), width = 8, height = 7, dpi = 300) })
    reg$paso(paste(etiqueta, "afiliaciones"), function() { M2 <- metaTagExtraction(M, Field = "AU_UN", sep = ";"); afi <- sort(table(unlist(strsplit(M2$AU_UN[!is.na(M2$AU_UN)], ";"))), decreasing = TRUE); write.csv(data.frame(afiliacion = names(afi), n = as.integer(afi))[1:min(20, length(afi)), ], file.path(dir_tablas, "B18_top_afiliaciones.csv"), row.names = FALSE) })
    reg$paso(paste(etiqueta, "colaboracion paises"), function() { M3 <- metaTagExtraction(M, Field = "AU_CO", sep = ";"); NetCo <- biblioNetwork(M3, analysis = "collaboration", network = "countries", sep = ";"); png(file.path(dir_figuras, "B19_colaboracion_paises.png"), 2400, 2400, res = 300); on.exit(dev.off(), add = TRUE); networkPlot(NetCo, n = 30, Title = paste(etiqueta, "- country collaboration"), type = "circle", labelsize = 0.8) })
    reg$paso(paste(etiqueta, "colaboracion instituciones"), function() { NetUni <- biblioNetwork(M, analysis = "collaboration", network = "universities", sep = ";"); png(file.path(dir_figuras, "B20_colaboracion_instituciones.png"), 2400, 2400, res = 300); on.exit(dev.off(), add = TRUE); networkPlot(NetUni, n = 30, Title = paste(etiqueta, "- institution collaboration"), type = "fruchterman", labelsize = 0.7) })
  }
  reg$paso(paste(etiqueta, "colaboracion autores"), function() { NetAu <- biblioNetwork(M, analysis = "collaboration", network = "authors", sep = ";"); png(file.path(dir_figuras, "B21_colaboracion_autores.png"), 2400, 2400, res = 300); on.exit(dev.off(), add = TRUE); networkPlot(NetAu, n = 40, Title = paste(etiqueta, "- author collaboration"), type = "fruchterman", labelsize = 0.7) })
  if (!is.null(fcon_campo)) reg$paso(paste(etiqueta, "three-field plot"), function() { if (!requireNamespace("htmlwidgets", quietly = TRUE)) install.packages("htmlwidgets"); tfp <- threeFieldsPlot(Mc, fields = c("AU", fcon_campo, "SO"), n = c(15, 15, 15)); htmlwidgets::saveWidget(tfp, file.path(dir_figuras, "B22_three_field_plot.html"), selfcontained = FALSE) })
}

for (etiqueta in names(corpora)) correr_bateria(corpora[[etiqueta]], etiqueta, file.path(DIR_TABLAS, etiqueta), file.path(DIR_FIGURAS, etiqueta), REG)
REG$nota(sprintf("FIN. Todo en %s; detalle en 04_registro.", CARPETA_DESTINO))
REG$escribir(file.path(DIR_LOG, "registro_analisis.txt"))
