#!/usr/bin/env Rscript

# connlu_nlp.R
# Uso: Rscript connlu_nlp.R <fichero_entrada.conllu> <fichero_salida.txt>


args <- commandArgs(trailingOnly = TRUE)

if (length(args) < 2) {
  stop("Uso: Rscript connlu_nlp.R <fichero_entrada.conllu> <fichero_salida.txt>",
       call. = FALSE)
}

input_file  <- args[1]
output_file <- args[2]

if (!file.exists(input_file)) {
  stop(paste("No se encontró el fichero de entrada:", input_file), call. = FALSE)
}

# 1. Lectura del fichero como TSV mediante read.table()

max_cols <- max(
  count.fields(
    file = input_file,
    sep = "\t",
    quote = "",
    comment.char = "",
    blank.lines.skip = TRUE
  ),
  na.rm = TRUE
)

if (!is.finite(max_cols) || max_cols < 6) {
  stop("El fichero no parece tener al menos 6 columnas separadas por tabulador.",
       call. = FALSE)
}

datos <- read.table(
  file = input_file,
  sep = "\t",
  header = FALSE,
  quote = "",
  comment.char = "",
  fill = TRUE,
  stringsAsFactors = FALSE,
  encoding = "UTF-8",
  col.names = paste0("V", seq_len(max_cols))
)

v1_trim <- trimws(datos$V1)


# 2. Pregunta 1: ¿Cuántas frases se analizan en este fichero?

cabeceras_frases <- grepl("^###\\s*orig_file_sentence", v1_trim)
if (any(cabeceras_frases)) {
  num_frases <- sum(cabeceras_frases)
  metodo_frases <- "cabeceras '### orig_file_sentence'"
} else {
  num_frases <- sum(v1_trim == "1", na.rm = TRUE)
  metodo_frases <- "conteo de tokens con ID = 1"
}

# Quedarnos solo con tokens simples (excluir cabeceras '#', rangos '27-28' y nodos '1.1')
tokens <- datos[grepl("^[0-9]+$", v1_trim), , drop = FALSE]


# 3. Pregunta 2: ¿Cuántos verbos distintos se utilizan?

upos_trim <- trimws(tokens$V4)

verbos <- tokens[!is.na(upos_trim) & upos_trim == "VERB", , drop = FALSE]

lemas_verbos <- tolower(trimws(verbos$V3))
lemas_verbos <- lemas_verbos[!is.na(lemas_verbos) & lemas_verbos != "" & lemas_verbos != "_"]

formas_verbos <- tolower(trimws(verbos$V2))
formas_verbos <- formas_verbos[!is.na(formas_verbos) & formas_verbos != "" & formas_verbos != "_"]

n_ocurrencias_verb <- nrow(verbos)
n_lemas_distintos  <- length(unique(lemas_verbos))
n_formas_distintas <- length(unique(formas_verbos))

# Dato complementario por si se contemplan también auxiliares (UPOS == "AUX")
verbos_y_aux <- tokens[!is.na(upos_trim) & upos_trim %in% c("VERB", "AUX"), , drop = FALSE]
lemas_verb_aux <- tolower(trimws(verbos_y_aux$V3))
lemas_verb_aux <- lemas_verb_aux[!is.na(lemas_verb_aux) & lemas_verb_aux != "" & lemas_verb_aux != "_"]
n_lemas_verb_aux <- length(unique(lemas_verb_aux))


# 4. Histograma / gráfico de frecuencias de formas verbales

extraer_verbform <- function(feats) {
  res <- rep("Sin especificar", length(feats))
  has_vf <- !is.na(feats) & grepl("(?:^|\\|)VerbForm=[^|]+", feats, perl = TRUE)
  res[has_vf] <- sub(".*(?:^|\\|)VerbForm=([^|]+).*", "\\1", feats[has_vf], perl = TRUE)
  res
}

verbforms <- extraer_verbform(verbos$V6)
freq_verbform <- sort(table(verbforms), decreasing = TRUE)

base_salida <- tools::file_path_sans_ext(output_file)
plot_file   <- paste0(base_salida, "_histograma_verbos.png")

output_dir <- dirname(output_file)
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

if (length(freq_verbform) > 0) {
  mapa_etiquetas <- c(
    "Fin"  = "Finita (Fin)",
    "Inf"  = "Infinitivo (Inf)",
    "Part" = "Participio (Part)",
    "Ger"  = "Gerundio (Ger)"
  )
  etiquetas <- ifelse(
    names(freq_verbform) %in% names(mapa_etiquetas),
    unname(mapa_etiquetas[names(freq_verbform)]),
    names(freq_verbform)
  )
  
  png(filename = plot_file, width = 900, height = 600, res = 120)
  par(mar = c(6, 5, 4, 2) + 0.1)
  bp <- barplot(
    freq_verbform,
    names.arg = etiquetas,
    col = "#4E79A7",
    border = NA,
    ylim = c(0, max(freq_verbform) * 1.15),
    main = "Distribución de formas verbales (VerbForm)",
    ylab = "Frecuencia",
    xlab = "Forma verbal (UPOS = VERB)",
    las = 1
  )
  text(x = bp, y = freq_verbform, labels = freq_verbform, pos = 3, cex = 0.9)
  dev.off()
}

# Top formas superficiales más frecuentes
top_formas <- head(sort(table(formas_verbos), decreasing = TRUE), 10)


# 5. Escritura de respuestas en el fichero de salida

lineas_salida <- c(
  "RESULTADOS DEL ANÁLISIS CONLL-U",
  "===============================",
  paste("Fichero de entrada:", input_file),
  "",
  "1. ¿Cuántas frases se analizan en este fichero?",
  paste0("   - Total de frases: ", num_frases, " (calculado por ", metodo_frases, ")"),
  "",
  "2. ¿Cuántos verbos distintos se utilizan?",
  paste0("   - Verbos distintos (lemas únicos, UPOS == 'VERB'): ", n_lemas_distintos),
  paste0("   - Formas superficiales distintas (V2, UPOS == 'VERB'): ", n_formas_distintas),
  paste0("   - Ocurrencias totales de verbos (UPOS == 'VERB'): ", n_ocurrencias_verb),
  paste0("   - Referencia incluyendo auxiliares (VERB + AUX, lemas únicos): ", n_lemas_verb_aux),
  "",
  "   Distribución por forma verbal (VerbForm en columna 6):",
  paste0("   - ", names(freq_verbform), ": ", as.integer(freq_verbform)),
  "",
  "   Top 10 formas verbales superficiales (V2) más frecuentes:",
  if (length(top_formas) > 0) {
    paste0("   - ", names(top_formas), ": ", as.integer(top_formas))
  } else {
    "   - (ninguna encontrada)"
  },
  "",
  paste("Histograma guardado en:", if (length(freq_verbform) > 0) plot_file else "(sin datos)")
)

con <- file(output_file, open = "w", encoding = "UTF-8")
writeLines(lineas_salida, con = con)
close(con)

message("Análisis completado. Resultados en: ", output_file)
if (length(freq_verbform) > 0) {
  message("Gráfico generado en: ", plot_file)
}