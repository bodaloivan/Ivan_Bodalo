# Cargamos las librerías
library(quanteda)
library(spacyr)

# Cargamos el archivo y separaramos las frases
datos <- readLines("../es_ancora-up-test.conllu", encoding = "UTF-8")
frases <- strsplit(paste(datos, collapse = "\n"),
                   "\n[[:space:]]*\n")[[1]]

# Extraemos las palabras de cada frase
textos <- lapply(frases, function(x) {
  lineas <- strsplit(x, "\n")[[1]]
  lineas <- lineas[grepl("^[0-9]+\t", lineas)]
  palabras <- sapply(strsplit(lineas, "\t"), `[`, 2)
  # Volvemos a agrupar cada frase
  paste(palabras, collapse = " ")
})

# Creamos el corpus
names(textos) <- paste0("text", seq_along(textos))
corpus_es <- corpus(unlist(textos))

# Comprobamos el numero de frases
ndoc(corpus_es)

# Calculamos el PoS con spaCy
spacy_initialize(model = "es_core_news_sm")
resultado <- spacy_parse(corpus_es, pos = TRUE)
spacy_finalize()

# Extraemos los PoS originales
original <- do.call(rbind, lapply(seq_along(frases), function(x) {
  lineas <- strsplit(frases[x], "\n")[[1]]
  lineas <- lineas[grepl("^[0-9]+\t", lineas)]
  columnas <- strsplit(lineas, "\t", fixed = TRUE)
  
  data.frame(
    doc_id = paste0("text", x),
    token = sapply(columnas, `[`, 2),
    pos_original = sapply(columnas, `[`, 4)
  )
}))

# Identificamos las apariciones de cada palabra en cada frase
original$aparicion <- ave(original$token, original$doc_id,
                          original$token, FUN = seq_along)
resultado$aparicion <- ave(resultado$token, resultado$doc_id,
                           resultado$token, FUN = seq_along)

# Compararamos ambos resultados
comparacion <- merge(original, resultado,
                     by = c("doc_id", "token", "aparicion"))

# Obtenemos las diferencias de PoS
diferencias <- comparacion[
  comparacion$pos_original != comparacion$pos, ]

# Contamos las frases con diferencias
length(unique(diferencias$doc_id))

# Mostramos las 10 diferencias más frecuentes
head(sort(table(paste(diferencias$pos_original,
                      "->", diferencias$pos)),
          decreasing = TRUE), 10)






