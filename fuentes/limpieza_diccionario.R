
normalizar_texto <- function(texto) {
  texto <- trimws(tolower(texto))
  chartr("áéíóúü", "aeiouu", texto)
}

limpiar_diccionario <- function(ruta_entrada = "datos/dic_es_completo.txt",
                                ruta_salida = "datos/dic_es_completo_limpio.txt") {
lineas <- readLines(ruta_entrada, encoding = "UTF-8", warn = FALSE)
  
dicc <- normalizar_texto(lineas)
  
# Eliminar duplicados y ordenar alfabéticamente
dicc <- sort(unique(dicc))
  
# Guardar el resultado limpio
writeLines(dicc, con = ruta_salida, useBytes = FALSE)
  
message("Diccionario limpio guardado en: ", ruta_salida,
          " (", length(dicc), " palabras únicas)")
invisible(dicc)
}

# Ejecutar
if (sys.nframe() == 0) {
  limpiar_diccionario("datos/dic_es_completo.txt", "datos/dic_es_completo_limpio.txt")
}

