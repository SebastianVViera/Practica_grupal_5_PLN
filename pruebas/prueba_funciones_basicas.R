# test_funciones_diccionario.R
source("fuentes/funciones_basicas.R", encoding = "UTF-8")

tmp <- tempfile(fileext = ".txt")
con <- file(tmp, open = "wb")
writeLines(
  enc2utf8(c("casa", "", "amor", "caño", "sol", "roma", "")),
  con = con,
  sep = "\n",
  useBytes = TRUE
)
close(con)

stopifnot(
  identical(cargar_diccionario(tmp), c("casa", "amor", "caño", "sol", "roma")),
  identical(cargar_diccionario(tmp, longitud = 4), c("casa", "amor", "caño", "roma")),
  identical(cargar_diccionario(tmp, longitud = 3), "sol"),
  identical(cargar_diccionario(tmp, longitud = 9), character(0))
)
unlink(tmp)
cat("[OK] cargar_diccionario()\n")

# es_permutacion()
stopifnot(
  isTRUE(es_permutacion("roma", "amor")),
  isTRUE(es_permutacion("caño", "coña")),      # anagrama con ñ
  isFALSE(es_permutacion("roma", "roma")),     # misma palabra
  isFALSE(es_permutacion("sol", "sola")),      # distinta longitud
  isFALSE(es_permutacion("casa", "cosa")),     # cambio de 1 letra, no anagrama
  isFALSE(es_permutacion("aabb", "abbb"))      # mismas letras únicas, distinta frecuencia
)
cat("[OK] es_permutacion()\n")

# difiere_en_una_letra()
stopifnot(
  isTRUE(difiere_en_una_letra("casa", "cosa")),
  isTRUE(difiere_en_una_letra("caño", "caña")),
  isFALSE(difiere_en_una_letra("casa", "casa")), # misma palabra
  isFALSE(difiere_en_una_letra("roma", "amor")), # anagrama (distancia 4)
  isFALSE(difiere_en_una_letra("casa", "piso")), # distinta en más de 1 posición
  isFALSE(difiere_en_una_letra("pato", "patos")) # distinta longitud
)
cat("[OK] difiere_en_una_letra()\n")

# es_movimiento_valido()
stopifnot(
  isTRUE(es_movimiento_valido("roma", "amor")),   # permutacion
  isTRUE(es_movimiento_valido("casa", "cosa")),   # cambio de 1 letra
  isFALSE(es_movimiento_valido("roma", "roma")),  # misma palabra
  isFALSE(es_movimiento_valido("casa", "cera")),  # cambio de 2 letras
  isFALSE(es_movimiento_valido("sol", "soles"))   # distinta longitud
)
cat("[OK] es_movimiento_valido()\n")

# obtener_vecinos()
dicc_prueba <- c("roma", "amor", "mora", "rama", "roca", "rima", "romas", "casa", "mano")
stopifnot(
  identical(
    obtener_vecinos("roma", dicc_prueba),
    c("amor", "mora", "rama", "roca", "rima")
  ),
  identical(obtener_vecinos("xxxx", dicc_prueba), character(0))
)

dicc_eñe <- c("caño", "coña", "paño", "cano", "caña", "caños")
stopifnot(
  identical(
    obtener_vecinos("caño", dicc_eñe),
    c("coña", "paño", "cano", "caña")
  )
)
cat("[OK] obtener_vecinos()\n")

# Prueba con el diccionario real
ruta_real <- "datos/dic_es_completo_limpio.txt"
if (file.exists(ruta_real)) {
  dicc_real <- cargar_diccionario(ruta_real)
  stopifnot(length(dicc_real) > 0L, all(nzchar(dicc_real)))
  
  dicc_4 <- cargar_diccionario(ruta_real, longitud = 4L)
  stopifnot(length(dicc_4) > 0L, all(nchar(dicc_4) == 4L))
  
  p <- if ("roma" %in% dicc_4) "roma" else dicc_4[1L]
  vec <- obtener_vecinos(p, dicc_4)
  
  stopifnot(
    !(p %in% vec),
    all(vec %in% dicc_4),
    all(vapply(vec, function(v) es_movimiento_valido(p, v), logical(1)))
  )
  cat("[OK] Prueba real con", ruta_real, "->", p, "tiene", length(vec), "vecinos:\n")
  print(vec)
} else {
  cat("No se encontró", ruta_real, "; se omitió la prueba.\n")
}
