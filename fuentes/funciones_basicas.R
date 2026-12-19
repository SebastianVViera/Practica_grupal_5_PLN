cargar_diccionario <- function(ruta = "datos/dicc_es_completo_limpio.txt", longitud = NULL) {
  dicc <- readLines(ruta, encoding = "UTF-8", warn = FALSE)
  dicc <- dicc[nzchar(dicc)]
  
  if (!is.null(longitud)) {
    dicc <- dicc[nchar(dicc) == longitud]
  }
  
  dicc
}

es_permutacion <- function(p1, p2) {
  if (p1 == p2 || nchar(p1) != nchar(p2)) return(FALSE)
  l1 <- sort(strsplit(p1, "", fixed = TRUE)[[1]])
  l2 <- sort(strsplit(p2, "", fixed = TRUE)[[1]])
  identical(l1, l2)
}

difiere_en_una_letra <- function(p1, p2) {
  if (p1 == p2 || nchar(p1) != nchar(p2)) return(FALSE)
  l1 <- strsplit(p1, "", fixed = TRUE)[[1]]
  l2 <- strsplit(p2, "", fixed = TRUE)[[1]]
  sum(l1 != l2) == 1L
}

es_movimiento_valido <- function(p1, p2) {
  xor(es_permutacion(p1, p2), difiere_en_una_letra(p1, p2))
}

obtener_vecinos <- function(palabra, dicc) {
  n <- nchar(palabra)
  candidatas <- dicc[nchar(dicc) == n & dicc != palabra]
  if (length(candidatas) == 0L) return(character(0))
  
  letras_p <- strsplit(palabra, "", fixed = TRUE)[[1]]
  letras_c <- strsplit(candidatas, "", fixed = TRUE)
  
  es_cambio <- vapply(
    letras_c,
    function(l) sum(l != letras_p) == 1L,
    logical(1)
  )
  
  clave_p <- paste(sort(letras_p), collapse = "")
  claves_c <- vapply(
    letras_c,
    function(l) paste(sort(l), collapse = ""),
    character(1)
  )
  es_anagrama <- claves_c == clave_p
  
  candidatas[xor(es_anagrama, es_cambio)]
}