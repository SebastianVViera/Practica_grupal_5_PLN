# Modelado del diccionario como un grafo

source("fuentes/funciones_basicas.R", encoding = "UTF-8")
library(igraph)

construir_grafo <- function(dicc,longitud){
  palabras <- unique(dicc[nchar(dicc) == longitud])
  grafo <- make_empty_graph(n=length(palabras),directed=FALSE)
  V(grafo)$name <- palabras
  
  claves <- vapply(strsplit(palabras,""),function(x) paste(sort(x), collapse = ""),character(1))
  grupos <- split(palabras, claves)
  for (grupo in grupos){
    if (length(grupo)>1){
      aristas <- combn(grupo,2)
      grafo <- add_edges(grafo,as.vector(aristas))
    }
  }
  
  for (i in seq_len(longitud)){
    claves_cambio <- palabras
    substr(claves_cambio,i,i) <- "*"
    grupos_cambio <- split(palabras,claves_cambio)
    for (grupo in grupos_cambio){
      if(length(grupo) > 1){
        aristas <- combn(grupo,2)
        grafo <- add_edges(grafo,as.vector(aristas))
      }
    }
  }
  grafo <- simplify(grafo)
  return(grafo)
}

