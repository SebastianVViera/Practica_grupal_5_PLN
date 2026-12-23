source("fuentes/grafo.R",encoding = "UTF-8")
dicc <- cargar_diccionario(ruta="datos/dic_es_limpio.txt",longitud=5)
g <- construir_grafo(dicc,5)

vcount(g)
ecount(g)
is_directed(g)
neighbors(g,"truco")


is_simple(g)
setequal(as_ids(neighbors(g,"truco")),obtener_vecinos("truco",dicc))
aristas <- as_edgelist(g)
all(apply(aristas,1,function(x){
  es_movimiento_valido(x[1],x[2])
}))


dicc_prueba <- c("roma","amor","mora","rama","roca","rima","casa","mano")
g_prueba <- construir_grafo(dicc_prueba,4)
all(vapply(dicc_prueba,function(p){
  setequal(
    as_ids(neighbors(g_prueba,p)),
    obtener_vecinos(p, dicc_prueba)
  )
}, logical(1)))
dicc3 <- cargar_diccionario(ruta = "datos/dic_es_limpio.txt", longitud = 3)
g3 <- construir_grafo(dicc3, 3)

vcount(g3)
ecount(g3)
is_simple(g3)

setequal(
  as_ids(neighbors(g3,"sol")),
  obtener_vecinos("sol", dicc3)
)