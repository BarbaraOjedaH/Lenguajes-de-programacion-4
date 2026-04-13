#lang scheme

;;Inicia la búsqueda del producto en la bodega representada como un árbol.
;;Llama a la función auxiliar comenzando desde el primer nivel interno del árbol.
;;
;;arbol   : Árbol que representa la bodega, donde cada sublista es un pasillo o estante.
;;producto: Producto que el robot debe buscar dentro del árbol.
(define(busqueda-almacen arbol producto)
  (buscar-en-nivel(cdr arbol)producto'() 1))

;;Recorre un nivel del árbol (una lista de productos y sublistas), buscando el producto.
;;Si lo encuentra, guarda la ruta actual como una lista de índices.
;;
;;nivel      : Lista del nivel actual dentro del árbol (puede contener productos o sublistas).
;;producto   : Producto que se está buscando.
;;ruta-actual: Ruta parcial recorrida hasta este nivel (se irá completando si se encuentra el producto).
;;indice     : Índice actual del elemento que se está evaluando dentro del nivel.
(define(buscar-en-nivel nivel producto ruta-actual indice)
  (cond
    [(null? nivel)'()]
    [(eq?(car nivel) producto)
     (cons(append ruta-actual(list indice))(buscar-en-nivel(cdr nivel)producto ruta-actual(+ indice 1)))]
    [(list?(car nivel))
     (append(buscar-en-subnivel(car nivel)producto ruta-actual indice)(buscar-en-nivel(cdr nivel)producto ruta-actual(+ indice 1)))]
    [else
     (buscar-en-nivel(cdr nivel)producto ruta-actual(+ indice 1))]))

;;Entra a una sublista del árbol para continuar la búsqueda del producto.
;;Agrega el índice de entrada a la sublista como parte de la ruta.
;;
;;subnivel       : Sublista dentro del árbol, que representa una subzona de la bodega.
;;producto       : Producto que se busca.
;;ruta-base      : Ruta acumulada hasta la entrada de este subnivel.
;;indice-subnivel: Índice que indica la posición del subnivel dentro del nivel anterior.
(define (buscar-en-subnivel subnivel producto ruta-base indice-subnivel)
  (let([contenido(if(and(not(null? subnivel))(symbol?(car subnivel)))(cdr subnivel)subnivel)])
    (buscar-en-nivel contenido producto(append ruta-base(list indice-subnivel))1)))

;;Ordena las rutas encontradas de menor a mayor longitud.
;;
;;rutas: Lista de rutas (listas de índices) encontradas en la búsqueda.
(define(ordenar-rutas rutas)
  (if(null? rutas)'()
     (insertar-ruta(car rutas)(ordenar-rutas(cdr rutas)))))

;;Inserta una ruta en una lista ordenada de rutas, manteniendo el orden por longitud.
;;
;;ruta           : Ruta nueva que se desea insertar.
;;rutas-ordenadas: Lista de rutas ordenadas por longitud.
(define(insertar-ruta ruta rutas-ordenadas)
  (cond
    [(null? rutas-ordenadas)(list ruta)]
    [(<(length ruta)(length(car rutas-ordenadas)))
     (cons ruta rutas-ordenadas)]
    [else
     (cons(car rutas-ordenadas)(insertar-ruta ruta(cdr rutas-ordenadas)))]))

