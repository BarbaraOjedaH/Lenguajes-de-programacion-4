#lang scheme

;;Aplica una lista de funciones rotativamente sobre una lista de insumos, acumulando resultados paso a paso.
;;En cada paso, rota la lista de funciones un lugar a la izquierda, aplica la primera función a la mezcla
;;y al insumo actual, guarda la nueva mezcla en la lista de resultados, y repite el proceso.
;;
;;fs    : Lista de funciones unarias que representan estaciones del circuito rotacional y que se aplican rotativamente.
;;inicio: Valor inicial de la variable mezcla (el estado base del plato que se va armando).
;;xs    : Lista de ingredientes que serán procesados uno a uno.
(define(secuencia-rotacional fs inicio xs)
  (cond
    [(null? xs) '()]
    [else
     (let([resultado-actual(procesar-elemento fs fs inicio (car xs))])
       (cons resultado-actual(secuencia-rotacional(rotar-funciones fs)resultado-actual(cdr xs))))]))

;;Aplica la función correspondiente de la lista de funciones a la mezcla y al insumo actual.
;;Si ya no quedan funciones en la lista actual, reinicia la rotación con la lista original.
;;
;;fs-originales: Lista completa de estaciones (funciones), usada para reiniciar el ciclo.
;;fs-actuales  : Lista restante de estaciones en esta rotación.
;;mezcla   : Estado parcial del plato hasta este paso.
;;elemento     : Ingrediente actual que debe ser procesado por la estación.
(define(procesar-elemento fs-originales fs-actuales mezcla elemento)
  (cond
    [(null? fs-actuales) 
     (procesar-elemento fs-originales fs-originales mezcla elemento)]
    [else
     ((car fs-actuales)mezcla elemento)]))

;;Rota una lista de funciones un lugar hacia la izquierda.
;;Mueve la primera función al final de la lista para simular el turno rotativo de estaciones.
;;
;;fs: Lista de funciones a rotar que representan las estaciones del circuito.
(define(rotar-funciones fs)
  (if(null?(cdr fs))
      fs
      (append(cdr fs)(list(car fs)))))  

;;Une dos listas en una sola.
;;Copia todos los elementos de la primera lista y los pone delante de la segunda.
;;Esta función se usa para hacer la rotación en `rotar-funciones`.
;;
;;lista1: Primera lista.
;;lista2: Segunda lista.
(define(append lista1 lista2)
  (if(null? lista1)
      lista2
      (cons(car lista1)(append(cdr lista1)lista2))))
