#lang scheme

;;Mezcla una lista de ingredientes aplicando una función paso a paso con recursión simple.
;;El robot–mezclador usa esta función para combinar ingredientes desde el final hacia el inicio de la lista.
;;Cada elemento se procesa aplicando la función a él y al resultado acumulado de los siguientes.
;;
;;f     : Función que recibe un ingrediente y una mezcla, y devuelve el nuevo estado del plato.
;;inicio: Valor inicial de la variable mezcla, que representa el estado base del plato.
;;lista : Lista de elementos a procesar.
(define(mezclador-gourmet-simple f inicio lista)
  (if(null? lista)
     inicio
     (f(car lista)(mezclador-gourmet-simple f inicio(cdr lista)))))

;;Mezcla ingredientes aplicando una recursión en cola.
;;El robot–mezclador simula aquí un proceso de mezcla desde el inicio de la lista hacia el final,
;;manteniendo el resultado acumulado en cada paso sin necesidad de esperar la recursión.
;;
;;f     : Función que recibe la mezcla actual y un ingrediente, y devuelve la nueva mezcla.
;;inicio: Valor inicial de la variable mezcla, que representa el plato base.
;;lista : Lista de elementos a procesar.
(define(mezclador-gourmet-cola f inicio lista)
  (mezclador-cola-aux f inicio lista))

;;Función auxiliar para realizar el mezclado en cola.
;;Procesa la lista desde el primer ingrediente, actualizando la mezcla en cada paso
;;hasta que no queden elementos, momento en que se devuelve el resultado final.
;;
;;f         : Función binaria que combina la mezcla actual con el siguiente ingrediente.
;;mezcla: Estado parcial del plato que se va construyendo.
;;lista     : Ingredientes restantes por procesar.
(define(mezclador-cola-aux f mezcla lista)
  (if(null? lista)
     mezcla
     (mezclador-cola-aux f(f mezcla(car lista))(cdr lista))))
