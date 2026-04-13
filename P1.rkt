#lang scheme

;;Verifica si el número entregado por el robot coincide con la cantidad real de ingredientes en la bandeja.
;;Recorre la lista de ingredientes y va restando 1 al contador hasta llegar a 0, asegurándose de que ambos
;;(contador y lista) se terminen al mismo tiempo.
;;
;;n    : Número estimado de ingredientes que detectó el robot.
;;lista: Lista de ingredientes escaneada por el robot (puede estar vacía o tener elementos).
(define(coincide? n lista)
  (cond
    [(and(= n 0)(null? lista))#t]
    [(and(= n 0)(not(null? lista)))#f]
    [(and(> n 0)(null? lista))#f]
    [else(coincide?(- n 1)(cdr lista))]))