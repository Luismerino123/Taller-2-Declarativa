#lang racket

;; ===============================================
;; Taller 2 - Programación Declarativa
;; ===============================================

;; Ejercicio 1 – Contar elementos positivos en una lista
(define (contar-positivos lst)
  (length (filter (lambda (x) (> x 0)) lst)))

;; Ejercicio 2 – Generar lista de cuadrados pares
(define (cuadrados-pares lst)
  (map (lambda (x) (* x x))
       (filter even? lst)))

;; Ejercicio 3 – Calcular el factorial de un número
(define (factorial n)
  (define (iter k acc)
    (if (zero? k) acc (iter (sub1 k) (* acc k))))
  (iter n 1))

;; Ejercicio 4 – Elevar cada número al cubo
(define (elevar-cada-al-cubo lst)
  (map (lambda (x) (* x x x)) lst))

;; Ejercicio 5 – Sumar todos los elementos impares
(define (sumar-impares lst)
  (foldl + 0 (filter odd? lst)))

;; Ejercicio 6 – Determinar si una lista contiene números negativos
(define (contiene-negativos? lst)
  (ormap (lambda (x) (< x 0)) lst))

;; Ejercicio 7 – Calcular la suma acumulada de una lista
(define (suma-acumulada lst)
  (reverse
   (foldl (lambda (x acc)
            (define previo (if (null? acc) 0 (car acc)))
            (cons (+ previo x) acc))
          '()
          lst)))

;; Ejercicio 8 – Concatenar cadenas de texto en una lista
(define (concatenar-cadenas lst)
  (foldr string-append "" lst))

;; Ejercicio 9 – Generar lista con el doble de los números mayores que 5
(define (doble-mayores-que-cinco lst)
  (map (lambda (x) (* 2 x))
       (filter (lambda (x) (> x 5)) lst)))

;; Ejercicio 10 – Invertir el orden de una lista
(define (invertir-lista lst)
  (foldl (lambda (x acc) (cons x acc)) '() lst))

;; Ejercicio 11 – Crear una función que reciba una función como parámetro
(define (aplicar-funcion-a-lista f lst)
  (map f lst))

(define (cuadrado x)
  (* x x))

;; Ejercicio 12 – Calcular el promedio de los números mayores que 5
(define (promedio-mayores-que-cinco lst)
  (let ([mayores (filter (lambda (x) (> x 5)) lst)])
    (if (null? mayores)
        0
        (exact->inexact (/ (foldl + 0 mayores)
                           (length mayores))))))

;; ===============================================
;; Salidas esperadas
;; ===============================================
(displayln (format "~a elementos positivos." (contar-positivos '(3 -2 7 0 -5 9))))
(displayln (cuadrados-pares '(1 2 3 4 5 6 7 8)))
(displayln (factorial 5))
(displayln (elevar-cada-al-cubo '(2 3 4)))
(displayln (sumar-impares '(1 2 3 4 5 6 7)))
(displayln (format "~a (contiene negativos)." (contiene-negativos? '(5 9 -3 2))))
(displayln (suma-acumulada '(1 2 3 4)))
(displayln (concatenar-cadenas '("Hola" " " "Mundo")))
(displayln (doble-mayores-que-cinco '(3 6 8 2 10)))
(displayln (invertir-lista '(1 2 3 4)))
(displayln (aplicar-funcion-a-lista cuadrado '(1 2 3 4)))
(displayln (promedio-mayores-que-cinco '(3 8 10 4 9 2 7)))

