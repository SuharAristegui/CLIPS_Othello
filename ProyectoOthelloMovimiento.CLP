;DEFINICIÓN DE PLANTILLAS
(deftemplate casilla
  (slot fila (type INTEGER))
  (slot columna (type INTEGER))
  (slot color(type SYMBOL) (allowed-symbols v b n)(default v))) ;"v=vacio b=blanco n=negro" 

(deftemplate game-state
  (slot jugador-actual (type SYMBOL) (allowed-symbols b n))
  (slot tamano (type INTEGER) (default 8))
  (slot num-negras (type INTEGER)(default 2))
  (slot num-blancas (type INTEGER)(default 2))
  (slot game-over (type SYMBOL) (allowed-symbols si no)))

(deftemplate turno-actual
  (slot fila (type INTEGER))
  (slot columna (type INTEGER))
  (slot jugador (type SYMBOL) (allowed-symbols b n))
)

(deftemplate movimiento-valido
  (slot fila (type INTEGER))
  (slot columna (type INTEGER))
  (slot jugador (type SYMBOL) (allowed-symbols b n)))

(deftemplate direccion
  (slot dir-fila (type INTEGER))
  (slot dir-col (type INTEGER)))

(deftemplate IA
  (slot color (type SYMBOL) (allowed-symbols b n))
  (slot profundidad (type INTEGER)(default 3)))









(deffunction cambiar-fichas-direcciones (?f ?c ?color)
  (bind ?total 0)
  (bind ?rival (if (eq ?color n) then b else n))
  
  (do-for-all-facts ((?dir direccion))
    TRUE
    (bind ?df (fact-slot-value ?dir dir-fila))
    (bind ?dc (fact-slot-value ?dir dir-col))
    
    (bind ?fila (+ ?f ?df))
    (bind ?columna (+ ?c ?dc))
    (bind ?fichas-para-voltear (create$))
    
    (while (and (>= ?fila 1) (<= ?fila 8) (>= ?columna 1) (<= ?columna 8))
      (bind ?casilla (nth$ 1 (find-all-facts ((?c casilla)) 
                         (and (eq ?c:fila ?fila) (eq ?c:columna ?columna)))))
      (bind ?casilla-color (fact-slot-value ?casilla color))
      
      (if (eq ?casilla-color ?rival) then
        (bind ?fichas-para-voltear (create$ ?fichas-para-voltear ?fila ?columna))
        (bind ?fila (+ ?fila ?df))
        (bind ?columna (+ ?columna ?dc))
      else
        (if (eq ?casilla-color ?color) then
          ; Voltear todas las acumuladas
          (bind ?i 1)
          (while (<= ?i (length$ ?fichas-para-voltear))
            (bind ?fila-v (nth$ ?i ?fichas-para-voltear))
            (bind ?col-v (nth$ (+ ?i 1) ?fichas-para-voltear))
            (bind ?casilla-v (nth$ 1 (find-all-facts ((?c casilla))
                                (and (eq ?c:fila ?fila-v) (eq ?c:columna ?col-v)))))
            (modify ?casilla-v (color ?color))
            (bind ?total (+ ?total 1))
            (bind ?i (+ ?i 2))
          )
        )
        (break)
      )
    )
  )
  (return ?total)
)


;FUNCION PARA VALIDACION DE MOVIMIENTOS

(deffunction es-valido-movimiento (?fila ?columna ?df ?dc ?rival)
  (while (and (>= ?fila 1) (<= ?fila 8) (>= ?columna 1) (<= ?columna 8))
    (bind ?casillas (find-all-facts ((?c casilla)) (and (eq ?c:fila ?fila) (eq ?c:columna ?columna))))
    (bind ?casilla (nth$ 1 ?casillas))
    (bind ?color (fact-slot-value ?casilla color))
    (if (eq ?color v) then
      (return FALSE)
    )
    (if (neq ?color ?rival) then
      (return TRUE)
    )
    (bind ?fila (+ ?fila ?df))
    (bind ?columna (+ ?columna ?dc))
  )
  (return FALSE)
)






(deffunction es-esquina (?f ?c)
  (return (or (and (= ?f 1) (= ?c 1))
              (and (= ?f 1) (= ?c 8))
              (and (= ?f 8) (= ?c 1))
              (and (= ?f 8) (= ?c 8)))))

(deffunction mejor-valor-max (?actual ?nuevo)
  (if (or (eq ?actual nil) (< ?actual ?nuevo)) then ?nuevo else ?actual))

(deffunction mejor-valor-min (?actual ?nuevo)
  (if (or (eq ?actual nil) (> ?actual ?nuevo)) then ?nuevo else ?actual))

(deffunction actualizar-alpha (?actual-alpha ?nuevo)
  (if (> ?nuevo ?actual-alpha) then ?nuevo else ?actual-alpha))

(deffunction actualizar-beta (?actual-beta ?nuevo)
  (if (< ?nuevo ?actual-beta) then ?nuevo else ?actual-beta))

(deffunction poda-alpha-beta (?alpha ?beta)
  (if (>= ?alpha ?beta) then TRUE else FALSE))


;;; =============================================
;;; Templates adicionales para el algoritmo Minimax
;;; =============================================

(deftemplate nodo
  (slot fila (type INTEGER))
  (slot columna (type INTEGER))
  (slot padre-fila (type INTEGER) (default -1))
  (slot padre-columna (type INTEGER) (default -1))
  (slot valor (type INTEGER) (default -9999))
  (slot profundidad(type INTEGER)(default 0))
  )


  (deftemplate minimax
    (slot profundidad (type INTEGER))
    (slot jugador (type SYMBOL))       ; b o n
    (slot tipo (type SYMBOL))          ; max o min
    (slot padre-fila (type INTEGER) (default -1))
    (slot padre-columna (type INTEGER) (default -1))
    )

;;; =============================================
;;; Función de evaluación para la IA
;;; =============================================



(deffunction valor-posicion (?fila ?columna ?color)
    ;; Contar fichas en el tablero simulado actual
   (bind ?num-blancas 0)
   (bind ?num-negras 0)

   (do-for-all-facts ((?c casilla)) TRUE
     (if (eq ?c:color b) then
         (bind ?num-blancas (+ ?num-blancas 1)))
     (if (eq ?c:color n) then
         (bind ?num-negras (+ ?num-negras 1))))

   (bind ?fichas-propias (if (eq ?color n) then ?num-negras else ?num-blancas))
   (bind ?fichas-oponente (if (eq ?color n) then ?num-blancas else ?num-negras))

   ;; Diferencia de fichas
   (bind ?diferencia (- ?fichas-propias ?fichas-oponente))

   ;; Verificar si la posición es una esquina
   (bind ?esquina (if (or (and (= ?fila 1) (= ?columna 1))
                          (and (= ?fila 1) (= ?columna 8))
                          (and (= ?fila 8) (= ?columna 1))
                          (and (= ?fila 8) (= ?columna 8))) then 1 else 0))

   (bind ?p (if (or (= ?fila 1)(= ?fila 8)(= ?columna 1)(= ?columna 8)) then 1 else 0))
   (bind ?x (if (or (= (+ ?fila ?columna) 3) 
                    (= (+ ?fila ?columna) 15)
                    (and (= ?fila 2) (= ?columna 2))
                    (and (= ?fila 7) (= ?columna 7))
                    (and (= ?fila 2) (= ?columna 7))
                    (and (= ?fila 7) (= ?columna 2))
                    (and (= ?fila 1) (= ?columna 7))
                    (and (= ?fila 7) (= ?columna 1))
                    (and (= ?fila 2) (= ?columna 2))
                    (and (= ?fila 8) (= ?columna 2))
                    (and (= ?fila 2) (= ?columna 8))) then -1 else 0))

   ;; Evaluación heurística
   (return (+ (* 5 ?diferencia)
              (* 100 ?esquina)
              (* 50 ?p)
              (* 75 ?x))))


(deffunction clonar-tablero ()
  (bind ?estado (create$))
  (do-for-all-facts ((?c casilla)) TRUE
    (bind ?estado (create$ ?estado ?c:fila ?c:columna ?c:color)))
  (return ?estado))


(deffunction restaurar-tablero (?estado)
  (bind ?longitud (length$ ?estado))
  (bind ?limite (- ?longitud 2))

  (do-for-all-facts ((?c casilla)) TRUE
    (bind ?fila ?c:fila)
    (bind ?col ?c:columna)
    (bind ?color-original ?c:color)
    (bind ?nuevo-color v)

    (bind ?i 1)
    (while (<= ?i ?limite) do
      (if (and (= ?fila (nth$ ?i ?estado))
               (= ?col (nth$ (+ ?i 1) ?estado)))
        then
          (bind ?nuevo-color (nth$ (+ ?i 2) ?estado))
          (bind ?i (+ ?limite 1)) ; salir
        else
          (bind ?i (+ ?i 3))))

    (if (neq ?nuevo-color ?color-original) then
      (modify ?c (color ?nuevo-color)))))



;;; ===============================
;;; FUNCIONES AUXILIARES PARA MINIMAX
;;; ===============================


(deffunction generar-movimientos-validos (?jugador)
  (do-for-all-facts ((?c casilla)) TRUE
    (if (eq ?c:color v) then
      (bind ?f ?c:fila)
      (bind ?c-col ?c:columna)
      (bind ?valido FALSE)
      (do-for-all-facts ((?d direccion)) TRUE
        (bind ?df ?d:dir-fila)
        (bind ?dc ?d:dir-col)
        (bind ?ff (+ ?f ?df))
        (bind ?cc (+ ?c-col ?dc))
        (bind ?vecino (nth$ 1 (find-all-facts ((?a casilla)) 
                          (and (eq ?a:fila ?ff) (eq ?a:columna ?cc)))))
        (if (and (neq ?vecino nil)
                 (neq (fact-slot-value ?vecino color) ?jugador)
                 (neq (fact-slot-value ?vecino color) v)
                 (es-valido-movimiento ?ff ?cc ?df ?dc (fact-slot-value ?vecino color))) then
          (bind ?valido TRUE)))
      (if ?valido then
        (assert (movimiento-valido (fila ?f) (columna ?c-col) (jugador ?jugador)))))))




(deffunction obtener-casilla (?fila ?col)
  (nth$ 1 (find-all-facts ((?c casilla))
    (and (eq ?c:fila ?fila) (eq ?c:columna ?col)))))

(deffunction aplicar-movimiento (?fila ?col ?jugador)
  (bind ?casilla (obtener-casilla ?fila ?col))
  (if (neq ?casilla nil) then
    (bind ?volteadas (cambiar-fichas-direcciones ?fila ?col ?jugador))
    (if (> ?volteadas 0) then
      (modify ?casilla (color ?jugador)))))


(deffunction profundizar (?fila ?col ?jugador ?tipo ?prof-actual ?padre-f ?padre-c)
  (assert (nodo (fila ?fila) (columna ?col) 
                (padre-fila ?padre-f) (padre-columna ?padre-c)(profundidad (+ ?prof-actual 1))(valor (if (eq ?tipo max) then -9999 else 9999))))
  (assert (minimax (profundidad (+ ?prof-actual 1))
                   (jugador (if (eq ?jugador b) then n else b))
                   (tipo (if (eq ?tipo max) then min else max))
                   (padre-fila ?fila) (padre-columna ?col))))

;;; =============================================
;;; Reglas para el algoritmo Minimax
;;; =============================================

(defrule iniciar-minimax-ia
  (declare (salience 850))
  (game-state (jugador-actual ?ia-color))
  (IA (color ?ia-color) (profundidad ?prof))
  =>
  (do-for-all-facts ((?n nodo)) TRUE (retract ?n))
  (do-for-all-facts ((?m minimax)) TRUE (retract ?m))
  (printout t "IA (" ?ia-color ") piensa con profundidad " ?prof crlf)
  (assert (minimax (profundidad 0)(jugador ?ia-color)(tipo max)(padre-fila -1)(padre-columna -1))))

(defrule generar-movimientos
  (declare (salience 750))
  (minimax (profundidad ?p) (jugador ?jugador) (tipo ?tipo) (padre-fila ?pf) (padre-columna ?pc))
  (IA (color ?ia-color) (profundidad ?prof-max))
  (test (< ?p ?prof-max)) 
  =>
  ;; Generar movimientos válidos
  (generar-movimientos-validos ?jugador)

  (bind ?movs (find-all-facts ((?m movimiento-valido)) (eq ?m:jugador ?jugador)))

  (if (neq ?movs nil) then
    (foreach ?m ?movs
      (bind ?fila (fact-slot-value ?m fila))
      (bind ?col (fact-slot-value ?m columna))
      (bind ?estado (clonar-tablero))
      (aplicar-movimiento ?fila ?col ?jugador)
      
      ;; Verificación de profundidad máxima, evaluamos el nodo
      (if (= ?p (- ?prof-max 1)) then
        (bind ?nuevo-valor (valor-posicion ?fila ?col ?jugador))
        (assert (nodo (fila ?fila) (columna ?col) (valor ?nuevo-valor) (padre-fila ?pf) (padre-columna ?pc) (profundidad (+ ?p 1))))
        (printout t "[TERMINAL] Nodo (" ?fila "," ?col ") evaluado con valor " ?nuevo-valor crlf)
      else
        (profundizar ?fila ?col ?jugador ?tipo ?p ?pf ?pc))

      (restaurar-tablero ?estado))
    else
      ;; No hay movimientos válidos, pasar turno
      (assert (nodo (fila ?pf) (columna ?pc) (padre-fila -1) (padre-columna -1) (profundidad (+ ?p 1))))
      (assert (minimax (profundidad (+ ?p 1)) (jugador (if (eq ?jugador b) then n else b)) (tipo (if (eq ?tipo max) then min else max)) (padre-fila ?pf) (padre-columna ?pc))))
      (do-for-all-facts ((?m movimiento-valido)) TRUE (retract ?m))
  )





;;; ======================================
;;; FUNCIONES AUXILIARES DE PROPAGACIÓN
;;; ======================================


(defrule propagar-valor-a-padre-max
  (declare (salience 650))
  ?hijo <- (nodo (fila ?f) (columna ?c) (valor ?vh)(padre-fila ?pf)(padre-columna ?pc) (profundidad ?dp)) 
  (minimax (padre-fila ?pf) (padre-columna ?pc) (tipo max))
  ?padre <- (nodo (fila ?pf) (columna ?pc) (valor ?vp) (padre-fila ?af)(padre-columna ?ac)(profundidad ?pp)) 
  (test (> ?dp ?pp))  ;; Asegurarse de que el nodo hijo tenga una profundidad mayor que el padre
  (test (< ?vp ?vh))  ;; Solo actualizar el valor si el valor del hijo es mayor
  =>
  (modify ?padre (valor ?vh))
  (printout t "[PROPAGACION-MAX] Nodo (" ?pf "," ?pc ") actualizado a valor " ?vh crlf))

(defrule propagar-valor-a-padre-min
  (declare (salience 650))
  ?hijo <- (nodo (fila ?f) (columna ?c) (valor ?vh)(padre-fila ?pf)(padre-columna ?pc)(profundidad ?dp)) 
  (minimax (padre-fila ?pf) (padre-columna ?pc) (tipo min))
  ?padre <- (nodo (fila ?pf) (columna ?pc) (valor ?vp) (padre-fila ?af)(padre-columna ?ac)(profundidad ?pp)) 
  (test (> ?dp ?pp))  ;; Asegurarse de que el nodo hijo tenga una profundidad mayor que el padre
  (test (> ?vp ?vh))  ;; Solo actualizar el valor si el valor del hijo es menor
  =>
  (modify ?padre (valor ?vh))
  (printout t "[PROPAGACION-MIN] Nodo (" ?pf "," ?pc ") actualizado a valor " ?vh crlf))





(defrule seleccionar-mejor-movimiento
   (declare (salience 100))
   (game-state (jugador-actual ?ia-color))
   (IA (color ?ia-color))
   =>
   (bind ?mejor-fila -1)
   (bind ?mejor-col -1)
   (bind ?mejor-valor -99999)

   ;; Genera los movimientos válidos actuales
   (generar-movimientos-validos ?ia-color)

   ;; Recolectar nodos generados por el algoritmo (nodo), solo aquellos con padres -1, -1
   (bind ?nodos (find-all-facts ((?n nodo)) (and (eq ?n:padre-fila -1) (eq ?n:padre-columna -1))))

   ;; Recolectar movimientos válidos reales
   (bind ?validos (find-all-facts ((?m movimiento-valido)) (eq (fact-slot-value ?m jugador) ?ia-color)))

   ;; Evaluar nodos con respecto a movimientos válidos
   (foreach ?n ?nodos
      (bind ?nf (fact-slot-value ?n fila))
      (bind ?nc (fact-slot-value ?n columna))
      (bind ?nv (fact-slot-value ?n valor))

      (foreach ?m ?validos
         (if (and 
                (= (fact-slot-value ?m fila) ?nf)
                (= (fact-slot-value ?m columna) ?nc))
             then
             (if (> ?nv ?mejor-valor)
                then
                   (bind ?mejor-valor ?nv)
                   (bind ?mejor-fila ?nf)
                   (bind ?mejor-col ?nc)))))

   ;; Ejecutar el movimiento seleccionado o pasar turno
   (if (and (> ?mejor-fila -1) (> ?mejor-col -1))
      then
         (printout t "IA selecciona (" ?mejor-fila "," ?mejor-col ") con valor " ?mejor-valor crlf)
         (assert (turno-actual (fila ?mejor-fila) (columna ?mejor-col) (jugador ?ia-color)))
      else
         (printout t "IA no encontró movimientos válidos. Pasando turno." crlf))
         )






;FUNCION PARA VER EL TABLERO

 (deffunction mostrarTablero ()
  (printout t " ")
  (loop-for-count (?a 1 8)
   (printout t "  " ?a " "))
   (printout t crlf)
   (printout t " ")
   (loop-for-count (?b 1 8)
   (printout t " ___"))
   (printout t crlf)
  (loop-for-count (?f 1 8)
    (printout t ?f)
    (loop-for-count (?c 1 8)
    (printout t "|")
 
      (bind ?casillas (find-all-facts ((?cas casilla)) (and (eq ?cas:fila ?f) (eq ?cas:columna ?c))))
      (bind ?casilla (nth$ 1 ?casillas))
      (bind ?color (fact-slot-value ?casilla color))
      (printout t (if (eq ?color n) then "_N_" 
         	   else (if (eq ?color b) then "_B_" 
         	   else "___"))     
    
  )
)
(printout t "|" crlf)
)
)


;FUNCION cambiar-fichas-direcciones





;REGLAS DE INICIALIZACIÓN


  (defrule setup-game
  (declare (salience 1000))
  ?inicializar <- (iniciar-juego)
  =>
  (retract ?inicializar)
  (printout t "=== OTHELLO - TABLERO 8x8 ===" crlf)
  (printout t "¿Color del jugador humano? (b/n): ")
  (bind ?humano (read))
  (printout t "¿Numero de profundidad de la busqueda para la maquina(IA)?: ")
  (bind ?prof (read))
  (if (eq ?humano b) then 
      (assert (IA (color n)(profundidad ?prof)))
  else 
      (assert (IA (color b)(profundidad ?prof))))

  
  (assert (game-state (jugador-actual n) (tamano 8) 
                     (num-negras 2) (num-blancas 2) (game-over no)))
  
  Crear celdas vacías
  (loop-for-count (?f 1 8)
    (loop-for-count (?c 1 8)
      (assert (casilla (fila ?f) (columna ?c)))))
  )
  
  
  (defrule posicionar-fichas-inicio
  (declare (salience 999))
  ?inic1<-(casilla (fila 4) (columna 4) (color v))
  ?inic2<-(casilla (fila 4) (columna 5) (color v))
  ?inic3<-(casilla (fila 5) (columna 4) (color v))
  ?inic4<-(casilla (fila 5) (columna 5) (color v))
  =>
  (retract ?inic1)
  (retract ?inic2)
  (retract ?inic3)
  (retract ?inic4)
  Fichas iniciales 
  (assert (casilla (fila 4) (columna 4) (color b)))
  (assert (casilla (fila 4) (columna 5) (color n)))
  (assert (casilla (fila 5) (columna 4) (color n)))
  (assert (casilla (fila 5) (columna 5) (color b)))
  (mostrarTablero))

  
  (defrule inicializar-direcciones
  (declare (salience 998))
  =>
  (assert (direccion (dir-fila -1) (dir-col -1)))
  (assert (direccion (dir-fila -1) (dir-col 0)))
  (assert (direccion (dir-fila -1) (dir-col 1)))
  (assert (direccion (dir-fila 0) (dir-col -1)))
  (assert (direccion (dir-fila 0) (dir-col 1)))
  (assert (direccion (dir-fila 1) (dir-col -1)))
  (assert (direccion (dir-fila 1) (dir-col 0)))
  (assert (direccion (dir-fila 1) (dir-col 1))))










;VALIDACION DE MOVIMIENTOS


;-Tomamos fichas del color contrario y que en elguna direccion tenga vacio sino no se pueden colocar fichas al rededor(no es valido)
;-Una vez conocemos todas las posiciones donde potencialmente se podria poner una ficha, 
;verificamos todas las direcciones para cada una de estas fichas potenciales.
;-Si en alguna direccion encontramos una ficha del color contrario al color del turno actual, seguido de otra de su mismo color seguimos en esa direccion
;-Si en esa misma direccion se encuentra una ficha del color del turno actual, el movimiento sera un movimiento valido, y se borra de movimiento potencial(pasa a ser uno valido)
;-En caso de encontrar vacio, o no poder seguir con la busqueda(pared) el movimiento potencial no sera valido, y no se guardara como tal.


(defrule movimientos-validos-b
  (declare (salience 600))
  (game-state (jugador-actual b))
  
  (casilla (fila ?f) (columna ?c) (color v))

  (not (movimiento-valido (fila ?f)(columna ?c)(jugador b)))

  (direccion (dir-fila ?df) (dir-col ?dc))

  (casilla (fila ?fila&:(= ?fila (+ ?f ?df))) (columna ?col&:(= ?col(+ ?c ?dc))) (color n))
  (test (es-valido-movimiento ?fila ?col ?df ?dc n))
  =>
  (assert (movimiento-valido (fila ?f) (columna ?c) (jugador b))))



  (defrule movimientos-validos-n
  (declare (salience 600))
  (game-state (jugador-actual n))
  
  (casilla (fila ?f) (columna ?c) (color v))

  (not (movimiento-valido (fila ?f)(columna ?c)(jugador n)))

  (direccion (dir-fila ?df) (dir-col ?dc))

  (casilla (fila ?fila&:(= ?fila (+ ?f ?df))) (columna ?col&:(= ?col(+ ?c ?dc))) (color b))
  (test (es-valido-movimiento ?fila ?col ?df ?dc b))
  =>
  (assert (movimiento-valido (fila ?f) (columna ?c) (jugador n))))
    



;REGLAS PARA EL FIN DE JUEGO

(defrule si-no-hay-movimientos-validos
    (declare (salience 500))
    (not (movimiento-valido (fila ?)(columna ?)(jugador ?)))
    (not (turno-saltado))
    ?estado<-(game-state (jugador-actual ?col))
    =>
    (if (eq ?col b) then  
      (modify ?estado (jugador-actual n))
    else
      (modify ?estado (jugador-actual b))
    )
    (assert (turno-saltado))
  )

  (defrule si-no-hay-mov-val-2
    (declare (salience 499))
    ?t<-(turno-saltado)
    (not (movimiento-valido))
    ?estado<-(game-state (num-negras ?neg)(num-blancas ?bla)(game-over no))
    =>
    (retract ?t)
    (modify ?estado (game-over si))
    (if (= ?neg ?bla) then
      (printout t "El juego se ha acabado, EMPATE.")
    else (if (> ?neg ?bla) then
      (printout t "El juego se ha acabado, ganan las NEGRAS.")
    else
      (printout t "El juego se ha acabado, ganan las BLANCAS.")
    )
    (halt)
    )
  )

  (defrule hemos-saltado-turno
    (declare (salience 450))
    (movimiento-valido)
    ?t<-(turno-saltado)
    =>
    (retract ?t)
  )














 ;EJECUCION DE MOVIMIENTOS

;-Si el juego no ha terminado, y el movimiento del turno que toca ahora es un movimiento válido, ademas de que la casilla en la que
; se quiere posicionar la ficha esta vacia
;-Cambiamos el color de la casilla, flipeamos todas las fichas que hay que flipear(en toda direccion posible o disponible)
;-Modificamos el conteo/numero de fichas de cada color segun la cantidad de fichas que se hayan flipeado
;-Borramos todos los movimientos validos que existen 
;-Y cambiamos el color del jugador al que le toca
;-Quitamos el movimiento hecho(el turno actual)

(defrule introducir-ficha
  (declare (salience 400))
  ?estado <- (game-state(jugador-actual ?jugador)(num-negras ?negras)(num-blancas ?blancas)(game-over no))
  ?turno <-(turno-actual(fila ?f)(columna ?c)(jugador ?jugador))
  ?valido <- (movimiento-valido(fila ?f)(columna ?c)(jugador ?jugador))
  ?casilla <- (casilla(fila ?f)(columna ?c)(color v))
  =>
  (modify ?casilla (color ?jugador))
  (do-for-all-facts  ((?mv movimiento-valido)) TRUE (retract ?mv))

  (bind ?volteadas (cambiar-fichas-direcciones ?f ?c ?jugador))
  (if (not (integerp ?volteadas)) then
    (bind ?volteadas 0)  ; Forzar a 0 si no es un número
  )
  (if (eq ?jugador n) then
    (modify ?estado (jugador-actual (if (eq ?jugador n) then b else n))(num-negras (+ ?negras ?volteadas 1))(num-blancas (- ?blancas ?volteadas)))
  else
    (modify ?estado (jugador-actual (if (eq ?jugador n) then b else n))(num-blancas (+ ?blancas ?volteadas 1))(num-negras (- ?negras ?volteadas))))
  (retract ?turno)
   (mostrarTablero))



;INTERFAZ DE USUARIO(SOLICITUD DE MOVIMIENTOS)





(defrule solicitar-movimiento
  (declare (salience 300))
  ?estado <- (game-state (jugador-actual ?jugador) (game-over no))
  (not (turno-actual))
  (not (IA (color ?jugador)))
  =>
  (printout t "Turno de " (if (eq ?jugador n) then "Negras" else "Blancas"))
  (printout t ". Ingrese fila (ej. 3): ")
  (bind ?f (read))
  (printout t ". Ingrese columna (ej. 4): ")
  (bind ?c (read))
  (assert (turno-actual (fila ?f) (columna ?c) (jugador ?jugador))))



(defrule movimiento-invalido
  (declare (salience 200))
  ?turno <- (turno-actual (fila ?f) (columna ?c) (jugador ?jugador))
  (not (movimiento-valido (fila ?f) (columna ?c) (jugador ?jugador)))
  (not (IA (color ?jugador)))
  =>
  (printout t "Movimiento inválido. Intente nuevamente." crlf)
  (retract ?turno))



