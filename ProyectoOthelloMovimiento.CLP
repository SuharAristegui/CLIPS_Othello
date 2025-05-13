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

;FUNCION cambiar-fichas-direcciones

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

(deffunction oponente (?jugador)
  (if (eq ?jugador b) then
    (return n)
  else
    (return b)
  )
)

(deffunction valor-posicion (?fila ?columna)
  (if (or (< ?fila 1) (> ?fila 8) (< ?columna 1) (> ?columna 8)) then
    (return 0)
  )

  (bind ?tabla (create$ 
    100000 -30 6 2 2 6 -30 1000000
    -30 -50 0 0 0 0 -50 -30
    6 0 0 0 0 0 0 6
    2 0 0 0 0 0 0 2
    2 0 0 0 0 0 0 2
    6 0 0 0 0 0 0 6
    -30 -50 0 0 0 0 -50 -30
    10000000 -30 6 2 2 6 -30 10000000
  ))

  (return (nth$ (+ ?columna(* (- ?fila 1) 8)) ?tabla))
)

(deffunction copiar-tablero ()
  (bind ?estado (create$))
  (do-for-all-facts ((?c casilla)) TRUE
    (bind ?estado (create$ ?estado (create$ ?c:fila ?c:columna ?c:color))))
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

(deffunction evaluar-tablero (?jugador)
  (bind ?total 0)

  (do-for-all-facts ((?c casilla)) TRUE
    (bind ?fila ?c:fila)
    (bind ?columna ?c:columna)
    (bind ?j ?c:color)

    (if (eq ?j ?jugador) then
      (bind ?total (+ ?total (valor-posicion ?fila ?columna)))
    )
    (if (and (neq ?j ?jugador) (neq ?j v)) then
      (bind ?total (- ?total (valor-posicion ?fila ?columna)))
    )
  )
  (return ?total)
)

(deffunction alpha-beta (?jugador ?profundidad ?alpha ?beta)
  (if (<= ?profundidad 0) then
    (return (evaluar-tablero ?jugador))
  )

  (bind ?mejor -10000)

  (bind ?hay-movimientos FALSE)
  
  (do-for-all-facts ((?m movimiento-valido)) TRUE
    (bind ?hay-movimientos TRUE)
    (bind ?fila ?m:fila)
    (bind ?columna ?m:columna)

    ; Guardamos el tablero actual
    (bind ?estado (copiar-tablero))

    ; Aplicamos el movimiento
    (assert (turno-actual (fila ?fila) (columna ?columna) (jugador ?jugador)))

    ; Evaluamos el hijo
    (bind ?valor (- 0 (alpha-beta (oponente ?jugador) (- ?profundidad 1) (- 0 ?beta) (- 0 ?alpha))))
    
    (do-for-all-facts  ((?mv turno-actual)) TRUE (retract ?mv))
    ; Restauramos tablero original
    (restaurar-tablero ?estado)

    (if (> ?valor ?mejor) then
      (bind ?mejor ?valor)
    )

    (if (> ?mejor ?alpha) then
      (bind ?alpha ?mejor)
    )

    (if (>= ?alpha ?beta) then
      (return ?alpha)
    )
  )
  
  ; Si no hay movimientos válidos, devuelve la evaluación del estado actual
  (if (eq ?hay-movimientos FALSE) then
    (return (evaluar-tablero ?jugador))
  )

  (return ?mejor)
)

(deffunction mejor-movimiento (?jugador ?profundidad)
  (bind ?mejor nil)
  (bind ?mejor-valor -10000)
  (bind ?hay-movimientos FALSE)

  (do-for-all-facts ((?m movimiento-valido)) TRUE
    (bind ?hay-movimientos TRUE)
    (bind ?fila ?m:fila)
    (bind ?columna ?m:columna)

    ; Guardamos el tablero actual
    (bind ?estado (copiar-tablero))

    ; Aplicamos movimiento
    (assert (turno-actual (fila ?fila) (columna ?columna) (jugador ?jugador)))

    ; Evalúa hijo
    (bind ?valor (- 0 (alpha-beta (oponente ?jugador) (- ?profundidad 1) -10000 10000)))

    (do-for-all-facts  ((?mv turno-actual)) TRUE (retract ?mv))
    ; Restauramos tablero original
    (restaurar-tablero ?estado)

    (if (> ?valor ?mejor-valor) then
      (bind ?mejor (create$ ?fila ?columna))
      (bind ?mejor-valor ?valor)
    )
  )
  
  ; Si no hay movimientos válidos, devuelve nil
  (if (eq ?hay-movimientos FALSE) then
    (return nil)
  )

  (return ?mejor)
)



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
  (declare (salience 90))
  (game-state (jugador-actual b))

  (casilla (fila ?f) (columna ?c) (color v))

  (not (movimiento-valido (fila ?f)(columna ?c)(jugador b)))

  (direccion (dir-fila ?df) (dir-col ?dc))

  (casilla (fila ?fila&:(= ?fila (+ ?f ?df))) (columna ?col&:(= ?col(+ ?c ?dc))) (color n))
  (test (es-valido-movimiento ?fila ?col ?df ?dc n))
  =>
  (assert (movimiento-valido (fila ?f) (columna ?c) (jugador b))))



  (defrule movimientos-validos-n
  (declare (salience 90))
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
    (declare (salience 60))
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
    (declare (salience 59))
    ?t<-(turno-saltado)
    (not (movimiento-valido))
    ?estado<-(game-state (num-negras ?neg)(num-blancas ?bla)(game-over no))
    =>
    (retract ?t)
    (modify ?estado (game-over si))
    (if (= ?neg ?bla) then
      (printout t "El juego se ha acabado, EMPATE." crlf)
    else (if (> ?neg ?bla) then
      (printout t "El juego se ha acabado, ganan las NEGRAS." crlf)
    else
      (printout t "El juego se ha acabado, ganan las BLANCAS." crlf)
    )
    (halt)
    )
  )

  (defrule hemos-saltado-turno
    (declare (salience 59))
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
  (declare (salience 80))
  ?estado <- (game-state(jugador-actual ?jugador)(num-negras ?negras)(num-blancas ?blancas)(game-over no))
  ?turno <-(turno-actual(fila ?f)(columna ?c)(jugador ?jugador))
  ?valido <- (movimiento-valido(fila ?f)(columna ?c)(jugador ?jugador))
  ?casilla <- (casilla(fila ?f)(columna ?c)(color v))
  =>
  (modify ?casilla (color ?jugador))
  
  (bind ?volteadas (cambiar-fichas-direcciones ?f ?c ?jugador))
  (if (not (integerp ?volteadas)) then
    (bind ?volteadas 0)  ; Forzar a 0 si no es un número
  )
  (if (eq ?jugador n) then
    (modify ?estado (jugador-actual (if (eq ?jugador n) then b else n))(num-negras (+ ?negras ?volteadas 1))(num-blancas (- ?blancas ?volteadas)))
  else
    (modify ?estado (jugador-actual (if (eq ?jugador n) then b else n))(num-blancas (+ ?blancas ?volteadas 1))(num-negras (- ?negras ?volteadas))))
  (do-for-all-facts  ((?mv movimiento-valido)) TRUE (retract ?mv))
  (retract ?turno)
  (mostrarTablero))



;INTERFAZ DE USUARIO(SOLICITUD DE MOVIMIENTOS)

(defrule Mov-IA
(declare (salience 50))
 ?gs <- (game-state (jugador-actual ?jugador))
 (not (turno-actual))
 ?ia <- (IA (color ?jugador)(profundidad ?p))
 =>
 ;Una vez sabemos que es el turno de la IA y que profundidad tiene, hay que llamarla.
 (bind ?mejor (mejor-movimiento ?jugador ?p))
 
 ; Comprobamos si hay movimientos disponibles
   (bind ?f (nth$ 1 ?mejor))
   (bind ?c (nth$ 2 ?mejor))
   (assert (turno-actual (fila ?f) (columna ?c) (jugador ?jugador)))
 
 )

(defrule solicitar-movimiento
  (declare (salience 50))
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
  (declare (salience 45))
  ?turno <- (turno-actual (fila ?f) (columna ?c) (jugador ?jugador))
  (not (movimiento-valido (fila ?f) (columna ?c) (jugador ?jugador)))
  (not (IA (color ?jugador)))
  =>
  (printout t "Movimiento inválido. Intente nuevamente." crlf)
  (retract ?turno))



