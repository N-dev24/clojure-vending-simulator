(ns maquina.core
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))

;SIMULADOR DE MAQUINA EXPENDEDORA

;FUNCIONES BASICAS

(def denoms [200 100 50 20 10 5 2 1])

;verifica la existencia y disponibilidad de un producto

(defn existe-producto? [maquina producto]
  (let [info (get-in maquina [:productos producto])]
    (and info
         (> (:cantidad info) 0))))

;determina si es posible dar cambio
(defn hay-cambio? [caja monto]
  (loop [resto monto denoms (sort > (keys caja))]
    (cond
      (zero? resto) true
      (empty? denoms) false
      :else (let [d    (first denoms)
                  disp (get caja d 0)
                  uso  (min (quot resto d) disp)]
              (recur (- resto (* d uso)) (rest denoms))))))

;funcion para generar el cambio
(defn generar-cambio [caja monto]
  (loop [resto monto
         denoms (sort > (keys caja))
         resultado []]
    (cond
      (zero? resto) resultado
      (empty? denoms) [] ; no se pudo dar cambio
      :else (let [d    (first denoms)
                  disp (get caja d 0)
                  uso  (min (quot resto d) disp)]
              (if (pos? uso)
                (recur (- resto (* d uso))
                       (rest denoms)
                       (into resultado (repeat uso d)))
                (recur resto (rest denoms) resultado))))))

;funcion para actualizar el inventario 

(defn actualizar-inventario [maquina producto]
  (update-in maquina [:productos producto :cantidad] dec))

;funcion para actualizar la caja de la maquina

(defn actualizar-caja [maquina pago cambio-entregado]
  (let [maquina1 (update-in maquina [:caja pago] (fnil inc 0))
        maquina2 (reduce (fn [m den] (update-in m [:caja den] dec))
                         maquina1
                         cambio-entregado)]
    maquina2))

;REGISTRO DE VENTAS 

(defn registrar-venta [maquina producto pago cambio-entregado]
  (let [info  (get-in maquina [:productos producto])
        entry {:producto producto
               :precio   (:precio info)
               :pago     pago
               :cambio   cambio-entregado
               :fecha    (str (java.time.LocalDateTime/now))}]
    (-> maquina
        (update :historial (fnil conj []) entry)
        (update :ventas (fnil identity {}))
        (update :ventas (fn [m] (update m producto (fnil inc 0))))
        (update :ganancias (fnil + 0) (:precio info)))))

;funcion para procesar una transaccion

(defn procesar-transaccion [maquina producto pago]
  (let [info (get-in maquina [:productos producto])]
    (cond
      (nil? info)
      {:ok false :msg "Producto no existe" :maquina maquina}

      (<= (:cantidad info) 0)
      {:ok false :msg "Producto agotado" :maquina maquina}

      (< pago (:precio info))
      {:ok false :msg "Pago insuficiente" :maquina maquina}

      :else
      (let [cambio (- pago (:precio info))]
        (if (hay-cambio? (:caja maquina) cambio)
          (let [cambio-entregado (generar-cambio (:caja maquina) cambio)
                maquina2 (-> maquina
                             (actualizar-inventario producto)
                             (actualizar-caja pago cambio-entregado)
                             ;; el conteo de ventas y ganancias lo hace registrar-venta
                             (registrar-venta producto pago cambio-entregado))]
            {:ok true
             :msg (str "Transaccion exitosa " (:id maquina)
                       ". cambio entregado: " cambio-entregado)
             :maquina maquina2})
          {:ok false :msg "No hay cambio disponible" :maquina maquina})))))


;funcion de ganancias

(defn ganancias [maquina]
  (:ganancias maquina))



; LECTURA DE ARCHIVOS (FORMATO EDN POR MAQUINA)


; cada archivo .edn de máquina debe tener algo como:
; {:id :m1
;  :productos {:papas {:precio 15 :cantidad 5 :reorden 1}
;              :refresco {:precio 20 :cantidad 3 :reorden 1}}
;  :caja {10 10, 5 10, 1 20}
;  :transacciones [[:papas 20] [:refresco 20] ...]}

(defn normalizar-maquina [m]
  (-> m
      (update :productos (fnil identity {}))
      (update :caja (fnil identity {}))
      (update :ventas (fnil identity {}))
      (update :historial (fnil identity []))
      (update :ganancias (fnil identity 0))))

(defn cargar-maquina-edn [ruta]
  (-> ruta slurp edn/read-string normalizar-maquina))

(defn cargar-multiples-maquinas [archivo-unico]
  (edn/read-string (slurp archivo-unico)))



; MÓDULO: PROCESAR TRANSACCIONES (UNA MÁQUINA)


(defn procesar-maquina [maquina]
  (reduce (fn [maq [producto pago]]
            (:maquina (procesar-transaccion maq producto pago)))
          maquina
          (:transacciones maquina)))



; MÓDULO: PARALELIZACIÓN (MÚLTIPLES MÁQUINAS)


(defn procesar-todas-paralelo [maquinas]
  (doall (pmap procesar-maquina maquinas)))



; REPORTES


;ganancias totales globales 

(defn ganancia-total [maquinas]
  (reduce + (map ganancias maquinas)))

;top 10% de maquinas con mas ganancias 

(defn top-10-porciento [maquinas]
  (let [ordenadas (sort-by ganancias > maquinas)
        n         (max 1 (int (* 0.10 (count maquinas))))]
    (map (fn [m] {:id (:id m) :ganancia (ganancias m)})
         (take n ordenadas))))

;maquinas que requieren resurtido de productos

(defn requiere-resurtido-producto? [maquina]
  (some (fn [[_ info]] (<= (:cantidad info) (:reorden info)))
        (:productos maquina)))

(defn maquinas-reorden-productos [maquinas]
  (map :id (filter requiere-resurtido-producto? maquinas)))

;maquinas que requieren resurtido de efectivo (monedas/billetes)

(defn requiere-resurtido-cambio? [maquina]
  (some (fn [[_ cant]] (< cant 3))
        (:caja maquina)))

(defn maquinas-reorden-cambio [maquinas]
  (map :id (filter requiere-resurtido-cambio? maquinas)))

;maquinas que requieren retiro de monedas/billetes

(defn requiere-retiro? [maquina]
  (some (fn [[_ cant]] (> cant 40))
        (:caja maquina)))

(defn maquinas-retiro [maquinas]
  (map :id (filter requiere-retiro? maquinas)))

;generar el reporte completo como un mapa 

(defn generar-reporte [maquinas]
  {:ganancia-total   (ganancia-total maquinas)
   :top-10           (top-10-porciento maquinas)
   :reorden-productos (maquinas-reorden-productos maquinas)
   :reorden-cambio    (maquinas-reorden-cambio maquinas)
   :retiro-cambio     (maquinas-retiro maquinas)})


; INTERFAZ INTERACTIVA PARA UNA SOLA MÁQUINA


;funcion para cargar maquina interactiva (mismo formato EDN)

(defn cargar-maquina-interactiva [ruta]
  (cargar-maquina-edn ruta))

;funcion que muestra los productos disponibles

(defn mostrar-productos [maquina]
  (println "Productos disponibles:")
  (doseq [[nombre info] (:productos maquina)]
    (println (str nombre ": Precio " (:precio info)
                  ", Cantidad " (:cantidad info)))))

;pedir un producto

(defn pedir-producto []
  (print "producto: ")
  (flush)
  (keyword (str/trim (read-line))))

;pedir pago

(defn pedir-pago []
  (print "pago: ")
  (flush)
  (Integer/parseInt (read-line)))

;ejecutar una transaccion

(defn ejecutar-transaccion [maquina]
  (mostrar-productos maquina)
  (let [prod     (pedir-producto)
        pago     (pedir-pago)
        resultado (procesar-transaccion maquina prod pago)]
    (println (:msg resultado))
    (:maquina resultado)))

;menu principal 

(defn loop-maquina [maquina]
  (println "\n --- MAQUINA ENCENDIDA ---")
  (loop [estado maquina]
    (println "\n1) comprar")
    (println "2) ver ganancias")
    (println "3) salir")
    (print "opcion: ")
    (flush)
    (let [opcion (read-line)]
      (cond
        (= opcion "1") (recur (ejecutar-transaccion estado))
        (= opcion "2") (do (println "Ganancias:" (ganancias estado))
                           (recur estado))
        (= opcion "3") estado
        :else (do (println "Opcion invalida")
                  (recur estado))))))

;iniciar sistema para una sola máquina

(defn iniciar [ruta]
  (let [maquina (cargar-maquina-interactiva ruta)]
    (loop-maquina maquina)))



; MAIN: PROCESAR MUCHAS MÁQUINAS EN PARALELO


; lista-file: archivo de texto con una ruta de máquina .edn por línea

(defn -main [& args]
  (let [lista-file (first args)]
    (when (nil? lista-file)
      (println "Uso: clj -M -m maquina.core <lista-de-archivos.txt>"))
    (when lista-file
      (let [maquinas (doall (cargar-multiples-maquinas lista-file))
            finales  (procesar-todas-paralelo maquinas)
            reporte  (generar-reporte finales)]
        (println "\n--- RESULTADOS FINALES ---")
        (println "Ganancia total:" (:ganancia-total reporte))
        (println "Top 10% máquinas con más ganancia:")
        (println (:top-10 reporte))
        (println "\nMáquinas que requieren resurtido de productos:")
        (println (:reorden-productos reporte))
        (println "\nMáquinas que requieren resurtido de cambio:")
        (println (:reorden-cambio reporte))
        (println "\nMáquinas que requieren retiro de dinero:")
        (println (:retiro-cambio reporte))
        (spit "reporte-final.edn" (pr-str reporte))
        (println "\nSimulación completa.")))))
