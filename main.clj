(defn busca_tabela [tabela]
  (fn [campos]
    (fn [filtros]
      (println (str "SELECT " campos " FROM " tabela " WHERE " filtros)))))


(defn camposParaSelecionar [campos]
  (defn concatString [acc, v]
    (if (= acc "")
      (str acc v)
      (str acc ", " v)))
  (reduce concatString "" campos))


(defn join [sep coll]
  (reduce
   (fn [acc el]
     (if (empty? acc)
       (str el)
       (str acc sep el)))
   ""
   (map str coll)))


(defn e_s [lista]
  (defn igual_a_fn [a b] (str a " = " b))
  (defn maior_que_fn [a b] (str a " > " b))
  (defn menor_que_fn [a b] (str a " < " b))
  (defn diferente_de_fn [a b] (str a " <> " b))
  (defn em_fn [a b]
    (let [valores (join ", " b)]
      (str a " IN (" valores ")")))

  (def comparisonFuncions {:igual_a igual_a_fn
                           :maior_que maior_que_fn
                           :menor_que menor_que_fn
                           :diferente_de diferente_de_fn
                           :em em_fn})


  (defn main [acc, item]
    (if (string? item)
      (str acc " " item " ")
      (str acc
           (if (empty? acc) "" " AND ")
           (let [campoValue (get item :campo)]
             (reduce (fn [innerAcc [k v]]
                       (if (= k :campo)
                         innerAcc
                         (str innerAcc ((get comparisonFuncions k) campoValue v))))
                     ""
                     item)))))

  ;; Redução final
  (reduce main "" lista))

(defn ou_s [lista]
  (defn cria-clausula [campo valor]
    (str campo " = " valor))


  (defn main-reducer-do-or [acc item]
    (let [campo (get item :campo)
          valor (get item :valor)]
      (let [clausula (cria-clausula campo valor)]
        (if (empty? acc)
          clausula ;
          (str acc " OR " clausula)))))

  (let [clausulas-juntadas (reduce main-reducer-do-or "" lista)]
    (str "OR (" clausulas-juntadas ")")))

(((busca_tabela "customer") (camposParaSelecionar ["id", "fullName", "idade"])) (e_s [{:campo "nome" :igual_a "jose"}, {:campo "idade" :em [42 43]} (ou_s [{:campo "camiseta", :valor "verde"}, {:campo "camiseta", :valor "azul"}])]))