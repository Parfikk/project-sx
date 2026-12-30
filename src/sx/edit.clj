(ns sx.edit
  "Изменение документа по пути."
  (:require [sx.format :as fmt]
            [sx.paths :as paths]))

(defn- matched
  [node path]
  (vec (paths/select node path)))

(defn- copy-tree
  [node]
  (if (fmt/element? node)
    (assoc node :children (mapv copy-tree (:children node)))
    node))

(defn- by-identity
  [ms]
  (fn [n] (boolean (some #(identical? n %) ms))))

(defn- rebuild
  [node matched? f]
  (cond
    (matched? node) (f node)
    (fmt/element? node)
    (assoc node :children
           (mapv (fn [c] (if (fmt/element? c) (rebuild c matched? f) c))
                 (:children node)))
    :else node))

(defn update-where
  "Заменяет каждый найденный узел на new-node."
  [node path new-node]
  (let [ms (matched node path)]
    (if (empty? ms)
      node
      (rebuild node (by-identity ms) (fn [_] (copy-tree new-node))))))

(defn delete-where
  "Удаляет каждый найденный узел. Корень удалить нельзя."
  [node path]
  (let [ms (matched node path)]
    (when (some #(identical? node %) ms)
      (throw (ex-info "удаление корневого узла не поддерживается" {:path path})))
    (if (empty? ms)
      node
      (let [matched? (by-identity ms)
            walk (fn walk [n]
                   (cond
                     (matched? n) ::deleted
                     (fmt/element? n)
                     (assoc n :children
                            (into [] (comp (map walk)
                                           (remove #(= ::deleted %)))
                                  (:children n)))
                     :else n))]
        (walk node)))))

(defn insert-child
  "Вставляет child в конец детей каждого найденного узла."
  [node path child]
  (let [ms (matched node path)]
    (if (empty? ms)
      node
      (rebuild node (by-identity ms)
               (fn [n] (update n :children (fnil conj []) (copy-tree child)))))))

(defn set-attr
  "Ставит атрибут каждому найденному узлу."
  [node path attr value]
  (when-not (keyword? attr)
    (throw (ex-info "имя атрибута должно быть ключевым словом"
                    {:attr attr})))
  (when-not (string? value)
    (throw (ex-info "значение атрибута должно быть строкой"
                    {:value value})))
  (let [ms (matched node path)]
    (if (empty? ms)
      node
      (rebuild node (by-identity ms)
               (fn [n] (assoc-in n [:attrs attr] value))))))
