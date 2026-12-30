(ns sx.html
  "Перевод документа в HTML по правилам."
  (:require [clojure.string :as str]
            [sx.format :as fmt]))

(defn escape-text
  "Экранирует текст для HTML."
  [s]
  (-> (str s)
      (str/replace "&" "&amp;")
      (str/replace "<" "&lt;")
      (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;")))

(defn- attrs->str
  [m]
  (apply str (for [[k v] m]
               (str " " (name k) "=\"" (escape-text v) "\""))))

(defn- split-shorthand
  [t]
  (let [s (name t)]
    (if-let [[_ base suffix] (re-matches #"([^.#]+)((?:[.#][^.#]+)*)" s)]
      (let [parts (re-seq #"([.#])([^.#]+)" (or suffix ""))
            classes (mapv #(nth % 2) (filter #(= "." (second %)) parts))
            id (first (mapv #(nth % 2) (filter #(= "#" (second %)) parts)))]
        {:tag base :classes classes :id id})
      {:tag s :classes [] :id nil})))

(defn open-tag
  "Открывающий тег с атрибутами."
  [t attrs]
  (let [{:keys [tag classes id]} (split-shorthand t)
        attrs (cond-> (or attrs {})
                (seq classes)
                (update :class (fn [old]
                                 (str/join " " (concat classes
                                                       (when old [old])))))
                (and id (not (contains? (or attrs {}) :id)))
                (assoc :id id))]
    (str "<" tag (attrs->str attrs) ">")))

(defn close-tag
  "Закрывающий тег."
  [t]
  (str "</" (:tag (split-shorthand t)) ">"))

(defn ->html
  "Печатает hiccup-дерево в строку HTML."
  [h]
  (cond
    (nil? h) ""
    (string? h) (escape-text h)
    (keyword? h) (name h)
    (vector? h)
    (if (keyword? (first h))
      (let [[t & more] h
            [a kids] (if (map? (first more))
                      [(first more) (rest more)]
                      [nil more])]
        (str (open-tag t a)
             (apply str (map ->html kids))
             (close-tag t)))
      (apply str (map ->html h)))
    (sequential? h) (apply str (map ->html h))
    :else (escape-text (str h))))

(defn transform
  "Строит hiccup-дерево по правилам. Если правила для тега нет,
   тег отбрасывается, дети обрабатываются дальше."
  ([node rules]
   (transform node rules {:root node :parent nil :rules rules}))
  ([node rules ctx]
   (cond
     (string? node) node
     (and (sequential? node)
          (some fmt/element? node))
     (into [] (map #(transform % rules ctx)) node)
     (vector? node) node
     (fmt/element? node)
     (if-let [f (get rules (:tag node))]
       (f node (assoc ctx :rules rules))
       (into []
             (map #(transform % rules (assoc ctx :parent node :rules rules)))
             (:children node)))
     :else (str node))))
