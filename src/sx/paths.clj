(ns sx.paths
  "Разбор пути и поиск узлов."
  (:require [clojure.string :as str]))

(def ^:private tag-re
  #"[A-Za-zА-Яа-яЁё_][A-Za-zА-Яа-яЁё0-9_.\-]*")

(defn- path-error
  [msg fragment]
  (throw (ex-info (str msg ": " (pr-str fragment))
                  {:fragment fragment})))

(defn- skip-ws
  [^String s i]
  (let [n (.length s)]
    (loop [i i]
      (if (and (< i n) (Character/isWhitespace (.charAt s i)))
        (recur (inc i)) i))))

(defn- parse-cond
  [content]
  (cond
    (re-matches #"@[A-Za-zА-Яа-яЁё_][A-Za-zА-Яа-яЁё0-9_\-]*\s*=\s*\"[^\"]*\"" content)
    (let [[_ nm val] (re-matches
                      #"@([A-Za-zА-Яа-яЁё_][A-Za-zА-Яа-яЁё0-9_\-]*)\s*=\s*\"([^\"]*)\""
                      content)]
      {:kind :attr-eq :name (keyword nm) :value val})

    (re-matches #"@[A-Za-zА-Яа-яЁё_][A-Za-zА-Яа-яЁё0-9_\-]*" content)
    {:kind :attr-has :name (keyword (subs content 1))}

    (= content "last()")
    {:kind :last}

    (re-matches #"[1-9][0-9]*" content)
    {:kind :pos :n (Long/parseLong content)}

    (re-matches tag-re content)
    {:kind :child-has :tag (keyword content)}

    :else
    (path-error "неподдерживаемое условие пути" (str "[" content "]"))))

(defn- parse-segment
  [^String s i]
  (let [n (.length s)
        tag-end (loop [j i]
                  (if (and (< j n)
                           (not (contains? #{\/ \[ \space \tab \newline \return}
                                           (.charAt s j))))
                    (recur (inc j)) j))
        tag-str (subs s i tag-end)]
    (when (zero? (count tag-str))
      (path-error "пустой сегмент пути"
                  (subs s i (min n (+ i 6)))))
    (when-not (re-matches tag-re tag-str)
      (path-error "некорректный тег в пути" tag-str))
    (loop [j (skip-ws s tag-end) conds []]
      (if (and (< j n) (= (.charAt s j) \[))
        (let [close (.indexOf s (int \]) (inc j))]
          (when (neg? close)
            (path-error "не закрыта квадратная скобка в пути"
                        (subs s j (min n (+ j 8)))))
          (let [content (str/trim (subs s (inc j) close))]
            (when (str/includes? content "[")
              (path-error "вложенные квадратные скобки не поддерживаются"
                          (str "[" content "]")))
            (recur (skip-ws s (inc close)) (conj conds (parse-cond content)))))
        [{:scope :child :tag (keyword tag-str) :conds conds} j]))))

(defn compile-path
  "Разбирает строку пути в шаги. Некорректный путь — исключение."
  [path]
  (when-not (string? path)
    (path-error "путь должен быть строкой" (pr-str path)))
  (when (zero? (count path))
    (path-error "пустой путь" path))
  (let [n (.length path)
        leading-desc? (and (>= n 2)
                             (= (.charAt path 0) \/)
                             (= (.charAt path 1) \/))
        absolute? (= (.charAt path 0) \/)
        start (cond leading-desc? 2
                    absolute? 1
                    :else 0)]
    (loop [i start steps [] descendant? leading-desc?]
      (let [i (skip-ws path i)]
        (when (>= i n)
          (path-error "пустой сегмент пути" path))
        (let [[step j] (parse-segment path i)
              step (assoc step :scope (if descendant? :descendant :child))
              j (skip-ws path j)]
          (if (>= j n)
            {:absolute? absolute? :steps (conj steps step)}
            (do
              (when-not (= (.charAt path j) \/)
                (path-error "ожидался разделитель / в пути"
                            (subs path j (min n (+ j 6)))))
              (let [next-i (inc j)
                    next-desc? (and (< next-i n) (= (.charAt path next-i) \/))]
                (when (and next-desc? (>= (inc next-i) n))
                  (path-error "пустой сегмент пути" path))
                (recur (if next-desc? (inc next-i) next-i)
                       (conj steps step)
                       next-desc?)))))))))

(defn- element-with-tag?
  [x tag]
  (and (map? x) (contains? x :tag) (= (:tag x) tag)))

(defn- descendant-nodes
  [node]
  (rest (tree-seq #(and (map? %) (contains? % :tag)) :children node)))

(defn- static-cond?
  [c]
  (not (contains? #{:pos :last} (:kind c))))

(defn- cond-ok?
  [node c]
  (case (:kind c)
    :attr-eq (= (get (:attrs node) (:name c)) (:value c))
    :attr-has (contains? (:attrs node) (:name c))
    :child-has (boolean (some #(element-with-tag? % (:tag c))
                              (:children node)))
    false))

(defn- apply-step
  [nodes step]
  (let [{:keys [scope tag conds]} step
        static (filter static-cond? conds)
        pos-conds (remove static-cond? conds)
        cand (into []
                   (comp
                    (mapcat
                     (fn [n]
                       (case scope
                         :self (if (= (:tag n) tag) [n] [])
                         :child (filter #(element-with-tag? % tag) (:children n))
                         :descendant (filter #(= (:tag %) tag) (descendant-nodes n)))))
                    (filter (fn [n] (every? #(cond-ok? n %) static))))
                   nodes)
        cand (reduce (fn [acc n]
                      (if (some #(identical? n %) acc) acc (conj acc n)))
                    [] cand)]
    (reduce (fn [acc c]
              (case (:kind c)
                :pos (if (<= (:n c) (count acc))
                       [(nth acc (dec (:n c)))]
                       [])
                :last (if (seq acc) [(peek acc)] [])))
            cand pos-conds)))

(defn select
  "Все узлы, подходящие под путь. Если совпадений нет — пустой вектор."
  [node path]
  (let [{:keys [absolute? steps]} (compile-path path)
        [f & more] steps
        first-step (if (and absolute? (= (:scope f) :child))
                     (assoc f :scope :self)
                     f)
        start (apply-step [node] first-step)]
    (reduce apply-step start more)))

(defn select1
  "Первый совпавший узел или nil."
  [node path]
  (first (select node path)))

(defn exists?
  "true, если есть хотя бы одно совпадение."
  [node path]
  (boolean (seq (select node path))))
