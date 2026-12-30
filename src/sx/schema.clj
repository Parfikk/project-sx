(ns sx.schema
  "Проверка документа по схеме."
  (:require [sx.format :as fmt]))

(def unexpected-message
  "недопустимый элемент")

(defn format-error
  [path msg]
  (str path ": " msg))

(defn segment
  [tag idx total]
  (str (name tag)
       (when (and total (> total 1)) (str "[" idx "]"))))

(defn root-mismatch-body
  [expected]
  (str unexpected-message ", ожидался " (name expected)))

(defn root-mismatch-message
  [actual expected]
  (str "/" (name actual) ": " (root-mismatch-body expected)))

(defn- element-word
  [n]
  (let [m (mod (Math/abs (long n)) 100)
        d (mod m 10)]
    (cond
      (and (>= m 11) (<= m 14)) "элементов"
      (= d 1) "элемент"
      (contains? #{2 3 4} d) "элемента"
      :else "элементов")))

(defn- check-type
  [type-spec v]
  (when (:type type-spec)
    (case (:type type-spec)
    :string (when-not (string? v)
              (str "должен быть строкой, получено " (pr-str v)))
    :integer (when-not (and (string? v) (re-matches #"[+-]?\d+" v))
               (str "должен быть целым, получено " (pr-str v)))
    :enum (when-not (some #(= % v) (:values type-spec))
            (str "должен быть одним из "
                 (pr-str (vec (:values type-spec)))
                 ", получено " (pr-str v)))
    (throw (ex-info (str "неизвестный тип в схеме: "
                         (pr-str (:type type-spec)))
                    {:type (:type type-spec)})))))

(defn attr-messages
  [spec-attrs node-attrs]
  (concat
   (for [[k _] node-attrs
         :when (not (contains? spec-attrs k))]
     (str "непредусмотренный атрибут " (pr-str k)))
   (for [[k s] spec-attrs
         :when (and (:required s) (not (contains? node-attrs k)))]
     (str "нет обязательного атрибута " (pr-str k)))
   (for [[k s] spec-attrs
         :when (contains? node-attrs k)
         :let [msg (check-type s (get node-attrs k))]
         :when msg]
     (str "атрибут " (pr-str k) " " msg))))

(defn count-messages
  [counts spec-children]
  (for [[t cs] spec-children
        :let [c (get counts t 0)
              mn (or (:min cs) 0)
              mx (:max cs)]
        :when (or (< c mn) (and mx (> c mx)))]
    (if (< c mn)
      {:tag t :idx (inc c) :total (inc c)
       :msg (str "нужно минимум " mn " " (element-word mn)
                 ", найдено " c)}
      {:tag t :idx 1 :total c
       :msg (str "не больше " mx " " (element-word mx)
                 ", найдено " c)})))

(defn text-message
  [text spec]
  (when-let [ts (:text spec)]
    (when-let [msg (check-type ts text)]
      (str "текст " msg))))

(defn- node-counts
  [node]
  (frequencies (keep #(when (fmt/element? %) (:tag %))
                     (:children node))))

(defn- own-errors
  [node spec path count-errs]
  (concat
   (map #(format-error path %)
        (attr-messages (:attrs spec) (:attrs node)))
   count-errs
   (if-let [msg (text-message (fmt/text-content node) spec)]
     [(format-error path msg)]
     [])))

(defn- validate-node
  [node spec path]
  (let [counts (node-counts node)
        child-specs (:children spec)
        {:keys [seen errs]}
        (reduce
         (fn [acc x]
           (if-not (fmt/element? x)
             acc
             (let [t (:tag x)
                   idx (inc (get (:seen acc) t 0))
                   total (get counts t 1)
                   cpath (str path "/" (segment t idx total))
                   cs (get child-specs t)]
               (-> acc
                   (update :seen update t (fnil inc 0))
                   (update :errs into
                           (if cs
                             (validate-node x cs cpath)
                             [(format-error cpath unexpected-message)]))))))
         {:seen {} :errs []}
         (:children node))
        count-errs (map (fn [{:keys [tag idx total msg]}]
                          (format-error (str path "/" (segment tag idx total))
                                        msg))
                        (count-messages counts child-specs))]
    (into (vec errs) (own-errors node spec path count-errs))))

(defn validate
  "Проверяет документ по схеме. Возвращает :ok или вектор ошибок."
  [doc schema]
  (when-not (fmt/element? doc)
    (throw (ex-info "документ должен быть узлом-элементом" {:doc doc})))
  (when-not (and (map? schema) (keyword? (:tag schema)))
    (throw (ex-info "схема должна быть map с :tag у корневой спецификации"
                    {:schema schema})))
  (if (not= (:tag doc) (:tag schema))
    [(root-mismatch-message (:tag doc) (:tag schema))]
    (let [errs (validate-node doc schema (str "/" (name (:tag doc))))]
      (if (seq errs) (vec errs) :ok))))
