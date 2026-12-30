(ns sx.stream
  "Потоковый разбор документа: события, проверка и HTML без дерева."
  (:require [clojure.edn :as edn]
            [sx.format :as fmt]
            [sx.html :as html]
            [sx.schema :as schema]))

(defn- ch [^CharSequence cs i] (.charAt cs i))
(defn- clen [^CharSequence cs] (.length cs))
(defn- slice [^CharSequence cs i j] (str (.subSequence cs i j)))

(defn- line-number
  [^CharSequence cs i]
  (loop [k 0 line 1]
    (if (>= k i)
      line
      (if (= \newline (ch cs k))
        (recur (inc k) (inc line))
        (recur (inc k) line)))))

(defn- syntax-error [cs i msg]
  (throw (ex-info (str "строка " (line-number cs i) ": " msg)
                  {:line (line-number cs i)})))

(defn- skip-ws
  [^CharSequence cs i]
  (let [n (clen cs)]
    (loop [i i]
      (if (< i n)
        (let [c (ch cs i)]
          (cond
            (or (Character/isWhitespace c) (= c \,)) (recur (inc i))
            (= c \;)
            (recur (loop [j (inc i)]
                     (if (or (>= j n) (= (ch cs j) \newline))
                       j
                       (recur (inc j)))))
            :else i))
        i))))

(defn- unescape
  [^String s]
  (let [n (.length s)
        sb (StringBuilder.)]
    (loop [i 0]
      (if (>= i n)
        (str sb)
        (let [c (.charAt s i)]
          (if (not= c \\)
            (do (.append sb c) (recur (inc i)))
            (let [c2 (if (< (inc i) n) (.charAt s (inc i)) nil)]
              (cond
                (nil? c2) (do (.append sb c) (recur (inc i)))
                (= c2 \") (do (.append sb \") (recur (+ i 2)))
                (= c2 \\) (do (.append sb \\) (recur (+ i 2)))
                (= c2 \n) (do (.append sb \newline) (recur (+ i 2)))
                (= c2 \t) (do (.append sb \tab) (recur (+ i 2)))
                (= c2 \r) (do (.append sb \return) (recur (+ i 2)))
                (and (= c2 \u)
                     (re-matches #"[0-9a-fA-F]{4}" (subs s (min n (+ i 2)) (min n (+ i 6)))))
                (do (.append sb (char (Integer/parseInt
                                       (subs s (+ i 2) (min n (+ i 6))) 16)))
                    (recur (+ i 6)))
                :else (do (.append sb c2) (recur (+ i 2)))))))))))

(defn- read-atom
  [^CharSequence cs i]
  (let [n (clen cs)]
    (if (= (ch cs i) \")
      (loop [j (inc i)]
        (cond
          (>= j n) (syntax-error cs i "незакрытая строка")
          (= (ch cs j) \\) (recur (min (+ j 2) n))
          (= (ch cs j) \") [(unescape (slice cs (inc i) j)) (inc j)]
          :else (recur (inc j))))
      (loop [j i]
        (if (and (< j n)
                 (not (Character/isWhitespace (ch cs j)))
                 (not (contains? #{\, \; \( \) \{ \} \[ \]} (ch cs j))))
          (recur (inc j))
          [(slice cs i j) j])))))

(defn- read-attrs
  [^CharSequence cs i]
  (let [n (clen cs)]
    (loop [j i depth 0 in-str? false esc? false]
      (cond
        (>= j n) (syntax-error cs i "не закрыта скобка атрибутов {")
        esc? (recur (inc j) depth in-str? false)
        (= (ch cs j) \\) (recur (inc j) depth in-str? true)
        (= (ch cs j) \") (recur (inc j) depth (not in-str?) false)
        in-str? (recur (inc j) depth in-str? false)
        (= (ch cs j) \;)
        (recur (loop [k (inc j)]
                 (if (or (>= k n) (= (ch cs k) \newline))
                   k (recur (inc k))))
               depth false false)
        (= (ch cs j) \{) (recur (inc j) (inc depth) false false)
        (= (ch cs j) \})
        (if (= depth 1)
          [(try
             (edn/read-string (slice cs i (inc j)))
             (catch Exception _
               (syntax-error cs i "некорректная запись атрибутов")))
           (inc j)]
          (recur (inc j) (dec depth) false false))
        :else (recur (inc j) depth in-str? false)))))

(declare step)

(defn- start-event [cs i tag-stack root-closed?]
  (let [[tg i2] (read-atom cs (skip-ws cs (inc i)))
        j (skip-ws cs i2)
        [at j2] (if (and (< j (clen cs)) (= (ch cs j) \{))
                  (read-attrs cs j)
                  [{} j])
        tag (try
              (let [v (edn/read-string tg)]
                (if (and (keyword? v) (nil? (namespace v)))
                  v
                  (syntax-error cs (inc i) "тег должен быть ключевым словом")))
              (catch Exception _
                (syntax-error cs (inc i) "тег должен быть ключевым словом")))]
    (cons [:start tag at]
          (step cs j2 (conj tag-stack tag) false))))

(defn- end-event [cs i tag-stack _root-closed?]
  (when (empty? tag-stack)
    (syntax-error cs i "лишняя закрывающая скобка"))
  (let [stack' (pop tag-stack)]
    (cons [:end (peek tag-stack)]
          (step cs (inc i) stack' (empty? stack')))))

(defn- text-event [cs i tag-stack root-closed?]
  (when (empty? tag-stack)
    (syntax-error cs i "текст вне элемента"))
  (let [[v i2] (read-atom cs i)]
    (when (zero? (count v))
      (syntax-error cs i (str "неожиданный символ " (ch cs i))))
    (cons [:text v]
          (step cs i2 tag-stack root-closed?))))

(defn- step
  [cs i tag-stack root-closed?]
  (lazy-seq
   (let [i (skip-ws cs i)]
     (when (< i (clen cs))
       (let [c (ch cs i)]
         (cond
           root-closed?
           (syntax-error cs i (if (= c \))
                                "лишняя закрывающая скобка"
                                "лишний текст после документа"))

           (= c \() (start-event cs i tag-stack root-closed?)
           (= c \)) (end-event cs i tag-stack root-closed?)
           :else (text-event cs i tag-stack root-closed?)))))))

(defn events
  "Ленивая последовательность событий из текста документа."
  [input]
  (cond
    (string? input) (step input 0 [] false)
    (instance? java.io.Reader input) (step (slurp input) 0 [] false)
    (instance? CharSequence input) (step input 0 [] false)
    :else (throw (ex-info "events: нужна строка или java.io.Reader"
                          {:input input}))))

(defn parse-with
  "Вызывает обработчик на каждое событие и возвращает итоговое состояние."
  [input f init]
  (reduce f init (events input)))

(defn- render-segs
  [segs]
  (apply str (map #(str "/" (schema/segment (:tag %) (:idx %) (:total %)))
                  segs)))

(defn- finalize-deepest
  [segs counts]
  (let [v (vec segs)
        i (loop [i (dec (count v))]
            (cond
              (neg? i) nil
              (nil? (:total (v i))) i
              :else (recur (dec i))))]
    (if i
      (assoc v i (assoc (v i) :total (get counts (:tag (v i)) 1)))
      v)))

(defn- close-errors
  [frame]
  (if-not (:validate? frame)
    []
    (let [counts (:counts frame)
          from-kids
          (mapcat (fn [item]
                    (if (:marker item)
                      [{:segs (conj (vec (:segs frame))
                                    {:tag (:tag item)
                                     :idx (:idx item)
                                     :total (get counts (:tag item) 1)})
                        :msg schema/unexpected-message}]
                      (map #(update % :segs finalize-deepest counts)
                           (:errs item))))
                  (:kids frame))
          base (:segs frame)
          own
          (concat
           (map (fn [m] {:segs base :msg m})
                (schema/attr-messages (:attrs (:spec frame))
                                      (:attrs frame)))
           (map (fn [{:keys [tag idx total msg]}]
                  {:segs (conj (vec base) {:tag tag :idx idx :total total})
                   :msg msg})
                (schema/count-messages counts (:children (:spec frame))))
           (if-let [msg (schema/text-message (apply str (:text-acc frame))
                                             (:spec frame))]
             [{:segs base :msg msg}]
             []))]
      (vec (concat from-kids own)))))

(defn- render-error
  [{:keys [segs msg]}]
  (schema/format-error (render-segs segs) msg))

(defn- v-init [schema]
  {:stack [] :root-bad nil :schema schema})

(defn- v-start [st tag attrs]
  (let [stack (:stack st)]
    (if (empty? stack)
      (let [schema (:schema st)
            ok? (= (:tag schema) tag)
            seg {:tag tag :total 1}
            frame {:tag tag :seg seg :segs [seg]
                   :spec (when ok? schema)
                   :validate? ok?
                   :counts {} :kids []
                   :attrs attrs :text-acc []}]
        (-> st
            (assoc :root-bad
                   (when-not ok?
                     {:segs [seg]
                      :msg (schema/root-mismatch-body (:tag schema))}))
            (update :stack conj frame)))
      (let [parent (peek stack)
            pspec (:spec parent)
            cs (when (:validate? parent)
                 (get-in pspec [:children tag]))
            validate? (and (:validate? parent) (some? cs))
            idx (inc (get (:counts parent) tag 0))
            seg {:tag tag :idx idx :total nil}
            frame {:tag tag :seg seg
                   :segs (conj (mapv :seg stack) seg)
                   :spec (when validate? cs)
                   :validate? validate?
                   :counts {} :kids []
                   :attrs attrs :text-acc []}]
        (-> st
            (update-in [:stack (dec (count stack)) :counts]
                       update tag (fnil inc 0))
            (cond-> (and (:validate? parent) (nil? cs))
              (update-in [:stack (dec (count stack)) :kids]
                         conj {:marker true :tag tag :idx idx}))
            (update :stack conj frame))))))

(defn- v-text [st v]
  (update st :stack
          (fn [stack]
            (mapv (fn [f]
                    (if (:text (:spec f))
                      (update f :text-acc (fnil conj []) v)
                      f))
                  stack))))

(defn- v-end [st tag]
  (let [stack (:stack st)]
    (when (empty? stack)
      (throw (ex-info (str "закрыт лишний элемент " (pr-str tag)) {})))
    (let [frame (peek stack)
          parent-stack (pop stack)]
      (if (empty? parent-stack)
        (assoc st :stack [] :result
               (if (:root-bad st)
                 [(:root-bad st)]
                 (mapv render-error (close-errors frame))))
        (-> st
            (assoc :stack parent-stack)
            (update-in [:stack (dec (count parent-stack)) :kids]
                       conj {:errs (close-errors frame)}))))))

(defn- v-step [st [ev a b]]
  (case ev
    :start (v-start st a b)
    :text (v-text st a)
    :end (v-end st a)))

(defn- finish-v [st]
  (when (seq (:stack st))
    (throw (ex-info (str "не закрыт элемент "
                         (pr-str (:tag (peek (:stack st)))))
                    {:tag (:tag (peek (:stack st)))})))
  (if-let [r (:result st)]
    (if (seq r) r :ok)
    (throw (ex-info "пустой документ" {}))))

(defn- check-schema [schema]
  (when-not (and (map? schema) (keyword? (:tag schema)))
    (throw (ex-info "схема должна быть map с :tag у корневой спецификации"
                    {:schema schema}))))

(defn validate-stream
  "Проверяет документ по схеме, не строя дерево."
  [input schema]
  (check-schema schema)
  (finish-v (parse-with input v-step (v-init schema))))

(defn- t-init [rules]
  {:out [] :cap [] :rules rules :depth 0 :open []})

(defn- partial-node [frame]
  (fmt/make-element (:tag frame) (:attrs frame) (:children frame)))

(defn- t-start [st tag attrs]
  (let [has (contains? (:rules st) tag)
        idx (count (:open st))
        st (-> st
               (update :depth inc)
               (update :open conj {:tag tag :attrs attrs :idx idx}))]
    (if (or has (seq (:cap st)))
      (update st :cap conj {:tag tag :attrs attrs
                            :children [] :rule? has :idx idx})
      st)))

(defn- t-text [st v]
  (if (seq (:cap st))
    (update-in st [:cap (dec (count (:cap st))) :children] conj v)
    (update st :out conj (html/escape-text v))))

(defn- t-end [st tag]
  (let [open (:open st)
        cap (:cap st)
        st (-> st
               (update :depth (fnil dec 0))
               (update :open (fn [o] (if (seq o) (pop o) o))))]
    (if (empty? cap)
      st
      (let [frame (peek cap)
            cap' (pop cap)
            node (partial-node frame)
            find-cap (fn [idx]
                       (some #(when (= (:idx %) idx) %)
                             (cons frame cap')))
            parent-info (when (> (count open) 1) (peek (pop open)))
            root-info (first open)
            ctx {:parent (when parent-info
                           (if-let [pf (find-cap (:idx parent-info))]
                             (partial-node pf)
                             (fmt/make-element (:tag parent-info)
                                           (:attrs parent-info) [])))
                 :root (if-let [rf (and root-info
                                        (find-cap (:idx root-info)))]
                         (partial-node rf)
                         (fmt/make-element (:tag root-info)
                                       (:attrs root-info) []))
                 :rules (:rules st)}]
        (cond
          (:rule? frame)
          (let [result ((get (:rules st) tag) node ctx)]
            (if (seq cap')
              (update-in (assoc st :cap cap')
                         [:cap (dec (count cap')) :children]
                         conj result)
              (update (assoc st :cap cap') :out conj
                      (if (string? result)
                        (html/escape-text result)
                        result))))

          (seq cap')
          (update-in (assoc st :cap cap')
                     [:cap (dec (count cap')) :children]
                     conj node)

          :else
          (update (assoc st :cap []) :out conj node))))))

(defn- t-step [st [ev a b]]
  (case ev
    :start (t-start st a b)
    :text (t-text st a)
    :end (t-end st a)))

(defn- finish-t [st]
  (when (seq (:cap st))
    (throw (ex-info (str "не закрыт элемент "
                         (pr-str (:tag (peek (:cap st)))))
                    {:tag (:tag (peek (:cap st)))})))
  (when (pos? (:depth st 0))
    (throw (ex-info (str "не закрыт элемент "
                         (pr-str (:tag (peek (:open st)))))
                    {:tag (:tag (peek (:open st)))})))
  (apply str (map #(if (string? %) % (html/->html %)) (:out st))))

(defn transform-stream
  "Собирает HTML по событиям, не строя дерево."
  [input rules]
  (finish-t (parse-with input t-step (t-init rules))))

(defn process-stream
  "За один проход возвращает {:validation ..., :html ...}."
  [input schema rules]
  (check-schema schema)
  (let [st (parse-with input
                       (fn [st e]
                         (-> st
                             (update :v v-step e)
                             (update :t t-step e)))
                       {:v (v-init schema) :t (t-init rules)})]
    {:validation (finish-v (:v st))
     :html (finish-t (:t st))}))
