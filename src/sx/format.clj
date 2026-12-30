(ns sx.format
  "Чтение и печать документа, доступ к узлам дерева."
  (:require [clojure.edn :as edn]))

(defn make-element
  "Создаёт узел. Атрибуты и дети необязательны."
  ([tag] (make-element tag {} []))
  ([tag attrs] (make-element tag attrs []))
  ([tag attrs children]
   {:tag tag :attrs attrs :children (vec children)}))

(defn tag
  "Тег узла."
  [node] (:tag node))

(defn attrs
  "Атрибуты узла."
  [node] (:attrs node))

(defn children
  "Дети узла: строки и вложенные узлы."
  [node] (:children node))

(defn element?
  "true, если значение — узел, а не текст."
  [x]
  (and (map? x) (contains? x :tag)))

(defn text-content
  "Весь текст узла, включая вложенные элементы."
  [node]
  (letfn [(walk [x]
            (cond
              (string? x) x
              (vector? x) (apply str (map walk (rest x)))
              (map? x) (apply str (map walk (:children x)))
              (nil? x) ""
              :else (str x)))]
    (walk node)))

(defn- syntax-error
  [msg line]
  (throw (ex-info (str "строка " line ": " msg) {:line line})))

(defn- scan
  [^String s]
  (let [n (.length s)]
    (loop [i 0 line 1 stack [] in-str? false esc? false]
      (if (>= i n)
        {:stack stack :line line :in-str? in-str?}
        (let [c (.charAt s i)]
          (cond
            in-str?
            (cond
              esc? (recur (inc i) line stack in-str? false)
              (= c \\) (recur (inc i) line stack in-str? true)
              (= c \newline) (recur (inc i) (inc line) stack in-str? false)
              (= c \") (recur (inc i) line stack false false)
              :else (recur (inc i) line stack in-str? false))

            (= c \;)
            (let [nl (.indexOf s (int \newline) i)]
              (if (neg? nl)
                (recur n line stack false false)
                (recur (inc nl) (inc line) stack false false)))

            (= c \\)
            (let [j (inc i)
                  j (if (and (< j n) (Character/isLetter (.charAt s j)))
                      (loop [j j]
                        (if (and (< j n) (Character/isLetter (.charAt s j)))
                          (recur (inc j)) j))
                      (min (inc j) n))]
              (recur j line stack false false))

            (contains? #{\( \[ \{} c)
            (recur (inc i) line (conj stack [c line]) false false)

            (contains? #{\) \] \}} c)
            (let [open (peek stack)
                  want (case c \) \( \] \[ \} \{)]
              (cond
                (nil? open)
                (syntax-error (str "лишняя закрывающая скобка " c) line)
                (not= (first open) want)
                (syntax-error (str "несовпадающая скобка " c
                                   ", открывалась " (first open)
                                   " в строке " (second open))
                              line)
                :else (recur (inc i) line (pop stack) false false)))

            (= c \newline) (recur (inc i) (inc line) stack false false)
            :else (recur (inc i) line stack false false)))))))

(defn- check-syntax
  [^String s]
  (let [{:keys [stack line in-str?]} (scan s)]
    (when in-str?
      (syntax-error "незакрытая строка" line))
    (when (seq stack)
      (let [[open open-line] (peek stack)]
        (syntax-error (str "не закрыта скобка " open
                           ", открывалась в строке " open-line)
                      line)))))

(defn- line-in-message
  [msg]
  (when-let [m (re-find #"line (\d+)" (str msg))]
    (Long/parseLong (nth m 1))))

(defn- skip-char-literal
  [^String s i]
  (let [n (.length s)
        j (inc i)]
    (if (and (< j n) (Character/isLetter (.charAt s j)))
      (loop [k j]
        (if (and (< k n) (Character/isLetter (.charAt s k)))
          (recur (inc k)) k))
      (min (inc j) n))))

(defn- skip-ws-comments
  [^String s i]
  (let [n (.length s)]
    (loop [i i]
      (if (< i n)
        (let [c (.charAt s i)]
          (cond
            (or (Character/isWhitespace c) (= c \,)) (recur (inc i))
            (= c \;)
            (recur (let [nl (.indexOf s (int \newline) i)]
                     (if (neg? nl) n nl)))
            :else i))
        i))))

(defn- first-form-end
  [^String s]
  (let [n (.length s)
        start (skip-ws-comments s 0)]
    (if (>= start n)
      n
      (let [c (.charAt s start)]
        (cond
          (contains? #{\( \[ \{ } c)
          (loop [i start depth 0 in-str? false esc? false]
            (cond
              (>= i n) n
              in-str?
              (cond
                esc? (recur (inc i) depth true false)
                (= (.charAt s i) \\) (recur (inc i) depth true true)
                (= (.charAt s i) \") (recur (inc i) depth false false)
                :else (recur (inc i) depth true false))
              (= (.charAt s i) \;) (recur (skip-ws-comments s i) depth false false)
              (= (.charAt s i) \\) (recur (skip-char-literal s i) depth false false)
              (contains? #{\( \[ \{ } (.charAt s i))
              (recur (inc i) (inc depth) false false)
              (contains? #{\) \] \}} (.charAt s i))
              (if (= depth 1)
                (inc i)
                (recur (inc i) (dec depth) false false))
              :else (recur (inc i) depth false false)))

          (= c \")
          (loop [i (inc start)]
            (cond
              (>= i n) n
              (= (.charAt s i) \\) (recur (+ i 2))
              (= (.charAt s i) \") (inc i)
              :else (recur (inc i))))

          (= c \\) (skip-char-literal s start)

          :else
          (loop [i start]
            (if (or (>= i n)
                    (Character/isWhitespace (.charAt s i))
                    (contains? #{\, \; \( \) \[ \] \{ \} \"} (.charAt s i)))
              i
              (recur (inc i)))))))))

(defn- line-at
  [^String s i]
  (let [n (min i (.length s))]
    (loop [k 0 line 1]
      (if (>= k n)
        line
        (recur (inc k) (if (= (.charAt s k) \newline) (inc line) line))))))

(defn- read-one
  [^String s]
  (check-syntax s)
  (let [rdr (java.io.PushbackReader. (java.io.StringReader. s))
        v (try
            (edn/read {:eof ::eof} rdr)
            (catch Exception e
              (let [line (or (line-in-message (.getMessage e)) 1)]
                (throw (ex-info (str "строка " line ": ошибка чтения: "
                                     (.getMessage e))
                                {:line line}))))) ]
    (when (= v ::eof)
      (throw (ex-info "строка 1: пустой документ" {:line 1})))
    (let [extra-line (fn []
                       (line-at s (skip-ws-comments s (first-form-end s))))
          more (try
                 (edn/read {:eof ::eof} rdr)
                 (catch Exception e
                   (let [line (extra-line)]
                     (throw (ex-info (str "строка " line
                                          ": лишний текст после документа")
                                     {:line line}))))) ]
      (when-not (= more ::eof)
        (let [line (extra-line)]
          (throw (ex-info (str "строка " line
                               ": лишний текст после документа")
                          {:line line})))))
    v))

(defn- fmt-error
  [path msg]
  (throw (ex-info (str (when (seq path) (str path ": ")) msg)
                  {:path path})))

(declare convert-node convert-children)

(defn- segment
  [tag-name idx total]
  (str tag-name (when (> total 1) (str "[" idx "]"))))

(defn- valid-tag?
  [x]
  (and (keyword? x) (nil? (namespace x))))

(defn- convert-node
  [expr own-path]
  (let [more (rest expr)
        [attrs child-exprs] (if (map? (first more))
                              [(first more) (rest more)]
                              [{} more])]
    (doseq [[k v] attrs]
      (when-not (keyword? k)
        (fmt-error own-path (str "ключ атрибута должен быть ключевым словом, получено "
                                 (pr-str k))))
      (when-not (string? v)
        (fmt-error own-path (str "значение атрибута " (pr-str k)
                                 " должно быть строкой, получено " (pr-str v)))))
    (make-element (first expr) attrs (convert-children child-exprs own-path))))

(defn- convert-children
  [child-exprs parent-path]
  (let [counts (frequencies
                (keep (fn [x]
                        (when (and (list? x) (seq x) (valid-tag? (first x)))
                          (name (first x))))
                      child-exprs))
        seen (atom {})]
    (mapv
     (fn [x]
       (cond
         (string? x) x

         (list? x)
         (let [t (first x)]
           (if (valid-tag? t)
             (let [nm (name t)
                   idx (inc (get @seen nm 0))]
               (swap! seen update nm (fnil inc 0))
               (convert-node x (str parent-path "/" (segment nm idx (get counts nm 1)))))
             (fmt-error (str parent-path "/" (pr-str t))
                        (str "тег должен быть ключевым словом без пространства имен, получено "
                             (pr-str t)))))

         (map? x)
         (fmt-error parent-path
                    (str "map среди детей (атрибуты могут стоять только вторым элементом), получено "
                         (pr-str x)))

         :else
         (fmt-error parent-path
                    (str "ребенок должен быть строкой или элементом, получено "
                         (pr-str x)))))
     child-exprs)))

(defn- convert-root
  [expr]
  (cond
    (not (list? expr))
    (fmt-error "/" (str "документ должен быть элементом - списком (:tag ...), получено "
                        (pr-str expr)))

    (empty? expr)
    (fmt-error "/" "пустой список: нет тега")

    (not (valid-tag? (first expr)))
    (fmt-error (str "/" (pr-str (first expr)))
               (str "тег должен быть ключевым словом без пространства имен, получено "
                    (pr-str (first expr))))

    :else
    (convert-node expr (str "/" (name (first expr))))))

(defn parse
  "Читает документ из строки. Синтаксическая ошибка — с номером строки,
   ошибка формата — с путём до узла."
  [^String s]
  (convert-root (read-one s)))

(defn- node->expr
  [node]
  (cond
    (string? node) node
    (element? node)
    (apply list
           (concat [(:tag node)]
                   (when (seq (:attrs node)) [(:attrs node)])
                   (map node->expr (:children node))))
    :else node))

(defn emit
  "Печатает дерево в ту же запись, из которой его читает parse."
  [node]
  (pr-str (node->expr node)))
