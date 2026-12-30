(ns sx.demo
  "Демонстрация библиотеки. Запуск: clojure -M -m sx.demo."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [sx.edit :as edit]
            [sx.format :as fmt]
            [sx.html :as html]
            [sx.paths :as paths]
            [sx.schema :as schema]
            [sx.stream :as stream]))

(def catalog-text
  "Каталог: две книги, теги, цены - как examples/catalog.edn."
  (str "(:catalog {:version \"1.0\"}\n"
       "  (:book {:id \"b1\" :lang \"en\"}\n"
       "    (:title \"SICP\")\n"
       "    (:author \"Abelson\")\n"
       "    (:author \"Sussman\")\n"
       "    (:price {:currency \"RUB\"} \"1200\"))\n"
       "  (:book {:id \"b2\" :lang \"ru\"}\n"
       "    (:title \"Структура и интерпретация программ\")\n"
       "    (:author \"Абельсон\")\n"
       "    (:price {:currency \"RUB\"} \"1500\")\n"
       "    (:tags (:tag \"classic\") (:tag \"cs\"))))"))

(def schema-text
  "Схема каталога - те же данные, что examples/schema.edn."
  (str "{:tag :catalog\n"
       " :attrs {:version {:type :string :required true}}\n"
       " :children {:book {:min 1\n"
       "                   :attrs {:id   {:type :string :required true}\n"
       "                           :lang {:type :string :required false}}\n"
       "                   :children {:title  {:min 1 :max 1 :text {:type :string}}\n"
       "                              :author {:min 1}\n"
       "                              :price  {:min 0 :max 1\n"
       "                                       :attrs {:currency {:type :string :required true}}\n"
       "                                       :text {:type :integer}}\n"
       "                              :tags   {:min 0 :max 1\n"
       "                                       :children {:tag {:min 0}}}}}}}"))

(def section-text
  "Книги лежат у РАЗНЫХ родителей - для показа глобальной позиции
   //book[2] и для изменения (два одинаковых title)."
  (str "(:catalog {:version \"1.0\"}\n"
       "  (:section {:name \"Фантастика\"}\n"
       "    (:book {:id \"b1\" :lang \"en\"}\n"
       "      (:title \"Dune\") (:author \"Herbert\")))\n"
       "  (:section {:name \"Классика\"}\n"
       "    (:book {:id \"b2\"}\n"
       "      (:title \"SICP\") (:author \"Abelson\") (:author \"Sussman\"))\n"
       "    (:book {:id \"b3\"}\n"
       "      (:title \"SICP\") (:author \"Abelson\"))))"))

(def broken-text
  "Битый по схеме, но синтаксически валидный документ:
   версия не из enum, недопустимый элемент, лишний атрибут,
   два title, текст цены не целое, у второй книги нет id/title/author."
  (str "(:catalog {:version \"9.9\"}\n"
       "  (:chapter {:n \"1\"})\n"
       "  (:book {:id \"b1\" :foo \"bar\"}\n"
       "    (:title \"SICP\") (:title \"Дубль\")\n"
       "    (:price {:currency \"RUB\"} \"хм\"))\n"
       "  (:book {:lang \"en\"}))"))

(def wrong-root-text
  "Корень документа не совпадает со схемой."
  "(:library {:version \"1.0\"})")

(def rules
  "Правила HTML: каталог - страница, заголовок - в h3,
   автор - в span. Для book/price/... правил нет - теги отбрасываются."
  {:catalog (fn [n ctx]
              [:html [:head [:title "Каталог"]]
               [:body (into [] (map #(html/transform % rules ctx))
                            (fmt/children n))]])
   :title  (fn [n _ctx] [:h3 (fmt/text-content n)])
   :author (fn [n _ctx] [:span (fmt/text-content n)])})

(defn- title [s]
  (println)
  (println "================================================================")
  (println " " s)
  (println "================================================================"))

(defn- in
  "Блок ВХОД: подпись и текст."
  [label text]
  (println (str "ВХОД - " label ":"))
  (doseq [l (str/split-lines (str text))]
    (println "   |" l)))

(defn- out
  "Блок ВЫХОД: подпись и значение."
  [label v]
  (println (str "ВЫХОД - " label ":"))
  (println "   ->" (if (string? v) v (pr-str v))))

(defn- try-message
  "Сообщение исключения или отметка, что не бросилось."
  [f]
  (try (f) "НЕ БРОСИЛО (неожиданно)"
       (catch Exception e (.getMessage e))))

(defn- demo-format []
  (title "1. Формат: parse, emit, функции доступа, ошибки чтения")

  (in "документ" catalog-text)
  (let [doc (fmt/parse catalog-text)]
    (out "parse -> дерево (корень, атрибуты, дети)"
         {:tag (fmt/tag doc)
          :attrs (fmt/attrs doc)
          :children (mapv fmt/tag (fmt/children doc))})
    (out "функции доступа: tag / attrs / children / text-content"
         {:tag (pr-str (fmt/tag doc))
          :attrs (pr-str (fmt/attrs doc))
          :children (count (fmt/children doc))
          :text-content-1-й-книги
          (pr-str (fmt/text-content (paths/select1 doc "//book[1]")))})
    (in "emit: дерево -> текст" (fmt/emit doc))
    (out "инвариант: parse(emit(tree)) == tree"
         (= doc (fmt/parse (fmt/emit doc)))))

    (let [mixed (fmt/parse "(:p \"до \" (:b \"жирный\") \" после\")")]
    (in "смешанное содержимое: текст и элемент вперемешку" (fmt/emit mixed))
    (out "дети mixed (строка, элемент, строка)"
         (mapv #(if (string? %) % (fmt/tag %)) (fmt/children mixed)))
    (out "text-content - весь текст поддерева, включая вложенный (:b)"
         (fmt/text-content mixed)))


(println)
  (in "ошибка 1: несбалансированные скобки" "(:catalog (")
  (out "исключение с номером строки"
       (try-message #(fmt/parse "(:catalog (")))

  (in "ошибка 2: ребенок не строка и не элемент" "(:catalog 42)")
  (out "исключение с путем до узла"
       (try-message #(fmt/parse "(:catalog 42)")))

  (in "ошибка 3: после документа - лишний текст" "(:catalog) хвост")
  (out "исключение: документ - ровно одно выражение"
       (try-message #(fmt/parse "(:catalog) хвост")))

  (in "ошибка 4: пустой ввод" "")
  (out "исключение"
       (try-message #(fmt/parse "")))

  (in "ошибка 5: тег не ключевое слово" "(\"catalog\")")
  (out "исключение с путем"
       (try-message #(fmt/parse "(\"catalog\")")))
  (in "ошибка 6: тег с пространством имен" "(:ns/book \"x\")")
  (out "исключение с путем"
       (try-message #(fmt/parse "(:ns/book \"x\")")))

  (in "ошибка 7: значение атрибута не строка" "(:book {:lang 5})")
  (out "исключение с путем до узла"
       (try-message #(fmt/parse "(:book {:lang 5})")))

  (in "ошибка 8: map среди детей (атрибуты - только вторым элементом)"
      "(:catalog (:book \"x\" {:id \"y\"}))")
  (out "исключение с путем до узла"
       (try-message #(fmt/parse "(:catalog (:book \"x\" {:id \"y\"}))")))

)

(defn- demo-search []
  (title "2. Поиск: состав пути, условия, select / select1 / exists?")

  (in "документ (книги у разных родителей, два одинаковых title)" section-text)
  (let [doc (fmt/parse section-text)]
    (out "select \"//book[2]\" - id найденных книг (ровно один: b2 - вторая книга ВСЕГО документа)"
         (mapv #(get (fmt/attrs %) :id) (paths/select doc "//book[2]")))
    (println "   -> ровно один узел: вторая книга ВСЕГО документа (b2),")
    (println "      хотя книги лежат у разных родителей; в XPath позиция")
    (println "      считалась бы отдельно внутри каждого родителя")

    (out "select \"/catalog/section[2]/book\" - абсолютный путь от корня; id найденных книг"
         (mapv #(get (fmt/attrs %) :id)
               (paths/select doc "/catalog/section[2]/book")))

    (out "относительный путь title от конкретной книги b2 (стартовый узел - сама книга b2); тексты её title"
         (mapv fmt/text-content
               (paths/select (paths/select1 doc "//book[@id=\"b2\"]") "title")))

    (out "условие [@id=\"b3\"] - id книг, у которых атрибут :id равен \"b3\""
         (mapv #(get (fmt/attrs %) :id) (paths/select doc "//book[@id=\"b3\"]")))

    (out "условие [@lang] - id книг, у которых атрибут :lang есть (только b1; у b2 и b3 его нет)"
         (mapv #(get (fmt/attrs %) :id) (paths/select doc "//book[@lang]")))

    (out "условие [author] - id книг, у которых есть дочерний элемент :author (у всех трёх)"
         (mapv #(get (fmt/attrs %) :id) (paths/select doc "//book[author]")))

    (out "условие [last()] - id последней книги на шаге (b3)"
         (mapv #(get (fmt/attrs %) :id) (paths/select doc "//book[last()]")))

        (out "условие в середине пути: //book[@lang=\"en\"]//author"
         (mapv fmt/text-content
               (paths/select doc "//book[@lang=\"en\"]//author")))
    (out "exists? \"//title\" - совпадение есть (true)"
         (paths/exists? doc "//title"))
    (out "select \"//isbn\" - корректный запрос без совпадений -> []"
         (paths/select doc "//isbn"))
    (out "неподдерживаемое условие count()"
         (try-message #(paths/select doc "//book[count()]")))

    (out "compile-path: путь разбирается в ДАННЫЕ, а не код"
         (paths/compile-path "//book[@id=\"b1\"]/title"))

    (out "select1 \"//title\" - текст первого совпавшего title в порядке документа (title книги b1)"
         (pr-str (fmt/text-content (paths/select1 doc "//title"))))

    (out "exists? \"//isbn\" - совпадений нет (false)"
         (paths/exists? doc "//isbn"))

    (in "некорректный запрос" "//book[@id=]")
    (out "исключение с фрагментом запроса"
         (try-message #(paths/select doc "//book[@id=]")))


    
))

(defn- demo-edit []
  (title "3. Изменение: узел - это место, обход сверху вниз")

  (in "документ (два одинаковых (:title \"SICP\"))" section-text)
  (let [doc (fmt/parse section-text)]

    (in "операция 1: каждый найденный узел (:title ...) заменить на новый узел"
        "(:title \"Другая\")")
    (out "update-where doc \"//title\" с новым узлом выше: тексты всех title в НОВОМ документе после замены"
         (mapv fmt/text-content (paths/select
                                 (edit/update-where doc "//title"
                                                    (fmt/parse "(:title \"Другая\")"))
                                 "//title")))
    (out "тот же запрос \"//title\" к ИСХОДНОМУ doc: тексты title в исходном документе (doc после операции не изменился)"
         (mapv fmt/text-content (paths/select doc "//title")))

    (in "операция 2: только у ПЕРВОЙ книги заменить её title на новый узел"
        "(:title \"Только первая\")   ; запрос: //book[1]/title")
    (out "update-where doc \"//book[1]/title\" с новым узлом выше: тексты всех title в новом документе (1-я книга - новая, 2-я и 3-я - прежние)"
         (mapv fmt/text-content (paths/select
                                 (edit/update-where doc "//book[1]/title"
                                                    (fmt/parse "(:title \"Только первая\")"))
                                 "//title")))

    (in "операция 3: в конец детей КАЖДОЙ книги вставить новый узел"
        "(:year \"1996\")")
    (out "insert-child doc \"//book\" с новым узлом выше: число детей каждой книги ДО и ПОСЛЕ вставки"
         (let [newdoc (edit/insert-child doc "//book"
                                         (fmt/parse "(:year \"1996\")"))]
           {:книги (mapv #(get (fmt/attrs %) :id) (paths/select doc "//book"))
            :детей-до (mapv #(count (fmt/children %)) (paths/select doc "//book"))
            :детей-после (mapv #(count (fmt/children %)) (paths/select newdoc "//book"))}))

    (in "операция 4: каждой книге поставить атрибут :checked (checked = \"проверено\")"
        ":checked \"проверено\"")
    (out "set-attr doc \"//book\" :checked \"проверено\": пары [id книги, значение её атрибута :checked] в новом документе"
         (let [newdoc (edit/set-attr doc "//book" :checked "проверено")]
           (mapv #(vector (get (fmt/attrs %) :id)
                          (get (fmt/attrs %) :checked))
                 (paths/select newdoc "//book"))))

    (in "авторы книги b2 ДО удаления: тексты по запросу //book[2]/author к исходному doc"
        (pr-str (mapv fmt/text-content (paths/select doc "//book[2]/author"))))
    (out "delete-where doc \"//book[2]/author[2]\": тексты авторов книги b2 в НОВОМ документе (удалён именно второй автор, Sussman)"
         (mapv fmt/text-content
               (paths/select (edit/delete-where doc "//book[2]/author[2]")
                             "//book[2]/author")))

    (out "delete-where: в дереве не остается следов удаленных узлов (emit)"
         (fmt/emit (edit/delete-where doc "//book[2]/author[2]")))

    (in "операция 5: КАЖДУЮ секцию заменить целиком на новый узел без детей (внешний узел найден - внутрь него не спускаемся)"
        "(:section {:name \"Пусто\"})")
    (let [r (edit/update-where doc "//section"
                                (fmt/parse "(:section {:name \"Пусто\"})"))]
      (out "update-where doc \"//section\" с новым узлом выше: что стало с секциями и книгами в новом документе"
           {:имена-секций (mapv #(get (fmt/attrs %) :name)
                                (paths/select r "//section"))
            :число-детей-в-секции (mapv #(count (fmt/children %))
                                        (paths/select r "//section"))
            :всего-книг-в-документе (count (paths/select r "//book"))}))

    (in "операция 6: путь, которого нет в документе (тега :isbn ни у одного узла нет)"
        "update-where doc \"//isbn\" (:isbn \"x\")")
    (out "нет совпадений у update-where: identical? doc <результат> (true = вернут тот же самый объект doc, изменений не было)"
         (identical? doc (edit/update-where doc "//isbn"
                                             (fmt/parse "(:isbn \"x\")"))))

    (in "операция 7: корневой узел /catalog заменить на новый узел"
        "(:library {:version \"0\"})")
    (out "update-where doc \"/catalog\" с новым узлом выше: тег нового корня (ожидается :library)"
         (fmt/tag (edit/update-where doc "/catalog"
                                      (fmt/parse "(:library {:version \"0\"})"))))

        (in "операция 8: только ПЕРВОЙ книге заменить существующий атрибут :lang со значения \"en\" на \"ru\""
            ":lang \"ru\"   ; запрос: //book[1]")
    (out "set-attr doc \"//book[1]\" :lang \"ru\": пары [id книги, значение её атрибута :lang] в новом документе"
         (let [newdoc (edit/set-attr doc "//book[1]" :lang "ru")]
           (mapv #(vector (get (fmt/attrs %) :id)
                          (get (fmt/attrs %) :lang))
                 (paths/select newdoc "//book"))))
    (out "нет совпадений у insert-child/set-attr/delete-where: identical? для каждой операции (true = операция вернула тот же самый doc)"
         {:insert-child (identical? doc (edit/insert-child doc "//isbn" (fmt/parse "(:x)")))
          :set-attr (identical? doc (edit/set-attr doc "//isbn" :x "y"))
          :delete-where (identical? doc (edit/delete-where doc "//isbn"))})

    (in "операция 9: попытка удалить корневой узел /catalog из doc (документ из начала этого раздела) - запрещена"
        "delete-where doc \"/catalog\"")
    (out "delete-where корня -> исключение"
         (try-message #(edit/delete-where doc "/catalog")))


    
))

(defn- demo-schema []
  (title "4. Схема и validate: все ошибки разом, путь - рабочий запрос")

  (in "схема (обычные данные: map с :tag, :attrs, :children)" schema-text)
  (let [sch (edn/read-string schema-text)
        doc (fmt/parse catalog-text)
        broken (fmt/parse broken-text)]

    (in "документ (валидный)" catalog-text)
    (out "validate -> :ok" (schema/validate doc sch))

    (in "битый документ" broken-text)
    (println "ВЫХОД - validate: все ошибки разом, в порядке обхода:")
    (doseq [e (schema/validate broken sch)]
      (println "   |" e))

    (println "ВЫХОД - путь из сообщения работает как запрос:")
    (doseq [e (schema/validate broken sch)]
      (let [p (first (str/split e #": "))
            found (paths/select broken p)]
        (println "   |" p
                 "-> найдено узлов:" (count found)
                 (if (seq found) (str ", первый: " (pr-str (fmt/tag (first found))))
                                 "(место определено, узла нет)"))))

    (println)
    (out "схема - данные: version -> enum (assoc-in, без кода)"
         (pr-str (get-in (assoc-in sch [:attrs :version]
                                   {:type :enum :values ["1.0" "2.0"] :required true})
                         [:attrs :version])))
    (let [doc99 (fmt/parse (str/replace catalog-text "\"1.0\"" "\"9.9\""))]
      (in "тот же документ, но версия \"9.9\" не из [\"1.0\" \"2.0\"]"
          (fmt/emit doc99))
      (out "ошибка атрибута по enum"
           (schema/validate doc99 (assoc-in sch [:attrs :version]
                                            {:type :enum :values ["1.0" "2.0"]
                                             :required true}))))

    (in "корень не совпал со схемой" wrong-root-text)
    (out "validate документа с чужим корнем (:library вместо :catalog): ошибки разом"
         (schema/validate (fmt/parse wrong-root-text) sch))
    (let [nested (fmt/parse "(:catalog {:version \"1.0\"} (:book {:id \"b1\"} (:title \"T\" (:b \"!\")) (:author \"A\") (:price {:currency \"RUB\"} \"12\" (:x \"00\"))))")]
      (in "текст элемента - весь текст поддерева (цена: \"12\" + \"00\"; заголовок с вложенным (:b))"
          (fmt/emit nested))
      (let [sch-nested (-> sch
                           (assoc-in [:children :book :children :title :children] {:b {:min 0}})
                           (assoc-in [:children :book :children :price :children] {:x {:min 0}}))]
        (out "validate (схема разрешает вложенные :b/:x): цена - 1200, проходит :integer"
             (schema/validate nested sch-nested))))
    (in "документ: корень :catalog без атрибутов и без книг" "(:catalog)")
    (out "validate этого документа: обе ошибки сразу (нет обязательного :version и нет ни одной книги)"
         (schema/validate (fmt/parse "(:catalog)") sch))

    
))

(defn- demo-html []
  (title "5. HTML как упрощенный XSLT: правила -> hiccup -> строка")

  (println "ВХОД - правила (тег -> функция (узел, контекст) -> hiccup):")
  (doseq [k (keys rules)]
    (println "   |" k))
  (println "   | :catalog -> вся страница [:html [:head [:title \"Каталог\"]] [:body ...дети...]]")
  (println "   | :title   -> [:h3 \"текст заголовка\"]")
  (println "   | :author  -> [:span \"текст автора\"]")
  (println "   | правил для :book, :price, :tags нет: их теги отброшены, а дети идут дальше в вывод")

  (in "документ" catalog-text)
  (let [doc (fmt/parse catalog-text)
        h (html/transform doc rules)]
    (out "transform -> hiccup-дерево (первые ветки)"
         (pr-str (vec (take 2 h))))
    (out "->html -> строка" (html/->html h))
    (println "   -> у book/price/tags правил нет: их теги отброшены,")
    (println "      содержимое вошло в вывод (см. <h3> и <span>)"))

  (in "экранирование: текст с < и &" "(:p \"a < b & c\")")
  (out "->html (правило :p)"
       (html/->html (html/transform (fmt/parse "(:p \"a < b & c\")")
                                    {:p (fn [n _ctx] [:p (fmt/text-content n)])})))
  (let [seen (atom nil)
        rules2 {:book (fn [n ctx]
                        (reset! seen {:parent (:tag (:parent ctx))
                                      :root (:tag (:root ctx))
                                      :rules-присутствует-в-ctx (some? (:rules ctx))})
                        [:section {:id (:id (fmt/attrs n)) :class "book"}
                         (html/transform (fmt/children n) (:rules ctx))])
                :title (fn [n _ctx] [:h3 (fmt/text-content n)])}
        doc (fmt/parse "(:catalog (:book {:id \"b1\"} (:title \"SICP\") (:author \"Abelson\")))")]
    (in "правило :book берёт id из атрибутов узла, детей ведёт через (:rules ctx)"
        "(:book {:id \"b1\"} (:title \"SICP\") (:author \"Abelson\"))")
    (out "->html: атрибуты id/class из правила попали в вывод"
         (html/->html (html/transform doc rules2)))
    (out "ctx, который увидело правило :book (тег родителя, тег корня, есть ли :rules)" @seen))

)

(defn- demo-stream []
  (title "6. Поток: события прямо из текста, без построения дерева")

  (in "документ" catalog-text)
  (let [ev (stream/events catalog-text)]
    (println "ВЫХОД - первые 8 событий (все три типа):")
    (doseq [e (take 8 ev)]
      (println "   |" (pr-str e)))
    (out "всего событий" (count (stream/events catalog-text))))

    (letfn [(tree-from-events [evs]
            (first
             (reduce (fn [stack e]
                       (case (first e)
                         :start (conj stack (fmt/make-element (nth e 1) (nth e 2)))
                         :text (conj (pop stack)
                                     (update (peek stack) :children conj (nth e 1)))
                         :end (let [node (peek stack)
                                    stack (pop stack)]
                                (if (seq stack)
                                  (conj (pop stack)
                                        (update (peek stack) :children conj node))
                                  [node]))))
                     []
                     evs)))]
    (out "дерево, собранное из событий, == parse того же текста"
         (= (fmt/parse catalog-text) (tree-from-events (stream/events catalog-text)))))

(out "push-вариант parse-with: обработчик считает события по типам; результат - map {тип события: сколько раз встретился}"
       (stream/parse-with catalog-text
                          (fn [m [ev _ _]] (update m ev (fnil inc 0)))
                          {}))

  (title "6a. Ленивость: взяли 3 события - документ не читали дальше")
  (let [text (str "(:a " (str/join " " (repeat 5000 "(:deep \"x\")")) ")")
        counter (atom 0)
        counted (reify CharSequence
                  (length [_] (.length ^String text))
                  (charAt [_ i] (swap! counter inc) (.charAt ^String text i))
                  (subSequence [_ i j] (.subSequence ^String text i j))
                  (toString [_] text))
        first3 (vec (take 3 (stream/events counted)))]
    (in "документ" (str (subs text 0 60) " ... (60000+ символов)"))
    (out "счётчик charAt: сколько реально прочитано входного текста при взятии только первых событий"
         {:взято-событий (count first3)
          :прочитано-символов @counter
          :всего-символов-во-входе (.length ^String text)})
    (out "остальной текст не разбирался" (< @counter (.length ^String text))))

  (title "6b. Память: 20000 книг, один проход по событиям")
  (let [big (str "(:catalog {:version \"1.0\"} "
                 (str/join " "
                           (for [i (range 20000)]
                             (str "(:book {:id \"b" i "\"} (:title \"T" i "\"))")))
                 ")")
        rt (Runtime/getRuntime)
        _ (do (System/gc) (Thread/sleep 50) (System/gc))
        before (- (.totalMemory rt) (.freeMemory rt))
        n (reduce (fn [acc _] (inc acc)) 0 (stream/events big))
        _ (do (Thread/sleep 50) (System/gc) (Thread/sleep 50) (System/gc))
        after (- (.totalMemory rt) (.freeMemory rt))
        delta-kb (max 0 (long (/ (- after before) 1024)))]
    (out "событий из символов; прирост памяти"
         (format "%d событий из %d символов, прирост %d КБ"
                 n (.length ^String big) delta-kb)))

  (title "6c. validate-stream: проверка по событиям = validate по дереву")
  (let [sch (edn/read-string schema-text)
        broken broken-text]
    (in "битый документ" broken)
    (in "схема" schema-text)
    (out "validate-stream (за один проход, стек, без буферизации)"
         (stream/validate-stream broken sch))
    (out "совпадает с validate по дереву, строка в строку"
         (= (stream/validate-stream broken sch)
            (schema/validate (fmt/parse broken) sch))))

  (title "6d. transform-stream: HTML по событиям = transform по дереву")
  (in "документ + те же правила, что в разделе 5" catalog-text)
  (out "transform-stream (буфер поддеревья только для элементов с правилом)"
       (stream/transform-stream catalog-text rules))
  (out "совпадает с ->html (transform ...) по дереву"
       (= (stream/transform-stream catalog-text rules)
          (html/->html (html/transform (fmt/parse catalog-text) rules))))

  (title "6e. Один поток - и валидация, и трансформация за один проход")
  (in "валидный документ + схема + правила" catalog-text)
  (let [r (stream/process-stream catalog-text
                                 (edn/read-string schema-text) rules)]
    (out "validation" (:validation r))
    (out "html" (:html r)))

  (title "6f. Исключения потока")
  (in "незакрытый документ" "(:catalog (:book")
  (out "validate-stream на незакрытом документе -> исключение"
       (try-message #(stream/validate-stream "(:catalog (:book"
                                            (edn/read-string schema-text))))
  (in "пустой ввод" "")
  (out "validate-stream на пустом вводе -> исключение"
       (try-message #(stream/validate-stream ""
                                            (edn/read-string schema-text))))
  (in "лишняя закрывающая скобка" "(:catalog))")
  (out "events при полном проходе (doall) на лишней скобке -> исключение"
       (try-message #(doall (stream/events "(:catalog))")))))

(defn- demo-pipeline []
  (title "7. Сквозной пример: поиск -> изменение -> валидация -> HTML -> поток")

  (in "исходный документ" catalog-text)
  (let [sch (edn/read-string schema-text)
        doc0 (fmt/parse catalog-text)]
    (out "1) поиск: id книг на английском (атрибут :lang равен \"en\")"
         (mapv #(get (fmt/attrs %) :id) (paths/select doc0 "//book[@lang=\"en\"]")))
    (in "операции раздела 7: применяются по очереди к doc0"
        "1. цену первой книги заменить на (:price {:currency \"RUB\"} \"999\")")
    (in "продолжение операций раздела 7"
        "2. второй книге поставить :lang = \"en\"; 3. у второй книги удалить узел (:tags ...)")
    (let [doc1 (edit/update-where doc0 "//book[1]/price"
                                  (fmt/parse "(:price {:currency \"RUB\"} \"999\")"))
          doc2 (-> doc1
                   (edit/set-attr "//book[2]" :lang "en")
                   (edit/delete-where "//book[2]/tags"))]
      (out "2) что получилось после этих трёх операций (и что осталось в исходном doc0)"
           {:цена-первой-книги-в-измененном-doc2 (fmt/text-content (paths/select1 doc2 "//book[1]/price"))
            :цена-первой-книги-в-исходном-doc0 (fmt/text-content (paths/select1 doc0 "//book[1]/price"))
            :lang-второй-книги-в-doc2 (get (fmt/attrs (paths/select1 doc2 "//book[2]")) :lang)
            :есть-ли-tags-у-второй-книги-в-doc2 (paths/exists? doc2 "//book[2]/tags")})
      (out "3) валидация измененного документа" (schema/validate doc2 sch))
      (let [page (html/->html (html/transform doc2 rules))
            r (stream/process-stream (fmt/emit doc2) sch rules)]
        (out "4) HTML измененного документа" page)
        (out "5) поток по тому же документу: валидация и HTML совпадают с деревом"
             {:validation (:validation r) :html-совпадает (= page (:html r))})))))


(defn -main [& _args]
  (println "Демо проекта S-выражения: формат, поиск, изменения, схема,")
  (println "HTML, поток. Каждый блок: ВХОД -> ВЫХОД.")

  (demo-format)
  (demo-search)
  (demo-edit)
  (demo-schema)
  (demo-html)
  (demo-stream)
  (demo-pipeline)

  (println)
  (println "Демо завершено. Тесты: clojure -X:test; документация: clojure -X:codox."))
