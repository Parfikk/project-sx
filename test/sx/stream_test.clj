(ns sx.stream-test
  (:require [clojure.test :refer [deftest is testing]]
            [sx.format :as fmt]
            [sx.html :as html]
            [sx.schema :as schema]
            [sx.stream :as stream]))

(def doc-text
  (str "(:catalog {:version \"1.0\"}"
       "  (:book {:id \"b1\" :lang \"en\"}"
       "    (:title \"SICP\")"
       "    (:author \"Abelson\")"
       "    (:price {:currency \"RUB\"} \"1200\"))"
       "  (:book {:id \"b2\"}"
       "    (:title \"Книга\")"
       "    (:author \"Абельсон\")))"))

(def sch
  {:tag :catalog
   :attrs {:version {:type :string :required true}}
   :children {:book {:min 1
                     :attrs {:id   {:type :string :required true}
                             :lang {:type :string :required false}}
                     :children {:title  {:min 1 :max 1 :text {:type :string}}
                                :author {:min 1}
                                :price  {:min 0 :max 1
                                         :attrs {:currency {:type :string :required true}}
                                         :text {:type :integer}}}}}})

(def rules
  {:catalog (fn [n ctx]
              [:html [:body (into [] (map #(html/transform % rules ctx))
                                  (fmt/children n))]])
   :title (fn [n _ctx] [:h3 (fmt/text-content n)])})

(defn tree-from-events
  "Собирает дерево из событий."
  [evs]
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
           evs)))

(deftest events-test
  (testing "форма событий"
    (is (= [[:start :catalog {:version "1.0"}]
            [:start :book {:id "b1" :lang "en"}]
            [:start :title {}]]
           (vec (take 3 (stream/events doc-text)))))
    (is (= 21 (count (stream/events doc-text))))
    (testing "дерево, собранное из событий, равно parse того же текста"
      (is (= (fmt/parse doc-text)
             (tree-from-events (stream/events doc-text)))))))

(deftest laziness-test
  (testing "при (take 3 ...) обрабатывается только начало документа:
            читатель не успевает прочитать весь текст"
    (let [text (str "(:a " (apply str (repeat 2000 "(:deep \"x\")")) ")")
          counter (atom 0)
          counted (reify CharSequence
                    (length [_] (.length ^String text))
                    (charAt [_ i]
                      (swap! counter inc)
                      (.charAt ^String text i))
                    (subSequence [_ i j] (.subSequence ^String text i j))
                    (toString [_] text))
          taken (vec (take 3 (stream/events counted)))]
      (is (= 3 (count taken)))
      (is (< @counter 100)
          (str "прочитано символов: " @counter " из " (.length ^String text))))))

(deftest parse-with-test
  (testing "push-вариант: обработчик вызывается на каждое событие"
    (let [n (stream/parse-with doc-text (fn [acc _] (inc acc)) 0)]
      (is (= 21 n)))
    (let [tags (stream/parse-with doc-text
                                  (fn [acc e]
                                    (if (= :start (first e))
                                      (conj acc (nth e 1))
                                      acc))
                                  [])]
      (is (= [:catalog :book :title :author :price :book :title :author]
             tags)))))

(deftest validate-stream-test
  (testing "результат совпадает с validate по дереву"
    (is (= :ok (schema/validate (fmt/parse doc-text) sch)))
    (is (= :ok (stream/validate-stream doc-text sch))))
  (testing "битый документ - те же ошибки, строка в строку"
    (let [broken (str "(:catalog {:version \"1.0\"}"
                      "  (:book {:id \"b1\" :foo \"bar\"}"
                      "    (:title \"SICP\")"
                      "    (:price {:currency \"RUB\"} \"хм\"))"
                      "  (:book {:id \"b2\"}"
                      "    (:title \"Книга\")))")]
      (is (= (schema/validate (fmt/parse broken) sch)
             (stream/validate-stream broken sch)))
      (is (= 4 (count (stream/validate-stream broken sch))))))
  (testing "незакрытый документ - исключение"
    (is (thrown? clojure.lang.ExceptionInfo
                 (stream/validate-stream "(:catalog (:book" sch))))
  (testing "пустой ввод - исключение"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"пустой документ"
                          (stream/validate-stream "" sch)))))

(deftest transform-stream-test
  (testing "результат совпадает с transform по дереву"
    (is (= (html/->html (html/transform (fmt/parse doc-text) rules))
           (stream/transform-stream doc-text rules))))
  (testing "правила получают узел целиком - поддерево из буфера событий"
    (let [r (stream/transform-stream doc-text rules)]
      (is (re-find #"<h3>SICP</h3>" r))
      (is (re-find #"<h3>Книга</h3>" r))
      (is (re-find #"<html><body>" r))))
  (testing "элементы без правил проходят насквозь (тегов нет, текст есть)"
    (let [r (stream/transform-stream "(:a (:b \"x\"))" {})]
      (is (= "x" r)))))

(deftest process-stream-test
  (testing "один поток - и валидация, и трансформация за один проход"
    (let [r (stream/process-stream doc-text sch rules)]
      (is (= :ok (:validation r)))
      (is (= (html/->html (html/transform (fmt/parse doc-text) rules))
             (:html r)))))
  (testing "на битом документе - и ошибки, и html"
    (let [broken "(:catalog {:version \"1.0\"} (:book {:id \"b1\"}))"
          r (stream/process-stream broken sch rules)]
      (is (vector? (:validation r)))
      (is (pos? (count (:validation r))))
      (is (string? (:html r))))))

(deftest stream-edge-cases-test
  (testing "комментарии и запятые не меняют события"
    (is (= (vec (stream/events "(:a \"x\")"))
           (vec (stream/events "(:a ;; комментарий\n \"x\") ;; после\n"))))
    (is (= (vec (stream/events "(:a \"x\")"))
           (vec (stream/events "(:a, \"x\")")))))
  (testing "второй корень после документа - ошибка, как в parse"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"лишний текст после документа"
                          (vec (stream/events "(:a) (:b)")))))
  (testing "transform-stream незакрытого документа - исключение и без правил, и с правилом"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"не закрыт элемент"
                          (stream/transform-stream "(:catalog (:book" {})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"не закрыт элемент"
                          (stream/transform-stream "(:catalog (:book"
                                                   {:book (fn [_ _] [:b])}))))
  (testing "ctx в потоке: :parent и :root как в дереве, :rules на месте"
    (let [seen (atom nil)
          rules {:title (fn [n ctx]
                          (reset! seen {:parent (:tag (:parent ctx))
                                        :root (:tag (:root ctx))
                                        :rules? (some? (:rules ctx))})
                          [:h3 (fmt/text-content n)])}]
      (stream/transform-stream "(:catalog (:book (:title \"x\")))" rules)
      (is (= {:parent :book :root :catalog :rules? true} @seen)))))
