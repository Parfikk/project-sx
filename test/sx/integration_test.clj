(ns sx.integration-test
  (:require [clojure.test :refer [deftest is testing]]
            [sx.edit :as edit]
            [sx.format :as fmt]
            [sx.html :as html]
            [sx.paths :as paths]
            [sx.schema :as schema]
            [sx.stream :as stream]))

(def catalog-text
  (str "(:catalog {:version \"1.0\"}"
       "  (:book {:id \"b1\" :lang \"en\"}"
       "    (:title \"SICP\")"
       "    (:author \"Abelson\")"
       "    (:price {:currency \"RUB\"} \"1200\"))"
       "  (:book {:id \"b2\" :lang \"ru\"}"
       "    (:title \"Структура и интерпретация программ\")"
       "    (:author \"Абельсон\")"
       "    (:price {:currency \"RUB\"} \"1500\")))"))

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

(deftest pipeline-test
  (testing "поиск -> изменение -> валидация -> HTML на одном документе"
    (let [doc (fmt/parse catalog-text)
          en-books (paths/select doc "//book[@lang=\"en\"]")]
      (is (= 1 (count en-books)))
      (let [doc2 (-> doc
                     (edit/update-where "//book[1]/price"
                                        (fmt/parse "(:price {:currency \"RUB\"} \"999\")"))
                     (edit/set-attr "//book[2]" :lang "en"))]
        (is (= "999" (fmt/text-content (paths/select1 doc2 "//book[1]/price"))))
        (is (= "en" (get (fmt/attrs (paths/select1 doc2 "//book[2]")) :lang)))
        (is (= :ok (schema/validate doc2 sch)))
        (let [page (html/->html (html/transform doc2 rules))]
          (is (re-find #"<h3>SICP</h3>" page))
          (is (re-find #"999" page))
          (let [r (stream/process-stream (fmt/emit doc2) sch rules)]
            (is (= :ok (:validation r)))
            (is (= page (:html r)))))))))

(deftest broken-pipeline-test
  (testing "битый документ: валидация ловит, путь из сообщения находит узел"
    (let [broken (fmt/parse (str "(:catalog {:version \"1.0\"}"
                                 "  (:book {:id \"b1\"}"
                                 "    (:title \"SICP\")))"))
          errs (schema/validate broken sch)]
      (is (= 1 (count errs)))
      (let [book-path "/catalog/book"]
        (is (some #(clojure.string/starts-with? % book-path) errs))
        (is (= 1 (count (paths/select broken book-path)))))
      (is (some #(clojure.string/starts-with? % "/catalog/book/author") errs))
      (is (= [] (paths/select broken "/catalog/book/author")))
      (is (= errs (stream/validate-stream (fmt/emit broken) sch))))))
