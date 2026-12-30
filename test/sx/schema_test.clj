(ns sx.schema-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [sx.format :as fmt]
            [sx.paths :as paths]
            [sx.schema :as schema]))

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
                                         :text {:type :integer}}
                                :tags   {:min 0 :max 1
                                         :children {:tag {:min 0}}}}}}})

(def valid-text
  (str "(:catalog {:version \"1.0\"}"
       "  (:book {:id \"b1\" :lang \"en\"}"
       "    (:title \"SICP\")"
       "    (:author \"Abelson\")"
       "    (:price {:currency \"RUB\"} \"1200\"))"
       "  (:book {:id \"b2\"}"
       "    (:title \"Книга\")"
       "    (:author \"Абельсон\")"
       "    (:tags (:tag \"classic\"))))"))

(def broken-text
  (str "(:catalog {:version \"1.0\"}"
       "  (:book {:id \"b1\" :foo \"bar\"}"
       "    (:title \"SICP\")"
       "    (:price {:currency \"RUB\"} \"хм\"))"
       "  (:book {:id \"b2\"}"
       "    (:title \"Книга\")))"))

(deftest valid-document-test
  (is (= :ok (schema/validate (fmt/parse valid-text) sch))))

(deftest all-errors-collected-test
  (let [errs (schema/validate (fmt/parse broken-text) sch)]
    (testing "ошибки собираются все разом, не останавливаясь на первой"
      (is (= 4 (count errs))))
    (testing "конкретные сообщения с путями"
      (is (= ["/catalog/book[1]/price: текст должен быть целым, получено \"хм\""
              "/catalog/book[1]: непредусмотренный атрибут :foo"
              "/catalog/book[1]/author: нужно минимум 1 элемент, найдено 0"
              "/catalog/book[2]/author: нужно минимум 1 элемент, найдено 0"]
             errs)))))

(deftest positions-in-paths-test
  (testing "одноименные братья получают позицию в пути"
    (let [broken (fmt/parse (str "(:catalog {:version \"1\"}"
                                 "  (:book {:id \"b1\"} (:title \"A\"))"
                                 "  (:book {:id \"b2\"} (:title \"B\")))"))
          errs (schema/validate broken sch)]
      (is (= ["/catalog/book[1]/author: нужно минимум 1 элемент, найдено 0"
              "/catalog/book[2]/author: нужно минимум 1 элемент, найдено 0"]
             errs))))
  (testing "когда братьев по одному - позиция не добавляется"
    (let [broken (fmt/parse (str "(:catalog {:version \"1\"}"
                                 "  (:book {:id \"b1\"} (:title \"A\")))"))]
      (is (= ["/catalog/book/author: нужно минимум 1 элемент, найдено 0"]
             (schema/validate broken sch))))))

(deftest message-path-is-selectable-test
  (testing "путь из сообщения - рабочий запрос: для ошибки в существующем
            узле select находит ровно его; для отсутствующего элемента -
            пусто, но место определено однозначно"
    (let [broken (fmt/parse broken-text)
          errs (schema/validate broken sch)]
      (doseq [e errs]
        (let [p (first (str/split e #": "))]
          (if (str/includes? e "нужно минимум")
            (is (= [] (paths/select broken p))
                (str "для отсутствующего: " p))
            (let [found (paths/select broken p)]
              (is (= 1 (count found))
                  (str "для существующего ровно один узел: " p)))))))))

(deftest attribute-errors-test
  (testing "нет обязательного атрибута"
    (let [broken (fmt/parse "(:catalog)")]
      (is (= ["/catalog: нет обязательного атрибута :version"
              "/catalog/book: нужно минимум 1 элемент, найдено 0"]
             (schema/validate broken sch)))))
  (testing "значение атрибута не того типа"
    (let [s2 {:tag :catalog :attrs {:version {:type :integer :required true}}}
          broken (fmt/parse "(:catalog {:version \"abc\"})")]
      (is (= ["/catalog: атрибут :version должен быть целым, получено \"abc\""]
             (schema/validate broken s2)))))
  (testing "тип атрибута не указан - значение не проверяется"
    (let [s2 {:tag :catalog :attrs {:version {:required true}}}]
      (is (= :ok (schema/validate (fmt/parse "(:catalog {:version \"что угодно\"})") s2))))))

(deftest type-and-limit-errors-test
  (testing "enum для атрибута"
    (let [s2 {:tag :catalog
              :attrs {:version {:type :enum :required true
                                :values ["1.0" "2.0"]}}}
          broken (fmt/parse "(:catalog {:version \"9.9\"})")]
      (is (= ["/catalog: атрибут :version должен быть одним из [\"1.0\" \"2.0\"], получено \"9.9\""]
             (schema/validate broken s2)))))
  (testing "max для детей"
    (let [broken (fmt/parse (str "(:catalog {:version \"1\"}"
                                 "  (:book {:id \"b1\"}"
                                 "    (:title \"A\") (:title \"B\")))"))]
      (is (= ["/catalog/book/title[1]: не больше 1 элемент, найдено 2"
              "/catalog/book/author: нужно минимум 1 элемент, найдено 0"]
             (schema/validate broken sch))))
  (testing "корень не совпал со схемой"
    (let [broken (fmt/parse "(:library {:version \"1\"})")]
      (is (= ["/library: недопустимый элемент, ожидался catalog"]
             (schema/validate broken sch)))))
  (testing "неизвестный тип в схеме - исключение (ошибка схемы, не документа)"
    (let [s2 {:tag :catalog :attrs {:version {:type :symbol}}}]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"неизвестный тип"
                            (schema/validate (fmt/parse "(:catalog {:version \"1\"})") s2))))))
  (testing "схема без :tag - исключение"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"схема должна быть map"
                          (schema/validate (fmt/parse "(:catalog)") {:attrs {}})))))
