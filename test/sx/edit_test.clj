(ns sx.edit-test
  (:require [clojure.test :refer [deftest is testing]]
            [sx.edit :as edit]
            [sx.format :as fmt]
            [sx.paths :as paths]))

(def doc
  (fmt/parse
   (str "(:catalog"
        "  (:book {:id \"b1\"}"
        "    (:title \"SICP\") (:author \"Abelson\") (:author \"Sussman\"))"
        "  (:book {:id \"b2\"}"
        "    (:title \"SICP\") (:author \"Абельсон\")))")))

(deftest update-where-test
  (testing "заменяет ВСЕ найденные узлы"
    (let [r (edit/update-where doc "//title"
                               (fmt/parse "(:title \"Другая\")"))]
      (is (= ["Другая" "Другая"]
             (mapv fmt/text-content (paths/select r "//title"))))))
  (testing "исходный документ не меняется"
    (edit/update-where doc "//title" (fmt/parse "(:title \"X\")"))
    (is (= ["SICP" "SICP"] (mapv fmt/text-content (paths/select doc "//title")))))
  (testing "нет совпадений - документ без изменений (тот же объект)"
    (is (identical? doc (edit/update-where doc "//isbn"
                                           (fmt/parse "(:isbn \"x\")")))))
  (testing "корень можно заменить"
    (let [r (edit/update-where doc "/catalog"
                               (fmt/parse "(:library)"))]
      (is (= :library (fmt/tag r)))))
  (testing "внешний узел заменяется целиком, вглубь не спускаемся"
    (let [r (edit/update-where doc "//book[1]"
                               (fmt/parse "(:book {:id \"new\"} (:title \"Новая\"))"))]
      (is (= "new" (get (fmt/attrs (paths/select1 r "//book[1]")) :id)))
      (is (= ["Новая"] (mapv fmt/text-content (paths/select r "//book[1]/title"))))
      (is (= 1 (count (paths/select r "//author")))))))

(deftest identity-not-equality-test
  (testing "два одинаковых узла не путаются: узел - это его место"
    (let [r (edit/update-where doc "//title[1]"
                               (fmt/parse "(:title \"Только первая\")"))]
      (is (= ["Только первая" "SICP"]
             (mapv fmt/text-content (paths/select r "//title")))))))

(deftest delete-where-test
  (testing "удаляет все найденные"
    (let [r (edit/delete-where doc "//author[2]")]
      (is (= 1 (count (paths/select r "//book[1]/author"))))
      (is (= 1 (count (paths/select r "//book[2]/author"))))))
  (testing "нет совпадений - без изменений"
    (is (identical? doc (edit/delete-where doc "//isbn"))))
  (testing "удаление корня - исключение"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"удаление корневого узла не поддерживается"
                          (edit/delete-where doc "/catalog"))))
  (testing "после удаления всех детей элемент остается (без детей)"
    (let [r (edit/delete-where doc "//author")]
      (is (= [] (paths/select r "//author"))
          "все авторы удалены")
      (is (= [:title] (mapv fmt/tag (fmt/children (first (fmt/children r)))))
          "у первой книги остался только title")
      (is (= "(:catalog (:book {:id \"b1\"} (:title \"SICP\")) (:book {:id \"b2\"} (:title \"SICP\")))"
             (fmt/emit r))
          "emit после удаления - чистый документ без следов"))))

(deftest insert-child-test
  (testing "вставляет ребенка в КАЖДЫЙ найденный узел"
    (let [r (edit/insert-child doc "//book"
                               (fmt/parse "(:year \"1996\")"))]
      (is (= [4 3] (mapv #(count (fmt/children %)) (fmt/children r))))
      (is (= ["1996" "1996"]
             (mapv fmt/text-content (paths/select r "//year"))))))
  (testing "нет совпадений - без изменений"
    (is (identical? doc (edit/insert-child doc "//isbn"
                                           (fmt/parse "(:x)"))))))

(deftest set-attr-test
  (testing "атрибут каждому найденному"
    (let [r (edit/set-attr doc "//book" :checked "yes")]
      (is (= ["yes" "yes"]
             (mapv #(get (fmt/attrs %) :checked) (fmt/children r))))))
  (testing "имя - ключевое слово, значение - строка"
    (is (thrown? clojure.lang.ExceptionInfo
                 (edit/set-attr doc "//book" "checked" "yes")))
    (is (thrown? clojure.lang.ExceptionInfo
                 (edit/set-attr doc "//book" :checked 1))))
  (testing "нет совпадений - без изменений"
    (is (identical? doc (edit/set-attr doc "//isbn" :x "y")))))
