(ns sx.format-test
  (:require [clojure.test :refer [deftest is testing]]
            [sx.format :as fmt]))

(def doc-text
  "(:catalog {:version \"1.0\"}
    (:book {:id \"b1\" :lang \"en\"}
      (:title \"SICP\")
      (:author \"Abelson\")
      (:price {:currency \"RUB\"} \"1200\")))")

(deftest accessors-test
  (let [n (fmt/make-element :book {:id "b1"} ["текст"])]
    (is (= :book (fmt/tag n)))
    (is (= {:id "b1"} (fmt/attrs n)))
    (is (= ["текст"] (fmt/children n)))
    (is (fmt/element? n))
    (is (not (fmt/element? "текст")))))

(deftest text-content-test
  (testing "текст всего поддерева, включая вложенные элементы"
    (let [doc (fmt/parse "(:p \"до \" (:b \"жирный\") \" после\")")]
      (is (= "до жирный после" (fmt/text-content doc)))))
  (testing "готовый фрагмент HTML читается как его текст"
    (is (= "SICP" (fmt/text-content [:h3 "SICP"])))))

(deftest parse-test
  (let [doc (fmt/parse doc-text)]
    (is (= :catalog (fmt/tag doc)))
    (is (= {:version "1.0"} (fmt/attrs doc)))
    (is (= [:book] (mapv fmt/tag (fmt/children doc))))
    (let [book (first (fmt/children doc))]
      (is (= {:id "b1" :lang "en"} (fmt/attrs book)))
      (is (= [:title :author :price] (mapv fmt/tag (fmt/children book))))
      (let [title (first (fmt/children book))]
        (is (= ["SICP"] (fmt/children title)))
        (is (every? string? (fmt/children title)))))))

(deftest emit-roundtrip-test
  (testing "parse (emit tree) = tree"
    (let [doc (fmt/parse doc-text)]
      (is (= doc (fmt/parse (fmt/emit doc))))))
  (testing "emit печатает ту же запись"
    (is (= "(:book {:id \"b1\"} (:title \"SICP\"))"
           (fmt/emit (fmt/parse "(:book {:id \"b1\"} (:title \"SICP\"))")))))
  (testing "пустые атрибуты не печатаются"
    (is (= "(:br)" (fmt/emit (fmt/make-element :br))))))

(deftest parse-errors-test
  (testing "несовпадающая скобка - исключение с номером строки"
    (try
      (fmt/parse "(:a\n  :b))")
      (is false "должно было бросить")
      (catch clojure.lang.ExceptionInfo e
        (is (re-find #"строка \d+" (.getMessage e))))))
  (testing "незакрытая скобка"
    (try
      (fmt/parse "(:a\n  (:b)")
      (is false "должно было бросить")
      (catch clojure.lang.ExceptionInfo e
        (is (re-find #"строка \d+" (.getMessage e))))))
  (testing "лишний текст после документа"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"лишний текст"
                          (fmt/parse "(:a) (:b)"))))
  (testing "документ должен быть списком"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"должен быть элементом"
                          (fmt/parse "42"))))
  (testing "тег - ключевое слово без пространства имен"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"тег должен быть ключевым словом"
                          (fmt/parse "(\"book\" \"x\")")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"тег должен быть ключевым словом"
                          (fmt/parse "(:ns/book \"x\")"))))
  (testing "ребенок - только строка или элемент, путь до узла в сообщении"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"/catalog/book: ребенок"
                          (fmt/parse "(:catalog (:book 42))")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"map среди детей"
                          (fmt/parse "(:catalog (:book \"x\" {:id \"y\"}))"))))
  (testing "значения атрибутов - строки"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #":lang должно быть строкой"
                          (fmt/parse "(:book {:lang 5})"))))
  (testing "номер строки после комментария не двоится"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"строка 4: не закрыта скобка"
                          (fmt/parse "(:a\n ; комментарий\n (:b)\n"))))
  (testing "путь до узла с неверным тегом - сам тег, а не его первый символ"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"/catalog/\"book\": тег должен быть ключевым словом"
                          (fmt/parse "(:catalog (\"book\" \"x\"))"))))
  (testing "лишний текст после документа - на его собственной строке"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"строка 3: лишний текст"
                          (fmt/parse "(:catalog)\n\n(:book)"))))
  (testing "комментарии и запятые в документе не ломают чтение"
    (is (= ["x"] (fmt/children (fmt/parse "; привет\n(:a, ;; хвост\n \"x\")"))))))
