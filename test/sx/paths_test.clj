(ns sx.paths-test
  (:require [clojure.test :refer [deftest is testing]]
            [sx.format :as fmt]
            [sx.paths :as paths]))

(def multi-parent
  (fmt/parse
   (str "(:catalog"
        "  (:section {:name \"A\"}"
        "    (:book {:id \"b1\"} (:title \"Первая\")))"
        "  (:section {:name \"B\"}"
        "    (:book {:id \"b2\"} (:title \"Вторая\"))"
        "    (:book {:id \"b3\"} (:title \"Третья\"))))")))

(def catalog
  (fmt/parse
   (str "(:catalog {:version \"1.0\"}"
        "  (:book {:id \"b1\" :lang \"en\"}"
        "    (:title \"SICP\") (:author \"Abelson\") (:price {:currency \"RUB\"} \"1200\"))"
        "  (:book {:id \"b2\" :lang \"ru\"}"
        "    (:title \"ICP\") (:author \"Абельсон\") (:price {:currency \"RUB\"} \"1500\")))")))

(deftest compile-path-test
  (testing "шаги пути"
    (is (= {:absolute? true
            :steps [{:scope :child :tag :catalog :conds []}
                    {:scope :child :tag :book
                     :conds [{:kind :attr-eq :name :lang :value "en"}
                             {:kind :pos :n 2}]}]}
           (paths/compile-path "/catalog/book[@lang=\"en\"][2]")))
    (is (= {:absolute? true
            :steps [{:scope :descendant :tag :title :conds []}]}
           (paths/compile-path "//title"))))
  (testing "все виды условий"
    (is (= [{:kind :attr-has :name :id}] (:conds (first (:steps (paths/compile-path "book[@id]"))))))
    (is (= [{:kind :child-has :tag :price}] (:conds (first (:steps (paths/compile-path "book[price]"))))))
    (is (= [{:kind :last}] (:conds (first (:steps (paths/compile-path "book[last()]"))))))))

(deftest select-test
  (testing "путь от корня и относительный"
    (is (= [:book :book] (mapv fmt/tag (paths/select catalog "/catalog/book"))))
    (is (= [:title :title] (mapv fmt/tag (paths/select catalog "book/title"))))
    (is (= 2 (count (paths/select catalog "/catalog/book/title")))))
  (testing "любая глубина"
    (is (= 2 (count (paths/select catalog "//title"))))
    (is (= 2 (count (paths/select catalog "//price")))))
  (testing "условия"
    (is (= ["b1"] (mapv #(get (fmt/attrs %) :id)
                        (paths/select catalog "//book[@lang=\"en\"]"))))
    (is (= 2 (count (paths/select catalog "//book[@id]"))))
    (is (= 2 (count (paths/select catalog "//book[price]"))))
    (is (= ["b2"] (mapv #(get (fmt/attrs %) :id)
                        (paths/select catalog "//book[2]"))))
    (is (= ["b2"] (mapv #(get (fmt/attrs %) :id)
                        (paths/select catalog "//book[last()]"))))
    (is (= ["b1"] (mapv #(get (fmt/attrs %) :id)
                        (paths/select catalog "//book[ @lang = \"en\" ]"))))))

(deftest global-position-test
  (testing "//book[2] — вторая книга документа"
    (let [found (paths/select multi-parent "//book[2]")]
      (is (= 1 (count found)))
      (is (= "b2" (get (fmt/attrs (first found)) :id)))))
  (testing "все книги по порядку документа"
    (is (= ["b1" "b2" "b3"]
           (mapv #(get (fmt/attrs %) :id) (paths/select multi-parent "//book"))))))

(deftest select1-exists-test
  (is (= "SICP" (fmt/text-content (paths/select1 catalog "//book[1]/title"))))
  (is (nil? (paths/select1 catalog "//isbn")))
  (is (false? (paths/exists? catalog "//isbn")))
  (is (true? (paths/exists? catalog "//title")))
  (testing "нет совпадений"
    (is (= [] (paths/select catalog "//isbn")))))

(deftest path-errors-test
  (testing "некорректный запрос"
    (try
      (paths/select catalog "//book[@id=]")
      (is false "должно было бросить")
      (catch clojure.lang.ExceptionInfo e
        (is (re-find #"@id=" (.getMessage e)))
        (is (= "[@id=]" (:fragment (ex-data e))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"неподдерживаемое условие"
                          (paths/select catalog "//book[count()]")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"пустой сегмент"
                          (paths/select catalog "/catalog//")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"некорректный тег"
                          (paths/select catalog "/catalog/1book")))))
