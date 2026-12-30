(ns sx.html-test
  (:require [clojure.test :refer [deftest is testing]]
            [sx.format :as fmt]
            [sx.html :as html]))

(def book
  (fmt/parse "(:book {:id \"b1\"} (:title \"SICP\") (:author \"Abelson\"))"))

(def rules-title
  {:title (fn [n _ctx] [:h3 (fmt/text-content n)])})

(deftest default-template-test
  (testing "нет правила — тег отбрасывается"
    (is (= [[:h3 "SICP"] ["Abelson"]]
           (html/transform book rules-title)))
    (is (= "<h3>SICP</h3>Abelson"
           (html/->html (html/transform book rules-title))))))

(deftest rules-test
  (testing "правило получает узел и контекст и само решает про детей"
    (let [rules (atom nil)]
      (reset! rules
              {:title (fn [n _ctx] [:h3 (fmt/text-content n)])
               :book (fn [n ctx]
                       (into [:div {:class "book"}]
                             (map #(html/transform % @rules ctx)
                                  (fmt/children n))))})
      (is (= "<div class=\"book\"><h3>SICP</h3>Abelson</div>"
             (html/->html (html/transform book @rules))))))
  (testing "ctx содержит :root и :parent"
    (let [seen (atom nil)
          root (fmt/parse "(:catalog (:book (:title \"x\")))")
          rules {:title (fn [n ctx]
                          (reset! seen ctx)
                          [:h3 (fmt/text-content n)])}]
      (html/transform root rules)
      (is (= root (:root @seen)))
      (is (= :book (:tag (:parent @seen)))))))

(deftest html-output-test
  (testing "текст экранируется"
    (let [rules {:p (fn [n _ctx] [:p (fmt/text-content n)])}]
      (is (= "<p>a &lt; b &amp; c</p>"
             (html/->html (html/transform
                           (fmt/parse "(:p \"a < b & c\")") rules))))))
  (testing "без правила тег отбрасывается, текст остается"
    (is (= "a &lt; b"
           (html/->html (html/transform
                         (fmt/parse "(:p \"a < b\")") {})))))
  (testing "атрибуты печатаются"
    (is (= "<div id=\"x\">t</div>"
           (html/->html [:div {:id "x"} "t"]))))
  (testing "вложенные векторы-фрагменты"
    (is (= "<h1>t</h1>rest"
           (html/->html [[:h1 "t"] "rest"]))))
  (testing "hiccup-сокращение класса и id в теге"
    (is (= "<div class=\"book\">t</div>"
           (html/->html [:div.book "t"])))
    (is (= "<span class=\"author extra\" id=\"main\">t</span>"
           (html/->html [:span.author#main {:class "extra"} "t"])))
    (is (= "</div>"
           (html/close-tag :div.book))))
  (testing "вектор детей и (:rules ctx) - как в примере из README"
    (let [rules {:book (fn [n ctx]
                         [:div.book (html/transform (fmt/children n) (:rules ctx))])
                 :title (fn [n _ctx] [:h3 (fmt/text-content n)])}]
      (is (= "<div class=\"book\"><h3>SICP</h3>Abelson</div>"
             (html/->html (html/transform book rules)))))))

(deftest escape-text-test
  (is (= "&lt;b&gt; &amp; &quot;q&quot;"
         (html/escape-text "<b> & \"q\""))))
