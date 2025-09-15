(ns hoge
  "データ処理と変換のための関数型ユーティリティ集"
  (:require [clojure.string :as str]))

;; ===========================================
;; 純粋関数による商品データ処理パイプライン
;; ===========================================

(def sample-products
  "サンプル商品データ"
  [{:id 1 :name "MacBook Pro" :price 298000 :category :electronics :in-stock true}
   {:id 2 :name "富嶽三十六景" :price 15000 :category :art :in-stock true}
   {:id 3 :name "Clojure Programming" :price 4500 :category :book :in-stock false}
   {:id 4 :name "iPhone 15" :price 124800 :category :electronics :in-stock true}
   {:id 5 :name "源氏物語" :price 3200 :category :book :in-stock true}])

(defn apply-tax
  "価格に消費税を適用する純粋関数"
  [rate price]
  {:pre [(number? rate) (pos? rate) (number? price) (>= price 0)]
   :post [(number? %) (>= % price)]}
  (* price (+ 1 rate)))

(defn discount-by-category
  "カテゴリ別の割引率を返す"
  [category]
  (case category
    :electronics 0.10
    :book 0.15
    :art 0.05
    0))

(defn calculate-final-price
  "商品の最終価格を計算する高階関数"
  [{:keys [price category] :as product}]
  (let [discount-rate (discount-by-category category)
        discounted-price (* price (- 1 discount-rate))
        tax-rate 0.10]
    (-> discounted-price
        (apply-tax tax-rate)
        Math/round)))

(defn enrich-product
  "商品データに追加情報を付与する"
  [product]
  (assoc product
         :final-price (calculate-final-price product)
         :display-name (str/upper-case (:name product))))

;; ===========================================
;; 遅延シーケンスとトランスデューサー
;; ===========================================

(defn infinite-fibonacci
  "無限フィボナッチ数列を生成する遅延シーケンス"
  []
  (letfn [(fib [a b]
            (lazy-seq (cons a (fib b (+ a b)))))]
    (fib 0 1)))

(def process-products-xf
  "商品処理用のトランスデューサー"
  (comp
   (filter :in-stock)
   (map enrich-product)
   (filter #(< (:final-price %) 150000))))

(defn process-inventory
  "在庫商品を処理して条件に合うものを返す"
  [products]
  (sequence process-products-xf products))

;; ===========================================
;; 関数合成とパイプライン
;; ===========================================

(defn format-price
  "価格を日本円形式でフォーマット"
  [price]
  (str "¥" (format "%,d" price)))

(defn product->summary
  "商品をサマリー文字列に変換"
  [{:keys [display-name final-price category]}]
  (format "【%s】 %s - %s"
          (name category)
          display-name
          (format-price final-price)))

(defn generate-report
  "商品レポートを生成する関数パイプライン"
  [products]
  (->> products
       process-inventory
       (map product->summary)
       (str/join "\n")
       (str "=== 在庫商品レポート ===\n")))

;; ===========================================
;; 高階関数とカリー化
;; ===========================================

(defn create-filter-fn
  "フィルタ関数を生成する高階関数"
  [field predicate value]
  (fn [item]
    (predicate (get item field) value)))

(def expensive?
  "高額商品判定関数"
  (create-filter-fn :price > 100000))

(def electronics?
  "電子機器判定関数"
  (create-filter-fn :category = :electronics))

(defn combine-predicates
  "複数の述語関数を組み合わせる"
  [& predicates]
  (fn [item]
    (every? #(% item) predicates)))

;; ===========================================
;; メモ化とパフォーマンス最適化
;; ===========================================

(def memoized-final-price
  "計算結果をキャッシュする最終価格計算"
  (memoize calculate-final-price))

(defn parallel-process
  "大量データを並列処理"
  [products]
  (->> products
       (partition-all 100)
       (pmap #(doall (map enrich-product %)))
       (apply concat)))

;; ===========================================
;; 実行例とテスト
;; ===========================================

(defn demo
  "デモ実行関数"
  []
  (println "\n=== Clojure関数型プログラミングデモ ===\n")

  (println "1. 商品レポート生成:")
  (println (generate-report sample-products))

  (println "\n2. 高額電子機器の検索:")
  (let [filter-fn (combine-predicates expensive? electronics?)]
    (doseq [product (filter filter-fn sample-products)]
      (println "  -" (product->summary (enrich-product product)))))

  (println "\n3. フィボナッチ数列の最初の10個:")
  (println "  " (take 10 (infinite-fibonacci)))

  (println "\n4. トランスデューサーによる効率的な処理:")
  (println "  処理された商品数:" (count (process-inventory sample-products))))

;; REPLで (demo) を実行してデモを確認できます