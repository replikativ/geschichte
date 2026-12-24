(ns geschichte.code-pdf-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.code.pdf :as pdf]
            [geschichte.repo :as repo])
  (:import [java.io ByteArrayOutputStream]
           [org.apache.pdfbox.pdmodel PDDocument PDPage PDPageContentStream]
           [org.apache.pdfbox.pdmodel.common PDRectangle]
           [org.apache.pdfbox.pdmodel.font PDFont PDType1Font Standard14Fonts$FontName]))

(def ^:private plain (PDType1Font. Standard14Fonts$FontName/HELVETICA))
(def ^:private bold (PDType1Font. Standard14Fonts$FontName/HELVETICA_BOLD))

(defn- wrap [^PDFont font size width text]
  (reduce (fn [lines word]
            (let [longer (str (peek lines) " " word)]
              (if (and (seq lines) (< (* size 0.001 (.getStringWidth font longer)) width))
                (conj (pop lines) longer)
                (conj lines word))))
          [] (str/split text #" ")))

(defn- write-line! [^PDPageContentStream out ^PDFont font size x y ^String text]
  (doto out .beginText (.setFont font size) (.newLineAtOffset x y) (.showText text) .endText))

(defn- pdf
  "A PDF with `blocks`, each a string for a paragraph or `[:h title]`, over as many
  pages as it takes."
  ^bytes [blocks & [{:keys [header height] :or {height 400}}]]
  (with-open [document (PDDocument.)]
    (let [out (volatile! nil) y (volatile! 0) n (volatile! 0)
          new-page! (fn []
                      (when @out (.close ^PDPageContentStream @out))
                      (let [page (PDPage. (PDRectangle. 400 height))]
                        (.addPage document page)
                        (vreset! out (PDPageContentStream. document page))
                        (vswap! n inc)
                        (when header
                          (write-line! @out plain 8 50 (- height 20) header)
                          (write-line! @out plain 8 180 20 (str "Page " @n)))
                        (vreset! y (- height 60))))]
      (new-page!)
      (doseq [block blocks]
        (let [[font size text] (if (vector? block) [bold 14 (second block)] [plain 10 block])]
          (doseq [line (wrap font size 300 text)]
            (when (< @y 50) (new-page!))
            (write-line! @out font size 50 @y line)
            (vswap! y - (* 1.2 size)))
          (vswap! y - 10)))
      (.close ^PDPageContentStream @out)
      (let [bytes (ByteArrayOutputStream.)] (.save document bytes) (.toByteArray bytes)))))

(def ^:private words
  (str "The Supplier shall provide the Services with reasonable care and in accordance with the Order "
       "and shall tell the Customer without delay when it becomes aware of anything that may keep it from doing so. "))

(defn- contract [& [extra rate]]
  [[:h "Services Agreement"] "Between Ada and Grace."
   [:h "1. Services"] (str extra words words) (str words words)
   [:h "2. Payment"] (str "The rate is " (or rate 100) " per hour. " words)
   [:h "3. Term"] (str words words) (str "Until the end of the year. " words)])

(deftest text-that-only-moved-is-the-same
  (let [diff (fn [before after]
               (code/diff "x.pdf" before after {:readers [pdf/reader]}))
        options {:header "Confidential"}
        before (pdf (contract) options)]
    (testing "to other lines and pages"
      (is (= ["1. Services"]
             (map :name (:changes (diff before (pdf (contract "Except on public holidays and on days before them. ") options)))))))
    (testing "on pages of another size"
      (is (= [] (:changes (diff before (pdf (contract) (assoc options :height 550)))))))
    (testing "an edit is one change"
      (let [{:keys [changes parts]} (diff before (pdf (contract nil 120) options))]
        (is (= [["2. Payment" true true]]
               (map (juxt :name #(str/includes? (:before %) "is 100 per") #(str/includes? (:after %) "is 120 per")) changes)))
        (is (= 1 (count parts)))))))

(deftest history-of-a-section
  (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write :keep-history? true :commit-graph? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg) readers [code/clojure pdf/reader]
          commit! (fn [message bytes]
                    (repo/write! conn "contract.pdf" bytes)
                    (repo/stage-all! conn)
                    (repo/commit! conn {:message message :author "Ada"}))]
      (try
        (repo/init! conn)
        (commit! "Draft" (pdf (contract)))
        (commit! "Holidays" (pdf (contract "Except on public holidays. ")))
        (commit! "Raise the rate" (pdf (contract "Except on public holidays. " 120)))
        (code/index! conn {:readers readers})
        (is (= ["Draft" "Raise the rate"] (map :message (code/history @conn "contract.pdf#2. Payment" {:readers readers}))))
        (is (= ["Draft" "Holidays"] (map :message (code/history @conn "contract.pdf#1. Services" {:readers readers}))))
        (finally (d/release conn) (d/delete-database cfg))))))
