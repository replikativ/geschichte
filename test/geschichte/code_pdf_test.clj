(ns geschichte.code-pdf-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.code.pdf :as pdf]
            [geschichte.repo :as repo])
  (:import [java.awt.image BufferedImage]
           [java.io ByteArrayInputStream ByteArrayOutputStream]
           [org.apache.pdfbox.cos COSDictionary COSName COSStream]
           [org.apache.pdfbox.pdmodel PDDocument PDDocumentNameDictionary PDEmbeddedFilesNameTreeNode
            PDPage PDPageContentStream PDResources]
           [org.apache.pdfbox.pdmodel.common PDRectangle PDStream]
           [org.apache.pdfbox.pdmodel.common.filespecification PDComplexFileSpecification PDEmbeddedFile]
           [org.apache.pdfbox.pdmodel.encryption AccessPermission StandardProtectionPolicy]
           [org.apache.pdfbox.pdmodel.font PDFont PDType1Font Standard14Fonts$FontName]
           [org.apache.pdfbox.pdmodel.graphics.form PDFormXObject]
           [org.apache.pdfbox.pdmodel.graphics.image LosslessFactory]
           [org.apache.pdfbox.pdmodel.interactive.annotation PDAnnotationText]
           [org.apache.pdfbox.pdmodel.interactive.documentnavigation.outline PDDocumentOutline PDOutlineItem]
           [org.apache.pdfbox.pdmodel.interactive.form PDAcroForm PDTextField]))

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
  pages as it takes. `change!` is called with the document at the end."
  ^bytes [blocks & [{:keys [header change! height] :or {height 400}}]]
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
      (when change! (change! document))
      (let [bytes (ByteArrayOutputStream.)] (.save document bytes) (.toByteArray bytes)))))

(defn- read-file [bytes] ((:read pdf/reader) "x.pdf" bytes))
(defn- texts [{:keys [forms]}] (into {} (map (juxt :name :text)) forms))

(def ^:private words
  (str "The Supplier shall provide the Services with reasonable care and in accordance with the Order "
       "and shall tell the Customer without delay when it becomes aware of anything that may keep it from doing so. "))

(defn- contract [& [extra rate]]
  [[:h "Services Agreement"] "Between Ada and Grace."
   [:h "1. Services"] (str extra words words) (str words words)
   [:h "2. Payment"] (str "The rate is " (or rate 100) " per hour. " words)
   [:h "3. Term"] (str words words) (str "Until the end of the year. " words)])

(deftest sections-of-a-document
  (let [found (read-file (pdf (contract) {:header "Confidential"}))]
    (is (= [[:section "Services Agreement"] [:section "1. Services"] [:section "2. Payment"] [:section "3. Term"]
            [:part "headers"]]
           (map (juxt :kind :name) (:forms found))))
    (testing "are what was written, without line ends and page numbers"
      (is (= (str "2. Payment\nThe rate is 100 per hour. " (str/trim words)) ((texts found) "2. Payment")))
      (is (= (str/join "\n" ["1. Services" (str/trim (str words words)) (str/trim (str words words))])
             ((texts found) "1. Services")))
      (is (= "Confidential\nPage #" ((texts found) "headers"))))
    (is (= #{"x.pdf#2. Payment"} (:defines (nth (:forms found) 2))))
    (is (nil? (:error found)))))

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

(deftest words-divided-at-the-end-of-a-line
  (let [lines (fn [& lines]
                (pdf [] {:change! (fn [^PDDocument document]
                                    (with-open [out (PDPageContentStream. document (.getPage document 0))]
                                      (doseq [[i line] (map-indexed vector lines)]
                                        (write-line! out plain 10 50 (- 300 (* 12 (long i))) line))))}))]
    (is (= "The agreement of Ada-Marie on sale- and rental contracts"
           ((texts (read-file (lines "The agree-" "ment of Ada-" "Marie on sale-" "and rental contracts"))) "page-1")))))

(deftest headers-are-not-what-is-counted
  (let [pages (fn [& footers]
                (pdf [] {:change! (fn [^PDDocument document]
                                    (doseq [[i footer] (map-indexed vector footers)
                                            :let [page (if (zero? (long i))
                                                         (.getPage document 0)
                                                         (doto (PDPage. (PDRectangle. 400 400)) (#(.addPage document %))))]]
                                      (with-open [out (PDPageContentStream. document page)]
                                        (write-line! out plain 10 50 300 (str "Text " (nth ["one" "two" "three"] i)))
                                        (write-line! out plain 10 50 50 footer))))}))]
    (is (= {"page-1" "Text one" "page-2" "Text two" "page-3" "Text three" "headers" "Page # of 9"}
           (texts (read-file (pages "Page 7 of 9" "Page 8 of 9" "Page 9 of 9")))))
    (is (= ["Text one\nTotal 100" "Text two\nTotal 250" "Text three\nTotal 300"]
           (map :text (:forms (read-file (pages "Total 100" "Total 250" "Total 300"))))))))

(deftest an-outline-has-the-headings
  (let [outline! (fn [titles]
                   (fn [^PDDocument document]
                     (let [outline (PDDocumentOutline.)]
                       (doseq [title titles]
                         (.addLast outline (doto (PDOutlineItem.) (.setTitle title) (.setDestination (.getPage document 0)))))
                       (.setDocumentOutline (.getDocumentCatalog document) outline))))
        names (fn [titles]
                (map :name (:forms (read-file (pdf ["Scope" "It is about this." "Terms of use" "They are these."]
                                                   {:change! (outline! titles)})))))]
    (is (= ["Scope" "Terms of use"] (names ["Scope" "TERMS OF USE"])))
    (is (= ["page-1"] (names ["Something" "Else" "Entirely" "Scope"])) "that are not in the text are no use")))

(deftest pages-without-text
  (let [picture! (fn [^PDDocument document]
                   (let [page (PDPage.)]
                     (.addPage document page)
                     (with-open [out (PDPageContentStream. document page)]
                       (.drawImage out (LosslessFactory/createFromImage document (BufferedImage. 9 9 BufferedImage/TYPE_INT_RGB)) 0. 0.))))
        found (read-file (pdf ["Some text"] {:change! picture!}))]
    (is (= {"page-1" "Some text"} (texts found)))
    (is (= "No text, only a picture, on page 2 of 2" (:error found)))))

(deftest what-else-is-in-a-file
  (let [change! (fn [value attachment]
                  (fn [^PDDocument document]
                    (let [form (PDAcroForm. document)
                          field (doto (PDTextField. form) (.setPartialName "Name"))
                          file (doto (PDComplexFileSpecification.) (.setFile "data.xml")
                                     (.setEmbeddedFile (PDEmbeddedFile. document (ByteArrayInputStream. (.getBytes ^String attachment)))))
                          tree (doto (PDEmbeddedFilesNameTreeNode.) (.setNames {"data.xml" file}))
                          note (doto (PDAnnotationText.) (.setContents "Is this right?") (.setRectangle (PDRectangle. 10 10)))]
                      ;; Setting it through the field would draw it, which needs a font.
                      (.setItem (.getCOSObject field) COSName/V (org.apache.pdfbox.cos.COSString. ^String value))
                      (.setFields form [field])
                      (.setAcroForm (.getDocumentCatalog document) form)
                      (.setNames (.getDocumentCatalog document)
                                 (doto (PDDocumentNameDictionary. (.getDocumentCatalog document)) (.setEmbeddedFiles tree)))
                      (.setAnnotations (.getPage document 0) [note]))))
        file (fn [value attachment] (pdf ["Some text"] {:change! (change! value attachment)}))]
    (is (= {"page-1" "Some text" "field-Name" "Ada" "comments" "Page 1: Is this right?"} (texts (read-file (file "Ada" "<a/>")))))
    (is (= {:changes [{:kind :field :name "field-Name" :defines ["x.pdf#field-Name"] :before "Ada" :after "Grace"}]
            :affected [] :parts ["attachment data.xml"]}
           (code/diff "x.pdf" (file "Ada" "<a/>") (file "Grace" "<b/>") {:readers [pdf/reader]})))))

(deftest files-that-are-refused
  (let [refused (fn [bytes] (try (read-file bytes) nil (catch clojure.lang.ExceptionInfo e (ex-message e))))
        content! (fn [^PDDocument document ^COSStream stream ^String text]
                   (with-open [out (.createOutputStream stream COSName/FLATE_DECODE)] (.write out (.getBytes text))) document)]
    (is (= "Encrypted"
           (refused (pdf ["Secret"] {:change! (fn [^PDDocument document]
                                                (.protect document (StandardProtectionPolicy. "owner" "user" (AccessPermission.))))}))))
    (is (str/starts-with? (refused (.getBytes "no PDF")) "Not a PDF file"))
    (testing "drawings that use each other many times"
      (is (= "Too much text"
             (refused (pdf ["x"] {:change! (fn [^PDDocument document]
                                             (let [drawing (fn [inner]
                                                             (let [form (PDFormXObject. document) resources (PDResources.)]
                                                               (.setResources form resources)
                                                               (.setBBox form (PDRectangle. 9 9))
                                                               (when inner (.put resources (COSName/getPDFName "X") ^PDFormXObject inner))
                                                               (content! document (.getCOSObject form) (if inner (str/join (repeat 20 "/X Do ")) "q Q"))
                                                               form))
                                                   form (nth (iterate drawing (drawing nil)) 12)]
                                               (with-open [out (PDPageContentStream. document (.getPage document 0))]
                                                 (.drawForm out form))))})))))
    (testing "a few bytes that unpack to many"
      (is (= "Too much in the file"
             (refused (pdf ["x"] {:change! (fn [^PDDocument document]
                                             (let [stream (PDStream. document)]
                                               (with-open [out (.createOutputStream (.getCOSObject stream) COSName/FLATE_DECODE)]
                                                 (let [blank (byte-array (* 1024 1024) (byte 32))] (dotimes [_ 300] (.write out blank))))
                                               (.setContents (.getPage document 0) stream)))})))))))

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
