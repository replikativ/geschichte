(ns geschichte.code.pdf
  "Reads the text of PDF files for `geschichte.code`.

  Optional. Requires `org.apache.pdfbox/pdfbox` (the `:pdf` alias).

  A PDF says where letters are, not what is a heading or a paragraph. This puts
  lines together to paragraphs, so that text which only moved to another line or
  page is the same as before. Names start with the path of the file. Its forms are

    :section   \"contract.pdf#4. Payment\", with the text up to the next heading.
               Headings are those of the outline (bookmarks) of the file, or else
               lines in larger or bold letters
    :document  \"contract.pdf\", the text before the first heading
    :page      \"scan.pdf#page-3\", instead of sections when no headings are found
    :field     \"form.pdf#field-Name\", a form field that is filled in
    :part      \"contract.pdf#headers\", what is repeated at the top or bottom of
               pages, and \"contract.pdf#comments\"

  Text in pictures is not read: the `:error` of a file names the pages that have
  only pictures. Recognise their text before, and commit that as a file of its
  own. Two columns, tables and formulas may be read in another order than one
  would. Pictures, drawings, attachments and signatures are only in `:parts`, by
  which `geschichte.code/diff` tells that they changed."
  (:require [clojure.string :as str])
  (:import [java.io InputStream]
           [java.util IdentityHashMap]
           [java.util.zip CRC32]
           [org.apache.pdfbox Loader]
           [org.apache.pdfbox.cos COSStream]
           [org.apache.pdfbox.io MemoryUsageSetting]
           [org.apache.pdfbox.pdmodel PDDocument PDPage PDResources]
           [org.apache.pdfbox.pdmodel.common PDNameTreeNode]
           [org.apache.pdfbox.pdmodel.common.filespecification PDComplexFileSpecification PDEmbeddedFile]
           [org.apache.pdfbox.pdmodel.encryption InvalidPasswordException]
           [org.apache.pdfbox.pdmodel.graphics.form PDFormXObject]
           [org.apache.pdfbox.pdmodel.graphics.image PDImageXObject]
           [org.apache.pdfbox.pdmodel.interactive.annotation PDAnnotation]
           [org.apache.pdfbox.pdmodel.interactive.digitalsignature PDSignature]
           [org.apache.pdfbox.pdmodel.interactive.documentnavigation.outline PDOutlineItem PDOutlineNode]
           [org.apache.pdfbox.pdmodel.interactive.form PDSignatureField PDTerminalField]
           [org.apache.pdfbox.text PDFTextStripper TextPosition]))

;; Files may come from anyone.
(def ^:private max-pages 5000)
(def ^:private max-characters 20000000)
(def ^:private max-drawings "That are used on all pages, also within others." 200000)
(def ^:private max-bytes "Unpacked, of all pages." (* 256 1024 1024))

(defn- refuse! [message] (throw (ex-info message {:type ::unreadable})))

;; ---------------------------------------------------------------------------
;; Lines

(defn- bold? [^TextPosition position]
  (boolean (some->> position .getFont .getName (re-find #"(?i)bold|black|heavy|semi"))))

(defn- lines
  "The lines of a document in the order of the file: their `:text`, `:page`,
  distance from the `:top`, `:style`, as `[size bold?]` of most letters, and
  whether one is the `:start` of a paragraph."
  [^PDDocument document]
  (let [found (volatile! (transient []))
        words (volatile! [])
        styles (volatile! {})
        top (volatile! nil)
        start? (volatile! true)
        characters (volatile! 0)
        drawings (volatile! 0)
        level (volatile! 0)
        count! (fn [counter limit n]
                 (when (> (long (vswap! counter + n)) (long limit)) (refuse! "Too much text")))
        end-line! (fn [page]
                    (let [text (str/trim (str/replace (str/join " " @words) #"[\s\u00a0]+" " "))]
                      (when (seq text)
                        (vswap! found conj! {:text text :page page :top @top :start @start?
                                             :style (key (apply max-key val @styles))})
                        (vreset! start? false))
                      (vreset! words []) (vreset! styles {}) (vreset! top nil)))
        stripper
        (proxy [PDFTextStripper] []
          ;; Drawings may use each other many times over.
          (increaseLevel [] (count! drawings max-drawings 1) (vswap! level inc))
          (decreaseLevel [] (vswap! level dec))
          (getLevel [] (int @level))
          (writeString
            ([_])
            ([^String text positions]
             (count! characters max-characters (count text))
             (vswap! words conj text)
             (doseq [^TextPosition position positions]
               (when-not @top (vreset! top (.getYDirAdj position)))
               (vswap! styles update [(Math/round (.getFontSizeInPt position)) (bold? position)] (fnil inc 0)))))
          (writeWordSeparator [])
          (writeLineSeparator [] (end-line! (.getCurrentPageNo ^PDFTextStripper this)))
          (writeParagraphStart [] (vreset! start? true))
          (writeParagraphEnd [])
          (writePageStart [])
          (writePageEnd []
            (end-line! (.getCurrentPageNo ^PDFTextStripper this))
            (vreset! start? true)))]
    (.getText ^PDFTextStripper stripper document)
    (persistent! @found)))

(defn- plain
  "Letters and digits only, to compare titles."
  [text]
  (str/trim (str/replace (str/lower-case text) #"[^\p{L}\p{N}]+" " ")))

(defn- running
  "`[headers others]` of the lines: headers and footers are the same at the top or
  bottom of several pages, but for the page number, here \"#\"."
  [lines]
  (let [outer (for [[_ on-page] (group-by :page lines)
                    :let [sorted (sort-by :top on-page)]
                    line (distinct (concat (take 2 sorted) (take-last 2 sorted)))]
                line)
        numbers #(re-seq #"(?<![\p{N}.,])\p{Nd}{1,4}(?![\p{N}]|[.,]\p{N})" %)
        ;; The first page need not have number 1.
        offsets (frequencies (for [{:keys [text page]} outer n (distinct (numbers text))]
                               (- (long (parse-long n)) (long page))))
        offset (long (if (seq offsets) (key (apply max-key val offsets)) 0))
        shape (fn [{:keys [^String text page]}]
                (let [number (str (+ (long page) offset))]
                  (if (some #{number} (numbers text))
                    (str/replace-first text (re-pattern (str "(?<![\\p{N}.,])" number "(?![\\p{N}])")) "#")
                    text)))
        pages (count (distinct (map :page lines)))
        repeated (into {} (for [[shape found] (group-by shape outer)
                                :let [on (count (distinct (map :page found)))]
                                :when (or (<= 3 on)
                                          ;; In a short document also at the same height.
                                          (and (= 2 on) (<= pages 4)
                                               (< (abs (- (double (:top (first found))) (double (:top (last found))))) 2.0)))]
                            [shape found]))
        header? (into #{} (mapcat val) repeated)]
    [(map key (sort-by (comp (juxt :page :top) first val) repeated))
     (into [] (remove header?) lines)]))

(defn- paragraphs
  "The text of lines, a line for each paragraph."
  [lines]
  (loop [^StringBuilder text (StringBuilder.) before nil [{:keys [start page] :as line} & more] lines]
    (if-not line
      (str text)
      (let [next-text (:text line)
            lower? (boolean (re-find #"^\p{Ll}" next-text))
            ;; A new page is no new paragraph if the sentence goes on.
            goes-on? (and before (not (:heading? before)) (not (:heading? line))
                          (if (= page (:page before))
                            (not start)
                            (and lower? (not (re-find #"[.!?:;]$" (:text before))))))]
        (cond
          (nil? before) nil
          (not goes-on?) (.append text "\n")
          ;; "agree-" "ment", but not "Ada-" "Marie" or "Kauf-" "und Mietvertrag".
          (and (re-find #"\p{L}[-\u00ad\u2010]$" (:text before)) (re-find #"^\p{L}" next-text)
               (not (re-find #"^(und|oder|bzw|and|or|to|et|ou)\b" next-text)))
          (when lower? (.setLength text (dec (.length text))))
          :else (.append text " "))
        (.append text ^String next-text)
        (recur text line more)))))

;; ---------------------------------------------------------------------------
;; Headings

(defn- outline
  "`[title page]` of the bookmarks, in their order. The page may be nil."
  [^PDDocument document]
  (let [pages (.getPages document)
        seen (IdentityHashMap.)
        walk (fn walk [^PDOutlineNode node depth]
               (mapcat (fn [^PDOutlineItem item]
                         (when-not (or (.put seen (.getCOSObject item) true) (> (long depth) 50))
                           (cons [(plain (str (.getTitle item)))
                                  (try (some->> (.findDestinationPage item document) (.indexOf pages) inc)
                                       (catch Exception _ nil))]
                                 (walk item (inc (long depth))))))
                       (take 20000 (.children node))))]
    (some->> (.getDocumentOutline (.getDocumentCatalog document))
             (#(walk % 0))
             (remove (comp str/blank? first))
             vec)))

(defn- titled
  "Where the titles of the outline are: `{line-index number-of-lines}`."
  [lines titles]
  (let [plains (mapv (comp plain :text) lines)
        first-on (reduce-kv (fn [m i {:keys [page]}] (if (m page) m (assoc m page i))) {} lines)
        ;; How many lines from i on are this title, nil if they are not.
        length (fn [title i]
                 (loop [n 1 text (plains i)]
                   (cond (= title text) n
                         (and (< n 4) (< (+ (long i) n) (count plains)) (str/starts-with? title (str text " ")))
                         (recur (inc n) (str text " " (plains (+ (long i) n)))))))]
    (second
     (reduce (fn [[from found] [title page]]
               (let [from (max (long from) (long (or (when page (first-on page)) 0)))
                     to (if page (or (first-on (+ 2 (long page))) (count lines)) (count lines))]
                 (if-let [[i n] (some (fn [i] (when-let [n (length title i)] [i n])) (range from (min (long to) (+ from 5000))))]
                   [(+ (long i) (long n)) (assoc found i n)]
                   [from found])))
             [0 {}] titles))))

(defn- larger
  "Lines that look like headings: `{line-index number-of-lines}`."
  [lines]
  (let [[size bold] (key (apply max-key val (reduce (fn [m {:keys [style text]}] (update m style (fnil + 0) (count text))) {} lines)))
        heading? (fn [{:keys [text style]}]
                   (let [[own-size own-bold] style]
                     (and (< 2 (count text) 150)
                          (re-find #"\p{L}{2}" text)
                          (or (> (long own-size) (long size))
                              (and own-bold (not bold) (= own-size size))))))
        ;; Within a paragraph, bold is for emphasis.
        first? (fn [{:keys [text style start] :as line}]
                 (and (heading? line)
                      (not (re-find #"^\p{Ll}" text))
                      (or start (> (long (first style)) (long size)))))]
    (loop [i 0 found {}]
      (if (>= i (count lines))
        found
        (let [{:keys [page style] :as line} (lines i)]
          (if-not (first? line)
            (recur (inc i) found)
            ;; A long one goes on in the next line.
            (let [n (count (take-while #(and (heading? %) (= page (:page %)) (= style (:style %)) (not (:start %)))
                                       (take 3 (subvec lines (inc i)))))]
              (recur (+ i 1 n) (assoc found i (inc n))))))))))

(defn- headings
  "`{line-index number-of-lines}`, nil if there are none to go by."
  [lines titles]
  (let [by-title (when (seq titles) (titled lines titles))]
    (if (and (<= 2 (count by-title)) (<= (* 0.6 (count titles)) (count by-title)))
      by-title
      (let [by-style (when (seq lines) (larger lines))]
        ;; Where much is large or bold it means something else.
        (when (and (<= 2 (count by-style)) (<= (reduce + (vals by-style)) (* 0.25 (count lines))))
          by-style)))))

;; ---------------------------------------------------------------------------
;; Forms

(defn- form [path kind name text]
  {:ns path :kind kind :name name :text text :keywords #{} :uses #{}
   :defines #{(if name (str path "#" name) path)}})

(defn- sections [path lines headings]
  (let [starts (sort (keys headings))
        before (subvec lines 0 (or (first starts) (count lines)))]
    (into (if (seq before) [(form path :document nil (paragraphs before))] [])
          (for [[from to] (map vector starts (concat (rest starts) [(count lines)]))
                :let [n (long (headings from))
                      title (-> (paragraphs (map #(dissoc % :start) (subvec lines from (+ (long from) n))))
                                (str/replace #"\s+" " "))]]
            (form path :section title
                  (paragraphs (cons (assoc (lines from) :text title :heading? true)
                                    (subvec lines (+ (long from) n) to))))))))

(defn- fields [path ^PDDocument document]
  (when-let [acro-form (.getAcroForm (.getDocumentCatalog document))]
    (for [field (take 20000 (.getFieldTree acro-form))
          :when (and (instance? PDTerminalField field) (not (instance? PDSignatureField field)))
          :let [value (try (.getValueAsString ^PDTerminalField field) (catch Exception _ nil))]
          ;; A box that is not ticked is "Off".
          :when (not (or (str/blank? value) (= "Off" value)))]
      (form path :field (str "field-" (.getFullyQualifiedName ^PDTerminalField field)) value))))

(defn- comments [^PDDocument document]
  (for [[i ^PDPage page] (map-indexed vector (.getPages document))
        ^PDAnnotation annotation (.getAnnotations page)
        :let [text (.getContents annotation)]
        :when (and (not (#{"Link" "Widget" "Popup"} (.getSubtype annotation))) (not (str/blank? text)))]
    (str "Page " (inc (long i)) ": " (str/trim text))))

;; ---------------------------------------------------------------------------
;; What is not read

(defn- update-digest!
  "Add what is in `in`. `left` is how many bytes there may be."
  [^CRC32 digest left ^InputStream in]
  (with-open [in in]
    (let [buffer (byte-array 65536)]
      (loop []
        (let [n (.read in buffer)]
          (when (pos? n)
            (when (neg? (long (vswap! left - n))) (refuse! "Too much in the file"))
            (.update digest buffer 0 n)
            (recur)))))))

(defn- pictures!
  "Add what the page draws from its resources to `digest`. Returns whether there
  is a picture."
  [^CRC32 digest left ^PDResources resources ^IdentityHashMap seen]
  (boolean
   (when resources
     (reduce (fn [picture? name]
               (let [object (try (.getXObject resources name) (catch Exception _ nil))
                     stream (when object (.getCOSObject object))]
                 (if (or (nil? stream) (.put seen stream true))
                   picture?
                   (do (update-digest! digest left (.createRawInputStream ^COSStream stream))
                       (or (instance? PDImageXObject object)
                           (and (instance? PDFormXObject object)
                                (pictures! digest left (.getResources ^PDFormXObject object) seen))
                           picture?)))))
             false (.getXObjectNames resources)))))

(defn- page-parts
  "`{:digest :picture?}` for each page."
  [^PDDocument document left]
  (vec (for [^PDPage page (.getPages document)
             :let [digest (CRC32.)]]
         (do (when-let [in (.getContents page)] (update-digest! digest left in))
             (let [picture? (pictures! digest left (.getResources page) (IdentityHashMap.))]
               {:digest (str (.getValue digest)) :picture? picture?})))))

(defn- attachments [^PDDocument document left]
  (let [walk (fn walk [^PDNameTreeNode node depth]
               (when (and node (< (long depth) 20))
                 (concat (.getNames node) (mapcat #(walk % (inc (long depth))) (.getKids node)))))]
    (into {} (for [[name ^PDComplexFileSpecification file]
                   (take 1000 (some-> (.getNames (.getDocumentCatalog document)) .getEmbeddedFiles (walk 0)))
                   :let [^PDEmbeddedFile embedded (when file (or (.getEmbeddedFileUnicode file) (.getEmbeddedFile file)))]
                   :when embedded
                   :let [digest (CRC32.)]]
               (do (update-digest! digest left (.createInputStream embedded))
                   [(str "attachment " (or (.getFilename file) name)) (str (.getValue digest))])))))

(defn- signatures [^PDDocument document]
  (into {} (map-indexed (fn [i ^PDSignature signature]
                          [(str "signature " (or (.getName signature) (inc (long i))))
                           (str (some-> (.getSignDate signature) .toInstant) " " (vec (.getByteRange signature)))]))
        (.getSignatureDictionaries document)))

;; ---------------------------------------------------------------------------

(defn- ranges
  "\"1-3, 7\""
  [numbers]
  (->> (reduce (fn [found n]
                 (if (= n (some-> (peek found) peek inc)) (conj (pop found) [(first (peek found)) n]) (conj found [n n])))
               [] numbers)
       (map (fn [[a b]] (if (= a b) a (str a "-" b))))
       (str/join ", ")))

(defn- read-document [path ^PDDocument document]
  (when (> (.getNumberOfPages document) (long max-pages)) (refuse! "Too many pages"))
  (let [left (volatile! max-bytes)
        pages (page-parts document left)
        attachments (attachments document left)
        found (lines document)
        [headers lines] (running found)
        written? (into #{} (map :page) found)
        unread (for [[i {:keys [picture?]}] (map-indexed vector pages)
                     :let [n (inc (long i))]
                     :when (and (not (written? n)) (or picture? (empty? found)))]
                 n)
        headings (headings lines (outline document))
        comments (comments document)]
    (cond->
     {:ns path
      :forms (-> (if headings
                   (sections path lines headings)
                   (mapv (fn [[page lines]] (form path :page (str "page-" page) (paragraphs lines)))
                         (sort-by key (group-by :page lines))))
                 (into (fields path document))
                 (cond-> (seq headers) (conj (form path :part "headers" (str/join "\n" headers)))
                         (seq comments) (conj (form path :part "comments" (str/join "\n" comments)))))
      :parts (into (merge attachments (signatures document))
                   (map-indexed (fn [i {:keys [digest]}] [(str "page " (inc (long i))) digest]))
                   pages)}
      (seq unread) (assoc :error (str "No text, only a picture, on page " (ranges unread) " of " (count pages))))))

(defn- read-pdf [path ^bytes payload]
  (let [document (try (Loader/loadPDF payload "" nil nil
                                      (.streamCache (MemoryUsageSetting/setupMainMemoryOnly max-bytes)))
                      (catch InvalidPasswordException _ (refuse! "Encrypted"))
                      (catch java.io.IOException e (refuse! (str "Not a PDF file, or damaged: " (ex-message e)))))]
    (with-open [^PDDocument document document]
      (read-document path document))))

(def reader
  "For the index: `(code/index! conn {:readers [code/clojure pdf/reader]})`, and
  for `geschichte.code/diff`."
  {:name :pdf :version 1 :extensions #{"pdf"} :max-bytes (* 25 1024 1024) :read read-pdf})
