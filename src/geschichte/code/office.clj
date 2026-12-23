(ns geschichte.code.office
  "Reads the files of Word, Excel and PowerPoint (.docx, .xlsx, .pptx) and of
  LibreOffice (.odt, .ods, .odp) for `geschichte.code`: what they say, not how
  they look. Needs only the JDK. Templates and files with macros are read too.

  Names start with the path of the file. Its forms are

    Excel       cells, \"budget.xlsx#Sheet1!B3\", of kind `:value`, or `:formula`
                with a text like \"=SUM(B1:B2)\"; and `:name`s of cells,
                \"budget.xlsx#TaxRate\". Formulas use the cells and names in them.
    Word        `:section`s, \"report.docx#Heading\", with the text up to the next
                heading; the `:document` before the first, \"report.docx\"; and
                `:part`s like \"report.docx#comments\" or \"report.docx#footnotes\"
    PowerPoint  `:slide`s, \"talk.pptx#slide-256\", with their notes. The number
                is that of the slide itself: it stays when slides move.
                Slides of LibreOffice go by name, \"talk.odp#page1\".

  Formulas of LibreOffice are shown and named as Excel writes them,
  \"=SUM(Sheet1!B1:B2)\" for \"of:=SUM([$Sheet1.B1:.B2])\".

  Formulas are read, not computed. Pictures, charts, formatting and macros are
  only in `:parts`, by which `geschichte.code/diff` tells that they changed."
  (:refer-clojure :exclude [descendants])
  (:require [clojure.string :as str])
  (:import [java.io InputStream]
           [java.nio.file Files OpenOption]
           [java.nio.file.attribute FileAttribute]
           [java.util.zip ZipEntry ZipException ZipFile]
           [javax.xml.stream XMLInputFactory XMLStreamConstants XMLStreamException
            XMLStreamReader]))

(def ^:private max-entries 10000)
(def ^:private max-unpacked-bytes
  "Of all XML in a file."
  (* 256 1024 1024))
(def ^:private max-indexed-cells
  "With more, only formulas, names and text are read, and no more of them."
  5000)
(def ^:private max-cells 500000)
(def ^:private max-range-cells
  "A larger range is used as one name, \"Sheet1!A1:A9999\"."
  500)

(defn- refuse! [message] (throw (ex-info message {:type ::unreadable})))

;; ---------------------------------------------------------------------------
;; Packages

(defn- with-package
  "Call `f` with the ZIP file `payload`. By its directory, since
  `ZipInputStream` refuses the Zip64 entries some programs write."
  [^bytes payload f]
  ;; Only the user can read what `Files` creates.
  (let [file (Files/createTempFile "geschichte-office" ".zip" (make-array FileAttribute 0))]
    (try
      (Files/write file payload ^"[Ljava.nio.file.OpenOption;" (make-array OpenOption 0))
      (with-open [zip (ZipFile. (.toFile file))]
        (when (> (.size zip) (long max-entries)) (refuse! "Too many parts"))
        (f zip))
      (catch ZipException _ (refuse! "Not an Office file, or encrypted"))
      (finally (Files/deleteIfExists file)))))

(def ^:private bookkeeping
  "Parts that programs rewrite on every save."
  #"docProps/.*|.*calcChain\.xml|meta\.xml|settings\.xml|Thumbnails/.*|META-INF/manifest\.xml")

(defn- parts
  "A digest for each part that is not `bookkeeping`."
  [^ZipFile zip]
  (into {} (for [^ZipEntry entry (enumeration-seq (.entries zip))
                 :when (not (or (.isDirectory entry)
                                (re-matches bookkeeping (.getName entry))))]
             [(.getName entry) (str (.getSize entry) "-" (.getCrc entry))])))

(defn- part-key
  "Parts are the same in any case, and some programs write \"xl\\workbook.xml\"."
  [name]
  (str/lower-case (str/replace name "\\" "/")))

(defn- entries [^ZipFile zip]
  (into {} (map (fn [^ZipEntry entry] [(part-key (.getName entry)) entry])) (enumeration-seq (.entries zip))))

(defn- entry ^ZipEntry [package part] (get (:entries package) (part-key part)))

(defn- limited
  "`in`, failing when more than what is `left` was read from it."
  ^InputStream [^InputStream in left]
  (let [count! (fn [n] (when (and (pos? n) (neg? (vswap! left - n))) (refuse! "Too large when unpacked")) n)]
    (proxy [InputStream] []
      (read
        ([] (let [b (.read in)] (when-not (neg? b) (count! 1)) b))
        ([buffer] (int (count! (.read in ^bytes buffer))))
        ([buffer offset length] (int (count! (.read in ^bytes buffer (int offset) (int length))))))
      (close [] (.close in)))))

(def ^:private ^XMLInputFactory xml
  (doto (XMLInputFactory/newDefaultFactory)
    (.setProperty XMLInputFactory/SUPPORT_DTD false)
    (.setProperty XMLInputFactory/IS_SUPPORTING_EXTERNAL_ENTITIES false)
    (.setProperty XMLInputFactory/IS_COALESCING true)
    ;; Without DTDs these only limit how much text with "&amp;" there may be.
    (.setProperty "jdk.xml.maxGeneralEntitySizeLimit" "0")
    (.setProperty "jdk.xml.totalEntitySizeLimit" "0")))

(defn- start
  "The element that `in` is at the start of, as `{:tag :attributes}` with local
  names. Relationship ids are under `:rel`."
  [^XMLStreamReader in]
  {:tag (.getLocalName in)
   :attributes (into {} (for [i (range (.getAttributeCount in))
                              :let [relationship? (some-> (.getAttributeNamespace in i)
                                                          (str/ends-with? "/relationships"))]]
                          [(if (and relationship? (= "id" (.getAttributeLocalName in i)))
                             :rel (.getAttributeLocalName in i))
                           (.getAttributeValue in i)]))})

(defn- element
  "Like `start`, with the `:content` up to its end."
  [^XMLStreamReader in]
  (let [opened (start in)]
    (loop [content []]
      (let [event (.next in)]
        (cond
          (= event XMLStreamConstants/START_ELEMENT)
          (let [child (element in)]
            ;; The same again, for programs that do not know the first choice.
            (recur (if (= "Fallback" (:tag child)) content (conj content child))))
          (= event XMLStreamConstants/END_ELEMENT) (assoc opened :content content)
          (= event XMLStreamConstants/CHARACTERS) (recur (conj content (.getText in)))
          :else (recur content))))))

(defn- elements
  "Reduce over the outermost elements of a part whose tag is in `tags`. Holds one
  of them at a time. A part that is missing has none. Of tags in `starts` only
  the start is given, before the elements inside."
  [{:keys [^ZipFile zip left] :as package} part tags f init & [starts]]
  (if-let [entry (entry package part)]
    (with-open [in (limited (.getInputStream zip entry) left)]
      (let [reader (.createXMLStreamReader xml in)]
        (try
          (loop [result init]
            (cond
              (not (.hasNext reader)) result
              (not= XMLStreamConstants/START_ELEMENT (.next reader)) (recur result)
              (= "Fallback" (.getLocalName reader)) (do (element reader) (recur result))
              (tags (.getLocalName reader)) (recur (f result (element reader)))
              (some-> starts (contains? (.getLocalName reader))) (recur (f result (start reader)))
              :else (recur result)))
          (catch XMLStreamException e
            (if-let [cause (.getNestedException e)] (throw cause) (refuse! (str "Invalid XML in " part))))
          (finally (.close reader)))))
    init))

(defn- all [package part tag] (elements package part #{tag} conj []))

;; ---------------------------------------------------------------------------
;; Elements

(defn- children [element tag] (filter #(= tag (:tag %)) (:content element)))
(defn- child [element tag] (first (children element tag)))
(defn- attribute [element name] (get (:attributes element) name))
(defn- descendants [element tag] (filter #(= tag (:tag %)) (tree-seq map? :content element)))
(defn- content [element] (apply str (filter string? (:content element))))

(defn- text
  "The text of runs. What a tracked change deleted is not in it."
  [element]
  (apply str (for [{:keys [tag] :as node} (filter map? (tree-seq #(and (map? %) (not= "rPh" (:tag %)))
                                                                 :content element))]
               (case tag "t" (content node) "tab" "\t" ("br" "cr") "\n" ""))))

(defn- relations
  "`{id target}` of a part, with targets inside the package as full names."
  [package part]
  (let [[_ folder file] (re-matches #"(.*/)?([^/]+)" part)]
    (into {}
          (for [r (all package (str folder "_rels/" file ".rels") "Relationship")
                :let [target (attribute r "Target")]]
            [(attribute r "Id")
             (cond (= "External" (attribute r "TargetMode")) target
                   (str/starts-with? target "/") (subs target 1)
                   :else (str/join "/" (reduce (fn [path step] (if (= ".." step) (vec (butlast path)) (conj path step)))
                                               [] (str/split (str folder target) #"/"))))]))))

(defn- form [path kind name text defines uses]
  {:ns path :kind kind :name name :text text :defines defines :uses uses :keywords #{}})

;; ---------------------------------------------------------------------------
;; Word

(defn- sections
  "Forms of the blocks of a document, `{:heading? :text :uses}`."
  [path blocks]
  (let [written? #(not (str/blank? (:text %)))
        sections (reduce (fn [sections block]
                           (if (and (:heading? block) (written? block))
                             (conj sections [block])
                             (conj (pop sections) (conj (peek sections) block))))
                         [[]] blocks)]
    (for [[i blocks] (map-indexed vector sections)
          :when (or (pos? (long i)) (some written? blocks))
          :let [name (when (pos? (long i)) (:text (first blocks)))]]
      (form path (if name :section :document) name (str/join "\n" (map :text blocks))
            #{(if name (str path "#" name) path)} (into #{} (mapcat :uses) blocks)))))

(defn- docx [path package]
  (let [links (relations package "word/document.xml")
        heading? (into #{} (keep #(when (re-find #"(?i)^(heading \d|title$)" (str (attribute (child % "name") "val")))
                                    (attribute % "styleId")))
                       (all package "word/styles.xml" "style"))
        block (fn [{:keys [tag] :as element}]
                {:heading? (and (= "p" tag)
                                (some-> element (child "pPr") (child "pStyle") (attribute "val") heading?))
                 :text (if (= "tr" tag)
                         (str/join " | " (map #(str/join "\n" (map text (descendants % "p"))) (children element "tc")))
                         (text element))
                 :uses (keep #(links (attribute % :rel)) (descendants element "hyperlink"))})
        blocks (elements package "word/document.xml" #{"p" "tr"} #(conj %1 (block %2)) [])]
    (concat
     (sections path blocks)
     (for [[_ part name] (sort (keep #(re-matches #"(word/((?:header|footer)\d*|footnotes|endnotes|comments)\.xml)" %)
                                     (keys (:parts package))))
           :let [text (str/join "\n" (remove str/blank? (map text (all package part "p"))))]
           :when (seq text)]
       (form path :part name text #{(str path "#" name)} #{})))))

;; ---------------------------------------------------------------------------
;; Excel

(defn- column ^long [letters] (reduce (fn [^long n c] (+ (* 26 n) (- (int c) 64))) 0 letters))
(defn- letters [^long column]
  (loop [n column found ""]
    (if (zero? n) found
        (recur (quot (dec n) 26) (str (char (+ 65 (rem (dec n) 26))) found)))))

(def ^:private formula-token
  "A string, or a cell, range or name with its sheet."
  #"(?x) \"(?:[^\"]|\"\")*\"
    | (?<![\p{L}\p{N}_.]) (?: ( '(?:[^']|'')+' | [\p{L}_\[][\p{L}\p{N}_.\[\]]* ) ! )?
      (?: \$?([A-Z]{1,3})\$?([0-9]+) (?: : \$?([A-Z]{1,3})\$?([0-9]+) )? (?![\p{L}\p{N}_.(])
        | \$?([A-Z]{1,3}) : \$?([A-Z]{1,3}) (?![\p{L}\p{N}_.(])
        | \$?([0-9]+) : \$?([0-9]+)
        | ([\p{L}_\\][\p{L}\p{N}_.\\]*) (?![\p{L}\p{N}_.(!]) )")

(defn- formula-uses
  "What a formula on `sheet` refers to: \"Sheet1!A1\", ranges cell by cell unless
  they are large, and those of the defined `names` in it."
  [sheet names formula]
  (into #{}
        (mapcat
         (fn [[_ other c1 r1 c2 r2 ca cb ra rb name]]
           (let [on (str (if other (str/replace (str/replace other #"^'|'$" "") "''" "'") sheet) "!")]
             (cond
               c2 (let [[x1 x2] (sort [(column c1) (column c2)])
                        [y1 y2] (sort [(parse-long r1) (parse-long r2)])]
                    (if (> (* (inc (- x2 x1)) (inc (- y2 y1))) (long max-range-cells))
                      [(str on (letters x1) y1 ":" (letters x2) y2)]
                      (for [x (range x1 (inc x2)) y (range y1 (inc y2))] (str on (letters x) y))))
               c1 [(str on c1 r1)]
               ca [(str on ca ":" cb)]
               ra [(str on ra ":" rb)]
               name (when-let [defined (names (str/lower-case name))] [defined])))))
        (re-seq formula-token formula)))

(defn- moved
  "A formula as it reads some rows and columns further: Excel stores one that
  was filled into several cells once."
  [formula ^long rows ^long columns]
  (str/replace formula
               #"\"(?:[^\"]|\"\")*\"|'(?:[^']|'')+'!|(?<![\p{L}\p{N}_.$])(\$?)([A-Z]{1,3})(\$?)([0-9]+)(?![\p{L}\p{N}_.(!])"
               (fn [[whole c$ c r$ r]]
                 (if-not c whole
                         (str c$ (if (= "" c$) (letters (+ columns (column c))) c)
                              r$ (if (= "" r$) (+ rows (long (parse-long r))) r))))))

(defn- position [address]
  (if-let [[_ c r] (re-matches #"([A-Z]{1,3})([0-9]+)" (str address))]
    [(column c) (parse-long r)]
    (refuse! "Invalid cell address")))

(defn- cell
  "`[kind text]` of a cell, nil if empty. `shared` keeps shared formulas."
  [strings shared element]
  (let [address (attribute element "r")
        formula (child element "f")
        value (some-> (child element "v") content)
        source (when formula
                 (let [id (when (= "shared" (attribute formula "t")) (attribute formula "si"))
                       own (content formula)]
                   (cond
                     (seq own) (do (when id (vswap! shared assoc id [(position address) own])) own)
                     id (let [[[c0 r0] own] (@shared id) [c1 r1] (position address)]
                          (when own (moved own (- (long r1) (long r0)) (- (long c1) (long c0))))))))
        kind (attribute element "t")]
    (cond
      source [:formula (str "=" source)]
      (= "s" kind) (when-let [s (get strings (parse-long (str value)))] (when (seq s) [:text s]))
      (= "inlineStr" kind) (let [s (text (child element "is"))] (when (seq s) [:text s]))
      (= "b" kind) [:value (if (= "1" value) "TRUE" "FALSE")]
      (seq value) [(if (= "str" kind) :text :value) value])))

(defn- workbook
  "The forms of `cells`, as `[sheet address kind text]`, and of the `names` of
  cells, as `[name formula]`."
  [complete? path cells names]
  (let [defined (into {} (map (fn [[name]] [(str/lower-case name) name])) names)
        qualify (fn [uses] (into #{} (map #(str path "#" %)) uses))
        few? #(<= (count %) (long max-indexed-cells))
        shown (if (or complete? (few? cells)) cells (filterv #(not= :value (% 2)) cells))
        kept (if (or complete? (few? shown)) shown (subvec shown 0 max-indexed-cells))]
    (cond->
     {:forms (into (vec (for [[name formula] names]
                          (form path :name name (str "=" formula) (qualify [name])
                                (qualify (formula-uses "" defined formula)))))
                   (map (fn [[sheet address kind text]]
                          (let [name (str sheet "!" address)]
                            (form path (if (= :formula kind) :formula :value) name text (qualify [name])
                                  (if (= :formula kind) (qualify (formula-uses sheet defined text)) #{})))))
                   kept)}
      (not= (count kept) (count cells))
      (assoc :error (str "Only " (count kept) " of " (count cells) " cells: "
                         (if (= (count kept) (count shown)) "formulas and text" "the first formulas and text"))))))

(defn- add-cell [cells cell]
  (when (>= (count cells) (long max-cells)) (refuse! "Too many cells"))
  (conj cells cell))

(defn- xlsx [complete? path package]
  (let [part "xl/workbook.xml"
        targets (relations package part)
        strings (mapv text (all package "xl/sharedStrings.xml" "si"))
        cells (reduce
               (fn [cells sheet]
                 (let [name (attribute sheet "name") shared (volatile! {})]
                   (elements package (str (targets (attribute sheet :rel))) #{"c"}
                             (fn [cells element]
                               (if-let [[kind text] (cell strings shared element)]
                                 (add-cell cells [name (attribute element "r") kind text])
                                 cells))
                             cells)))
               [] (all package part "sheet"))]
    (workbook complete? path cells
              (for [name (all package part "definedName")
                    :when (not (or (= "1" (attribute name "hidden"))
                                   (str/starts-with? (attribute name "name") "_xlnm.")))]
                [(attribute name "name") (content name)]))))

(defn- touches?
  "Whether a use of a range is of one of the `defined` cells."
  [use defined]
  (when-let [[_ sheet c1 r1 c2 r2] (re-matches #"(?s)(.*!)([A-Z]*)([0-9]*):([A-Z]*)([0-9]*)" use)]
    (let [within? (fn [low value high] (or (= "" low) (<= (long low) (long value) (long high))))
          [c1 c2] (if (= "" c1) ["" ""] [(column c1) (column c2)])
          [r1 r2] (if (= "" r1) ["" ""] [(parse-long r1) (parse-long r2)])]
      (some (fn [^String name]
              (when (str/starts-with? name sheet)
                (when-let [[_ c r] (re-matches #"([A-Z]+)([0-9]+)" (subs name (count sheet)))]
                  (and (within? c1 (column c) c2) (within? r1 (parse-long r) r2)))))
            defined))))

;; ---------------------------------------------------------------------------
;; PowerPoint

(defn- pptx [path package]
  (let [presentation "ppt/presentation.xml"
        targets (relations package presentation)
        paragraphs (fn [part] (remove str/blank? (map text (all package part "p"))))]
    (for [slide (all package presentation "sldId")
          :let [part (str (targets (attribute slide :rel)))
                lines (paragraphs part)
                notes (some #(when (str/includes? % "/notesSlides/") %) (vals (relations package part)))
                notes (when notes (paragraphs notes))
                name (str "slide-" (attribute slide "id"))]]
      (form path :slide (or (first lines) name)
            (str/join "\n" (concat lines (when (seq notes) (cons "Notes:" notes))))
            #{(str path "#" name)} #{}))))

;; ---------------------------------------------------------------------------
;; LibreOffice: OpenDocument

(def ^:private apart
  "Elements inside a paragraph that are not part of its text."
  #{"annotation" "note" "tracked-changes" "ruby-text"})

(defn- odf-text [element]
  (let [collect (fn collect [node]
                  (cond
                    (string? node) (str/replace node #"\s+" " ")
                    (apart (:tag node)) ""
                    :else (case (:tag node)
                            "s" (apply str (repeat (min 1000 (or (some-> (attribute node "c") parse-long) 1)) " "))
                            "tab" "\t"
                            "line-break" "\n"
                            (apply str (map collect (:content node))))))]
    (apply str (map collect (:content element)))))

(defn- inside
  "The outermost elements in `element` with a tag in `tags`, but not in what is
  `apart` from it."
  [element tags]
  (mapcat (fn [node]
            (cond (not (map? node)) nil
                  (tags (:tag node)) [node]
                  (apart (:tag node)) nil
                  :else (inside node tags)))
          (:content element)))

(defn- odf-paragraphs [element] (map odf-text (inside element #{"p" "h"})))

(defn- odf-parts
  "Comments and notes, and headers and footers, as forms."
  [path package elements*]
  (let [asides (fn [tag] (mapcat (fn [element] (descendants element tag)) elements*))
        lines (fn [elements] (str/join "\n" (remove str/blank? (mapcat odf-paragraphs elements))))]
    (for [[name text] [["comments" (lines (asides "annotation"))]
                       ["footnotes" (lines (mapcat #(descendants % "note-body") (asides "note")))]
                       ["header" (lines (all package "styles.xml" "header"))]
                       ["footer" (lines (all package "styles.xml" "footer"))]]
          :when (seq text)]
      (form path :part name text #{(str path "#" name)} #{}))))

(defn- odt [path package]
  (let [titles (into #{"Title"} (keep #(when (= "Title" (attribute % "parent-style-name")) (attribute % "name")))
                     (all package "content.xml" "style"))
        blocks (elements package "content.xml" #{"h" "p" "table-row" "tracked-changes"}
                         #(if (= "tracked-changes" (:tag %2)) %1 (conj %1 %2)) [])
        block (fn [{:keys [tag] :as element}]
                {:heading? (or (= "h" tag) (and (= "p" tag) (titles (attribute element "style-name"))))
                 :text (if (= "table-row" tag)
                         (str/join " | " (map #(str/join "\n" (odf-paragraphs %)) (children element "table-cell")))
                         (odf-text element))
                 :uses (keep #(attribute % "href") (inside element #{"a"}))})]
    (concat (sections path (map block blocks)) (odf-parts path package blocks))))

(defn- odp [path package]
  (let [pages (all package "content.xml" "page")]
    (concat
     (for [page pages
           :let [name (attribute page "name")
                 lines (remove str/blank? (odf-paragraphs (update page :content (partial remove #(= "notes" (:tag %))))))
                 notes (remove str/blank? (mapcat odf-paragraphs (children page "notes")))]]
       (form path :slide (or (first lines) name)
             (str/join "\n" (concat lines (when (seq notes) (cons "Notes:" notes))))
             #{(str path "#" name)} #{}))
     (odf-parts path package pages))))

(defn- excel-formula
  "A formula, or the address of a cell, in the notation of Excel."
  [formula]
  (let [cell #"(\$?(?:'(?:[^']|'')*'|[^.\[\]:'#]+))?\.([$A-Z0-9#!]+)"
        reference (fn [whole]
                    (let [[_ s1 a1 s2 a2 :as found]
                          (re-matches (re-pattern (str "\\[" cell "(?::" cell ")?\\]")) whole)
                          sheet (some-> s1 (str/replace #"^\$" ""))]
                      (if-not found
                        whole            ; of another file
                        (str (when sheet (str (if (re-matches #"'.*'|[\p{L}_][\p{L}\p{N}_]*" sheet) sheet (str "'" sheet "'")) "!"))
                             a1 (when a2 (str ":" a2))))))]
    (str/replace (str/replace formula #"^\w+:(?==)" "")
                 #"\"(?:[^\"]|\"\")*\"|\[(?:'(?:[^']|'')*'|[^\]'])*\]|[;|]"
                 (fn [whole]
                   (case whole
                     ";" ","            ; between arguments, and columns of an array
                     "|" ";"            ; between rows of an array
                     (if (str/starts-with? whole "\"") whole (reference whole)))))))

(defn- odf-cell
  "`[kind text]` of a cell, nil if empty."
  [cell]
  (let [formula (attribute cell "formula")
        shown (delay (str/join "\n" (odf-paragraphs cell)))]
    (if formula
      [:formula (let [formula (excel-formula formula)] (if (str/starts-with? formula "=") formula (str "=" formula)))]
      (case (attribute cell "value-type")
        ("float" "percentage" "currency") [:value (attribute cell "value")]
        "date" [:value (attribute cell "date-value")]
        "time" [:value (attribute cell "time-value")]
        "boolean" [:value (if (= "true" (attribute cell "boolean-value")) "TRUE" "FALSE")]
        (let [text (or (attribute cell "string-value") @shown)] (when (seq text) [:text text]))))))

(defn- repeated [element name] (max 1 (or (some-> (attribute element name) parse-long) 1)))

(defn- ods [complete? path package]
  (let [add-row (fn [{:keys [sheet row] :as state} element]
                  (let [times (repeated element "number-rows-repeated")
                        found (loop [[c & more] (filter #(#{"table-cell" "covered-table-cell"} (:tag %)) (:content element))
                                     column (long 1) found []]
                                (if-not c
                                  found
                                  (let [n (repeated c "number-columns-repeated")]
                                    (recur more (+ column (long n))
                                           (if-let [cell (odf-cell c)]
                                             (into found (map (fn [i] (into [(+ column (long i))] cell)))
                                                   (range (min n (inc (long max-cells)))))
                                             found)))))]
                    (-> (reduce (fn [state i]
                                  (reduce (fn [state [column kind text]]
                                            (update state :cells add-cell [sheet (str (letters column) (+ row (long i))) kind text]))
                                          state found))
                                state (if (seq found) (range times) nil))
                        (assoc :row (+ row times)))))
        {:keys [cells names asides]}
        (elements package "content.xml"
                  #{"table-row" "named-range" "named-expression" "tracked-changes"}
                  (fn [state {:keys [tag] :as element}]
                    (case tag
                      "table" (assoc state :sheet (attribute element "name") :row 1)
                      "table-row" (cond-> (if (:sheet state) (add-row state element) state)
                                    (seq (descendants element "annotation")) (update :asides conj element))
                      "tracked-changes" state
                      (update state :names conj
                              [(attribute element "name")
                               (str/replace
                                (excel-formula (or (attribute element "expression")
                                                   (str "[" (attribute element "cell-range-address") "]")))
                                #"^=" "")])))
                  {:cells [] :names [] :asides [] :row 1} #{"table"})]
    (update (workbook complete? path cells names) :forms into
            (filter #(= "comments" (:name %))) (odf-parts path package asides))))

(defn- open-document [complete? path {:keys [^ZipFile zip left] :as package}]
  (when (seq (all package "META-INF/manifest.xml" "encryption-data"))
    (refuse! "Not an Office file, or encrypted"))
  (let [type (with-open [in (limited (.getInputStream zip (entry package "mimetype")) left)]
               (String. (.readNBytes in 200) "UTF-8"))]
    (condp #(str/starts-with? %2 (str "application/vnd.oasis.opendocument." %1)) type
      "spreadsheet" (ods complete? path package)
      "text" {:forms (vec (odt path package))}
      "presentation" {:forms (vec (odp path package))}
      (refuse! "Not an Office file"))))

;; ---------------------------------------------------------------------------

(defn- read-office [complete? path payload]
  (with-package payload
    (fn [^ZipFile zip]
      (let [parts (parts zip)
            package {:zip zip :parts parts :entries (entries zip) :left (volatile! max-unpacked-bytes)}
            result (condp #(entry %2 %1) package
                     "xl/workbook.xml" (xlsx complete? path package)
                     "word/document.xml" {:forms (vec (docx path package))}
                     "ppt/presentation.xml" {:forms (vec (pptx path package))}
                     "mimetype" (open-document complete? path package)
                     (refuse! "Not an Office file"))]
        (assoc result :ns path :parts parts)))))

(def reader
  "For the index: `(code/index! conn {:readers [code/clojure office/reader]})`.
  Of a workbook with more than 5,000 cells it reads formulas and text only, up
  to that number, and says so in the `:error` of the file."
  {:name :office :version 2
   :extensions #{"docx" "docm" "dotx" "dotm" "xlsx" "xlsm" "xltx" "xltm"
                 "pptx" "pptm" "potx" "potm" "ppsx" "ppsm"
                 "odt" "ott" "ods" "ots" "odp" "otp"}
   :max-bytes (* 25 1024 1024)
   :read (partial read-office false) :touches? touches?})

(def complete-reader
  "For `geschichte.code/diff`: reads every cell, up to half a million."
  (assoc reader :read (partial read-office true)))
