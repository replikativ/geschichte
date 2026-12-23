(ns geschichte.code-office-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.code.office :as office]
            [geschichte.git.command :as command]
            [geschichte.query :as query]
            [geschichte.repo :as repo])
  (:import [java.io ByteArrayOutputStream]
           [java.util.zip ZipEntry ZipOutputStream]))

;; ---------------------------------------------------------------------------
;; Files

(defn- package ^bytes [parts]
  (let [out (ByteArrayOutputStream.)]
    (with-open [zip (ZipOutputStream. out)]
      (doseq [[name content] parts]
        (.putNextEntry zip (ZipEntry. ^String name))
        (.write zip (.getBytes (str content) "UTF-8"))
        (.closeEntry zip)))
    (.toByteArray out)))

(def ^:private relationships "http://schemas.openxmlformats.org/officeDocument/2006/relationships")

(defn- relations [targets]
  (str "<Relationships>"
       (str/join (for [[id target] targets]
                   (str "<Relationship Id='" id "' Target='" target "'"
                        (when (str/includes? target "://") " TargetMode='External'") "/>")))
       "</Relationships>"))

(defn- workbook
  "`sheets` is `{name {address value}}`, where a value is a number, a string or
  the XML of a cell in a vector."
  [sheets & [{:keys [names parts]}]]
  (package
   (merge
    {"xl/workbook.xml" (str "<workbook xmlns:r='" relationships "'><sheets>"
                            (str/join (map-indexed (fn [i [name]] (str "<sheet name='" name "' r:id='r" i "'/>")) sheets))
                            "</sheets><definedNames>"
                            (str/join (for [[name target] names]
                                        (str "<definedName name='" name "'>" target "</definedName>")))
                            "</definedNames></workbook>")
     "xl/_rels/workbook.xml.rels" (relations (map-indexed (fn [i _] [(str "r" i) (str "worksheets/s" i ".xml")]) sheets))
     "xl/sharedStrings.xml" "<sst><si><r><t>Tax </t></r><r><t>rate</t></r></si></sst>"}
    (into {} (map-indexed
              (fn [i [_ cells]]
                [(str "xl/worksheets/s" i ".xml")
                 (str "<worksheet><sheetData><row>"
                      (str/join (for [[address value] cells]
                                  (cond
                                    (vector? value) (str "<c r='" address "'>" (first value) "</c>")
                                    (= :shared value) (str "<c r='" address "' t='s'><v>0</v></c>")
                                    (string? value) (str "<c r='" address "' t='inlineStr'><is><t>" value "</t></is></c>")
                                    :else (str "<c r='" address "'><v>" value "</v></c>"))))
                      "</row></sheetData></worksheet>")])
              sheets))
    parts)))

(defn- formula [text] [(str "<f>" text "</f><v>0</v>")])

(defn- document [body & [parts]]
  (package (merge {"word/document.xml" (str "<w:document xmlns:w='w' xmlns:r='" relationships "'><w:body>" body "</w:body></w:document>")
                   "word/styles.xml" "<w:styles xmlns:w='w'><w:style w:styleId='berschrift1'><w:name w:val='heading 1'/></w:style></w:styles>"
                   "word/_rels/document.xml.rels" (relations {"l" "https://example.org/x"})}
                  parts)))

(defn- p [text & [style]]
  (str "<w:p>" (when style (str "<w:pPr><w:pStyle w:val='" style "'/></w:pPr>")) "<w:r><w:t>" text "</w:t></w:r></w:p>"))

(defn- budget [rate & [options]]
  (workbook {"Assumptions" {"A1" :shared "B1" rate}
             "Q1 2026" {"A1" "Paper" "B1" 100 "B2" 200
                        "B3" (formula "SUM(B1:B2)")
                        "B4" (formula "B3*(1+Assumptions!$B$1)")
                        "B5" (formula "ROUND(B4,2)")}}
            options))

(defn- read-file [path bytes] ((:read office/reader) path bytes))
(defn- by-name [{:keys [forms]}] (into {} (map (juxt :name identity)) forms))

;; ---------------------------------------------------------------------------

(deftest workbooks
  (let [found (by-name (read-file "b.xlsx" (budget 0.19)))]
    (is (= {:ns "b.xlsx" :kind :value :name "Assumptions!A1" :text "Tax rate"
            :defines #{"b.xlsx#Assumptions!A1"} :uses #{} :keywords #{}}
           (found "Assumptions!A1")))
    (is (= "0.19" (:text (found "Assumptions!B1"))))
    (is (= {:kind :formula :text "=B3*(1+Assumptions!$B$1)"
            :uses #{"b.xlsx#Q1 2026!B3" "b.xlsx#Assumptions!B1"}}
           (select-keys (found "Q1 2026!B4") [:kind :text :uses])))
    (is (= #{"b.xlsx#Q1 2026!B1" "b.xlsx#Q1 2026!B2"} (:uses (found "Q1 2026!B3"))))))

(deftest what-formulas-refer-to
  (let [uses (fn [text]
               (-> (workbook {"S" {"A1" (formula text)}} {:names {"Rate" "Other!$C$3"}})
                   (->> (read-file "x")) by-name (get "S!A1") :uses
                   (->> (into (sorted-set) (map #(subs % 2))))))]
    (is (= #{"S!B1" "S!C2"} (uses "B1+$C$2")))
    (is (= #{"S!Z1" "S!AA1" "S!AB1"} (uses "SUM(Z1:AB1)")))
    (is (= #{"S!A1:B9999"} (uses "SUM($A$1:B9999)")) "a large range is one name")
    (is (= #{"S!C:D" "S!2:5"} (uses "SUM(C:D)+SUM($2:$5)")))
    (is (= #{"Bob's Q1!A1" "Other!B2"} (uses "'Bob''s Q1'!A1+Other!B2")))
    (is (= #{"Rate"} (uses "rate*2")))
    (is (= #{"S!B2"} (uses "['file:///x.ods'#$Other.A1:.B9]+B2")) "not what is in another file")
    (is (= #{} (uses "LOG10(5)&amp;\"A1\"&amp;TRUE+1E5+Unknown")) "neither functions, strings nor numbers")))

(deftest references-to-several-sheets
  (let [sheets (fn [f] {"Jan" {"A1" 1} "Feb 1" {} "Mar" {"A1" 3} "Sum" {"A1" (formula f)}})
        uses #(into (sorted-set) (map (fn [use] (subs use 2))) (:uses ((by-name (read-file "x" (workbook (sheets %)))) "Sum!A1")))]
    (is (= #{"Jan!A1" "Feb 1!A1" "Mar!A1"} (uses "SUM(Jan:Mar!A1)") (uses "SUM('Jan:Mar'!A1)") (uses "SUM('Jan':'Mar'!A1)")))
    (is (= #{"Feb 1!A1" "Mar!A1" "Sum!B1"} (uses "SUM('Feb 1:Mar'!A1)+B1")))
    (is (= #{"Mar!A1"} (uses "SUM(Gone:Mar!A1)")))))

(deftest shared-formulas-are-those-of-each-cell
  (let [found (by-name (read-file "x" (workbook
                                       {"S" {"B1" ["<f t='shared' ref='B1:C3' si='0'>A1*$D$1+'A1 x'!A1&amp;\"A1\"</f>"]
                                             "C3" ["<f t='shared' si='0'/>"]}})))]
    (is (= "=B3*$D$1+'A1 x'!B3&\"A1\"" (:text (found "S!C3"))))
    (is (= #{"x#S!B3" "x#S!D1" "x#A1 x!B3"} (:uses (found "S!C3"))))))

(deftest cells-without-an-address-are-the-next-ones
  (let [sheet "<worksheet><sheetData><row><c><v>1</v></c><c r='D1'><v>2</v></c><c><v>3</v></c></row><row/><row><c/><c><v>4</v></c></row></sheetData></worksheet>"]
    (is (= {"S!A1" "1" "S!D1" "2" "S!E1" "3" "S!B3" "4"}
           (update-vals (by-name (read-file "x" (workbook {"S" {}} {:parts {"xl/worksheets/s0.xml" sheet}}))) :text)))))

(deftest large-workbooks-are-read-in-part
  (let [cells (into {"B1" "Total" "C1" (formula "SUM(A1:A6000)")} (map (fn [i] [(str "A" (inc i)) i])) (range 6000))
        bytes (workbook {"S" cells})]
    (is (= {:names ["S!B1" "S!C1"] :error "Only 2 of 6002 cells: formulas and text"}
           (let [{:keys [forms error]} (read-file "x" bytes)] {:names (sort (map :name forms)) :error error})))
    (is (= 6002 (count (:forms ((:read office/complete-reader) "x" bytes)))))
    (testing "but compared in full, also what uses an edited cell by a large range"
      (is (= {:changes [{:kind :value :name "S!A7" :defines ["x.xlsx#S!A7"] :before "6" :after "7"}]
              :affected [{:kind :formula :name "S!C1" :defines ["x.xlsx#S!C1"] :text "=SUM(A1:A6000)"}]
              :parts ["xl/worksheets/s0.xml"]}
             (code/diff "x.xlsx" bytes (workbook {"S" (assoc cells "A7" 7)})
                        {:readers [office/complete-reader]}))))))

(deftest documents
  (let [bytes (document (str (p "Draft") (p "Scope" "berschrift1") (p "We cover 2027.")
                             "<w:tbl><w:tr><w:tc>" (p "a") "</w:tc><w:tc>" (p "b") "</w:tc></w:tr></w:tbl>"
                             (p "Sources" "berschrift1")
                             "<w:p><w:hyperlink r:id='l'><w:r><w:t>here</w:t></w:r></w:hyperlink><w:del><w:r><w:delText>gone</w:delText></w:r></w:del></w:p>")
                        {"word/comments.xml" (str "<w:comments xmlns:w='w'>" (p "Really?") "</w:comments>")})]
    (is (= [[:document nil "Draft" #{"r.docx"}]
            [:section "Scope" "Scope\nWe cover 2027.\na | b" #{"r.docx#Scope"}]
            [:section "Sources" "Sources\nhere" #{"r.docx#Sources"}]
            [:part "comments" "Really?" #{"r.docx#comments"}]]
           (map (juxt :kind :name :text :defines) (:forms (read-file "r.docx" bytes)))))
    (is (= #{"https://example.org/x"} (:uses ((by-name (read-file "r.docx" bytes)) "Sources"))))))

(deftest presentations
  (let [slide (fn [text] (str "<p:sld xmlns:p='p' xmlns:a='a'><a:p><a:r><a:t>" text "</a:t></a:r></a:p></p:sld>"))
        bytes (package {"ppt/presentation.xml" (str "<p:presentation xmlns:p='p' xmlns:r='" relationships "'><p:sldIdLst>"
                                                    "<p:sldId id='257' r:id='b'/><p:sldId id='256' r:id='a'/></p:sldIdLst></p:presentation>")
                        "ppt/_rels/presentation.xml.rels" (relations {"a" "slides/slide1.xml" "b" "/ppt/slides/slide2.xml"})
                        "ppt/slides/slide1.xml" (slide "One") "ppt/slides/slide2.xml" (slide "Two")
                        "ppt/slides/_rels/slide1.xml.rels" (relations {"n" "../notesSlides/n1.xml"})
                        "ppt/notesSlides/n1.xml" (slide "Say hello")})]
    (is (= [["Two" "Two" #{"t.pptx#slide-257"}] ["One" "One\nNotes:\nSay hello" #{"t.pptx#slide-256"}]]
           (map (juxt :name :text :defines) (:forms (read-file "t.pptx" bytes)))))))

(deftest text-that-is-there-twice-is-read-once
  (let [box (fn [text] (str "<w:txbxContent>" (p text) "</w:txbxContent>"))]
    (is (= ["Before\n" "In a box"]
           (->> (document (str (p "Before") "<w:p><AlternateContent><Choice>" (box "In a box") "</Choice><Fallback>"
                               (box "In a box") "</Fallback></AlternateContent></w:p>"))
                (read-file "r.docx") :forms first :text
                (re-find #"(?s)(Before\n)(.*)") rest)))))

(deftest part-names-in-other-spellings
  (let [parts (update-keys (with-open [zip (java.util.zip.ZipInputStream. (java.io.ByteArrayInputStream. (budget 1)))]
                             (loop [found {}]
                               (if-let [entry (.getNextEntry zip)]
                                 (recur (assoc found (.getName entry) (String. (.readAllBytes zip) "UTF-8")))
                                 found)))
                           #(str/upper-case (str/replace % "/" "\\")))]
    (is (= (:forms (read-file "b.xlsx" (budget 1))) (:forms (read-file "b.xlsx" (package parts)))))))

;; ---------------------------------------------------------------------------
;; LibreOffice

(defn- open-document [type body & [parts]]
  (package (merge {"mimetype" (str "application/vnd.oasis.opendocument." type)
                   "content.xml" (str "<office:document-content xmlns:office='o' xmlns:table='t' xmlns:text='x' xmlns:style='s'"
                                      " xmlns:draw='d' xmlns:presentation='p' xmlns:xlink='l'>"
                                      "<office:automatic-styles><style:style style:name='P1' style:parent-style-name='Title'/></office:automatic-styles>"
                                      "<office:body>" body "</office:body></office:document-content>")}
                  parts)))

(deftest open-document-spreadsheets
  (let [cell (fn [type value & [more]]
               (str "<table:table-cell office:value-type='" type "' office:" (case type "date" "date-value" "boolean" "boolean-value" "value")
                    "='" value "' " more "><text:p>shown</text:p></table:table-cell>"))
        text (fn [s & [more]] (str "<table:table-cell office:value-type='string' " more "><text:p>" s "</text:p></table:table-cell>"))
        formula (fn [f] (str "<table:table-cell office:value-type='float' office:value='1' table:formula=\"" f "\"/>"))
        row (fn [cells & [more]] (str "<table:table-row " more ">" cells "</table:table-row>"))
        bytes (open-document
               "spreadsheet"
               (str "<table:tracked-changes><table:table-row>" (text "gone") "</table:table-row></table:tracked-changes>"
                    "<table:table table:name='Assumptions'>"
                    (row (str (text "Tax<text:s text:c='2'/>rate") (cell "percentage" "0.19")))
                    "</table:table><table:table table:name='Q1 2026'>"
                    (row "<table:table-cell/>" "table:number-rows-repeated='3'")
                    "<table:table-row-group>"
                    (row (str "<table:table-cell table:number-columns-repeated='2'/>" (cell "float" "7" "table:number-columns-repeated='2'")
                              (cell "date" "2026-12-24") (cell "boolean" "true")
                              "<table:table-cell office:value-type='float' office:value='1'><office:annotation><text:p>Checked</text:p></office:annotation></table:table-cell>")
                         "table:number-rows-repeated='2'")
                    "</table:table-row-group>"
                    (row (str (formula "of:=SUM([.C4:.D5])*(1+[$Assumptions.$B$1])") (formula "of:=IF([.A6]&gt;1;&quot;a;[.B1]&quot;;Rate)")
                              (formula "of:=[$'Q1 2026'.A6]+['file:///x.ods'#$Sheet1.A1]+SUM({1;2|3;4})")))
                    (row "<table:table-cell table:number-columns-repeated='16384'/>" "table:number-rows-repeated='1048570'")
                    "</table:table><table:named-expressions>"
                    "<table:named-range table:name='Rate' table:cell-range-address='$Assumptions.$B$1'/>"
                    "</table:named-expressions>"))
        found (by-name (read-file "b.ods" bytes))]
    (is (= {"Assumptions!A1" "Tax  rate" "Assumptions!B1" "0.19"
            "Q1 2026!C4" "7" "Q1 2026!D4" "7" "Q1 2026!E4" "2026-12-24" "Q1 2026!F4" "TRUE" "Q1 2026!G4" "1"
            "Q1 2026!C5" "7" "Q1 2026!D5" "7" "Q1 2026!E5" "2026-12-24" "Q1 2026!F5" "TRUE" "Q1 2026!G5" "1"
            "Q1 2026!A6" "=SUM(C4:D5)*(1+Assumptions!$B$1)"
            "Q1 2026!B6" "=IF(A6>1,\"a;[.B1]\",Rate)"
            "Q1 2026!C6" "='Q1 2026'!A6+['file:///x.ods'#$Sheet1.A1]+SUM({1,2;3,4})"
            "Rate" "=Assumptions!$B$1" "comments" "Checked"}
           (update-vals found :text)))
    (is (= #{"b.ods#Q1 2026!C4" "b.ods#Q1 2026!D4" "b.ods#Q1 2026!C5" "b.ods#Q1 2026!D5" "b.ods#Assumptions!B1"}
           (:uses (found "Q1 2026!A6"))))
    (is (= #{"b.ods#Q1 2026!A6" "b.ods#Rate"} (:uses (found "Q1 2026!B6"))))
    (is (= #{"b.ods#Q1 2026!A6"} (:uses (found "Q1 2026!C6"))))
    (is (= #{"b.ods#Assumptions!B1"} (:uses (found "Rate"))))
    (is (= "1" (:result (found "Q1 2026!A6"))))
    (is (= [nil nil] (map :result [(found "Rate") (found "Assumptions!B1")])))))

(deftest a-few-bytes-do-not-become-many-cells
  (let [sheet (fn [n] (open-document "spreadsheet"
                                     (str "<table:table table:name='S'><table:table-row table:number-rows-repeated='" n "'>"
                                          "<table:table-cell table:number-columns-repeated='" n "' office:value-type='float' office:value='1'/>"
                                          "</table:table-row></table:table>")))]
    (is (= "Too many cells" (get-in (code/diff "x.ods" nil (sheet 1000000) {:readers [office/reader]}) [:errors :after])))))

(deftest open-document-texts
  (let [bytes (open-document
               "text"
               (str "<text:tracked-changes><text:p>gone</text:p></text:tracked-changes>"
                    "<text:p text:style-name='P1'>Report</text:p><text:p>By <text:span>Ada</text:span></text:p>"
                    "<text:h>Scope</text:h><text:p>We cover<text:tab/>2027.<text:note><text:note-citation>1</text:note-citation>"
                    "<text:note-body><text:p>Mostly.</text:p></text:note-body></text:note></text:p>"
                    "<text:list><text:list-item><text:p>One <text:a xlink:href='https://example.org/x'>link</text:a></text:p></text:list-item></text:list>"
                    "<table:table><table:table-row><table:table-cell><text:p>a</text:p></table:table-cell><table:table-cell><text:p>b</text:p></table:table-cell></table:table-row></table:table>")
               {"styles.xml" "<x xmlns:style='s' xmlns:text='x'><style:footer><text:p>Page</text:p></style:footer></x>"})
        forms (:forms (read-file "r.odt" bytes))]
    (is (= [[:section "Report" "Report\nBy Ada"]
            [:section "Scope" "Scope\nWe cover\t2027.\nOne link\na | b"]
            [:part "footnotes" "Mostly."]
            [:part "footer" "Page"]]
           (map (juxt :kind :name :text) forms)))
    (is (= #{"https://example.org/x"} (:uses (second forms))))))

(deftest open-document-presentations
  (is (= [["Hello" "Hello\nNotes:\nSmile" #{"t.odp#page1"}] ["end" "" #{"t.odp#end"}]]
         (map (juxt :name :text :defines)
              (:forms (read-file "t.odp" (open-document "presentation"
                                                        (str "<draw:page draw:name='page1'><draw:frame><draw:text-box><text:p>Hello</text:p></draw:text-box></draw:frame>"
                                                             "<presentation:notes><draw:frame><text:p>Smile</text:p></draw:frame></presentation:notes></draw:page>"
                                                             "<draw:page draw:name='end'/>"))))))))

(deftest hostile-files
  (let [error (fn [^bytes bytes] (get-in (code/diff "x.xlsx" nil bytes {:readers [office/reader]}) [:errors :after]))]
    (is (= "Not an Office file, or encrypted" (error (.getBytes "not a zip"))))
    (is (= "Not an Office file" (error (package {"a.txt" "a"}))))
    (is (= "Not an Office file" (error (open-document "graphics" ""))))
    (is (= "Not an Office file, or encrypted"
           (error (open-document "spreadsheet" "" {"META-INF/manifest.xml" "<m><encryption-data/></m>"}))))
    (is (= "Invalid XML in xl/workbook.xml" (error (package {"xl/workbook.xml" "<workbook><sheets>"}))))
    (testing "entities are not expanded, or read from elsewhere"
      (is (= "Invalid XML in xl/sharedStrings.xml"
             (error (budget 1 {:parts {"xl/sharedStrings.xml" "<!DOCTYPE x [<!ENTITY e SYSTEM 'file:///etc/passwd'>]><sst><si><t>&e;</t></si></sst>"}})))))
    (testing "nor is more unpacked than allowed"
      (with-redefs [office/max-unpacked-bytes 100]
        (is (= "Too large when unpacked" (error (budget 1))))))
    (is (= "Too large" (get-in (code/diff "x.xlsx" nil (budget 1) {:readers [(assoc office/reader :max-bytes 10)]})
                               [:errors :after])))
    (testing "nor is deep nesting a problem"
      (is (some? (error (budget 1 {:parts {"xl/sharedStrings.xml" (str "<sst><si>" (str/join (repeat 200000 "<r>")))}})))))))

(deftest changed-results
  (let [sheet (fn [cells] (workbook {"S" cells}))
        result (fn [text value & [type]] [(str "<f>" text "</f>" (when value (str "<v>" value "</v>"))) type])
        results (fn [before after]
                  (mapv (juxt :name :was :before :after)
                        (:results (code/diff "b.xlsx" before after {:readers [office/reader]}))))]
    (testing "of an edited formula, and of one that only uses what changed"
      (is (= [["S!A2" nil "2" "4"] ["S!A3" nil "3" "5"]]
             (results (sheet {"A1" 1 "A2" (result "A1*2" 2) "A3" (result "A2+1" 3) "A4" (result "7" 7)})
                      (sheet {"A1" 2 "A2" (result "A1+2" 4) "A3" (result "A2+1" 5) "A4" (result "7" 7)})))))
    (testing "the last digits differ between programs"
      (is (= [["S!A2" nil "0.3" "0.3001"]]
             (results (sheet {"A1" (result "0.1+0.2" "0.30000000000000004") "A2" (result "B1" "0.3") "A3" (result "B2" "1E3")})
                      (sheet {"A1" (result "0.1+0.2" "0.3") "A2" (result "B1" "0.3001") "A3" (result "B2" "1000")})))))
    (testing "a program that does not compute stores none"
      (is (= [["S!A1" nil "2" nil]]
             (results (sheet {"A1" (result "1+1" 2)}) (sheet {"A1" (result "1+1" nil)})))))
    (testing "a formula that moved is the same one, and a new one had no result"
      (is (= [["S!A3" "S!A2" "2" "3"] ["S!B1" nil nil "9"]]
             (sort (results (sheet {"A1" 1 "A2" (result "A1*2" 2) "A9" 5 "A8" 8})
                            (sheet {"A1" 1 "A2" 4 "A3" (result "A1*2" 3) "A10" 5 "A9" 8 "B1" (result "9" 9)}))))))
    (testing "the index does not depend on them"
      (is (= (mapv #(dissoc % :result) (:forms (read-file "b.xlsx" (sheet {"A1" (result "1+1" 2)}))))
             (:forms (read-file "b.xlsx" (sheet {"A1" (result "1+1" nil)}))))))))

(deftest reviewing-a-change
  (testing "an edited cell with the formulas over it"
    (is (= {:changes [{:kind :value :name "Assumptions!B1" :defines ["b.xlsx#Assumptions!B1"] :before "0.19" :after "0.21"}]
            :affected ["Q1 2026!B4" "Q1 2026!B5"]
            :parts ["xl/worksheets/s0.xml"]}
           (update (code/diff "b.xlsx" (budget 0.19) (budget 0.21) {:readers [office/complete-reader]})
                   :affected #(mapv :name %)))))
  (testing "what is not read is at least named"
    (is (= {:changes [] :affected [] :parts ["xl/vbaProject.bin"]}
           (code/diff "b.xlsx" (budget 1) (budget 1 {:parts {"xl/vbaProject.bin" "macro"}}) {:readers [office/reader]}))))
  (testing "Clojure code"
    (let [bytes #(.getBytes ^String %)]
      (is (= {:changes [{:kind :def :name "x" :defines ["a/x"] :before nil :after "(def x 1)"}
                        {:kind :defn :name "f" :defines ["a/f"] :before "(defn f [] 1)" :after "(defn f [] 2)"}
                        {:kind :def :name "y" :defines ["a/y"] :before "(def y 1)" :after nil}]
              :affected [{:kind :defn :name "g" :defines ["a/g"] :text "(defn g [] (f))"}]}
             (code/diff "a.clj" (bytes "(ns a) (defn f [] 1) (defn g [] (f)) (def y 1)")
                        (bytes "(ns a) (def x 1) (defn f [] 2) (defn g [] (f))"))))))
  (testing "new and deleted files, and those nobody reads"
    (is (= 8 (count (:changes (code/diff "b.xlsx" nil (budget 1) {:readers [office/reader]})))))
    (is (every? (comp nil? :after) (:changes (code/diff "b.xlsx" (budget 1) nil {:readers [office/reader]}))))
    (is (nil? (code/diff "b.xlsx" nil (budget 1))))))

;; ---------------------------------------------------------------------------
;; In a repository

(defn- with-repository [f]
  (let [config {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
                :keep-history? true :commit-graph? true}]
    (d/create-database config)
    (let [conn (d/connect config)]
      (try (repo/init! conn) (f conn)
           (finally (d/release conn) (d/delete-database config))))))

(defn- write! [conn files]
  (doseq [[path bytes] files]
    (if bytes (repo/write! conn path bytes) (repo/remove! conn path)))
  (repo/stage-all! conn))

(defn- commit! [conn message files]
  (write! conn files)
  (repo/commit! conn {:message message :author "Ada"}))

(def ^:private both {:readers [code/clojure office/reader]})
(defn- clj [text] (.getBytes (str "(ns a)\n" text)))

(defn- index
  "What the index says, without the identities of its entities."
  [db]
  {:files (set (d/q '[:find ?path ?reader ?hash :where [?f :code.file/path ?path] [?f :code.file/reader ?reader]
                      [?f :code.file/forms ?form] [?form :code.form/hash ?hash]] db))
   :changes (set (d/q '[:find ?message ?path ?a ?hash :in $ [?a ...]
                        :where [?c :code.change/commit ?commit] [?commit :geschichte.commit/message ?message]
                        [?c :code.change/path ?path] [?c ?a ?form] [?form :code.form/hash ?hash]]
                      db [:code.change/added :code.change/removed]))
   :readers (set (d/q '[:find ?message ?reader :where [?c :geschichte.commit/message ?message]
                        [?c :code.commit/readers ?reader]] db))})

(def ^:private story
  [["one" {"b.xlsx" (budget 0.19) "a.clj" (clj "(def x 1)")}]
   ["two" {"b.xlsx" (budget 0.21)}]
   ["three" {"a.clj" (clj "(def x 2)") "README" (.getBytes "text")}]
   ["four" {"b.xlsx" nil "c.xlsx" (budget 0.21)}]])

(deftest rows-and-columns-that-moved
  (let [book (fn [rows & [options]]
               (workbook {"Items" (into {} (for [[y row] (map-indexed vector rows) [x value] (map-indexed vector row) :when value]
                                             [(str (char (+ 65 (long x))) (inc (long y))) value]))
                          "Summary" {"A1" (formula (:total options "Items!B5*1.19"))}}
                         {:names {"Total" (:name options "Items!$B$5")}}))
        diff (fn [before after] (code/diff "i.xlsx" before after {:readers [office/reader]}))
        change (fn [name before after & [was]]
                 (cond-> {:kind (if (str/starts-with? (str (or after before)) "=") :formula :value)
                          :name name :defines [(str "i.xlsx#" name)] :before before :after after}
                   was (assoc :was was)))
        names #(mapv :name %)
        rows [["Item" "Price"] ["Paper" 10] ["Ink" 20] ["Pens" 30] ["Total" (formula "SUM(B2:B4)")]]
        old (book rows)
        moved {:total "Items!B6*1.19" :name "Items!$B$6"}
        with-glue (fn [total & [options]]
                    (book (-> (subvec rows 0 2) (conj ["Glue" 5]) (into (subvec rows 2 4)) (conj ["Total" (formula total)]))
                          (or options moved)))]
    (testing "an inserted row is what is in it, and what uses it"
      (let [{:keys [changes moves affected]} (diff old (with-glue "SUM(B2:B5)"))]
        (is (= [{:sheet "Items" :inserted "3:3"}] moves))
        (is (= [(change "Items!A3" nil "Glue") (change "Items!B3" nil "5")] changes))
        (is (= #{"Total" "Items!B6" "Summary!A1"} (set (names affected))))))
    (testing "formulas that were not adjusted are changes"
      (let [{:keys [changes]} (diff old (with-glue "SUM(B2:B4)" {}))]
        (is (= #{(change "Items!A3" nil "Glue") (change "Items!B3" nil "5")
                 (change "Items!B6" "=SUM(B2:B5)" "=SUM(B2:B4)" "Items!B5")
                 (change "Summary!A1" "=Items!B6*1.19" "=Items!B5*1.19")
                 (assoc (change "Total" "=Items!$B$6" "=Items!$B$5") :kind :name)}
               (set changes)))))
    (testing "a deleted row"
      (let [{:keys [changes moves affected]}
            (diff (with-glue "SUM(B2:B5)") old)]
        (is (= [{:sheet "Items" :deleted "3:3"}] moves))
        (is (= [(change "Items!A3" "Glue" nil "Items!A3") (change "Items!B3" "5" nil "Items!B3")] changes))
        (is (= #{"Total" "Items!B5" "Summary!A1"} (set (names affected))))))
    (testing "a formula that used a deleted cell, whether it says so or not"
      (doseq [now ["Items!#REF!*1.19" "Items!B2*1.19"]
              :let [{:keys [changes moves]} (diff (book rows {:total "Items!B2*1.19"})
                                                  (book (-> [(first rows)] (into (subvec rows 2 4)) (conj ["Total" (formula "SUM(B2:B3)")]))
                                                        {:total now :name "Items!$B$4"}))]]
        (is (= [{:sheet "Items" :deleted "2:2"}] moves))
        (is (= (change "Summary!A1" "=Items!B2*1.19" (str "=" now)) (first changes)))
        (is (= 3 (count changes)))))
    (testing "a column and an edit at once"
      (let [{:keys [changes moves]}
            (diff old (book [["Item" "Unit" "Price"] ["Paper" "box" 10] ["Ink" nil 25] ["Pens" "box" 30]
                             ["Total" nil (formula "SUM(C2:C4)")]]
                            {:total "Items!C5*1.19" :name "Items!$C$5"}))]
        (is (= [{:sheet "Items" :inserted "B:B"}] moves))
        (is (= #{(change "Items!B1" nil "Unit") (change "Items!B2" nil "box") (change "Items!B4" nil "box")
                 (change "Items!C3" "20" "25" "Items!B3")}
               (set changes)))))
    (testing "without one, edits are edits"
      (let [{:keys [changes] :as found} (diff old (book (assoc rows 2 ["Toner" 80])))]
        (is (= [(change "Items!A3" "Ink" "Toner") (change "Items!B3" "20" "80")] changes))
        (is (not (contains? found :moves))))
      (is (= [(change "Items!B5" "=SUM(B2:B4)" "60")] (:changes (diff old (book (assoc rows 4 ["Total" 60])))))
          "a number in the place of a formula is one change"))))

(deftest large-sheets-that-moved
  (let [cells (fn [rows] (into {} (for [[y row] (map-indexed vector rows) [x value] (map-indexed vector row)]
                                    [(str (char (+ 65 (long x))) (inc (long y))) value])))
        rows (vec (for [y (range 2000)] [(str "Item " y) (mod (* 7919 (long y)) 1000) "9"]))
        after (-> (subvec rows 0 1000) (conj ["New" 1 "9"] ["Newer" 2 "9"]) (into (subvec rows 1000)) (assoc 1500 ["Edited" 3 "9"]))
        {:keys [moves changes]} (code/diff "l.xlsx" (workbook {"S" (cells rows)}) (workbook {"S" (cells after)})
                                           {:readers [office/complete-reader]})]
    (is (= [{:sheet "S" :inserted "1001:1002"}] moves))
    (is (= 8 (count changes)))))

(deftest a-reader-added-later-reads-its-files-in-all-of-history
  (with-repository
    (fn [at-once]
      (with-repository
        (fn [later]
          (doseq [[message files] story conn [at-once later]] (commit! conn message files))
          (is (= 4 (:commits (code/index! at-once both))))
          (is (= ["one" "two"] (map :message (take 2 (code/history @at-once "b.xlsx#Assumptions!B1")))))
          (is (= [{:path "c.xlsx" :text "=B3*(1+Assumptions!$B$1)"}]
                 (map #(select-keys % [:path :text :line])
                      (code/uses at-once "c.xlsx#Assumptions!B1" both))))
          (code/index! later)
          (is (= [] (code/definitions later "c.xlsx#Assumptions!B1")))
          (is (= 4 (:commits (code/index! later both))))
          (is (= (index @at-once) (index @later)))
          (testing "and is not needed to keep the others up to date"
            (commit! later "five" {"c.xlsx" (budget 0.5) "a.clj" (clj "(def x 3)")})
            (is (= 1 (:commits (code/index! later))))
            (is (= [] (code/definitions later "c.xlsx#Assumptions!B1")) "no outdated answers")
            (is (= 1 (:commits (code/index! later both))))
            (is (= "0.5" (:text (first (code/definitions later "c.xlsx#Assumptions!B1"))))))
          (testing "nothing is left to do"
            (let [before (d/commit-id @later)]
              (code/index! later both)
              (is (= before (d/commit-id @later))))))))))

(deftest a-new-version-of-a-reader-reads-again
  (with-repository
    (fn [conn]
      (doseq [[message files] story] (commit! conn message files))
      (code/index! conn both)
      (let [loud (assoc office/reader :version 5
                        :read (fn [path bytes] (update ((:read office/reader) path bytes) :forms
                                                       (partial mapv #(update % :text str "!")))))]
        (is (= 4 (:commits (code/index! conn {:readers [code/clojure loud]}))))
        (is (= ["0.19!" "0.21!"] (map :after (take 2 (code/history @conn "b.xlsx#Assumptions!B1")))))
        (is (= "0.21!" (:text (first (code/definitions conn "c.xlsx#Assumptions!B1")))))
        (is (= #{"clojure/1" "office/5"} (into #{} (map second) (:readers (index @conn)))))))))

(deftest an-index-from-before-readers
  (with-repository
    (fn [conn]
      (commit! conn "one" {"a.clj" (clj "(def x 1)")})
      (code/index! conn)
      (d/transact conn (concat (for [{:keys [e a v]} (mapcat #(d/datoms @conn :aevt %) [:code.commit/readers :code.ref/readers :code.file/reader])]
                                 [:db/retract e a v])
                               [[:db/add [:geschichte.commit/id (:geschichte.commit/id (repo/head-commit conn))] :code.commit/indexed true]]))
      (is (= 0 (:commits (code/index! conn))))
      (is (= 1 (count (code/definitions conn "a/x"))))
      (commit! conn "two" {"a.clj" (clj "(def x 2)")})
      (is (= 1 (:commits (code/index! conn))))
      (is (= ["one" "two"] (map :message (code/history @conn "a/x")))))))

(defn- publish!
  "Commit with the index in one transaction."
  [conn message files opts]
  (write! conn files)
  (let [plan (repo/prepare-commit conn {:message message :author "Ada"})
        index (code/commit-tx @conn plan files opts)]
    (d/transact conn [[:db.fn/call (fn [db] (into (repo/prepared-commit-tx db plan) index))]])
    index))

(deftest publishing-a-commit-with-its-index
  (with-repository
    (fn [in-one]
      (with-repository
        (fn [after]
          (code/install! in-one)
          (doseq [[message files] story]
            (is (seq (publish! in-one message files both)))
            (commit! after message files)
            (code/index! after both)
            (is (= (index @after) (index @in-one)) message))
          (testing "leaves nothing for index!"
            (is (= 0 (:commits (code/index! in-one both))))
            (is (= (index @after) (index @in-one))))
          (testing "is refused while the index is behind, and index! catches up"
            (commit! in-one "five" {"a.clj" (clj "(def x 5)")})
            (is (nil? (publish! in-one "six" {"a.clj" (clj "(def x 6)")} both)))
            (is (= 2 (:commits (code/index! in-one both))))
            (is (seq (publish! in-one "seven" {"a.clj" (clj "(def x 7)")} both)))
            (is (= ["one" "three" "five" "six" "seven"] (map :message (code/history @in-one "a/x")))))
          (testing "and with a reader the index was not made with"
            (is (nil? (publish! in-one "eight" {"a.clj" (clj "(def x 8)")}
                                {:readers [code/clojure (assoc office/reader :version 5)]}))))
          (testing "nothing to commit"
            (is (nil? (publish! in-one "none" {} both)))))))))

(defn- git! [conn & args]
  (command/execute {:conn conn :config (atom {})} (vec args)))

(defn- pending-merge!
  "What `prepare-merge!` does, for one who decides on the files."
  [conn message]
  (d/transact conn [{:geschichte.repo/id (:geschichte.repo/id (query/repository @conn))
                     :geschichte.repo/merge-parent
                     [:geschichte.commit/id (d/q '[:find ?id . :in $ ?message
                                                   :where [?c :geschichte.commit/message ?message] [?c :geschichte.commit/id ?id]]
                                                 @conn message)]}]))

(defn- list-of
  "A workbook with these amounts and their total."
  [items]
  (let [rows (vec (for [[item amount] items] [item amount]))
        n (count rows)]
    (workbook {"Items" (into {(str "A" (inc n)) "Total" (str "B" (inc n)) (formula (str "SUM(B1:B" n ")"))}
                             (for [[y row] (map-indexed vector rows) [x value] (map vector ["A" "B"] row)]
                               [(str x (inc (long y))) value]))
               "Summary" {"A1" (formula (str "Items!B" (inc n) "*2"))}})))

(deftest history-of-what-was-moved
  (let [steps (fn [found] (mapv (juxt :message :name :before :after) found))
        history (fn [conn cell & [ref]] (steps (code/history @conn (str "i.xlsx#Items!" cell) (assoc both :ref ref))))
        story [["one" {"i.xlsx" (list-of [["Paper" 10] ["Ink" 20] ["Pens" 30]])}]
               ["dearer ink" {"i.xlsx" (list-of [["Paper" 10] ["Ink" 25] ["Pens" 30]])}]
               ["add glue" {"i.xlsx" (list-of [["Glue" 5] ["Paper" 10] ["Ink" 25] ["Pens" 30]])}]
               ["cheap ink" {"i.xlsx" (list-of [["Glue" 5] ["Paper" 10] ["Ink" 15] ["Pens" 30]])}]
               ["no paper" {"i.xlsx" (list-of [["Glue" 5] ["Ink" 15] ["Pens" 30]])}]]
        ink [["one" "Items!B2" nil "20"] ["dearer ink" "Items!B2" "20" "25"] ["cheap ink" "Items!B3" "25" "15"]]
        check (fn [conn]
                (is (= ink (history conn "B2")))
                (is (= [["one" "Items!B3" nil "30"]] (history conn "B3")) "moving is no change")
                (is (= [["add glue" "Items!B1" nil "5"]] (history conn "B1")))
                (is (= [["one" "Items!B4" nil "=SUM(B1:B3)"] ["add glue" "Items!B5" "=SUM(B2:B4)" "=SUM(B1:B4)"]]
                       (history conn "B4")) "a range that grew")
                (is (= ["one"] (map :message (code/history @conn "i.xlsx#Summary!A1" both))))
                (is (= [] (history conn "Z9")))
                (is (= [[nil "20"] ["20" "25"] ["25" "10"] ["10" "15"]]
                       (map (juxt :before :after) (code/history @conn "i.xlsx#Items!B2")))
                    "without readers, that of the address"))]
    (with-repository
      (fn [conn]
        (doseq [[message files] story] (commit! conn message files))
        (code/index! conn both)
        (check conn)
        (testing "a merge that takes over a file follows the branch it came from"
          (git! conn "switch" "-c" "topic")
          (commit! conn "ink on topic" {"i.xlsx" (list-of [["Tape" 1] ["Glue" 5] ["Ink" 16] ["Pens" 30]])})
          (git! conn "switch" "main")
          (commit! conn "elsewhere" {"README" (.getBytes "text")})
          (is (zero? (:exit (git! conn "merge" "topic" "-m" "merge"))))
          (code/index! conn both)
          (is (= (conj ink ["ink on topic" "Items!B3" "15" "16"]) (history conn "B3"))))
        (testing "and one that does not is not misled by it"
          (git! conn "switch" "-c" "other")
          (commit! conn "rows on other" {"i.xlsx" (list-of [["Clips" 3] ["Staples" 4] ["Tape" 1] ["Glue" 5] ["Ink" 99] ["Pens" 30]])})
          (git! conn "switch" "main")
          (let [ours (list-of [["Tape" 1] ["Glue" 5] ["Ink" 17] ["Pens" 30]])]
            (commit! conn "ink on main" {"i.xlsx" ours})
            (pending-merge! conn "rows on other")
            (repo/commit! conn {:message "keep ours" :author "Ada"})
            (is (= 2 (count (:geschichte.commit/parents (repo/head-commit conn))))))
          (code/index! conn both)
          (code/index! conn (assoc both :ref "refs/heads/other"))
          (let [before (conj ink ["ink on topic" "Items!B3" "15" "16"])]
            (is (= (conj before ["ink on main" "Items!B3" "16" "17"]) (history conn "B3"))
                (is (= (conj before ["rows on other" "Items!B5" "16" "99"]) (history conn "B5" "refs/heads/other"))))))
        (testing "and one that has something of both says what it took from the other"
          (git! conn "switch" "-c" "third")
          (commit! conn "pens on third" {"i.xlsx" (list-of [["Tape" 1] ["Glue" 5] ["Ink" 17] ["Pens" 33]])})
          (git! conn "switch" "main")
          (commit! conn "glue on main" {"i.xlsx" (list-of [["Tape" 1] ["Glue" 6] ["Ink" 17] ["Pens" 30]])})
          (pending-merge! conn "pens on third")
          (commit! conn "both" {"i.xlsx" (list-of [["Tape" 1] ["Glue" 6] ["Ink" 17] ["Pens" 33]])})
          (code/index! conn both)
          (is (= ["both" "Items!B4" "30" "33"] (peek (history conn "B4"))))
          (is (= ["glue on main" "Items!B2" "5" "6"] (peek (history conn "B2")))))))
    (with-repository
      (fn [conn]
        (code/install! conn)
        (doseq [[message files] story] (is (some? (publish! conn message files both))))
        (check conn)))))

(deftest readers-must-not-overlap
  (is (thrown-with-msg? Exception #"Two readers for"
                        (code/diff "x.xlsx" nil nil {:readers [office/reader office/complete-reader]}))))
