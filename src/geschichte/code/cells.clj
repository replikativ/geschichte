(ns geschichte.code.cells
  "Addresses and formulas of spreadsheets, for `geschichte.code.office`: what a
  formula refers to, and which cells of two versions are the same ones when rows
  or columns were inserted or deleted."
  (:require [clojure.string :as str])
  (:import [java.util TreeMap]))

(def ^:private max-range-cells
  "A larger range is used as one name, \"Sheet1!A1:A9999\"."
  500)

(defn column ^long [letters] (reduce (fn [^long n c] (+ (* 26 n) (- (int c) 64))) 0 letters))
(defn letters [^long column]
  (loop [n column found ""]
    (if (zero? n) found
        (recur (quot (dec n) 26) (str (char (+ 65 (rem (dec n) 26))) found)))))

(def ^:private formula-token
  "A string or something in another file, or a cell, range or name with its
  sheet or sheets, as in \"Jan:Mar!A1\"."
  #"(?x) \"(?:[^\"]|\"\")*\" | \[ '(?:[^']|'')*' \# [^\]]* \]
    | (?<![\p{L}\p{N}_.]) (?: ( (?: (?: '(?:[^']|'')+' | [\p{L}_][\p{L}\p{N}_.]* ) : )?
                                (?: '(?:[^']|'')+' | [\p{L}_\[][\p{L}\p{N}_.\[\]]* ) ) ! )?
      (?: \$?([A-Z]{1,3})\$?([0-9]+) (?: : \$?([A-Z]{1,3})\$?([0-9]+) )? (?![\p{L}\p{N}_.(])
        | \$?([A-Z]{1,3}) : \$?([A-Z]{1,3}) (?![\p{L}\p{N}_.(])
        | \$?([0-9]+) : \$?([0-9]+)
        | ([\p{L}_\\][\p{L}\p{N}_.\\]*) (?![\p{L}\p{N}_.(!]) )")

(defn- sheet-name
  "The name of a sheet as it is in a formula, without quotes."
  [text]
  (str/replace (str/replace text #"^'|'$" "") "''" "'"))

(defn- sheets-named
  "The sheets of a reference: all from the first to the last of \"Jan:Mar\"."
  [sheets text]
  (let [[a b] (map sheet-name (str/split text #":"))
        [i j] (map #(.indexOf ^java.util.List sheets %) [a b])]
    (cond (nil? b) [a]
          (or (neg? (long i)) (neg? (long j))) [b]
          :else (subvec sheets (min (long i) (long j)) (inc (max (long i) (long j)))))))

(defn formula-uses
  "What a formula on `sheet`, one of the `sheets` in their order, refers to:
  \"Sheet1!A1\", ranges cell by cell unless they are large, and those of the
  defined `names` in it."
  [sheets sheet names formula]
  (into #{}
        (mapcat
         (fn [[_ other c1 r1 c2 r2 ca cb ra rb name]]
           (for [on (map #(str % "!") (if other (sheets-named sheets other) [sheet]))
                 use
                 (cond
                   c2 (let [[x1 x2] (sort [(column c1) (column c2)])
                            [y1 y2] (sort [(parse-long r1) (parse-long r2)])]
                        (if (> (* (inc (- x2 x1)) (inc (- y2 y1))) (long max-range-cells))
                          [(str on (letters x1) y1 ":" (letters x2) y2)]
                          (for [x (range x1 (inc x2)) y (range y1 (inc y2))] (str on (letters x) y))))
                   c1 [(str on c1 r1)]
                   ca [(str on ca ":" cb)]
                   ra [(str on ra ":" rb)]
                   name (when-let [defined (names (str/lower-case name))] [defined]))]
             use)))
        (re-seq formula-token formula)))

(defn shifted
  "A formula as it reads some rows and columns further: Excel stores one that
  was filled into several cells once."
  [formula ^long rows ^long columns]
  (str/replace formula
               #"\"(?:[^\"]|\"\")*\"|'(?:[^']|'')+'!|(?<![\p{L}\p{N}_.$])(\$?)([A-Z]{1,3})(\$?)([0-9]+)(?![\p{L}\p{N}_.(!])"
               (fn [[whole c$ c r$ r]]
                 (if-not c whole
                         (str c$ (if (= "" c$) (letters (+ columns (column c))) c)
                              r$ (if (= "" r$) (+ rows (long (parse-long r))) r))))))

(defn touches?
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
;; Rows and columns that were inserted or deleted
;;
;; `moves` are maps like {:sheet "Budget" :inserted "5:7"}, by the numbers of the
;; new version, and {:sheet "Budget" :deleted "C:C"}, by those of the old one.

(defn- shape
  "What two cells have in common when one is the other moved."
  [{:keys [kind text]}]
  (if (= :formula kind)
    (str/replace text formula-token
                 (fn [[whole _ c1 _ _ _ ca _ ra]] (if (or c1 ca ra) "\u0000" whole)))
    text))

(defn- place
  "`[sheet column row]` of a form that is a cell."
  [{:keys [kind name]}]
  (when (#{:value :formula} kind)
    (when-let [[_ sheet c r] (re-matches #"(?s)(.*)!([A-Z]+)([0-9]+)" name)]
      [sheet (column c) (parse-long r)])))

(defn- sheets
  "`{sheet {[column row] shape}}`"
  [forms]
  (persistent!
   (reduce-kv (fn [m sheet cells] (assoc! m sheet (persistent! cells))) (transient {})
              (reduce (fn [found form]
                        (if-let [[sheet c r] (place form)]
                          (assoc found sheet (assoc! (or (found sheet) (transient {})) [c r] (shape form)))
                          found))
                      {} forms))))

(defn- segments
  "How lines move, as a map from the first line of each run that stays together
  to `[first line now, length]`. `inserted` and `deleted` are `[first last]`."
  ^TreeMap [inserted deleted]
  (let [found (TreeMap.)]
    (loop [old 1 new 1 [[i1 i2] & more-i :as inserted] (sort inserted) [[d1 d2] & more-d :as deleted] (sort deleted)]
      (cond
        (and i1 (= new (long i1))) (recur old (inc (long i2)) more-i deleted)
        (and d1 (= old (long d1))) (recur (inc (long d2)) new inserted more-d)
        :else (let [length (min (if i1 (- (long i1) new) Long/MAX_VALUE) (if d1 (- (long d1) old) Long/MAX_VALUE))]
                (.put found old [new length])
                (when (< length Long/MAX_VALUE) (recur (+ old length) (+ new length) inserted deleted)))))
    found))

(defn- line-now
  "Where `line` is now, nil if it was deleted."
  [^TreeMap segments ^long line]
  (when-let [entry (.floorEntry segments line)]
    (let [[now length] (val entry) offset (- line (long (key entry)))]
      (when (< offset (long length)) (+ (long now) offset)))))

(defn- ends-now
  "The first and last line of a range now, without those deleted at its ends."
  [^TreeMap segments ^long low ^long high]
  (let [low (or (line-now segments low) (some-> (.higherEntry segments low) val first))
        high (or (line-now segments high)
                 (when-let [entry (.floorEntry segments high)]
                   (let [[now length] (val entry)] (+ (long now) (dec (long length))))))]
    (when (and low high (<= (long low) (long high))) [low high])))

(defn- longest-increasing
  "Of `pairs`, sorted by the first, the most whose second increases too."
  [pairs]
  (let [tails (TreeMap.)]               ; last second -> the pairs, newest first
    (doseq [[_ b :as pair] pairs]
      (let [before (.lowerEntry tails b)
            chain (cons pair (when before (val before)))
            after (.ceilingKey tails b)]
        (when after (.remove tails after))
        (.put tails b chain)))
    (if (.isEmpty tails) [] (reverse (val (.lastEntry tails))))))

(def ^:private max-comparisons "Of lines, to place a difference." 40000)
(def ^:private max-compared "Cells in all those lines." 2000000)

(defn- cheapest
  "`[inserted deleted]` of the lines `a` to `a2` of one version and `b` to `b2`
  of the other, by the least edits. `edits` is how many it takes from one line
  to the other, nil for no line. The further lines may have moved, the more there
  is to compare, up to `limit`: in a large difference they are taken to have
  moved less."
  [limit a a2 b b2 edits]
  (let [a (long a) b (long b)
        m (inc (- (long a2) a)) n (inc (- (long b2) b)) d (- n m)
        spare (- (quot (long limit) (inc m)) (inc (abs d)))
        width (max 0 (min (max m n) (quot spare 2)))
        low (- (min 0 d) width) band (inc (- (+ (max 0 d) width) low))]
    (cond
      (or (zero? m) (zero? n)) [(range b (+ b n)) (range a (+ a m))]
      ;; Nobody could tell: what is more is at the end.
      (neg? spare) [(range (+ b (min m n)) (+ b n)) (range (+ a (min m n)) (+ a m))]
      :else
      (let [costs (double-array (* (inc m) band) Double/MAX_VALUE)
            steps (byte-array (* (inc m) band)) ; 0 both, 1 deleted, 2 inserted
            at (fn ^long [^long i ^long j] (+ (* i band) (- j i low)))
            within? (fn [^long i ^long j] (and (<= 0 i) (<= 0 j) (< -1 (- j i low) band)))]
        (dotimes [i (inc m)]
          (doseq [j (range (max 0 (+ i low)) (inc (min n (+ i low (dec band)))))
                  :let [i (long i) j (long j)
                        old-line (+ a (dec i)) new-line (+ b (dec j))
                        ;; A move is one thing to explain too; ties are none.
                        [cost step] (if (and (zero? i) (zero? j))
                                      [0.0 0]
                                      (reduce (fn [best option] (if (and option (< (double (first option)) (double (first best)))) option best))
                                              [Double/MAX_VALUE 0]
                                              [(when-not (or (zero? i) (zero? j))
                                                 [(+ (aget costs (at (dec i) (dec j))) (double (edits old-line new-line))) 0])
                                               (when (and (pos? i) (within? (dec i) j))
                                                 [(+ (aget costs (at (dec i) j)) 0.01 (double (edits old-line nil))) 1])
                                               (when (and (pos? j) (within? i (dec j)))
                                                 [(+ (aget costs (at i (dec j))) 0.01 (double (edits nil new-line))) 2])]))]]
            (aset costs (at i j) (double cost))
            (aset steps (at i j) (byte step))))
        (loop [i m j n inserted nil deleted nil]
          (if (and (zero? i) (zero? j))
            [inserted deleted]
            (case (int (aget steps (at i j)))
              0 (recur (dec i) (dec j) inserted deleted)
              1 (recur (dec i) j inserted (cons (+ a (dec i)) deleted))
              2 (recur i (dec j) (cons (+ b (dec j)) inserted) deleted))))))))

(defn- runs
  "`[first last]` of the runs in sorted numbers."
  [lines]
  (reduce (fn [found line]
            (let [[a b] (peek found)]
              (if (and b (= (long line) (inc (long b)))) (conj (pop found) [a line]) (conj found [line line]))))
          [] lines))

(defn- arrange
  "`[inserted deleted]` lines, given what is in the lines of two versions as
  `{line content}`, and how many `edits` it is from one content to another. Lines
  that are there once, and the same, are found first."
  [old new edits]
  (let [once (fn [lines] (let [n (frequencies (vals lines))] (into {} (for [[line content] lines :when (= 1 (n content))] [content line]))))
        new-once (once new)
        fixed (longest-increasing (sort (for [[content line] (once old) :let [other (new-once content)] :when other] [line other])))
        limit (min (long max-comparisons)
                   (quot (* (long max-compared) (inc (count old))) (inc (long (reduce + (map count (vals old)))))))
        last-line (fn [lines] (reduce max 0 (keys lines)))
        between (fn [[a b] [a2 b2]]
                  (let [same? (fn [x y] (= (get old x) (get new y)))
                        [a b] (loop [a (inc (long a)) b (inc (long b))]
                                (if (and (< a (long a2)) (< b (long b2)) (same? a b)) (recur (inc a) (inc b)) [a b]))
                        [a2 b2] (loop [a2 (dec (long a2)) b2 (dec (long b2))]
                                  (if (and (<= (long a) a2) (<= (long b) b2) (same? a2 b2)) (recur (dec a2) (dec b2)) [a2 b2]))]
                    (cheapest limit a a2 b b2 #(edits (get old %1) (get new %2)))))
        ;; Below the last line are only empty ones.
        ends [(inc (long (last-line old))) (inc (long (last-line new)))]
        gaps (map between (cons [0 0] fixed) (concat fixed [ends]))
        below? (fn [[_ line] end] (= (inc (long line)) end))
        inserted (runs (mapcat first gaps))
        deleted (runs (mapcat second gaps))]
    [(cond-> inserted (some-> (peek inserted) (below? (second ends))) pop)
     (cond-> deleted (some-> (peek deleted) (below? (first ends))) pop)]))

(defn- lines-of
  "`{line {cross-line shape}}`"
  [cells line cross]
  (persistent! (reduce-kv (fn [found position shape]
                            (let [n (position line)] (assoc! found n (assoc (get found n) (position cross) shape))))
                          (transient {}) cells)))

(defn- differences
  "How many cells would have to be edited, with this many moves."
  [old new [columns rows]]
  (let [[old-columns old-rows] (map (fn [[inserted deleted]] (segments inserted deleted)) [columns rows])
        [hit differ] (reduce-kv (fn [[hit differ] [c r] shape]
                                  (let [c (line-now old-columns c) r (line-now old-rows r)
                                        other (when (and c r) (get new [c r]))]
                                    [(if other (inc (long hit)) hit) (if (= shape other) differ (inc (long differ)))]))
                                [0 0] old)]
    (+ (long differ) (- (count new) (long hit)) (count (concat (first columns) (second columns) (first rows) (second rows))))))

(defn- sheet-moves
  "`[columns rows]`, each `[inserted deleted]`, that leave the fewest cells to
  explain."
  [old new]
  (let [none [[nil nil] [nil nil]]
        edited (fn [a b]
                 (let [both (reduce-kv (fn [n c shape] (case (get b c) nil n (if (= shape (get b c)) (+ 2 (long n)) (inc (long n))))) 0 a)]
                   ;; Cells of one only, and those that differ.
                   (- (+ (count a) (count b)) (long both))))
        rows (fn [columns]
               (let [[inserted deleted] columns
                     now (segments inserted deleted)
                     stays (into #{} (keep #(line-now now %)) (map first (keys old)))
                     was (persistent! (reduce-kv (fn [m [c r] shape] (if-let [c (line-now now c)] (assoc! m [c r] shape) m)) (transient {}) old))
                     is (if (or (seq inserted) (seq deleted)) (into {} (filter (fn [[[c]]] (stays c))) new) new)]
                 [columns (arrange (lines-of was 1 0) (lines-of is 1 0) edited)]))
        columns (fn []
                  (let [bags (fn [cells] (update-vals (lines-of cells 0 1) (comp frequencies vals)))
                        size (fn [bag] (reduce + 0 (vals bag)))
                        edited (fn [a b]
                                 (- (long (max (long (size a)) (long (size b))))
                                    (long (reduce-kv (fn [n shape k] (+ (long n) (min (long k) (long (get b shape 0))))) 0 a))))]
                    (arrange (bags old) (bags new) edited)))
        better (fn [[_ n :as best] candidate]
                 (let [m (differences old new candidate)] (if (< (long m) (long n)) [candidate m] best)))
        edits (long (differences old new none))
        few? #(< (long %) 4)]
    (if (and (few? edits) (= (count old) (count new)) (every? new (keys old)))
      none
      (let [best (better [none edits] (rows [nil nil]))]
        (first (if (few? (second best)) best (better best (rows (columns)))))))))

(defn undo
  "The moves from the new version back to the old one."
  [moves]
  (mapv (fn [{:keys [sheet inserted deleted]}]
          (cond-> {:sheet sheet} inserted (assoc :deleted inserted) deleted (assoc :inserted deleted)))
        moves))

(defn- sheet-segments
  "`{sheet [columns rows]}` as `segments`."
  [moves]
  (update-vals (group-by :sheet moves)
               (fn [moves]
                 (let [found (fn [change pattern line]
                               (for [move moves :let [[_ a b] (some->> (change move) (re-matches pattern))] :when a] [(line a) (line b)]))
                       along (fn [pattern line] (segments (found :inserted pattern line) (found :deleted pattern line)))]
                   [(along #"([A-Z]+):([A-Z]+)" column) (along #"([0-9]+):([0-9]+)" parse-long)]))))

(defn- formula-now
  "A formula after the moves, as a spreadsheet program would adjust it. nil if
  something it refers to is gone."
  [segments sheet formula]
  (let [gone (volatile! false)
        now (str/replace
             formula formula-token
             (fn [[whole other c1 r1 c2 r2 ca cb ra rb]]
               (if-let [[columns rows] (when (or c1 ca ra) (segments (if other (sheet-name other) sheet)))]
                 (let [[start end] (if (or c2 ca ra) [(or c1 ca) (or c2 cb)] [c1 c1])
                       ends (fn [along a b line show]
                              (if a
                                (let [[a b] [(line a) (line b)]
                                      found (if (<= (long a) (long b)) (ends-now along a b) (some-> (ends-now along b a) reverse))
                                      found (if (or c2 ca ra) found (when (line-now along a) found))]
                                  (if found (map show found) (vreset! gone true)))
                                [nil nil]))
                       columns-now (ends columns start end column letters)
                       rows-now (ends rows (or r1 ra) (or r2 rb r1) parse-long str)]
                   (if @gone
                     whole
                     (let [prefix (if other (str other "!") "")
                           both (map vector columns-now rows-now)
                           parts (str/split (subs whole (count prefix)) #":")]
                       (str prefix
                            (str/join ":" (map (fn [part [c r]]
                                                 (let [[_ c$ _ r$] (re-matches #"(\$?)([A-Z]*)(\$?)([0-9]*)" part)
                                                       ;; "$5" has its sign before no column.
                                                       r$ (if c r$ c$)]
                                                   (str (when c (str c$ c)) (when r (str r$ r)))))
                                               parts both))))))
                 whole)))]
    (when-not @gone now)))

(defn follow
  "A function of a form of the old version that returns it as it reads after the
  `moves`, with its former name as `:was` if it has another one. One that is
  gone is returned as it was, with `:gone` true; so is, with `:broken` true, a
  formula that refers to something that is."
  [moves]
  (let [segments (sheet-segments moves)]
    (fn [{:keys [kind name text] :as form}]
      (let [[sheet c r] (place form)
            [columns rows] (segments sheet)
            c2 (when columns (line-now columns c))
            r2 (when rows (line-now rows r))
            now (when (and c2 r2) (str sheet "!" (letters c2) r2))
            form (cond
                   (nil? columns) form
                   (nil? now) (assoc form :gone true :was name)
                   (= now name) form
                   :else (assoc form :name now :was name
                                :defines (into #{} (map #(str (subs % 0 (- (count %) (count name))) now)) (:defines form))))]
        (if (and (#{:formula :name} kind) (not (:gone form)))
          (if-let [text (formula-now segments (or sheet "") text)]
            (assoc form :text text)
            (assoc form :broken true))
          form)))))

(defn- emptied
  "The last columns and the last rows of a sheet as deletions, if the new
  version has nothing in their place. They may as well have been emptied."
  [moves sheet old new]
  (let [along (or ((sheet-segments moves) sheet) (repeat 2 (segments nil nil)))]
    (for [[segments line show] (map vector along [first second] [letters str])
          :let [last-old (reduce max 0 (map line (keys old)))
                last-new (reduce max 0 (map line (keys new)))
                first-gone (->> (into (sorted-set) (map line) (keys old))
                                rseq
                                (take-while #(> (long (or (line-now segments %) Long/MAX_VALUE)) (long last-new)))
                                last)]
          :when (and first-gone (line-now segments last-old))]
      {:sheet sheet :deleted (str (show first-gone) ":" (show last-old))})))

(defn moves
  "The rows and columns that were inserted or deleted between the forms of two
  versions, nil if none. They are found by what is in the cells: this is what
  takes the fewest edits to explain, not what someone did."
  [old-forms new-forms]
  (let [[old new] (map sheets [old-forms new-forms])
        changed (for [[sheet cells] (sort-by key old)
                      :let [others (get new sheet)]
                      :when (and others (not= cells others))]
                  [sheet cells others])
        found (vec (for [[sheet cells others] changed
                         :let [[columns rows] (sheet-moves cells others)]
                         [[inserted deleted] show] [[columns letters] [rows str]]
                         [change lines] [[:deleted deleted] [:inserted inserted]]
                         [a b] lines]
                     {:sheet sheet change (str (show a) ":" (show b))}))
        formulas (delay (filterv #(#{:formula :name} (:kind %)) old-forms))
        text-now (delay (into {} (map (juxt :name :text)) new-forms))
        ;; Formulas tell a deletion: they were adjusted to it.
        unexplained (fn [moves]
                      (count (remove (fn [{:keys [name text gone broken]}]
                                       (or gone (let [now (str (@text-now name))]
                                                  (if broken (str/includes? now "#REF!") (= now text)))))
                                     (map (follow moves) @formulas))))]
    (not-empty
     (first (reduce (fn [[moves n :as best] move]
                      (let [n (or n (unexplained moves)) more (conj moves move) m (unexplained more)]
                        (if (< (long m) (long n)) [more m] best)))
                    [found nil]
                    (mapcat (fn [[sheet cells others]] (emptied found sheet cells others)) changed))))))
